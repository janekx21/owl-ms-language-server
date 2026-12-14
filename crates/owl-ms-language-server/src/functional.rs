use std::{
    cell::RefCell,
    collections::{HashMap, HashSet},
    path::{Path, PathBuf},
    str::FromStr,
    sync::LazyLock,
};

use itertools::Itertools;
use language::Language;
use log::{debug, trace};
use pretty::RcDoc;
use ropey::{Rope, RopeSlice};
use tower_lsp::lsp_types::{DidChangeTextDocumentParams, PositionEncodingKind, Url};
use tree_sitter_c2rust::{Node, Parser, Query, QueryCursor, StreamingIterator};

use crate::{
    consts::{ofn_keyword_hover_info, STRING_IRI},
    debugging::timeit,
    error::{Error, Result},
    iri::{Iri, ToIriUnchecked, TryToIri},
    pos::Position,
    queries::{
        first_leaf, get_last_leaf, possible_nodes,
        treesitter_highlight_capture_into_semantic_token_type_index, OFN_ALL_QUERIES,
        OFN_KEYWORDS_MAP, OFN_NODE_TYPES,
    },
    range::{LineRange, Range, RangeBox},
    rope_provider::RopeProvider,
    workspace::{
        capture_by_name, changes_from_lsp, node_text, trim_full_iri_rope_slice,
        word_before_character, Annotation, Diagnostic, DiagnosticKind, DocumentId,
        FormattingSettings, FrameInfo, FrameType, Highlights, HoverResult, IriAtPosition,
        IriCompletion, IriDefinition, KeywordAction, OntologyDocument, ParsedDocument, RenameInfo,
        Workspace,
    },
    USizeextra,
};

pub static LANGUAGE_OFN: LazyLock<tree_sitter_c2rust::Language> =
    LazyLock::new(|| tree_sitter_owl_fn::LANGUAGE.into());

thread_local! {
    static OFN_PARSER: LazyLock<RefCell<Parser>> = LazyLock::new(|| {
        let mut parser = Parser::new();
        parser
            .set_language(&LANGUAGE_OFN)
            .expect("the language to be valid");
        parser.set_logger(Some(Box::new(|type_, str| match type_ {
            tree_sitter_c2rust::LogType::Parse => trace!(target: "ofn tree-sitter-parse", "{str}"),
            tree_sitter_c2rust::LogType::Lex => trace!(target: "ofn tree-sitter-lex", "{str}"),
        })));

        RefCell::new(parser)
    });
}

#[derive(Debug)]
pub struct InternalOfnDocument {
    id: DocumentId,
    parsed_document: ParsedDocument,
    /// range is the prefix name (with :) not the whole prefix like in omn
    prefixes: HashMap<String, RangeBox<String>>,
    definitions: Vec<RangeBox<IriDefinition>>,
    references: Vec<RangeBox<Iri>>,
    imports: Vec<Iri>,
    syntax_errors: Vec<Diagnostic>,
    folds: Vec<LineRange>,
    annotations: Vec<Annotation>,
    frame_infos: Vec<FrameInfo>,
}

impl InternalOfnDocument {
    pub fn new(uri: Url, version: i32, text: String) -> Self {
        // TODO what should happen with non local files?
        let path = uri.to_file_path().expect("URL should be a file path");
        Self::new_with_path(uri, version, text, path)
    }

    pub fn new_with_path(uri: Url, version: i32, text: String, path: PathBuf) -> Self {
        let id = DocumentId { path, uri, version };

        let tree = timeit("create_document (ofn) / parse", || {
            OFN_PARSER.with(|parser| {
                parser
                    .borrow_mut() // This shoud exit scope after the with
                    .parse(&text, None)
                    .expect("language to be set, no timeout to be used, no cancellation flag")
            })
        });

        let rope = Rope::from(text);
        let parsed_document = ParsedDocument::new(tree, rope);

        let prefixes = gen_prefixes(&parsed_document);
        let definitions = gen_definitions(&parsed_document, &prefixes);
        let imports = gen_imports(&parsed_document);
        let syntax_errors = gen_syntax_errors(&parsed_document);
        let references = gen_references(&parsed_document, &prefixes);
        let folds = gen_folds(&parsed_document);
        let annotations = gen_annotations(&parsed_document, &prefixes);
        let frame_infos = gen_frame_infos(&definitions, &annotations, &id.uri);

        Self {
            id,
            parsed_document,
            prefixes,
            definitions,
            references,
            imports,
            syntax_errors,
            folds,
            annotations,
            frame_infos,
        }
    }

    pub fn edit_inner(
        self, // TODO #30 do a mut instead so the analytics do not get dropped
        params: DidChangeTextDocumentParams,
        encoding: &PositionEncodingKind,
    ) -> Result<Self> {
        let new_version = params.text_document.version;
        if self.version() >= new_version {
            return Ok(self); // no change needed
        }

        if params
            .content_changes
            .iter()
            .any(|change| change.range.is_none())
        {
            // Change the whole file
            return Err(Error::LspFeatureNotSupported(
                "Whole file (null range) change event",
            ));
        }

        debug!("content changes {:#?}", params.content_changes);

        let InternalOfnDocument {
            id,
            parsed_document,
            prefixes: _,    // regenreated for now
            definitions: _, // regenreated for now
            imports: _,
            syntax_errors: _,
            references: _,
            folds: _,
            annotations: _,
            frame_infos: _,
        } = self;

        let changes = changes_from_lsp(params, encoding, parsed_document.rope());

        // Note that these ranges are in the pre edit form
        for change in &changes {
            debug!("Updating changed range (pre edit) {change:?}");
        }

        let (parsed_document, _old_tree) = OFN_PARSER.with(|parser| {
            parsed_document.edit_parsed_document(changes.iter(), &mut parser.borrow_mut())
        })?;

        // Increment ID
        let id = DocumentId {
            version: new_version,
            ..id
        };

        let prefixes = gen_prefixes(&parsed_document);
        let definitions = gen_definitions(&parsed_document, &prefixes);
        let imports = gen_imports(&parsed_document);
        let syntax_errors = gen_syntax_errors(&parsed_document);
        let references = gen_references(&parsed_document, &prefixes);
        let folds = gen_folds(&parsed_document);
        let annotations = gen_annotations(&parsed_document, &prefixes);
        let frame_infos = gen_frame_infos(&definitions, &annotations, &id.uri);

        let doc = Self {
            id,
            parsed_document,
            prefixes,
            definitions,
            references,
            imports,
            syntax_errors,
            folds,
            annotations,
            frame_infos,
        };

        Ok(doc)
    }

    fn prefix_at(&self, pos: Position) -> Option<(&String, &RangeBox<String>)> {
        self.prefixes.iter().find(|(_, v)| v.range().contains(pos))
    }

    fn prefix_name_trim_colon(&self, v: &RangeBox<String>) -> Range {
        Range::new(v.range().start, v.range().end.moved_left(1, self.rope()))
    }

    fn trim_full_iri(&self, i: &Range) -> Range {
        // Move the range to fit
        let mut range = *i;
        let start_byte = range.start.byte_index(self.parsed_document.rope());
        let end_byte = range.end.byte_index(self.parsed_document.rope());
        let text = self
            .parsed_document
            .rope()
            .get_byte_slice(start_byte..end_byte);
        debug!(
            "rope slice {start_byte}:{end_byte} -> {:?}",
            text.map(|t| t.to_string())
        );

        if text.and_then(|x| x.get_char(0)) == Some('<') {
            range.start = range.start.moved_right(1, self.parsed_document.rope());
        }
        if text.and_then(|x| x.get_char(x.len_chars().saturating_sub(1))) == Some('>') {
            range.end = range.end.moved_left(1, self.parsed_document.rope());
        }

        range
    }
}

fn gen_folds(parsed_document: &ParsedDocument) -> Vec<LineRange> {
    parsed_document
        .query(&OFN_ALL_QUERIES.folds)
        .iter()
        .map(|m| match &m.captures[..] {
            [fold_capture] => LineRange::new(
                fold_capture.node.range.start.line(),
                fold_capture.node.range.end.line(),
            ),
            _ => unimplemented!(),
        })
        .collect_vec()
}

fn gen_references(
    parsed_document: &ParsedDocument,
    prefixes: &HashMap<String, RangeBox<String>>,
) -> Vec<RangeBox<Iri>> {
    parsed_document
        .query(&OFN_ALL_QUERIES.iri_query_all)
        .into_iter()
        .filter_map(|m| {
            let iri_c = m.captures.first().expect("should be one");

            trim_full_iri_rope_slice(iri_c.node.text)
                .try_to_iri()
                .ok()
                .map(|iri| {
                    let iri = iri.try_to_full(prefixes).unwrap_or(iri);
                    RangeBox::new(iri, iri_c.node.range)
                })
        })
        .collect()
}

fn gen_prefixes(parsed_document: &ParsedDocument) -> HashMap<String, RangeBox<String>> {
    let mut prefixes = HashMap::new();
    for ele in parsed_document.query(&OFN_ALL_QUERIES.prefix) {
        let (prefix_name_c, full_iri_c) = ele
            .captures
            .into_iter()
            .next_tuple()
            .expect("should match query");

        let mut name = prefix_name_c.node.text.to_string();
        if name.ends_with(':') {
            name.pop();
        }

        let iri = trim_full_iri_rope_slice(full_iri_c.node.text).to_string();
        prefixes.insert(name, RangeBox::new(iri, prefix_name_c.node.range));
    }
    prefixes
}

fn gen_definitions(
    parsed_document: &ParsedDocument,
    prefixes: &HashMap<String, RangeBox<String>>,
) -> Vec<RangeBox<IriDefinition>> {
    parsed_document
        .query(&OFN_ALL_QUERIES.definition)
        .into_iter()
        .filter_map(|m| {
            let iri_c = m.captures.first().expect("should be one");
            trim_full_iri_rope_slice(iri_c.node.text)
                .try_to_iri()
                .ok()
                .map(|iri| {
                    let iri = iri.try_to_full(prefixes).unwrap_or(iri);
                    RangeBox::new(
                        IriDefinition {
                            iri,
                            kind: FrameType::parse(
                                iri_c.node.parent_kind.expect("iri should have parent"),
                            ),
                        },
                        iri_c.node.range,
                    )
                })
        })
        .collect()
}

fn gen_imports(parsed_document: &ParsedDocument) -> Vec<Iri> {
    parsed_document
        .query(&OFN_ALL_QUERIES.import)
        .into_iter()
        .filter_map(|m| {
            let iri_c = m.captures.iter().exactly_one().expect("should be one");
            trim_full_iri_rope_slice(iri_c.node.text).try_to_iri().ok()
        })
        .collect()
}

/// Generate the diagnostics for a single node, walking recursively down to every child and every syntax error within
fn gen_syntax_errors(parsed_document: &ParsedDocument) -> Vec<Diagnostic> {
    let mut cursor = parsed_document.tree().root_node().walk();
    let mut diagnostics = Vec::<Diagnostic>::new();

    loop {
        let node = cursor.node();

        if node.is_error() {
            let leaf = first_leaf(node);
            let range: Range = cursor.node().range().into();

            let prev_node = node.prev_sibling().unwrap_or(node.parent().unwrap_or(node));

            let mut prev = if let Some(prev_sib) = node.prev_sibling() {
                let prev_sibs_last_leaf = get_last_leaf(prev_sib);
                prev_sibs_last_leaf
            } else {
                prev_node
            };

            let mut parent_chain = vec![prev.kind()];
            while let Some(par) = prev.parent() {
                parent_chain.push(par.kind());
                prev = par;
            }

            let possible_nodes = possible_nodes(node)
                .iter()
                .map(ToString::to_string)
                .collect();
            debug!("Possible nodes: {possible_nodes:#?}");
            debug!("Parent chain: {parent_chain:#?}");

            let parent_chain_children = parent_chain
                .iter()
                .flat_map(|kind| {
                    OFN_NODE_TYPES
                        .get(&(*kind).to_string())
                        .iter()
                        .flat_map(|t| {
                            t.children
                                .types
                                .iter()
                                .map(|c| c.type_.clone())
                                .collect_vec()
                        })
                        .collect_vec()
                })
                .collect::<HashSet<_>>();

            let valid_children = parent_chain_children.intersection(&possible_nodes);

            let valid_children: String = valid_children
                // .map(|nt| node_type_to_string(nt)) // TODO!
                .sorted_unstable()
                .join(", ");

            let parent = parent_chain
                .iter()
                // .map(|parent_kind| node_type_to_string(parent_kind)) // TODO!
                .join(" < ");

            diagnostics.push(Diagnostic {
                range,
                kind: DiagnosticKind::SyntaxError {
                    valid_children,
                    parent,
                    msg: leaf
                        .to_string()
                        .trim_start_matches('(')
                        .trim_end_matches(')')
                        .to_string(),
                },
            });

            // move along
            while !cursor.goto_next_sibling() {
                // move out
                if !cursor.goto_parent() {
                    // this node has no parent, it's the root
                    return diagnostics;
                }
            }
        } else if node.has_error() {
            // move in
            let has_child = cursor.goto_first_child(); // should always work

            if !has_child {
                while !cursor.goto_next_sibling() {
                    // move out
                    if !cursor.goto_parent() {
                        // this node has no parent, it's the root
                        return diagnostics;
                    }
                }
            }
        } else {
            // move along
            while !cursor.goto_next_sibling() {
                // move out
                if !cursor.goto_parent() {
                    // this node has no parent, it's the root
                    return diagnostics;
                }
            }
        }
    }
}

fn gen_annotations(
    parsed_document: &ParsedDocument,
    prefixes: &HashMap<String, RangeBox<String>>,
) -> Vec<Annotation> {
    parsed_document
        .query(&OFN_ALL_QUERIES.annotations)
        .into_iter()
        .filter_map(|m| {
            let prop_c = capture_by_name(&OFN_ALL_QUERIES.annotations, &m.captures, "property_iri")
                .expect("valid capture");

            let sub_c = capture_by_name(&OFN_ALL_QUERIES.annotations, &m.captures, "subject_iri")
                .expect("valid capture");

            let val_s_c =
                capture_by_name(&OFN_ALL_QUERIES.annotations, &m.captures, "value_string")
                    .expect("valid capture");

            let language =
                capture_by_name(&OFN_ALL_QUERIES.annotations, &m.captures, "language_tag")
                    .and_then(|lt_c| {
                        Language::try_from(lt_c.node.text.to_string().trim_start_matches('@')).ok()
                    });

            let datatype =
                capture_by_name(&OFN_ALL_QUERIES.annotations, &m.captures, "datatype_iri")
                    .and_then(|datatype_iri_c| {
                        trim_full_iri_rope_slice(datatype_iri_c.node.text)
                            .try_to_iri()
                            .ok()?
                            .try_to_full(prefixes)
                    })
                    .unwrap_or(STRING_IRI.to_iri_unchecked());

            Some(Annotation {
                frame_iri: trim_full_iri_rope_slice(sub_c.node.text)
                    .try_to_iri()
                    .ok()?
                    .try_to_full(prefixes)?,
                iri: trim_full_iri_rope_slice(prop_c.node.text)
                    .try_to_iri()
                    .ok()?
                    .try_to_full(prefixes)?,
                string_value: trim_quoted_string(val_s_c.node.text),
                language,
                datatype,
            })
        })
        .inspect(|a| debug!("- {a:?}"))
        .collect()
}

fn gen_frame_infos(
    definitions: &[RangeBox<IriDefinition>],
    annotations: &[Annotation],
    self_uri: &Url,
) -> Vec<FrameInfo> {
    definitions
        .iter()
        .map(|d| FrameInfo {
            iri: d.value().iri.clone(),
            annotations: annotations
                .iter()
                .filter(|a| a.frame_iri == d.value().iri)
                .cloned()
                .collect(),
            frame_type: d.value().kind,
            definitions: vec![crate::workspace::Location {
                uri: self_uri.clone(),
                range: *d.range(),
            }],
        })
        .into_group_map_by(|f| (f.iri.clone(), f.frame_type))
        .into_values()
        .map(|fis| {
            fis.into_iter()
                .tree_reduce(FrameInfo::merge)
                .expect("at least one element")
        })
        .collect()
}

fn trim_quoted_string(rc: RopeSlice) -> String {
    if let Some(slice) = rc.as_str() {
        // This does not need to allocate twice
        slice.trim_matches('"').to_string()
    } else {
        rc.to_string().trim_matches('"').to_string()
    }
}

impl PartialEq for InternalOfnDocument {
    fn eq(&self, other: &Self) -> bool {
        self.id == other.id
    }
}

impl Eq for InternalOfnDocument {}

impl OntologyDocument for InternalOfnDocument {
    fn path(&self) -> &Path {
        self.id.path.as_path()
    }

    fn uri(&self) -> &Url {
        &self.id.uri
    }

    fn version(&self) -> i32 {
        self.id.version
    }
    fn rope(&self) -> &Rope {
        self.parsed_document.rope()
    }

    fn frame_infos(&self) -> Vec<&FrameInfo> {
        self.frame_infos.iter().collect()
    }

    fn find_frame_info(&self, iri: &Iri) -> Option<FrameInfo> {
        self.definitions
            .iter()
            .filter(|d| &d.value().iri == iri)
            .map(|d| FrameInfo {
                iri: d.value().iri.clone(),
                annotations: self
                    .annotations
                    .iter()
                    .filter(|a| a.frame_iri == d.value().iri)
                    .cloned()
                    .collect(),
                frame_type: d.value().kind,
                definitions: vec![crate::workspace::Location {
                    uri: self.uri().clone(),
                    range: *d.range(),
                }],
            })
            .tree_reduce(FrameInfo::merge)
    }

    fn ontology_iri(&self) -> Option<Iri> {
        None // TODO
    }

    fn version_iri(&self) -> Option<Iri> {
        None // TODO
    }

    fn definitions(&self) -> Vec<&RangeBox<IriDefinition>> {
        debug!(
            "get definitions of func {:?} and got {:#?}",
            self.id, self.definitions
        );
        self.definitions.iter().collect()
    }

    fn references(&self) -> Vec<&RangeBox<Iri>> {
        self.references.iter().collect()
    }

    fn directly_imports(&self) -> Vec<&Iri> {
        self.imports.iter().collect()
    }

    fn directly_references_doc(&self) -> Vec<&Iri> {
        self.imports.iter().collect()
    }

    fn local_diagnostics(&self) -> &[Diagnostic] {
        &self.syntax_errors
    }

    fn iri_location(&self, iri: &Iri) -> Vec<Range> {
        // TODO optimize using hashmap
        self.references
            .iter()
            .filter(|rb| *rb.value() == *iri)
            .map(|rb| *rb.range())
            .collect()
    }

    fn abbreviated_iri_to_full_iri(&self, iri: &Iri) -> Option<Iri> {
        iri.try_to_full(&self.prefixes)
    }

    fn full_iri_to_abbreviated_iri(&self, full_iri: &Iri) -> Option<String> {
        full_iri.try_to_abbriviated(&self.prefixes).map(|s| {
            if s.contains(':') {
                s
            } else {
                format!(":{s}") // We have to prefix!
            }
        })
    }

    fn prefixes(&self) -> HashMap<String, String> {
        self.prefixes
            .iter()
            .map(|(k, v)| (k.clone(), v.value().clone()))
            .collect()
    }

    fn range(&self) -> Range {
        self.parsed_document.tree().root_node().range().into()
    }

    fn iri_at(&self, pos: Position) -> Option<RangeBox<IriAtPosition>> {
        self.references
            .iter()
            .find(|r| r.range().contains(pos))
            .map(|i| {
                RangeBox::new(
                    IriAtPosition {
                        full_iri: i.value().clone(),
                        is_import: false,   // TODO!
                        is_ontology: false, // TODO!
                        frame_type: self
                            .definitions
                            .iter()
                            .find(|d| &d.value().iri == i.value())
                            .map(|d| d.value().kind),
                    },
                    *i.range(),
                )
            })
    }

    fn rename_range(&self, pos: Position) -> Option<Range> {
        self.iri_at(pos)
            .map(|i| self.trim_full_iri(i.range()))
            .or_else(|| {
                self.prefix_at(pos)
                    .map(|(_, v)| self.prefix_name_trim_colon(v))
            })
    }

    fn rename_info_at(&self, pos: Position, new_name: &str) -> Result<Option<RenameInfo>> {
        debug!("func rename info at {pos} {new_name}");
        Ok(self
            .iri_at(pos)
            .and_then(|i| {
                debug!("rename frame {:?}", i.value());
                let new_iri = Iri::from_str(new_name).ok()?;

                // TODO Problem! What if this is a full iri
                let new_full_iri = self
                    .abbreviated_iri_to_full_iri(&new_iri)
                    .unwrap_or(new_iri);

                Some(RenameInfo::Iri(crate::workspace::IriRenameInfo {
                    old_iri: i.value().full_iri.clone(),
                    new_iri: new_full_iri,
                    frame_type: i.value().frame_type?,
                }))
            })
            .or_else(|| {
                self.prefix_at(pos)
                    .map(|(k, _)| RenameInfo::Prefix(k.clone(), new_name.to_string()))
            })
            .inspect(|i| debug!("rename info result{i:?}")))
    }

    fn rename_edits(&self, rename_info: &RenameInfo) -> Vec<RangeBox<String>> {
        debug!("rename info func {rename_info:#?}");
        match rename_info {
            RenameInfo::Iri(iri_rename_info) => self
                .references
                .iter()
                .filter_map(|iri_box| {
                    if iri_box.value() == &iri_rename_info.old_iri {
                        let value = self.full_iri_to_shorter_iri(&iri_rename_info.new_iri);

                        Some(RangeBox::new(value, *iri_box.range()))
                    } else {
                        None
                    }
                })
                .collect(),
            RenameInfo::Prefix(old_prefix, new_prefix) => {
                if self.prefixes.contains_key(new_prefix) && old_prefix != new_prefix {
                    // this is a conflict, lets not rename anything!
                    return vec![];
                }
                if let Some(p) = self.prefixes.get(old_prefix) {
                    let name_range = *p.range();

                    let mut edits = vec![RangeBox::new(format!("{new_prefix}:"), name_range)];
                    for iri in self.references() {
                        if let Some(postfix) = iri.value().strip_prefix(p.value()) {
                            if !postfix.contains('/') && !postfix.contains('#') {
                                edits.push(RangeBox::new(
                                    if new_prefix.is_empty() {
                                        postfix.into()
                                    } else {
                                        format!("{new_prefix}:{postfix}")
                                    },
                                    *iri.range(),
                                ));
                            }
                        }
                    }
                    edits
                } else {
                    vec![]
                }
            }
        }
    }

    fn keyword_actions_at(&self, _pos: Position) -> Vec<KeywordAction> {
        vec![] // TODO
    }

    fn all_iris_in_range(&self, range: Range) -> Vec<RangeBox<Iri>> {
        // TODO optimize
        self.references
            .iter()
            .filter(|rb| rb.range().overlaps(&range))
            .map(|rb| RangeBox::new(rb.value().clone(), *rb.range()))
            .collect()
    }

    fn formatted(&self, options: &FormattingSettings) -> String {
        let root = self.parsed_document.tree().root_node();
        let doc = to_doc(&root, self.rope(), options);
        doc.pretty(options.ruler_width as usize).to_string()
    }

    fn hover(&self, pos: Position) -> Option<HoverResult> {
        // TODO optimize
        // TODO include ontology iri
        let iri_hover = self
            .references
            .iter()
            .find(|d| d.range().contains(pos))
            .map(|d| HoverResult::Iri {
                iri: d.value().clone(),
                range: *d.range(),
            });

        if iri_hover.is_some() {
            return iri_hover;
        }

        let node = self
            .parsed_document
            .tree()
            .root_node()
            .descendant_for_point_range(pos.into(), pos.into())?;

        let range: Range = node.range().into();

        let text = ofn_keyword_hover_info(node.kind());
        if text.is_empty() {
            None
        } else {
            Some(HoverResult::Keyword { text, range })
        }
    }

    fn highlights(&self, range: Range) -> Highlights {
        let query_source = tree_sitter_owl_fn::HIGHLIGHTS_QUERY;
        let query = Query::new(&LANGUAGE_OFN, query_source).expect("valid query expect");
        let mut query_cursor = QueryCursor::new();
        if range != Range::FULL_RANGE {
            query_cursor.set_point_range(range.into());
        }
        let matches = query_cursor.matches(
            &query,
            self.parsed_document.tree().root_node(),
            RopeProvider::new(self.rope()),
        );

        let nodes = matches
            .map_deref(|m| m.captures)
            .flatten()
            .map(|c| {
                (
                    c.node,
                    treesitter_highlight_capture_into_semantic_token_type_index(
                        query.capture_names()[c.index as usize],
                    ),
                )
            })
            .collect_vec();

        nodes
            .iter()
            .map(|(node, type_index)| RangeBox::new(*type_index, node.range().into()))
            .collect()
    }

    fn get_keyword_competions_at(&self, pos: Position) -> Vec<String> {
        /// Returns the position of the last non-whitespace char before `pos`.
        /// If there is none (start of document), returns the start position.
        fn skip_whitespace_left(mut pos: Position, rope: &Rope) -> Position {
            loop {
                let prev = pos.moved_left(1, rope);
                if prev == pos {
                    return pos; // start of document, can't move further
                }
                match rope.get_char(prev.char_index(rope)) {
                    Some(c) if c.is_whitespace() => pos = prev,
                    _ => return prev, // non-whitespace (or oob): this is the last char of the previous token
                }
            }
        }

        debug!("rope:\n{}\n{}", self.parsed_document.rope(), pos);

        let line = self
            .rope()
            .get_line(pos.line() as usize)
            .map(|s| s.to_string())
            .unwrap_or_default();
        debug!("line: {line:?}");
        let partial = word_before_character(pos.character_byte() as usize, &line);

        // look at the char just before the word, skipping whitespace
        let anchor = pos.moved_left(partial.chars().count().to_u32(), self.rope());
        let left = skip_whitespace_left(anchor, self.rope()); // no extra moved_left

        let root = self.parsed_document.tree().root_node();
        let mut node = root
            .descendant_for_point_range(left.into(), left.into())
            .expect("pos in a node");

        // descend to the last leaf that ends at/before the anchor
        // (ERROR nodes have children for the tokens that did parse)
        while let Some(child) = node
            .children(&mut node.walk())
            .filter(|c| c.end_position() <= anchor.into())
            .last()
        {
            node = child;
        }

        // if node.kind() == ")" {
        //     if let Some(parent) = node.parent() {
        //         if !parent.is_error() {
        //             // the axiom/expression this paren closes: use goto-based state
        //             node = parent;

        //             // Lets try one parent up when the next parse state is invalid
        //             if node.next_parse_state() == u16::MAX {
        //                 node = node.parent().unwrap_or(node);
        //             }
        //         }
        //     }
        // }

        debug!("left: {left}, node: {node:#?}");

        let state = node.next_parse_state();
        debug!(
            "anchor node: {:?}, parent: {:?}, state: {state}",
            node.kind(),
            node.parent().map(|p| p.kind())
        );
        let mut lei = LANGUAGE_OFN
            .lookahead_iterator(state)
            .or_else(|| {
                debug!("fallback to sate 1");
                LANGUAGE_OFN.lookahead_iterator(1)
            })
            .expect("valid state");

        lei.iter_names()
            .inspect(|n| debug!("- LEI name: {n}"))
            .filter_map(|x| OFN_KEYWORDS_MAP.get(x))
            .cloned()
            .inspect(|n| debug!("- Keyword: {n}"))
            .filter(|kw| kw.starts_with(&partial))
            .unique()
            .collect_vec()
    }

    fn get_iri_completions_at(&self, pos: Position, workspace: &Workspace) -> Vec<IriCompletion> {
        let pos_one_left = pos.moved_left(1, self.rope());
        let node = self
            .parsed_document
            .tree()
            .root_node()
            .named_descendant_for_point_range(pos_one_left.into(), pos_one_left.into())
            .expect("The pos to be in at least one node");

        let partial_text = node_text(&node, self.rope()).to_string();

        debug!("get iri completions, partial text: {partial_text:?}, node: {node:?}");
        if node.kind() == "abbreviatedIRI" {
            workspace
                .search_frame(partial_text.trim_start_matches(':'))
                .into_iter()
                .unique_by(|(_, iri, _)| iri.clone())
                .sorted_unstable_by_key(|(v, _, _)| v.clone())
                .filter_map(|(full, maybe_full_iri, frame)| {
                    debug!("- Found canidate: {full:?}");
                    let iri = self.full_iri_to_shorter_iri(&maybe_full_iri);
                    if iri == partial_text {
                        None
                    } else {
                        Some(IriCompletion {
                            label: frame.label(workspace).unwrap_or(full),
                            details: frame.info_display(workspace),
                            edit: RangeBox::new(iri, node.range().into()),
                            deprecated: frame.is_deprecated(),
                        })
                    }
                })
                .collect_vec()
        } else {
            Vec::new()
        }
    }

    fn statistic(&self) -> String {
        "Not implemented".into()
    }

    fn add_annotation_edits(&self, _annotation: Annotation) -> Vec<RangeBox<String>> {
        vec![]
    }

    fn folding_range(&self) -> Vec<LineRange> {
        self.folds.clone()
    }
}

fn to_doc(node: &Node, rope: &Rope, options: &FormattingSettings) -> RcDoc<'static, ()> {
    // I do not target 32 systems
    #[allow(clippy::cast_possible_wrap)]
    let text = node_text(node, rope).to_string();
    debug!(
        "to_doc for {text} that is {} at {:?}",
        node.kind(),
        node.range()
    );
    let mut cursor = node.walk();

    // So if this node as an error child then the translation into RcDoc could exclude that error node.
    // Therefore, lets not translate it at all.
    if node.children(&mut cursor).any(|child| child.is_error()) {
        return RcDoc::text(text);
    }

    match node.kind() {
        "ontologyDocument" => {
            // ontologyDocument: $ => seq(repeat($.prefixDeclaration), $.Ontology),

            let mut cursor = node.walk();

            let prefix_docs = node
                .children(&mut cursor)
                .filter(|n| n.kind() == "prefixDeclaration")
                .map(|n| to_doc(&n, rope, options))
                .collect_vec();

            let ontology_doc = node
                .children(&mut cursor)
                .find(|n| n.kind() == "Ontology")
                .map_or(RcDoc::nil(), |n| to_doc(&n, rope, options));

            if prefix_docs.is_empty() {
                ontology_doc
            } else {
                RcDoc::intersperse(
                    [
                        RcDoc::intersperse(prefix_docs, RcDoc::hardline()),
                        ontology_doc,
                    ],
                    RcDoc::hardline().append(RcDoc::hardline().append(RcDoc::hardline())),
                )
            }
        }
        "Ontology" => {
            // Ontology :=
            //   'Ontology' '(' [ ontologyIRI [ versionIRI ] ]
            //      directlyImportsDocuments
            //      ontologyAnnotations
            //      axioms
            //   ')'

            let mut cursor = node.walk();
            let children = node.children(&mut cursor);
            debug!("node kind ? {:#?}", children.collect_vec());

            let mut cursor = node.walk();
            let children = node.children(&mut cursor).collect_vec();

            let ontology_iri_doc = children
                .iter()
                .find(|n| n.kind() == "ontologyIRI")
                .map_or(RcDoc::nil(), |n| to_doc(n, rope, options));

            let version_iri_doc = children
                .iter()
                .find(|n| n.kind() == "versionIRI")
                .map_or(RcDoc::nil(), |n| to_doc(n, rope, options));

            RcDoc::intersperse(
                [
                    RcDoc::concat([
                        RcDoc::text("Ontology("),
                        RcDoc::softline_(),
                        ontology_iri_doc,
                        RcDoc::softline(),
                        version_iri_doc,
                    ])
                    .nest(isize::try_from(options.tab_size).expect("tab size should not truncate")),
                    RcDoc::intersperse(
                        children
                            .iter()
                            .filter(|n| {
                                n.is_named()
                                    && n.kind() != "ontologyIRI"
                                    && n.kind() != "versionIRI"
                            })
                            .chunk_by(|n| {
                                if n.kind() == "Axiom" {
                                    n.child(0).expect("axiom has exacly one child").kind()
                                    // TODO what you could also do is then also spererate different kinds of declarations for example
                                } else {
                                    n.kind()
                                }
                            })
                            .into_iter()
                            .map(|(key, mut group)| {
                                debug!("new chunk of kind {key}");
                                if key == "comment" {
                                    let first = group.next().expect("at least one elment");
                                    let last = group.last().unwrap_or(first);
                                    let text = rope.byte_slice(first.start_byte()..last.end_byte());
                                    RcDoc::text(text.to_string())
                                } else {
                                    RcDoc::intersperse(
                                        group.map(|n| to_doc(n, rope, options)),
                                        RcDoc::hardline(),
                                    )
                                }
                            }),
                        RcDoc::hardline().append(RcDoc::hardline()),
                    ),
                    RcDoc::text(")"),
                ],
                RcDoc::hardline(),
            )
        }
        _ => RcDoc::text(text), // this applies also to "ERROR" nodes!
    }
}

#[cfg(test)]
mod tests {

    use super::*;
    use indoc::indoc;
    use tempdir::TempDir;
    use test_log::{self, test};

    #[test]
    fn keyword_completion_class_assertion() {
        keyword_completion_helper(
            &indoc! {"
                Ontology(
                    Cla#cursor#
                )
            "},
            &["ClassAssertion"],
        );
    }

    #[test]
    fn keyword_completion_declaration() {
        keyword_completion_helper(
            &indoc! {"
                Ontology(
                    Dec#cursor#
                )
            "},
            &["Declaration"],
        );
    }

    #[test]
    fn keyword_completion_ontology() {
        keyword_completion_helper(
            &indoc! {"
                Ont#cursor#
            "},
            &["Ontology"],
        );
    }

    #[test]
    fn keyword_completion_prefix() {
        keyword_completion_helper(
            &indoc! {"
                Pref#cursor#
            "},
            &["Prefix"],
        );
    }

    #[test]
    fn keyword_completion_class() {
        keyword_completion_helper(
            &indoc! {"
                Ontology(
                    Declaration( Cla#cursor#
                )
            "},
            &["Class"],
        );
    }

    fn keyword_completion_helper(ont: &str, keywords: &[&str]) {
        // Arrange
        let cursor = ont.find("#cursor#").unwrap();
        let ont = ont.replace("#cursor#", "");
        let dir = TempDir::new("owl-ms-test").unwrap();
        let path = dir.path().join("foo.ofn");
        let doc = InternalOfnDocument::new(Url::from_file_path(path).unwrap(), 0, ont);
        let cursor = Position::new_from_byte_index(doc.rope(), cursor);

        // Act
        let completions = doc.get_keyword_competions_at(cursor);

        // Assert
        assert_eq!(completions, keywords);
    }

    #[test]
    fn iri_completion_abbr() {
        iri_completions_helper(
            &indoc! {"
                Prefix(:=<http://exammple/onto#>)
                Ontology(
                    Declaration(Class(:hello))

                    SubClassOf(:he#cursor#)
                )
            "},
            &["http://exammple/onto#hello"],
        );
    }

    fn iri_completions_helper(ont: &str, completions: &[&str]) {
        // Arrange
        let cursor = ont.find("#cursor#").unwrap();
        let ont = ont.replace("#cursor#", "");
        let dir = TempDir::new("owl-ms-test").unwrap();
        let path = dir.path().join("foo.ofn");
        let doc = InternalOfnDocument::new(Url::from_file_path(path.clone()).unwrap(), 0, ont);
        let cursor = Position::new_from_byte_index(doc.rope(), cursor);
        let mut ws = Workspace::new(tower_lsp::lsp_types::WorkspaceFolder {
            uri: Url::from_file_path(dir).unwrap(),
            name: "test".into(),
        });
        ws.insert_internal_document(crate::workspace::InternalDocument::Ofn(doc));
        let doc = ws.get_internal_document(&path).unwrap();

        // Act
        let res = doc.get_iri_completions_at(cursor, &ws);

        // Assert
        assert_eq!(res.into_iter().map(|c| c.label).collect_vec(), completions);
    }
}
