use crate::{
    catalog::Catalog,
    range::{Change, Range},
    rope_provider::RopeProvider,
    test_helpers::*,
    workspace::{
        apply_change_to_rope_and_tree, diagnostics as ws_diagnostics, DiagnosticKind,
        OntologyDocument,
    },
    *,
};
use futures::{SinkExt, StreamExt};
use horned_owl::{
    io::{OWXParserConfiguration, ParserConfiguration, RDFParserConfiguration},
    model::{AnnotatedComponent, Build},
};
use indoc::indoc;
use pos::Position;
use pretty_assertions::assert_eq;
use ropey::Rope;
use serde_json::json;
use sophia::api::term::SimpleTerm;
use tempdir::TempDir;
use test_log::test;
use tower_lsp::{jsonrpc::Response, LspService};
use tree_sitter_c2rust::Tree;

/// This module contains all functional tests.
/// Each test's function name is in the form of `<function>_<thing>_<condition>_<expectation>`.

/////////////////////////
// Tree sitter tests
/////////////////////////

#[test]
fn parse_ofn_should_work() {
    let mut parser = arrange_parser_ofn();

    let source_code = "Prefix(:=<http://www.example.com/iri#>)
Prefix(o:=<http://www.example.com/iri#>)
Prefix(owl:=<http://www.w3.org/2002/07/owl#>)
Prefix(rdf:=<http://www.w3.org/1999/02/22-rdf-syntax-ns#>)
Prefix(xml:=<http://www.w3.org/XML/1998/namespace>)
Prefix(xsd:=<http://www.w3.org/2001/XMLSchema#>)
Prefix(rdfs:=<http://www.w3.org/2000/01/rdf-schema#>)


Ontology(<http://www.example.com/iri>
<http://www.example.com/viri>

)";

    // Act
    let tree = parser.parse(source_code, None).unwrap();

    // Assert
    info!("{tree:?}");
    assert_eq!(tree.root_node().has_error(), false);
}

#[test]
fn parse_omn_should_work() {
    setup();
    // Arrange
    let mut parser = arrange_parser_omn();

    let source_code = "Ontology: Foobar";

    // Act
    let tree = parser.parse(source_code, None).unwrap();

    // Assert
    assert_eq!(tree.root_node().has_error(), false);
}

#[test]
#[ignore = "Just for experimentation"]
fn reparse_ontology_node_ids() {
    // Just for exploration purposes
    setup();
    // Arrange
    let mut parser = arrange_parser_omn();

    let source_code = indoc! {"
Ontology: Foobar
    # The foo class
    Class: Foo
    Datatype: Bar
    Class: FooBar
    "};
    let mut rope = Rope::from(source_code);
    let mut tree = {
        let rope_provider = RopeProvider::new(&rope);
        parser
            .parse_with_options(&mut |i, _| rope_provider.chunk_callback(i), None, None)
            .unwrap()
    };

    info!("Text: \n{rope}\n");
    print_tree(&tree);

    info!("------ edit ------");
    let edits = [
        (
            Range::new(Position::new(0, 10), Position::new(0, 16)),
            "Foo Bar",
        ),
        (Range::new(Position::new(3, 0), Position::new(3, 0)), "#"),
    ];

    for (range, text) in edits {
        apply_change_to_rope_and_tree(
            &mut tree,
            &mut rope,
            &Change {
                range,
                text: text.to_string(),
            },
        )
        .unwrap();
    }

    info!("Text: \n{rope}\n");
    print_tree(&tree);

    info!("------ reparsing ------");

    // Act
    let rope_provider = RopeProvider::new(&rope);
    let tree_2 = parser
        .parse_with_options(
            &mut |i, _| rope_provider.chunk_callback(i),
            Some(&tree),
            None,
        )
        .unwrap();

    // Assert

    info!("Text: \n{rope}\n");
    print_tree(&tree_2);

    for change in tree.changed_ranges(&tree_2) {
        info!("Changed syntax at {}", Range::from(change));
    }

    for change in tree_2.changed_ranges(&tree) {
        info!("Changed syntax (rev) at {}", Range::from(change));
    }

    panic!();
}

fn print_tree(tree: &Tree) {
    let mut w = tree.walk();
    'outer: loop {
        info!(
            "{}+ {}, ID: {}, C?: {}, {:?}",
            " ".repeat(w.depth() as usize),
            w.node().kind(),
            w.node().id(),
            w.node().has_changes(),
            w.node().byte_range(),
        );

        // In order traversal
        if !w.goto_first_child() {
            while !w.goto_next_sibling() {
                if !w.goto_parent() {
                    break 'outer;
                }
            }
        }
    }
}

///////////////////////////////////////////
// Backend Tests
//////////////////////////////////////////

#[test]
#[ignore = "This was just a spike for messing around"]
fn horned_owl_should_parse_rdf_xml() {
    let x = r##"
<rdf:RDF xmlns="http://www.example.com/iri#"
     xml:base="http://www.example.com/iri"
     xmlns:o="http://www.example.com/iri#"
     xmlns:owl="http://www.w3.org/2002/07/owl#"
     xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
     xmlns:xml="http://www.w3.org/XML/1998/namespace"
     xmlns:xsd="http://www.w3.org/2001/XMLSchema#"
     xmlns:rdfs="http://www.w3.org/2000/01/rdf-schema#">
    <owl:Ontology rdf:about="http://www.example.com/iri">
        <owl:versionIRI rdf:resource="http://www.example.com/viri"/>
    </owl:Ontology>

    <owl:Class rdf:about="http://www.example.com/iri#C"/>

</rdf:RDF>"##;
    let mut buffer = x.as_bytes();

    let b = Build::new_string();

    let a =
        horned_owl::io::rdf::reader::read_with_build::<String, AnnotatedComponent<String>, &[u8]>(
            &mut buffer,
            &b,
            ParserConfiguration {
                rdf: RDFParserConfiguration { lax: true },
                owx: OWXParserConfiguration::default(),
            },
        )
        .unwrap();
    info!("{a:?}");
}

#[test]
#[ignore = "This was just a spike for messing around"]
fn sophia_should_parse_rdf_xml() {
    use sophia::api::prelude::*;
    use sophia::inmem::graph::LightGraph;

    use sophia::turtle::serializer::nt::NtSerializer;
    let x = r##"
<rdf:RDF xmlns="http://www.example.com/iri#"
     xml:base="http://www.example.com/iri"
     xmlns:o="http://www.example.com/iri#"
     xmlns:owl="http://www.w3.org/2002/07/owl#"
     xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
     xmlns:xml="http://www.w3.org/XML/1998/namespace"
     xmlns:xsd="http://www.w3.org/2001/XMLSchema#"
     xmlns:rdfs="http://www.w3.org/2000/01/rdf-schema#">
    <owl:Ontology rdf:about="http://www.example.com/iri">
        <owl:versionIRI rdf:resource="http://www.example.com/viri"/>
    </owl:Ontology>

    <owl:Class rdf:about="http://www.example.com/iri#C"/>

    <rdf:Property rdf:about="http://www.w3.org/2000/01/rdf-schema#seeAlso">
      <rdfs:isDefinedBy rdf:resource="http://www.w3.org/2000/01/rdf-schema#"/>
      <rdfs:label>seeAlso</rdfs:label>
      <rdfs:comment>Further information about the subject resource.</rdfs:comment>
      <rdfs:range rdf:resource="http://www.w3.org/2000/01/rdf-schema#Resource"/>
      <rdfs:domain   rdf:resource="http://www.w3.org/2000/01/rdf-schema#Resource"/>
    </rdf:Property>
</rdf:RDF>"##;

    let graph: LightGraph = sophia::xml::parser::parse_str(x).collect_triples().unwrap();

    let triples = graph
        .triples_matching(
            |s: SimpleTerm| {
                s.iri()
                    .map(|iri| iri.as_str() == "http://www.w3.org/2000/01/rdf-schema#seeAlso")
                    .unwrap_or(false)
            },
            Any,
            Any,
        )
        .flatten()
        .flat_map(
            |[subject, predicate, object]| match (subject, predicate, object) {
                (SimpleTerm::Iri(r), _, c) => {
                    info!("Found one {c:#?}");
                    Some(r)
                }
                _ => None,
            },
        );
    for a in triples {
        info!("{a}");
    }

    // for [a, b, c] in triples {
    //     let a = a.iri().unwrap();
    //     let a = a.as_str();
    //     let b = b.iri().unwrap();
    //     let b = b.as_str();
    //     let c = c.iri().unwrap();
    //     let c = c.as_str();
    //     info!("{a},{b},{c}");
    // }

    let mut nt_stringifier = NtSerializer::new_stringifier();
    let example2 = nt_stringifier.serialize_graph(&graph).unwrap().as_str();
    info!("nt={example2:#?}");
}

#[test(tokio::test)]
async fn backend_did_open_should_create_document() {
    setup();
    // Arrange
    let service = arrange_backend(None, vec![]).await;

    let dir = TempDir::new("owl-ms-test").unwrap();
    let url = Url::from_file_path(dir.path().join("foo.omn")).unwrap();

    // Act

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: "abc".to_string(),
            },
        })
        .await;

    // Assert
    let sync = service.inner().read_sync().await;
    let workspaces = sync.workspaces();
    let workspace = workspaces.iter().exactly_one().unwrap();

    let docs = workspace.internal_documents().collect_vec();

    let doc = docs
        .iter()
        .exactly_one()
        .unwrap_or_else(|_| panic!("Should be exactly one"));

    assert_eq!(doc.uri(), &url);
    assert_eq!(doc.version(), 0);
    assert_eq!(doc.rope().to_string(), "abc");
    assert!(!doc.local_diagnostics().is_empty());
}

#[test(tokio::test)]
async fn backend_did_open_ofn_should_create_document() {
    setup();
    // Arrange
    let service = arrange_backend(None, vec![]).await;

    let dir = TempDir::new("owl-ms-test").unwrap();
    let url = Url::from_file_path(dir.path().join("foo.ofn")).unwrap();

    // Act

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "owl-functional".to_string(),
                version: 0,
                text: "abc".to_string(),
            },
        })
        .await;

    // Assert
    let sync = service.inner().read_sync().await;
    let workspaces = sync.workspaces();
    let workspace = workspaces.iter().exactly_one().unwrap();

    let docs = workspace.internal_documents().collect_vec();

    let doc = docs
        .iter()
        .exactly_one()
        .unwrap_or_else(|_| panic!("Should be exactly one"));

    let _ofn = match doc {
        InternalDocument::Ofn(internal_fn_document) => internal_fn_document,
        _ => panic!("Should be ofn"),
    };
    // TODO ofn do stuff

    assert_eq!(doc.uri(), &url);
    assert_eq!(doc.version(), 0);
    assert_eq!(doc.rope().to_string(), "abc");
    // assert!(!doc.local_diagnostics().is_empty()); // TODO
}

#[test(tokio::test)]
async fn backend_did_open_ttl_should_create_document() {
    setup();
    // Arrange
    let service = arrange_backend(None, vec![]).await;

    let dir = TempDir::new("owl-ms-test").unwrap();
    let url = Url::from_file_path(dir.path().join("foo.ofn")).unwrap();

    // Act

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "turtle".to_string(),
                version: 0,
                text: "abc".to_string(),
            },
        })
        .await;

    // Assert
    let sync = service.inner().read_sync().await;
    let workspaces = sync.workspaces();
    let workspace = workspaces.iter().exactly_one().unwrap();

    let docs = workspace.internal_documents().collect_vec();

    let doc = docs
        .iter()
        .exactly_one()
        .unwrap_or_else(|_| panic!("Should be exactly one"));

    let _doc = match doc {
        InternalDocument::Ttl(doc) => doc,
        _ => panic!("Should be ttl"),
    };
    // TODO ofn do stuff

    assert_eq!(doc.uri(), &url);
    assert_eq!(doc.version(), 0);
    assert_eq!(doc.rope().to_string(), "abc");
    // assert!(!doc.local_diagnostics().is_empty()); // TODO
}

#[test(tokio::test)]
async fn backend_semantic_highlight_ttl_should_not_panic() {
    setup();
    // Arrange
    let service = arrange_backend(None, vec![]).await;

    let dir = TempDir::new("owl-ms-test").unwrap();
    let url = Url::from_file_path(dir.path().join("foo.ofn")).unwrap();

    let ontology = r#"


# =============================================================================
# highlight-test.ttl -- exercises every capture in highlights.scm
# =============================================================================

# --- directives: @keyword.directive, @namespace, punctuation.delimiter -------
@base <http://example.org/> .
@prefix ex: <http://example.org/ns#> .
@prefix rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#> .
@prefix xsd: <http://www.w3.org/2001/XMLSchema#> .
@prefix : <http://example.org/default#> .

# SPARQL-style directives (case-insensitive)
BASE <http://example.org/sparql/>
PREFIX foaf: <http://xmlns.com/foaf/0.1/>
prefix schema: <http://schema.org/>

# --- subjects (@constant), predicates (@variable.other.member) ---------------
# `a` (@keyword) and its objects (@type)
ex:alice a foaf:Person, <http://example.org/ns#Agent> ;
    foaf:name "Alice"@en, "Alicia"@es-ES ;      # lang_tag (@attribute)
    foaf:age 30 ;                               # integer
    ex:height 1.68 ;                            # decimal
    ex:mass 6.0e1 ;                             # double
    ex:balance -.5e2 ;                          # double, signed
    ex:active true ;                            # boolean
    ex:retired false ;
    foaf:knows ex:bob, _:carol, [] ;            # blank_node_label, anon
    ex:address [                                # blank_node_property_list
        ex:city "Paris" ;
        ex:zip "75001"^^xsd:string ;            # datatype (prefixed_name)
        ex:code "42"^^<http://www.w3.org/2001/XMLSchema#integer> ;
    ] ;
    ex:friends ( ex:bob ex:dave 1 2.5 "three" ) ;   # collection
    ex:empty ( ) ;
    <http://example.org/ns#customPredicate> "iri predicate" ;
    <#me> ex:self <#anchor> .

# --- IRI and blank-node subjects ---------------------------------------------
<http://example.org/thing> ex:label "an IRI subject" .
<#fragment> ex:label "a fragment subject" .
_:b1 ex:label "a blank node subject" .
[] ex:label "an anon subject" .
[ ex:label "property list subject" ] ex:other "trailing properties" .

# --- default (empty) prefix --------------------------------------------------
:thing :prop :value .

# --- numbers -----------------------------------------------------------------
ex:numbers
    ex:int1 42 ;
    ex:int2 -7 ;
    ex:int3 +7 ;
    ex:dec1 3.14 ;
    ex:dec2 .5 ;
    ex:dec3 -0.001 ;
    ex:dbl1 1e10 ;
    ex:dbl2 -2.5E-3 ;
    ex:dbl3 .5e2 ;
    ex:dbl4 12.e+3 .

# --- strings and escapes (@string, @constant.character.escape) --------------
ex:strings
    ex:double "double quoted with \"escape\" and \n newline and \t tab" ;
    ex:single 'single quoted with \'escape\' and \\ backslash' ;
    ex:unicode "caf\u00E9 and \U0001F600" ;
    ex:longDouble """long
double "quoted" string
with \t escapes""" ;
    ex:longSingle '''long
single 'quoted' string
with \n escapes''' ;
    ex:langLong """Bonjour
le monde"""@fr .

# --- graphs: labels (@type), GRAPH (@keyword), braces ------------------------
{
    ex:default1 ex:p "default graph, no label" .
}

ex:graph1 {
    ex:s1 ex:p1 ex:o1 .
    ex:s2 ex:p2 "last triple has no terminating dot"
}

GRAPH <http://example.org/graph2> {
    ex:s3 a ex:Thing ;
        ex:p3 "iri graph label" .
}

GRAPH _:graph3 {
    ex:s4 ex:p4 42 .
}

GRAPH ex:graph4 {
    ex:s5 ex:p5 true
}

<http://example.org/graph5> {
    ex:s6 ex:p6 ex:o6 .
}

_:graph6 {
    ex:s7 ex:p7 1.5e0 .
}
        
    "#;

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "turtle".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Act

    let result = service
        .inner()
        .semantic_tokens_full(SemanticTokensParams {
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
            partial_result_params: PartialResultParams {
                partial_result_token: None,
            },
            text_document: TextDocumentIdentifier { uri: url.clone() },
        })
        .await;

    // Assert
    result.unwrap().unwrap();
}

/// This tests if the "did_change" feature works on the lsp. It takes the document DEF and adds two changes resolving in ABCDEFGHI.
#[test(tokio::test)]
async fn backend_did_change_should_update_internal_rope() -> error::Result<()> {
    setup();
    // Arrange
    let service = arrange_backend(None, vec![]).await;

    let dir = TempDir::new("owl-ms-test").unwrap();
    let ontology_url = Url::from_file_path(dir.path().join("file.omn")).unwrap();

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: ontology_url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: "DE😊F".to_string(),
            },
        })
        .await;

    {
        let sync = service.inner().read_sync().await;
        info!("{sync:#?}");
    }

    // Act
    service
        .inner()
        .did_change(DidChangeTextDocumentParams {
            text_document: VersionedTextDocumentIdentifier {
                uri: ontology_url.clone(),
                version: 2,
            },
            content_changes: vec![
                TextDocumentContentChangeEvent {
                    range: Some(lsp_types::Range {
                        start: lsp_types::Position::new(0, 0),
                        end: lsp_types::Position::new(0, 0),
                    }),
                    range_length: None,
                    text: "A😊BC".to_string(),
                },
                TextDocumentContentChangeEvent {
                    range: Some(lsp_types::Range {
                        start: lsp_types::Position::new(
                            0,
                            // Changes depend on each other in order. By the time that the first
                            // change is applied the line ends at charater 6 not 3.
                            14,
                        ),
                        end: lsp_types::Position::new(0, 14),
                    }),
                    range_length: None,
                    text: "GH😊I".to_string(),
                },
            ],
        })
        .await;

    // Assert
    let sync = service.inner().read_sync().await;
    info!("{sync:#?}");
    let (doc, _) = sync.get_internal_document(&ontology_url).unwrap();

    let doc_content = doc.rope().to_string();

    assert_eq!(doc_content, "A😊BCDE😊FGH😊I");
    Ok(())
}

#[test(tokio::test)]
async fn backend_hover_on_class_should_show_class_info() {
    setup();
    // Arrange
    let service = arrange_backend(
        None,
        vec![("http://www.w3.org/2000/01/rdf-schema", "dummy")],
    )
    .await;

    let dir = TempDir::new("owl-ms-test").unwrap();
    let url = Url::from_file_path(dir.path().join("file.omn")).unwrap();

    let ontology = r#"
        Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>
        Ontology: HoverOnto
            Class: Janek
                Annotations:
                    rdfs:label "Janek der Coder"@de,
                    rdfs:label "Janek the coder"@en
        AnnotationProperty: rdfs:label
    "#;
    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Act
    let hover_result = service
        .inner()
        .hover(HoverParams {
            text_document_position_params: TextDocumentPositionParams {
                text_document: TextDocumentIdentifier { uri: url.clone() },
                position: lsp_types::Position::new(3, 21),
            },
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
        })
        .await
        .unwrap();

    // Assert
    assert_empty_diagnostics(&service).await;
    let hover_result = hover_result.unwrap();
    let range = hover_result.range.unwrap();
    assert_eq!(
        range,
        // Range of the "Janek" in the ontology
        lsp_types::Range {
            start: lsp_types::Position::new(3, 19),
            end: lsp_types::Position::new(3, 24)
        }
    );

    let contents = match hover_result.contents {
        HoverContents::Scalar(MarkedString::String(str)) => str,
        _ => panic!("Did not think of that"),
    };
    info!("Contents: {}", contents);

    assert!(contents.contains("Class"));
    assert!(contents.contains("**Janek"));
    assert!(contents.contains("`label`: Janek der Coder"));
    assert!(contents.contains("German"));
    assert!(!contents.contains("English")); // because english is implied
    assert!(contents.contains("IRI: Janek"));
}

#[test(tokio::test)]
async fn backend_hover_on_class_should_show_datatype_label() {
    setup();
    // Arrange
    let service = arrange_backend(
        None,
        vec![("http://www.w3.org/2000/01/rdf-schema", "dummy")],
    )
    .await;

    let dir = TempDir::new("owl-ms-test").unwrap();
    let url = Url::from_file_path(dir.path().join("file.omn")).unwrap();

    let ontology = r#"
        Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>
        Prefix: : <http://example.com/o#>
        Ontology: HoverOnto
            Class: Janek
                Annotations:
                    rdfs:deprecated "true"^^bool

            AnnotationProperty: rdfs:label
            AnnotationProperty: rdfs:deprecated
            Datatype: bool
                Annotations: rdfs:label "Wahrheitswert"@de
    "#;
    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Act
    let hover_result = service
        .inner()
        .hover(HoverParams {
            text_document_position_params: TextDocumentPositionParams {
                text_document: TextDocumentIdentifier { uri: url.clone() },
                position: lsp_types::Position::new(4, 21), // hover "Janek" the class definition iri
            },
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
        })
        .await
        .unwrap();

    // Assert
    assert_empty_diagnostics(&service).await;
    let hover_result = hover_result.unwrap();

    let contents = match hover_result.contents {
        HoverContents::Scalar(MarkedString::String(str)) => str,
        _ => panic!("Did not think of that"),
    };
    info!("Contents: {}", contents);

    assert!(contents.contains("Class"));
    assert!(contents.contains("Janek"));
    assert!(contents.contains("Wahrheitswert"));
    assert!(contents.contains("German"));
}

async fn arrange_multi_file_ontology() -> (LspService<Backend>, TempDir) {
    let tmp_dir = arrange_workspace_folders(|dir| {
        vec![
            WorkspaceMember::Folder {
                name: "ontology-a".into(),
                children: vec![
                    WorkspaceMember::CatalogFile(
                        Catalog::new(dir.join("catalog-v001.xml").to_str().unwrap())
                            .with_uri("http://ontology-a.org/a1.omn", "a1.omn")
                            .with_uri("http://ontology-a.org/a2.omn", "a2.omn"),
                    ),
                    WorkspaceMember::OmnFile {
                        name: "a2.omn".into(),
                        content: r#"
                        Prefix: #comment
                            : #comment
                            <http://ontology-a.org/ontology#> #comment
                        Prefix: #comment
                            rdfs: #comment
                            <http://www.w3.org/2000/01/rdf-schema#> #comment
                        Ontology: #comment
                            <http://ontology-a.org/a2.omn> #comment
                            AnnotationProperty: rdfs:label
                            Class: #comment
                                ClassA2 #comment
                                Annotations: #comment
                                    rdfs:label #comment
                                    "Some class in A2", #comment
                                    test #comment
                                    "test" #comment
                            Class: test
                    "#
                        .into(),
                    },
                ],
            },
            WorkspaceMember::Folder {
                name: "ontology-b".into(),
                children: vec![
                    WorkspaceMember::CatalogFile(
                        Catalog::new(dir.join("catalog-v001.xml").to_str().unwrap())
                            .with_uri("http://ontology-b.org/b1.omn", "b1.omn")
                            .with_uri("http://ontology-b.org/b2.omn", "b2.omn"),
                    ),
                    WorkspaceMember::OmnFile {
                        name: "b2.omn".into(),
                        content: r#"
                        Prefix: : <http://ontology-a.org/ontology#>
                        Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>
                        Ontology: <http://ontology-b.org/b2.omn>
                            AnnotationProperty: rdfs:label
                            Class: ClassB2
                                Annotations:
                                    rdfs:label "Some class in B2"
                    "#
                        .into(),
                    },
                ],
            },
        ]
    });

    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(tmp_dir.path()).unwrap(),
            name: "test wosrkpace".into(),
        }),
        vec![
            ("http://www.w3.org/2000/01/rdf-schema", ""), //dummy
        ],
    )
    .await;

    let url = Url::from_file_path(tmp_dir.path().join("ontology-a").join("a1.omn")).unwrap();

    let ontology = r#"
        Prefix: : <http://ontology-a.org/ontology#>
        Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>
        Ontology: <http://ontology-a.org/a1.omn>
            Import: <http://ontology-a.org/a2.omn>
            AnnotationProperty: rdfs:label
            Class: ClassA1
                Annotations:
                    rdfs:label "Some class in A1"
                SubClassOf: ClassA2,ClassB2

    "#;

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    (service, tmp_dir)
}

#[test(tokio::test)]
async fn backend_hover_in_multi_file_ontology_should_work() {
    setup();
    // Arrange
    let (service, tmp_dir) = arrange_multi_file_ontology().await;

    let url = Url::from_file_path(tmp_dir.path().join("ontology-a").join("a1.omn")).unwrap();

    // Act
    let hover_result = service
        .inner()
        .hover(HoverParams {
            text_document_position_params: TextDocumentPositionParams {
                text_document: TextDocumentIdentifier { uri: url.clone() },
                position: lsp_types::Position::new(9, 31),
            },
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
        })
        .await
        .unwrap();

    // Assert
    let diagnostics = service_diagnostics(&service).await;
    assert!(
        diagnostics.len() == 1,
        "The not defined class B2 should generate a diagnostic"
    );
    let hover_result = hover_result.unwrap();
    let range = hover_result.range.unwrap();
    assert_eq!(
        range,
        // Range of the "Janek" in the ontology
        lsp_types::Range {
            start: lsp_types::Position::new(9, 28),
            end: lsp_types::Position::new(9, 35)
        }
    );

    let contents = match hover_result.contents {
        HoverContents::Scalar(MarkedString::String(str)) => str,
        _ => panic!("Did not think of that"),
    };
    let sync = service.inner().read_sync().await;
    info!("{:#?}", sync.workspaces());
    info!("{contents}");
    assert!(contents.contains("Some class in A2"));
    assert!(contents.contains("test"));
}

#[test(tokio::test)]
async fn backend_hover_in_multi_file_ontology_on_not_imported_iri_should_not_work() {
    setup();
    // Arrange
    let (service, tmp_dir) = arrange_multi_file_ontology().await;

    let url = Url::from_file_path(tmp_dir.path().join("ontology-a").join("a1.omn")).unwrap();

    // Act
    let hover_result = service
        .inner()
        .hover(HoverParams {
            text_document_position_params: TextDocumentPositionParams {
                text_document: TextDocumentIdentifier { uri: url.clone() },
                position: lsp_types::Position::new(9, 38),
            },
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
        })
        .await
        .unwrap();

    // Assert
    let diagnostics = service_diagnostics(&service).await;
    assert!(
        diagnostics.len() == 1,
        "The not defined class B2 should generate a diagnostic"
    );
    let hover_result = hover_result.unwrap();

    let contents = match hover_result.contents {
        HoverContents::Scalar(MarkedString::String(str)) => str,
        _ => panic!("Did not think of that"),
    };
    assert!(contents.contains("ClassB2"));
    assert!(!contents.contains("Some class"));
    assert!(!contents.contains("b2"));
}

#[test(tokio::test)]
async fn backend_hover_on_external_simple_iri_should_show_external_info() {
    setup();
    // Arrange
    let tmp_dir = arrange_workspace_folders(|dir| {
        vec![WorkspaceMember::Folder {
            name: "ontology-a".into(),
            children: vec![WorkspaceMember::CatalogFile(
                Catalog::new(dir.join("catalog-v001.xml").to_str().unwrap())
                    .with_uri("http://ontology-a.org/a1", "a1.omn")
                    .with_uri("http://ontology-a.org/a2", "http://ontology-a.org/a2.owx"),
            )],
        }]
    });

    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(tmp_dir.path()).unwrap(),
            name: "test wosrkpace".into(),
        }),
        vec![
            (
                "http://ontology-a.org/a2.owx",
                r##"
                <?xml version="1.0"?>
                <Ontology xmlns="http://www.w3.org/2002/07/owl#"
                     xml:base="http://foo.org/ontology"
                     xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
                     xmlns:xml="http://www.w3.org/XML/1998/namespace"
                     xmlns:xsd="http://www.w3.org/2001/XMLSchema#"
                     xmlns:rdfs="http://www.w3.org/2000/01/rdf-schema#"
                     ontologyIRI="http://foo.org/ontology#">

                     <Prefix name="" IRI="http://foo.org/ontology#"/>
                     <Prefix name="rdfs" IRI="http://www.w3.org/2000/01/rdf-schema#"/>

                    <Declaration>
                        <Class IRI="ClassA2"/>
                    </Declaration>

                    <AnnotationAssertion>
                        <AnnotationProperty abbreviatedIRI="rdfs:label"/>
                        <IRI>ClassA2</IRI>
                        <Literal>Some class in A2</Literal>
                    </AnnotationAssertion>

                </Ontology>
            "##,
            ),
            ("http://www.w3.org/2000/01/rdf-schema", "dummy"),
        ],
    )
    .await;

    let url = Url::from_file_path(tmp_dir.path().join("ontology-a").join("a1.omn")).unwrap();

    let ontology = r#"
        Prefix: : <http://foo.org/ontology#>
        Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>
        Ontology: <http://ontology-a.org/a1>
            Import: <http://ontology-a.org/a2>
            Class: ClassA1
                Annotations:
                    rdfs:label "Some class in A1"
                SubClassOf: ClassA2,ClassB2
            AnnotationProperty: rdfs:label
    "#;

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    let url = Url::from_file_path(tmp_dir.path().join("ontology-a").join("a1.omn")).unwrap();

    // Act
    let hover_result = service
        .inner()
        .hover(HoverParams {
            text_document_position_params: TextDocumentPositionParams {
                text_document: TextDocumentIdentifier { uri: url.clone() },
                position: lsp_types::Position::new(8, 32), // ClassA2
            },
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
        })
        .await
        .unwrap();

    // Assert
    let diagnostics = service_diagnostics(&service).await;
    debug!("{diagnostics:#?}");
    assert!(
        diagnostics.len() == 1,
        "The not defined class B2 should generate a diagnostic"
    );
    let hover_result = hover_result.unwrap();

    let contents = match hover_result.contents {
        HoverContents::Scalar(MarkedString::String(str)) => str,
        _ => panic!("Did not think of that"),
    };
    // info!("{:#?}", service.inner().workspaces.read());
    info!("contents={contents}");
    assert!(!contents.contains("**ClassA2**"));
    assert!(contents.contains("Some class in A2"));
}

#[test(tokio::test)]
async fn backend_hover_on_external_full_iri_should_show_external_info() {
    setup();
    // Arrange
    let tmp_dir = arrange_workspace_folders(|dir| {
        vec![WorkspaceMember::Folder {
            name: "ontology-a".into(),
            children: vec![WorkspaceMember::CatalogFile(
                Catalog::new(dir.join("catalog-v001.xml").to_str().unwrap())
                    .with_uri("http://ontology-a.org/a1", "a1.omn")
                    .with_uri("http://ontology-a.org/a2", "http://ontology-a.org/a2.owx"),
            )],
        }]
    });

    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(tmp_dir.path()).unwrap(),
            name: "test wosrkpace".into(),
        }),
        vec![
            (
                "http://ontology-a.org/a2.owx",
                r##"
                <?xml version="1.0"?>
                <Ontology xmlns="http://www.w3.org/2002/07/owl#"
                     xml:base="http://foo.org/a"
                     xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
                     xmlns:xml="http://www.w3.org/XML/1998/namespace"
                     xmlns:xsd="http://www.w3.org/2001/XMLSchema#"
                     xmlns:rdfs="http://www.w3.org/2000/01/rdf-schema#"
                     ontologyIRI="http://ontology-a.org/a2.owx">

                     <Prefix name="rdfs" IRI="http://www.w3.org/2000/01/rdf-schema#"/>

                    <Declaration>
                        <Class IRI="#ClassA2"/>
                    </Declaration>

                    <AnnotationAssertion>
                        <AnnotationProperty abbreviatedIRI="rdfs:label"/>
                        <IRI>#ClassA2</IRI>
                        <Literal>Some class in A2</Literal>
                    </AnnotationAssertion>

                </Ontology>
            "##,
            ),
            ("http://www.w3.org/2000/01/rdf-schema", "dummy"),
        ],
    )
    .await;

    let url = Url::from_file_path(tmp_dir.path().join("ontology-a").join("a1.omn")).unwrap();

    let ontology = r#"
        Prefix: : <http://ontology-a.org/a1#> Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>
        Ontology: <http://ontology-a.org/a1>
            Import: <http://ontology-a.org/a2>
            Class: ClassA1
                Annotations:
                    rdfs:label "Some class in A1"
                SubClassOf: <http://ontology-a.org/a2.owx#ClassA2>,ClassB2

            AnnotationProperty: rdfs:label
    "#;

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    let url = Url::from_file_path(tmp_dir.path().join("ontology-a").join("a1.omn")).unwrap();

    // Act
    let hover_result = service
        .inner()
        .hover(HoverParams {
            text_document_position_params: TextDocumentPositionParams {
                text_document: TextDocumentIdentifier { uri: url.clone() },
                position: lsp_types::Position::new(7, 32),
            },
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
        })
        .await
        .unwrap();

    // Assert
    let diagnostics = service_diagnostics(&service).await;
    debug!("{diagnostics:#?}");
    assert!(
        diagnostics.len() == 1,
        "The not defined class B2 should generate a diagnostic"
    );
    let hover_result = hover_result.unwrap();

    let contents = match hover_result.contents {
        HoverContents::Scalar(MarkedString::String(str)) => str,
        _ => panic!("Did not think of that"),
    };
    info!("contents={contents}");
    assert!(!contents.contains("**ClassA2**"));
    assert!(contents.contains("Some class in A2"));
    assert!(contents.contains("IRI: http://ontology-a.org/a2.owx#ClassA2"));
}

#[test(tokio::test)]
async fn backend_hover_on_external_rdf_document_at_simple_iri_should_show_external_info() {
    setup();
    // Arrange
    let tmp_dir = arrange_workspace_folders(|dir| {
        vec![WorkspaceMember::Folder {
            name: "ontology-a".into(),
            children: vec![WorkspaceMember::CatalogFile(
                Catalog::new(dir.join("catalog-v001.xml").to_str().unwrap())
                    .with_uri("http://ontology-a.org/a1", "a1.omn")
                    .with_uri("http://ontology-a.org/a2", "http://ontology-a.org/a2.rdf"),
            )],
        }]
    });

    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(tmp_dir.path()).unwrap(),
            name: "test wosrkpace".into(),
        }),
        vec![
            (
                "http://ontology-a.org/a2.rdf",
                r##"
                <?xml version="1.0"?>
                <rdf:RDF xmlns="http://www.w3.org/2002/07/owl#"
                     xml:base="http://www.w3.org/2002/07/owl"
                     xmlns:owl="http://www.w3.org/2002/07/owl#"
                     xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
                     xmlns:xml="http://www.w3.org/XML/1998/namespace"
                     xmlns:xsd="http://www.w3.org/2001/XMLSchema#"
                     xmlns:rdfs="http://www.w3.org/2000/01/rdf-schema#">
                    <Ontology rdf:about="http://ontology-a.org/a2.rdf"/>

                    <!-- http://ontology-a.org/a2#ClassA2 -->

                    <Class rdf:about="http://foo.org/ontology#ClassA2">
                        <rdfs:label>Some class in A2</rdfs:label>
                    </Class>
                </rdf:RDF>
            "##,
            ),
            ("http://foo.org/ontology", "dummy"),
            ("http://www.w3.org/1999/02/22-rdf-syntax-ns", "dummy"),
            ("http://www.w3.org/2002/07/owl", "dummy"),
            ("http://www.w3.org/2000/01/rdf-schema", "dummy"),
        ],
    )
    .await;

    let url = Url::from_file_path(tmp_dir.path().join("ontology-a").join("a1.omn")).unwrap();

    let ontology = r#"
        Prefix: : <http://foo.org/ontology#> Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>
        Ontology: <http://ontology-a.org/a1>
            Import: <http://ontology-a.org/a2>
            Class: ClassA1
                Annotations:
                    rdfs:label "Some class in A1"
                SubClassOf: ClassA2,ClassB2
        AnnotationProperty: rdfs:label
    "#;

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    let url = Url::from_file_path(tmp_dir.path().join("ontology-a").join("a1.omn")).unwrap();

    // Act
    let hover_result = service
        .inner()
        .hover(HoverParams {
            text_document_position_params: TextDocumentPositionParams {
                text_document: TextDocumentIdentifier { uri: url.clone() },
                position: lsp_types::Position::new(7, 32),
            },
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
        })
        .await
        .unwrap();

    // Assert
    let diagnostics = service_diagnostics(&service).await;
    debug!("{diagnostics:#?}");
    assert!(
        diagnostics.len() == 1,
        "The not defined class B2 should generate a diagnostic"
    );
    let hover_result = hover_result.unwrap();

    let contents = match hover_result.contents {
        HoverContents::Scalar(MarkedString::String(str)) => str,
        _ => panic!("Did not think of that"),
    };
    // info!("{:#?}", service.inner().workspaces.read());
    info!("contents={contents}");
    assert!(!contents.contains("**ClassA2**"));
    assert!(contents.contains("Some class in A2"));
}

#[test(tokio::test)]
async fn backend_formatting_on_omn_should_correctly_format() -> error::Result<()> {
    setup();
    // Arrange

    let source = indoc! {"
    Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#> Prefix:    a:    <http://a.b/c/>

    Prefix:    b:    <http://a.b/b/>
    Ontology:   foo    ver
    Class:    A    SubClassOf: Y    Annotations:   rdfs:label    \"Y\"    EquivalentTo:    Y

                 DisjointWith:    Y   DisjointUnionOf:    Y,Z    HasKey:    Y



    Datatype:     B
               EquivalentTo:    Y
    DataProperty:    C
    ObjectProperty:    D
    AnnotationProperty:    E
    Individual:    F
    Class: C
    SubClassOf: p some (A and B)
    SubClassOf: inverse p some (A and B)
    SubClassOf: inverse p some A and B
    Class: Y
    Class: Z
    AnnotationProperty: rdfs:label
    Class: p
    "};

    // Reordering frames is disabled on default
    let target = indoc! {"
    Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>
    Prefix: a: <http://a.b/c/>
    Prefix: b: <http://a.b/b/>

    Ontology: foo ver


    Class: A
        SubClassOf: Y
        Annotations: rdfs:label \"Y\"
        EquivalentTo: Y
        DisjointWith: Y
        DisjointUnionOf: Y, Z
        HasKey: Y

    Datatype: B
        EquivalentTo: Y

    DataProperty: C


    ObjectProperty: D


    AnnotationProperty: E


    Individual: F


    Class: C
        SubClassOf: p some ( A and B )
        SubClassOf: inverse p some ( A and B )
        SubClassOf: inverse p some A and B

    Class: Y


    Class: Z


    AnnotationProperty: rdfs:label


    Class: p

    "};

    let tmp_dir = arrange_workspace_folders(|_| vec![]);

    let service = arrange_backend(
        None,
        vec![("http://a.b/c/", "dummy"), ("http://a.b/b/", "dummy")],
    )
    .await;

    let url = Url::from_file_path(tmp_dir.path().join("main.omn")).unwrap();
    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: source.to_string(),
            },
        })
        .await;

    // Act
    let result = service
        .inner()
        .formatting(DocumentFormattingParams {
            text_document: TextDocumentIdentifier { uri: url.clone() },
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
            options: FormattingOptions {
                tab_size: 4,
                insert_spaces: true,
                ..FormattingOptions::default()
            },
        })
        .await
        .unwrap();

    // Assert
    assert_empty_diagnostics(&service).await;
    let edits = result.unwrap();

    service
        .inner()
        .did_change(DidChangeTextDocumentParams {
            text_document: VersionedTextDocumentIdentifier {
                uri: url.clone(),
                version: 1,
            },
            content_changes: edits
                .iter()
                .sorted_by_key(|e| e.range.start)
                .rev()
                .map(|e| TextDocumentContentChangeEvent {
                    range: Some(e.range),
                    range_length: None,
                    text: e.new_text.clone(),
                })
                .collect(),
        })
        .await;

    let sync = service.inner().read_sync().await;
    let workspace = sync.get_workspace(&url).unwrap();

    let doc = workspace
        .get_internal_document(&url.to_file_path().unwrap())
        .unwrap();
    assert_empty_diagnostics(&service).await;
    assert_eq!(doc.rope().to_string(), target);
    Ok(())
}

#[test(tokio::test)]
async fn backend_formatting_on_ofn_should_correctly_format() -> error::Result<()> {
    setup();
    // Arrange

    let source = indoc! {r#"
        Prefix(:=<http://www.co-ode.org/ontologies/pizza/pizza.owl#>) Prefix(rdfs:=<http://www.w3.org/2000/01/rdf-schema#>) Prefix(pizza:=<http://www.co-ode.org/ontologies/pizza/pizza.owl#>)


        Ontology(<http://www.co-ode.org/ontologies/pizza> <http://www.co-ode.org/ontologies/pizza/2.0.0>
        Annotation(dc:description "An ontology about pizzas and their toppings.

        This is an example ontology that contains all constructs required for the various versions of the Pizza Tutorial run by Manchester University (see http://owl.cs.manchester.ac.uk/publications/talks-and-tutorials/protg-owl-tutorial)."@en) Annotation(dc:title "pizza"@en) Declaration(Class(pizza:American)) Declaration(Class(pizza:AmericanHot)) Declaration(Class(pizza:AnchoviesTopping)) Declaration(Class(pizza:ArtichokeTopping)) Declaration(Class(pizza:AsparagusTopping))

        ############################
        #   Classes
        ############################

        # Class: :Developer (:Developer)

        EquivalentClasses(:Developer DataHasValue(:canCode "true"^^xsd:boolean))
        SubClassOf(:Developer :Person)
        #hi
        
    "#};

    // Reordering frames is disabled on default
    let target = indoc! {r#"
        Prefix(:=<http://www.co-ode.org/ontologies/pizza/pizza.owl#>)
        Prefix(rdfs:=<http://www.w3.org/2000/01/rdf-schema#>)
        Prefix(pizza:=<http://www.co-ode.org/ontologies/pizza/pizza.owl#>)


        Ontology(<http://www.co-ode.org/ontologies/pizza>
            <http://www.co-ode.org/ontologies/pizza/2.0.0>
        Annotation(dc:description "An ontology about pizzas and their toppings.

        This is an example ontology that contains all constructs required for the various versions of the Pizza Tutorial run by Manchester University (see http://owl.cs.manchester.ac.uk/publications/talks-and-tutorials/protg-owl-tutorial)."@en)
        Annotation(dc:title "pizza"@en)

        Declaration(Class(pizza:American))
        Declaration(Class(pizza:AmericanHot))
        Declaration(Class(pizza:AnchoviesTopping))
        Declaration(Class(pizza:ArtichokeTopping))
        Declaration(Class(pizza:AsparagusTopping))

        ############################
        #   Classes
        ############################

        # Class: :Developer (:Developer)

        EquivalentClasses(:Developer DataHasValue(:canCode "true"^^xsd:boolean))
        SubClassOf(:Developer :Person)

        #hi
        )"#};

    let tmp_dir = arrange_workspace_folders(|_| vec![]);

    let service = arrange_backend(
        None,
        vec![("http://a.b/c/", "dummy"), ("http://a.b/b/", "dummy")],
    )
    .await;

    let url = Url::from_file_path(tmp_dir.path().join("main.omn")).unwrap();
    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "owl-functional".to_string(),
                version: 0,
                text: source.to_string(),
            },
        })
        .await;

    // Act
    let result = service
        .inner()
        .formatting(DocumentFormattingParams {
            text_document: TextDocumentIdentifier { uri: url.clone() },
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
            options: FormattingOptions {
                tab_size: 4,
                insert_spaces: true,
                ..FormattingOptions::default()
            },
        })
        .await
        .unwrap();

    // Assert
    // assert_empty_diagnostics(&service).await; // TODO
    let edits = result.unwrap();

    service
        .inner()
        .did_change(DidChangeTextDocumentParams {
            text_document: VersionedTextDocumentIdentifier {
                uri: url.clone(),
                version: 1,
            },
            content_changes: edits
                .iter()
                .sorted_by_key(|e| e.range.start)
                .rev()
                .map(|e| TextDocumentContentChangeEvent {
                    range: Some(e.range),
                    range_length: None,
                    text: e.new_text.clone(),
                })
                .collect(),
        })
        .await;

    let sync = service.inner().read_sync().await;
    let workspace = sync.get_workspace(&url).unwrap();

    let doc = workspace
        .get_internal_document(&url.to_file_path().unwrap())
        .unwrap();
    // assert_empty_diagnostics(&service).await; // TODO
    info!("\n{}\n", doc.rope());
    assert_eq!(doc.rope().to_string(), target);
    Ok(())
}

#[test(tokio::test)]
async fn backend_inlay_hint_on_external_simple_iri_should_show_iri() {
    setup();
    // Arrange
    let tmp_dir = arrange_workspace_folders(|dir| {
        vec![WorkspaceMember::Folder {
            name: "ontology-a".into(),
            children: vec![WorkspaceMember::CatalogFile(
                Catalog::new(dir.join("catalog-v001.xml").to_str().unwrap())
                    .with_uri("http://ontology-a.org/a1", "a1.omn")
                    .with_uri("http://ontology-a.org/a2", "http://ontology-a.org/a2.owx"),
            )],
        }]
    });

    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(tmp_dir.path()).unwrap(),
            name: "test wosrkpace".into(),
        }),
        vec![
            (
                "http://ontology-a.org/a2.owx",
                r##"
                <?xml version="1.0"?>
                <Ontology xmlns="http://www.w3.org/2002/07/owl#"
                     xml:base="http://foo.org/a"
                     xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
                     xmlns:xml="http://www.w3.org/XML/1998/namespace"
                     xmlns:xsd="http://www.w3.org/2001/XMLSchema#"
                     xmlns:rdfs="http://www.w3.org/2000/01/rdf-schema#"
                     ontologyIRI="http://foo.org/ontology#">

                     <Prefix name="" IRI="http://foo.org/ontology#"/>
                     <Prefix name="rdfs" IRI="http://www.w3.org/2000/01/rdf-schema#"/>

                    <Declaration>
                        <Class IRI="ClassA2"/>
                    </Declaration>

                    <AnnotationAssertion>
                        <AnnotationProperty abbreviatedIRI="rdfs:label"/>
                        <IRI>ClassA2</IRI>
                        <Literal>Some class in A2</Literal>
                    </AnnotationAssertion>

                </Ontology>
            "##,
            ),
            ("http://www.w3.org/2000/01/rdf-schema", ""), // dummy
        ],
    )
    .await;

    let url = Url::from_file_path(tmp_dir.path().join("ontology-a").join("a1.omn")).unwrap();

    let ontology = r#"
        Prefix: : <http://foo.org/ontology#>
        Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>
        Ontology: <http://ontology-a.org/a1>
            Import: <http://ontology-a.org/a2>
            Class: ClassA1
                Annotations:
                    rdfs:label "Some class in A1"
                SubClassOf: ClassA2,ClassB2
        AnnotationProperty: rdfs:label
    "#;

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    let url = Url::from_file_path(tmp_dir.path().join("ontology-a").join("a1.omn")).unwrap();

    // Act
    let result = service
        .inner()
        .inlay_hint(InlayHintParams {
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
            text_document: TextDocumentIdentifier { uri: url.clone() },
            range: lsp_types::Range {
                start: lsp_types::Position::new(0, 0),
                end: lsp_types::Position::new(999, 0),
            },
        })
        .await
        .unwrap();

    // Assert
    let diagnostics = service_diagnostics(&service).await;
    debug!("{diagnostics:#?}");
    assert!(
        diagnostics.len() == 1,
        "The not defined class B2 should generate a diagnostic"
    );
    let result = result.unwrap();

    info!("result={result:#?}");
    assert_eq!(result.len(), 2); // no rdfs:label inlay hint anymore

    assert!(result.iter().any(|x| match &x.label {
        InlayHintLabel::String(a) => a.contains("Some class in A1"),
        InlayHintLabel::LabelParts(_) => unreachable!(),
    }));

    assert!(result.iter().any(|x| match &x.label {
        InlayHintLabel::String(a) => {
            a.contains("Some class in A2")
        }
        InlayHintLabel::LabelParts(_) => unreachable!(),
    }));
}

#[test(tokio::test)]
async fn backend_inlay_hint_with_empty_language_list_should_show_all_languages() {
    setup();
    // Arrange
    let (_tmp_dir, service, url) = arrange_single_file_backend(indoc! {r#"
        Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>
        Prefix: : <http://small/ontology#>

        Ontology: <http://small/ontology>
        AnnotationProperty: rdfs:label
        Class: Table
            Annotations: rdfs:label "Table no lang", rdfs:label "Table en"@en, rdfs:label "Tisch de"@de
        "#})
    .await;

    // Act
    let result = service
        .inner()
        .inlay_hint(InlayHintParams {
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
            text_document: TextDocumentIdentifier { uri: url.clone() },
            range: lsp_types::Range {
                start: lsp_types::Position::new(0, 0),
                end: lsp_types::Position::new(999, 0),
            },
        })
        .await
        .unwrap();

    // Assert
    assert_empty_diagnostics(&service).await;
    let result = result.unwrap();

    info!("result={result:#?}");
    assert_eq!(result.len(), 1); // One hint at the definition

    assert!(
        result.iter().any(|x| match &x.label {
            InlayHintLabel::String(a) =>
                a.contains("Tisch de @ German")
                    && a.contains("Table en")
                    && a.contains("Table no lang"),
            InlayHintLabel::LabelParts(_) => todo!(),
        })
    );
}

#[test(tokio::test)]
async fn backend_inlay_hint_with_single_language_list_should_show_single_language() {
    setup();
    // Arrange
    let tmp_dir = arrange_workspace_folders(|_| vec![]);
    let (service, _) =
        arrange_backend_with_client(None, vec![], json!({"preferredLanguages": ["de"]})).await;

    let url = arrange_main_omn(&tmp_dir, &service, indoc! {r#"
        Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>
        Prefix: : <http://small/ontology#>

        Ontology: <http://small/ontology>
        AnnotationProperty: rdfs:label
        Class: Table
            Annotations: rdfs:label "Table no lang", rdfs:label "Table en"@en, rdfs:label "Tisch de"@de
        "#})
    .await;

    // Act
    let result = service
        .inner()
        .inlay_hint(InlayHintParams {
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
            text_document: TextDocumentIdentifier { uri: url.clone() },
            range: lsp_types::Range {
                start: lsp_types::Position::new(0, 0),
                end: lsp_types::Position::new(999, 0),
            },
        })
        .await
        .unwrap();

    // Assert
    assert_empty_diagnostics(&service).await;
    let result = result.unwrap();

    info!("result={result:#?}");
    assert_eq!(result.len(), 1); // One hint at the definition

    assert!(result.iter().any(|x| match &x.label {
        InlayHintLabel::String(a) =>
            a.contains("Tisch de @ German")
                && !a.contains("Table en")
                && !a.contains("Table no lang"),
        InlayHintLabel::LabelParts(_) => todo!(),
    }));
}

#[test(tokio::test)]
async fn backend_inlay_hint_with_two_language_list_should_show_single_language() {
    setup();
    // Arrange
    let tmp_dir = arrange_workspace_folders(|_| vec![]);
    let (service, _) =
        arrange_backend_with_client(None, vec![], json!({"preferredLanguages": ["de", "en"]}))
            .await;

    let url = arrange_main_omn(&tmp_dir, &service, indoc! {r#"
        Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>
        Prefix: : <http://small/ontology#>

        Ontology: <http://small/ontology>
        AnnotationProperty: rdfs:label
        Class: Table
            Annotations: rdfs:label "Table no lang", rdfs:label "Table en"@en, rdfs:label "Tisch de"@de
        "#})
    .await;

    // Act
    let result = service
        .inner()
        .inlay_hint(InlayHintParams {
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
            text_document: TextDocumentIdentifier { uri: url.clone() },
            range: lsp_types::Range {
                start: lsp_types::Position::new(0, 0),
                end: lsp_types::Position::new(999, 0),
            },
        })
        .await
        .unwrap();

    // Assert
    assert_empty_diagnostics(&service).await;
    let result = result.unwrap();

    info!("result={result:#?}");
    assert_eq!(result.len(), 1); // One hint at the definition

    assert!(result.iter().any(|x| match &x.label {
        InlayHintLabel::String(a) =>
            a.contains("Tisch de @ German")
                && !a.contains("Table en")
                && !a.contains("Table no lang"),
        InlayHintLabel::LabelParts(_) => todo!(),
    }));
}

#[test(tokio::test)]
async fn backend_inlay_hint_without_matching_lang_should_show_all_languages() {
    setup();
    // Arrange
    let tmp_dir = arrange_workspace_folders(|_| vec![]);
    let (service, _) =
        arrange_backend_with_client(None, vec![], json!({"preferredLanguages": ["ru"]})).await;

    let url = arrange_main_omn(&tmp_dir, &service, indoc! {r#"
        Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>
        Prefix: : <http://small/ontology#>

        Ontology: <http://small/ontology>
        AnnotationProperty: rdfs:label
        Class: Table
            Annotations: rdfs:label "Table no lang", rdfs:label "Table en"@en, rdfs:label "Tisch de"@de
        "#})
    .await;

    // Act
    let result = service
        .inner()
        .inlay_hint(InlayHintParams {
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
            text_document: TextDocumentIdentifier { uri: url.clone() },
            range: lsp_types::Range {
                start: lsp_types::Position::new(0, 0),
                end: lsp_types::Position::new(999, 0),
            },
        })
        .await
        .unwrap();

    // Assert
    assert_empty_diagnostics(&service).await;
    let result = result.unwrap();

    info!("result={result:#?}");
    assert_eq!(result.len(), 1); // One hint at the definition

    assert!(
        result.iter().any(|x| match &x.label {
            InlayHintLabel::String(a) =>
                a.contains("Tisch de @ German")
                    && a.contains("Table en")
                    && a.contains("Table no lang"),
            InlayHintLabel::LabelParts(_) => todo!(),
        })
    );
}

#[test(tokio::test)]
async fn backend_import_resolve_should_load_documents() {
    setup();
    // Arrange

    let tmp_dir = arrange_workspace_folders(|dir| {
        vec![
            WorkspaceMember::CatalogFile(
                Catalog::new(dir.join("catalog-v001.xml").to_str().unwrap())
                    .with_uri("http://external.org/shared.omn", "foobaronto.omn")
                    .with_uri("http://foobar.org/ontology/", "foo.omn"),
            ),
            WorkspaceMember::OmnFile {
                name: "foobaronto.omn".into(),
                content: "Ontology: X".into(),
            },
        ]
    });

    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(tmp_dir.path()).unwrap(),
            name: "test workspace".into(),
        }),
        vec![],
    )
    .await;

    let file_url = Url::from_file_path(tmp_dir.path().join("foo.omn")).expect("valid url");
    let ontology = r#"
        Ontology: <http://foobar.org/ontology/>
        Import: <http://external.org/shared.omn>
    "#;

    // Act
    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: file_url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Assert
    assert_empty_diagnostics(&service).await;
    let sync = service.inner().read_sync().await;
    let workspaces = sync.workspaces();
    assert_eq!(workspaces.len(), 1, "all files should be in one workspace");
    let workspace = workspaces.first().unwrap();
    info!(" Workspace documents {:#?}", workspace.internal_documents());
    let document_count = workspace.internal_documents().count();
    assert_eq!(document_count, 2);
}

#[test(tokio::test)]
async fn backend_did_change_should_remove_old_infos() {
    setup();
    // Arrange
    let service = arrange_backend(None, vec![]).await;

    let dir = TempDir::new("owl-ms-test").unwrap();
    let ontology_url = Url::from_file_path(dir.path().join("file.omn")).unwrap();

    let ontology = r#"Ontology: <http://a.b/multi-file>
Class: class-in-first-file
    Annotations: rdfs:label "This class is in the first file"
"#;

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: ontology_url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Act

    service
        .inner()
        .did_change(DidChangeTextDocumentParams {
            text_document: VersionedTextDocumentIdentifier {
                uri: ontology_url.clone(),
                version: 1,
            },
            content_changes: vec![TextDocumentContentChangeEvent {
                text: "".into(),
                range: Some(lsp_types::Range {
                    start: lsp_types::Position::new(2, 0),
                    end: lsp_types::Position::new(2, 61),
                }),
                range_length: None,
            }],
        })
        .await;

    // Assert

    let sync = service.inner().read_sync().await;
    let workspaces = sync.workspaces();
    let workspace = workspaces.iter().exactly_one().unwrap();
    let document = workspace
        .internal_documents()
        .exactly_one()
        .unwrap_or_else(|_| panic!("Multiple documents"));
    assert_eq!(
        document.rope().to_string(),
        r#"Ontology: <http://a.b/multi-file>
Class: class-in-first-file

"#
    );
    // let frame = document.frame_infos.get("class-in-first-file").unwrap();
    // TODO #32 assert_eq!(frame.annotations.get("rdfs:label"), None);
}

#[test(tokio::test)]
async fn backend_workspace_symbols_should_work() {
    setup();
    // Arrange

    let tmp_dir = arrange_workspace_folders(|dir| {
        vec![
            WorkspaceMember::CatalogFile(
                Catalog::new(dir.join("catalog.xml").to_str().unwrap())
                    .with_uri("http://foo.org/a.omn", "a.omn"),
            ),
            WorkspaceMember::OmnFile {
                name: "a.omn".into(),
                content: r#"
                Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>
                Ontology: <http://foo.org/a>
                    AnnotationProperty: rdfs:label
                    Class: some-class # This will get found by iri
                        Annotations:
                            rdfs:label "Some class"
                    Class: C_123 # This will get found by label
                        Annotations:
                            rdfs:label "some number class"
                    Class: some-iri-class # This will get found by iri and has no label
                "#
                .into(),
            },
            WorkspaceMember::OmnFile {
                name: "b.omn".into(),
                content: r#"
                Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>
                Ontology: <http://foo.org/b>
                    AnnotationProperty: rdfs:label
                    Import: <http://foo.org/a.omn>
                    Class: some-other-class # This will also be found by iri
                        Annotations:
                            rdfs:label "Some other class"
                "#
                .into(),
            },
        ]
    });

    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(tmp_dir.path()).unwrap(),
            name: "foo".into(),
        }),
        vec![],
    )
    .await;

    let url = Url::from_file_path(tmp_dir.path().join("c.omn")).unwrap();

    let ontology = r#"
        Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>
        Ontology: <http://foo.org/c>
            Import: <http://foo.org/a.omn>
            Class: some-other-class-at-c
                Annotations:
                    rdfs:label "Some other class at c"
    "#;
    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Act

    let result = service
        .inner()
        .symbol(WorkspaceSymbolParams {
            partial_result_params: PartialResultParams {
                partial_result_token: None,
            },
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
            query: "some".to_string(),
        })
        .await;

    // Assert
    assert_empty_diagnostics(&service).await;
    let symbols = result
        .expect("Symbols should not throw errors")
        .expect("Symbols should contain something");

    info!("{symbols:#?}");
    assert_eq!(symbols.len(), 4);
    assert!(symbols.iter().any(|s| s.name == "Some class"));
    assert!(!symbols.iter().any(|s| s.name == "some-class"));
    assert!(symbols.iter().any(|s| s.name == "Some other class at c"));
    assert!(!symbols.iter().any(|s| s.name == "some-other-class-at-c"));
    assert!(symbols.iter().any(|s| s.name == "some number class"));
    assert!(!symbols.iter().any(|s| s.name == "C_123"));
    assert!(symbols.iter().any(|s| s.name == "some-iri-class"));
}

#[test(tokio::test)]
async fn backend_did_open_should_load_external_documents_via_http() {
    setup();
    // Arrange

    let tmp_dir = arrange_workspace_folders(|dir| {
        vec![
            WorkspaceMember::CatalogFile(
                Catalog::new(dir.join("catalog-v001.xml").to_str().unwrap())
                    .with_uri("http://foo.org/a.omn", "http://foo.org/version/file.owx")
                    .with_uri("http://foo.org/c.omn", "c.omn"),
            ),
            WorkspaceMember::OmnFile {
                name: "a.omn".into(),
                content: r#"
                Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#> Ontology: <http://foo.org/a>
                    AnnotationProperty: rdfs:label
                    Class: some-class
                        Annotations:
                            rdfs:label "Some class"
                "#
                .into(),
            },
        ]
    });

    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(tmp_dir.path()).unwrap(),
            name: "foo".into(),
        }),
        vec![(
            "http://foo.org/version/file.owx",
            r##"
                <?xml version="1.0"?>
                <Ontology xmlns="http://www.w3.org/2002/07/owl#"
                     xml:base="http://foo.org/a"
                     xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
                     xmlns:xml="http://www.w3.org/XML/1998/namespace"
                     xmlns:xsd="http://www.w3.org/2001/XMLSchema#"
                     xmlns:rdfs="http://www.w3.org/2000/01/rdf-schema#"
                     ontologyIRI="http://foo.org/a">

                    <Prefix name="rdfs" IRI="http://www.w3.org/2000/01/rdf-schema#"/>

                    <Declaration>
                        <Class IRI="#SomeOtherClass"/>
                    </Declaration>

                    <AnnotationAssertion>
                        <AnnotationProperty abbreviatedIRI="rdfs:label"/>
                        <IRI>#SomeOtherClass</IRI>
                        <Literal>Some other class at a</Literal>
                    </AnnotationAssertion>

                </Ontology>
            "##,
        )],
    )
    .await;

    let url = Url::from_file_path(tmp_dir.path().join("c.omn")).unwrap();

    let ontology = r#"
        Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#> Ontology: <http://foo.org/c>
            Import: <http://foo.org/a.omn>
            AnnotationProperty: rdfs:label
            Class: some-other-class-at-c
                Annotations:
                    rdfs:label "Some other class at c"
    "#;

    // Act

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Assert

    assert_empty_diagnostics(&service).await;
    let sync = service.inner().read_sync().await;
    let workspaces = sync.workspaces();
    let workspace = workspaces
        .iter()
        .exactly_one()
        .expect("Only one workspace should be crated");

    assert_eq!(
        workspace.internal_documents().len(),
        1,
        "One internal document should be loaded. It was given"
    );
    assert_eq!(
        workspace.external_documents().len(),
        1,
        "One external document should be loaded"
    );
}

#[test(tokio::test)]
async fn backend_did_open_should_load_external_rdf_via_http() {
    setup();
    // Arrange

    let tmp_dir = arrange_workspace_folders(|_| vec![]);

    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(tmp_dir.path()).unwrap(),
            name: "foo".into(),
        }),
        vec![
            (
                "http://www.w3.org/2000/01/rdf-schema",
                r##"<?xml version="1.0"?>
                    <rdf:RDF xmlns="http://www.example.com/iri#"
                         xml:base="http://www.example.com/iri"
                         xmlns:o="http://www.example.com/iri#"
                         xmlns:owl="http://www.w3.org/2002/07/owl#"
                         xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
                         xmlns:xml="http://www.w3.org/XML/1998/namespace"
                         xmlns:xsd="http://www.w3.org/2001/XMLSchema#"
                         xmlns:rdfs="http://www.w3.org/2000/01/rdf-schema#">
                        <owl:Ontology rdf:about="http://www.example.com/iri">
                            <owl:versionIRI rdf:resource="http://www.example.com/viri"/>
                        </owl:Ontology>

                        <owl:Class rdf:about="http://www.example.com/iri#C"/>
                    </rdf:RDF>"##,
            ),
            ("http://www.example.com/", "dummy"),
        ],
    )
    .await;

    let url = Url::from_file_path(tmp_dir.path().join("has-rdf.omn")).unwrap();

    let ontology = r"
        Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>
        Ontology: <http://foo.org/has-rdf>
            AnnotationProperty: rdfs:label
            Class: some-class
                Annotations:
                    rdfs:seeAlso some-other-class

            Class: some-other-class
            AnnotationProperty: rdfs:label
            AnnotationProperty: rdfs:seeAlso
    ";

    // Act

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Assert

    assert_empty_diagnostics(&service).await;

    let sync = service.inner().read_sync().await;
    let workspaces = sync.workspaces();
    let workspace = workspaces
        .iter()
        .exactly_one()
        .expect("Only one workspace should be crated");

    assert_eq!(
        workspace.internal_documents().len(),
        1,
        "One internal document should be loaded. It was given"
    );

    info!("External Documents: {:#?}", workspace.external_documents());
    assert_eq!(
        workspace.external_documents().len(),
        1,
        "One external document should be loaded"
    );
}

#[test(tokio::test)]
async fn backend_hover_should_use_external_rdf_info() {
    setup();
    // Arrange

    let tmp_dir = arrange_workspace_folders(|_| vec![]);

    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(tmp_dir.path()).unwrap(),
            name: "foo".into(),
        }),
        vec![
            (
                "http://www.w3.org/2000/01/rdf-schema",
                r##"
                <rdf:RDF
                    xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
                    xmlns:rdfs="http://www.w3.org/2000/01/rdf-schema#"
                    xmlns:owl="http://www.w3.org/2002/07/owl#"
                    xmlns:dc="http://purl.org/dc/elements/1.1/">

                <owl:Ontology
                     rdf:about="http://www.w3.org/2000/01/rdf-schema#"
                     dc:title="The RDF Schema vocabulary (RDFS)"/>

                <rdfs:Class rdf:about="http://www.w3.org/2000/01/rdf-schema#Resource">
                    <rdfs:isDefinedBy rdf:resource="http://www.w3.org/2000/01/rdf-schema#"/>
                    <rdfs:label>Resource</rdfs:label>
                    <rdfs:comment>The class resource, everything.</rdfs:comment>
                </rdfs:Class>

                <rdf:Property rdf:about="http://www.w3.org/2000/01/rdf-schema#seeAlso">
                    <rdfs:isDefinedBy rdf:resource="http://www.w3.org/2000/01/rdf-schema#"/>
                    <rdfs:label>Seeeeee Alsooooooo</rdfs:label>
                    <rdfs:comment>Further information about the subject resource.</rdfs:comment>
                    <rdfs:range rdf:resource="http://www.w3.org/2000/01/rdf-schema#Resource"/>
                    <rdfs:domain   rdf:resource="http://www.w3.org/2000/01/rdf-schema#Resource"/>
                </rdf:Property>

                </rdf:RDF>
            "##,
            ),
            ("http://purl.org/dc/elements/1.1/", "dummy"),
            ("http://purl.org/dc/elements/1.1", "dummy"),
            ("http://www.w3.org/1999/02/22-rdf-syntax-ns", "dummy"),
            ("http://www.w3.org/2002/07/owl", "dummy"),
        ],
    )
    .await;

    let url = Url::from_file_path(tmp_dir.path().join("has-rdf.omn")).unwrap();

    let ontology = indoc! {r#"
        Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>
        Ontology: <http://foo.org/has-rdf>
            Class: some-class
                Annotations:
                    rdfs:seeAlso "bar"

            Class: some-other-class
        AnnotationProperty: rdfs:seeAlso
    "#};

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Act

    let result = service
        .inner()
        .hover(HoverParams {
            text_document_position_params: TextDocumentPositionParams {
                text_document: TextDocumentIdentifier { uri: url },
                position: tower_lsp::lsp_types::Position {
                    line: 2,
                    character: 13,
                },
            },
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
        })
        .await;

    // Assert

    assert_empty_diagnostics(&service).await;
    let result = result.unwrap();
    let result = result.unwrap();
    let contents = result.contents;
    let string = match contents {
        HoverContents::Scalar(MarkedString::String(string)) => string,
        _ => todo!(),
    };
    info!("string={string}");
    assert!(string.contains("Seeeeee Alsooooooo"));
}

#[test(tokio::test)]
async fn backend_did_open_should_load_external_documents_via_file() {
    setup();
    // Arrange

    let tmp_dir = arrange_workspace_folders(|dir| {
        vec![
            WorkspaceMember::CatalogFile(
                Catalog::new(dir.join("catalog-v001.xml").to_str().unwrap())
                    .with_uri("http://foo.org/a", "a.owx")
                    .with_uri("http://foo.org/c", "c.omn"),
            ),
            WorkspaceMember::OwxFile {
                name: "a.owx".into(),
                content: r##"
                    <?xml version="1.0"?>
                    <Ontology xmlns="http://www.w3.org/2002/07/owl#"
                         xml:base="http://foo.org/a"
                         xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
                         xmlns:xml="http://www.w3.org/XML/1998/namespace"
                         xmlns:xsd="http://www.w3.org/2001/XMLSchema#"
                         xmlns:rdfs="http://www.w3.org/2000/01/rdf-schema#"
                         ontologyIRI="http://foo.org/a">

                        <Prefix name="rdfs" IRI="http://www.w3.org/2000/01/rdf-schema#"/>

                        <Declaration>
                            <Class IRI="#SomeOtherClass"/>
                        </Declaration>

                        <AnnotationAssertion>
                            <AnnotationProperty abbreviatedIRI="rdfs:label"/>
                            <IRI>#SomeOtherClass</IRI>
                            <Literal>Some other class at a</Literal>
                        </AnnotationAssertion>

                    </Ontology>
                "##
                .into(),
            },
        ]
    });

    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(tmp_dir.path()).unwrap(),
            name: "foo".into(),
        }),
        vec![],
    )
    .await;

    let url = Url::from_file_path(tmp_dir.path().join("c.omn")).unwrap();

    let ontology = r#"
        Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#> Ontology: <http://foo.org/c>
            Import: <http://foo.org/a>
            AnnotationProperty: rdfs:label
            Class: some-other-class-at-c
                Annotations:
                    rdfs:label "Some other class at c"
    "#;

    // Act

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Assert
    assert_empty_diagnostics(&service).await;
    let sync = service.inner().read_sync().await;
    let workspaces = sync.workspaces();
    let workspace = workspaces
        .iter()
        .exactly_one()
        .expect("Only one workspace should be crated");

    assert_eq!(
        workspace.internal_documents().len(),
        1,
        "One internal document should be loaded. It was given"
    );
    assert_eq!(
        workspace.external_documents().len(),
        1,
        "One external document should be loaded"
    );
}

#[test(tokio::test)]
async fn backend_completion_should_work_for_keyword_class() {
    setup();
    let ontology = indoc! {r#"
        Ontology: <http://foo.org/a>

            <PARTIAL>

            Class: c
    "#};
    backend_completion_test_helper("Cl", "Class:", ontology).await;
}

#[test(tokio::test)]
async fn backend_completion_should_work_for_keyword_class_at_the_end() {
    setup();
    let ontology = indoc! {r#"
        Ontology: <http://foo.org/a> Version

        <PARTIAL>
    "#};
    backend_completion_test_helper("Cl", "Class:", ontology).await;
}

#[test(tokio::test)]
async fn backend_completion_should_work_for_keyword_datatype() {
    setup();
    let ontology = indoc! {r#"
        Ontology: <http://foo.org/a>

            <PARTIAL>

            Class: c
    "#};
    backend_completion_test_helper("Datat", "Datatype:", ontology).await;
}

#[test(tokio::test)]
async fn backend_completion_should_work_for_keyword_integer() {
    setup();
    let ontology = indoc! {r#"
        Ontology: <http://foo.org/a>

            Datatype: Foo
                EquivalentTo: (<PARTIAL>

            Class: c
    "#};
    backend_completion_test_helper("in", "integer", ontology).await;
}

#[test(tokio::test)]
async fn backend_completion_should_work_for_keyword_some() {
    setup();
    let ontology = indoc! {r#"
        Ontology: <http://foo.org/a>

            Ontology:
            	Class: Person
            		SubClassOf: hasAge <PARTIAL> 1 and hasAge only not NegInt

            Class: c
    "#};
    backend_completion_test_helper("so", "some", ontology).await;
}

#[test(tokio::test)]
async fn backend_completion_should_work_for_keyword_functionnal() {
    setup();
    let ontology = indoc! {r#"
        Ontology: <http://foo.org/a>

            Ontology:
            	ObjectProperty: Thing
            		Characteristics: <PARTIAL>

            Class: c
    "#};
    backend_completion_test_helper("Fu", "Functional", ontology).await;
}

async fn backend_completion_test_helper(partial: &str, full: &str, ontology: &str) -> Vec<String> {
    // Arrange

    let tmp_dir = arrange_workspace_folders(|_| vec![]);
    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(tmp_dir.path()).unwrap(),
            name: "foo".into(),
        }),
        vec![],
    )
    .await;

    let url = Url::from_file_path(tmp_dir.path().join("a.omn")).unwrap();

    let rope = Rope::from_str(ontology);
    let pos = ontology
        .lines()
        .enumerate()
        .find_map(|(li, line)| {
            line.find("<PARTIAL>")
                .map(|ci| Position::new(li as u32, ci as u32))
        })
        .expect("Should contain <PARTIAL> str");

    let ontology = ontology.replace("<PARTIAL>", partial);

    let pos = pos.moved_right(partial.len() as u32, &rope);

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    let pos = pos.into_lsp(&rope, &PositionEncodingKind::UTF16).unwrap();

    // Act

    let result = service
        .inner()
        .completion(CompletionParams {
            text_document_position: TextDocumentPositionParams {
                text_document: TextDocumentIdentifier { uri: url },
                position: pos,
            },
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
            partial_result_params: PartialResultParams {
                partial_result_token: None,
            },
            context: None,
        })
        .await;

    // Assert

    let result = result.expect("Result shoud not produce error");
    let result = result.expect("Result should contain completion response");

    match result {
        CompletionResponse::Array(completion_items) => {
            let completion_items = completion_items
                .into_iter()
                .filter(|i| i.kind == Some(CompletionItemKind::KEYWORD))
                .collect_vec();
            assert_eq!(completion_items.len(), 1);
            assert_eq!(completion_items[0].label, full);
            completion_items.into_iter().map(|i| i.label).collect_vec()
        }
        CompletionResponse::List(_) => unimplemented!(),
    }
}

#[test(tokio::test)]
async fn backend_completion_should_not_panic() {
    setup();
    // Arrange

    let tmp_dir = arrange_workspace_folders(|_| vec![]);
    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(tmp_dir.path()).unwrap(),
            name: "foo".into(),
        }),
        vec![],
    )
    .await;

    let url = Url::from_file_path(tmp_dir.path().join("a.omn")).unwrap();

    let ontology = indoc! {r#"
        Ontology: <http://foo.org/a>

            ööööö

            Class: some-other-class-at-c
                Annotations:
                    rdfs:label "Some other class at c"
    "#};

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Act

    let _ = service
        .inner()
        .completion(CompletionParams {
            text_document_position: TextDocumentPositionParams {
                text_document: TextDocumentIdentifier { uri: url },
                position: lsp_types::Position::new(2, 6),
            },
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
            partial_result_params: PartialResultParams {
                partial_result_token: None,
            },
            context: None,
        })
        .await;

    // Assert
    // Does not panic!
}

#[test(tokio::test)]
async fn backend_completion_on_empty_doc_should_suggest_ontology() {
    setup();
    // Arrange

    let tmp_dir = arrange_workspace_folders(|_| vec![]);
    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(tmp_dir.path()).unwrap(),
            name: "test-doc".into(),
        }),
        vec![],
    )
    .await;

    let url = Url::from_file_path(tmp_dir.path().join("test-doc.omn")).unwrap();

    let ontology = ""; // EMPTY

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Act

    let completions = service
        .inner()
        .completion(CompletionParams {
            text_document_position: TextDocumentPositionParams {
                text_document: TextDocumentIdentifier { uri: url },
                position: lsp_types::Position::new(0, 0),
            },
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
            partial_result_params: PartialResultParams {
                partial_result_token: None,
            },
            context: None,
        })
        .await;

    // Assert

    let completions = completions.unwrap().unwrap();
    let items = match completions {
        CompletionResponse::Array(completion_items) => completion_items,
        CompletionResponse::List(_) => todo!(),
    };
    let labels = items.iter().map(|i| &i.label).collect_vec();
    assert!(labels.contains(&&"Ontology:".to_string()));
    assert!(labels.contains(&&"Prefix:".to_string()));
}

#[test(tokio::test)]
async fn backend_completion_with_iri_should_complete_to_iri() {
    setup();
    // Arrange

    let tmp_dir = arrange_workspace_folders(|_| vec![]);
    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(tmp_dir.path()).unwrap(),
            name: "foo".into(),
        }),
        vec![],
    )
    .await;

    let url = Url::from_file_path(tmp_dir.path().join("a.omn")).unwrap();

    // Turns out you need a default prefix for simple IRIs to make sense
    let ontology = indoc! {r#"
        Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>
        Prefix: : <http://foo.org/a#>
        Ontology: <http://foo.org/a>
        Class: F_1234
            Annotations:
                rdfs:label "Some Class"
        Class: Other
            SubClassOf: Som #<--here
    "#};

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Act

    let res = service
        .inner()
        .completion(CompletionParams {
            text_document_position: TextDocumentPositionParams {
                text_document: TextDocumentIdentifier { uri: url },
                position: lsp_types::Position::new(7, 19),
            },
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
            partial_result_params: PartialResultParams {
                partial_result_token: None,
            },
            context: None,
        })
        .await;

    // Assert

    let res = res.unwrap();
    let res = res.unwrap();
    let items = match res {
        CompletionResponse::Array(completion_items) => completion_items,
        CompletionResponse::List(_) => unimplemented!(),
    };

    let item = items.into_iter().exactly_one().unwrap();

    assert_eq!(item.label, "Some Class");
    assert_eq!(item.insert_text, Some("F_1234".to_string()));
}

#[test(tokio::test)]
async fn backend_completion_with_iri_should_be_case_insensitive() {
    setup();
    // Arrange

    let tmp_dir = arrange_workspace_folders(|_| vec![]);
    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(tmp_dir.path()).unwrap(),
            name: "foo".into(),
        }),
        vec![],
    )
    .await;

    let url = Url::from_file_path(tmp_dir.path().join("a.omn")).unwrap();

    // Use lowercase "som" to match "Some Class" (case-insensitive)
    // Turns out you need a default prefix for simple IRIs to make sense
    let ontology = indoc! {r#"
        Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>
        Prefix: : <http://foo.org/a#>
        Ontology: <http://foo.org/a>
        Class: F_1234
            Annotations:
                rdfs:label "Some Class"
        Class: Other
            SubClassOf: som #<--here (lowercase)
    "#};

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Act

    let res = service
        .inner()
        .completion(CompletionParams {
            text_document_position: TextDocumentPositionParams {
                text_document: TextDocumentIdentifier { uri: url },
                position: lsp_types::Position::new(7, 19),
            },
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
            partial_result_params: PartialResultParams {
                partial_result_token: None,
            },
            context: None,
        })
        .await;

    // Assert

    let res = res.unwrap();
    let res = res.unwrap();
    let items = match res {
        CompletionResponse::Array(completion_items) => completion_items,
        CompletionResponse::List(_) => unimplemented!(),
    };

    let item = items.into_iter().exactly_one().unwrap();

    // Should match "Some Class" even though we typed "som" (lowercase)
    assert_eq!(item.label, "Some Class");
    assert_eq!(item.insert_text, Some("F_1234".to_string()));
}

#[test(tokio::test)]
async fn backend_references_in_multi_file_ontology_should_work() {
    setup();
    // Arrange
    let (service, tmp_dir) = arrange_multi_file_ontology().await;

    let url = Url::from_file_path(tmp_dir.path().join("ontology-a").join("a1.omn")).unwrap();

    // Act
    let result = service
        .inner()
        .references(ReferenceParams {
            text_document_position: TextDocumentPositionParams {
                text_document: TextDocumentIdentifier { uri: url.clone() },
                position: lsp_types::Position::new(9, 31),
            },
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
            partial_result_params: PartialResultParams {
                partial_result_token: None,
            },
            context: ReferenceContext {
                include_declaration: true,
            },
        })
        .await
        .unwrap();

    // Assert
    let diagnostics = service_diagnostics(&service).await;
    assert!(
        diagnostics.len() == 1,
        "The not defined class B2 should generate a diagnostic"
    );

    let url2 = Url::from_file_path(tmp_dir.path().join("ontology-a").join("a2.omn")).unwrap();
    let result = result.unwrap();
    info!("{result:#?}");
    assert_eq!(result.len(), 2);
    assert!(result.iter().any(|l| l.uri == url));
    assert!(result.iter().any(|l| l.uri == url2));
}

#[test(tokio::test)]
async fn backend_references_without_def_should_not_show_def() {
    setup();
    // Arrange
    let (service, tmp_dir) = arrange_multi_file_ontology().await;

    let url = Url::from_file_path(tmp_dir.path().join("ontology-a").join("a1.omn")).unwrap();

    // Act
    let result = service
        .inner()
        .references(ReferenceParams {
            text_document_position: TextDocumentPositionParams {
                text_document: TextDocumentIdentifier { uri: url.clone() },
                position: lsp_types::Position::new(9, 31), // This is on "ClassA2" -> not a definition
            },
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
            partial_result_params: PartialResultParams {
                partial_result_token: None,
            },
            context: ReferenceContext {
                include_declaration: false,
            },
        })
        .await
        .unwrap();

    // Assert
    let diagnostics = service_diagnostics(&service).await;
    assert!(
        diagnostics.len() == 1,
        "The not defined class B2 should generate a diagnostic"
    );

    let result = result.unwrap();
    info!("{result:#?}");
    assert_eq!(result.len(), 1);
    assert!(result.iter().any(|l| l.uri == url));
}

#[test(tokio::test)]
async fn backend_goto_definition_in_multi_file_ontology_should_work() {
    setup();
    // Arrange
    let (service, tmp_dir) = arrange_multi_file_ontology().await;

    let url = Url::from_file_path(tmp_dir.path().join("ontology-a").join("a1.omn")).unwrap();

    // Act
    let result = service
        .inner()
        .goto_definition(GotoDefinitionParams {
            text_document_position_params: TextDocumentPositionParams {
                text_document: TextDocumentIdentifier { uri: url.clone() },
                position: lsp_types::Position::new(9, 31),
            },
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
            partial_result_params: PartialResultParams {
                partial_result_token: None,
            },
        })
        .await
        .unwrap();

    // Assert
    let diagnostics = service_diagnostics(&service).await;
    assert!(
        diagnostics.len() == 1,
        "The not defined class B2 should generate a diagnostic"
    );
    // info!("{:#?}", service.inner().workspaces.read());
    let url2 = Url::from_file_path(tmp_dir.path().join("ontology-a").join("a2.omn")).unwrap();
    let result = result.unwrap();
    match result {
        GotoDefinitionResponse::Array(locations) => {
            let location = locations.into_iter().exactly_one().unwrap();
            assert_eq!(location.uri, url2);
        }
        _ => todo!(),
    }
}

#[test(tokio::test)]
async fn backend_document_symbols_in_multi_file_ontology_should_just_show_symbols_from_active_file()
{
    setup();
    // Arrange
    let (service, tmp_dir) = arrange_multi_file_ontology().await;

    let url = Url::from_file_path(tmp_dir.path().join("ontology-a").join("a2.omn")).unwrap();

    {
        let sync = service.inner().read_sync().await;
        debug!("Sync Backend: \n{sync:#?}");
    }

    // Act
    let result = service
        .inner()
        .document_symbol(DocumentSymbolParams {
            text_document: TextDocumentIdentifier { uri: url.clone() },
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
            partial_result_params: PartialResultParams {
                partial_result_token: None,
            },
        })
        .await
        .unwrap();

    // Assert
    let diagnostics = service_diagnostics(&service).await;
    assert!(
        diagnostics.len() == 1,
        "The not defined class B2 should generate a diagnostic"
    );
    match result.unwrap() {
        DocumentSymbolResponse::Flat(symbol_informations) => {
            let info = symbol_informations
                .iter()
                // These two are also defnined but we ignore them for the test
                .filter(|si| si.name != "rdfs:label")
                .filter(|si| si.name != "test")
                .exactly_one()
                .unwrap();
            assert_eq!(info.name, "Some class in A2"); // aka the label
        }
        DocumentSymbolResponse::Nested(_document_symbols) => todo!(),
    }
}

#[test(tokio::test)]
async fn backend_rename_simple_iri_should_work() {
    setup();
    let ontology = indoc! {"
        Prefix: : <https://example.com/ontology#>
        Prefix: o: <https://example.com/ontology#>

        Ontology:
        Class: B
            SubClassOf: o:B, B, <https://example.com/ontology#B>
    "};
    let new_ontology = indoc! {"
        Prefix: : <https://example.com/ontology#>
        Prefix: o: <https://example.com/ontology#>

        Ontology:
        Class: beta
            SubClassOf: beta, beta, beta
    "};

    backend_rename_helper(ontology, new_ontology, Position::new(4, 7), "beta").await;
}

#[test(tokio::test)]
async fn backend_rename_at_end_should_work() {
    setup();
    let ontology = indoc! {"
        Prefix: : <https://example.com/ontology#>

        Ontology:
        Class: B
    "};
    let new_ontology = indoc! {"
        Prefix: : <https://example.com/ontology#>

        Ontology:
        Class: beta
    "};

    backend_rename_helper(ontology, new_ontology, Position::new(3, 8), "beta").await;
}

#[test(tokio::test)]
async fn backend_rename_prefixless_simple_iri_should_work() {
    setup();
    let ontology = indoc! {"
        Ontology:
        Class: B
            SubClassOf: B
    "};
    let new_ontology = indoc! {"
        Ontology:
        Class: beta
            SubClassOf: beta
    "};

    backend_rename_helper(ontology, new_ontology, Position::new(1, 7), "beta").await;
}

#[test(tokio::test)]
async fn backend_rename_unknown_abbriviated_iri_should_work() {
    setup();
    let ontology = indoc! {"
        Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#> Ontology:
        Class: unknown_prefix:B
            SubClassOf: unknown_prefix:B
    "};
    let new_ontology = indoc! {"
        Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#> Ontology:
        Class: unknown_prefix:beta
            SubClassOf: unknown_prefix:beta
    "};

    backend_rename_helper(ontology, new_ontology, Position::new(1, 22), "beta").await;
}

#[test(tokio::test)]
async fn backend_rename_prefix_should_work() {
    setup();
    let ontology = indoc! {"
        Prefix: some: <http://some/some#>
        Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>
        Ontology:
        Class: some:B
            SubClassOf: some:B
    "};
    let new_ontology = indoc! {"
        Prefix: another: <http://some/some#>
        Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>
        Ontology:
        Class: another:B
            SubClassOf: another:B
    "};

    backend_rename_helper(ontology, new_ontology, Position::new(3, 10), "another").await;
}

#[test(tokio::test)]
async fn backend_rename_full_iri_should_shorten() {
    setup();
    let ontology = indoc! {"
        Prefix: : <https://example.com/ontology#>
        Prefix: o: <https://example.com/ontology#>

        Ontology:
        Class: <https://example.com/ontology#B>
            SubClassOf: o:B, B, <https://example.com/ontology#B>
    "};
    let new_ontology = indoc! {"
        Prefix: : <https://example.com/ontology#>
        Prefix: o: <https://example.com/ontology#>

        Ontology:
        Class: beta
            SubClassOf: beta, beta, beta
    "};

    backend_rename_helper(
        ontology,
        new_ontology,
        Position::new(4, 7),
        "https://example.com/ontology#beta",
    )
    .await;
}

#[test(tokio::test)]
async fn backend_rename_abbriviated_iri_should_work_for_matching() {
    setup();
    let ontology = indoc! {"
        Prefix: o: <https://example.com/ontology#>

        Ontology:
        Class: o:B
            SubClassOf: o:B, B, <https://example.com/ontology#B>
        Class: B
    "};
    let new_ontology = indoc! {"
        Prefix: o: <https://example.com/ontology#>

        Ontology:
        Class: o:beta
            SubClassOf: o:beta, B, o:beta
        Class: B
    "};

    backend_rename_helper(ontology, new_ontology, Position::new(3, 9), "beta").await;
}

#[test(tokio::test)]
async fn backend_rename_full_iri_should_work_for_matching() {
    setup();
    let ontology = indoc! {"
        Prefix: o: <http://o.org/o#> Ontology:
        Class: <https://example.com/ontology#B>
            SubClassOf: o:B, B, <https://example.com/ontology#B>
        Class: B
        Class: o:B
    "};
    let new_ontology = indoc! {"
        Prefix: o: <http://o.org/o#> Ontology:
        Class: <https://example.com/ontology#beta>
            SubClassOf: o:B, B, <https://example.com/ontology#beta>
        Class: B
        Class: o:B
    "};

    backend_rename_helper(
        ontology,
        new_ontology,
        Position::new(1, 9),
        "https://example.com/ontology#beta",
    )
    .await;
}

#[test(tokio::test)]
async fn backend_rename_full_iri_should_not_shorten() {
    setup();
    let ontology = indoc! {"
        Prefix: o: <https://example.com/ontology#>
        Prefix: : <https://example.com/ontology#>

        Ontology:
        Class: <https://example.com/ontology#B>
            SubClassOf: o:B, B, <https://example.com/ontology#B>
        Class: B
    "};
    let new_ontology = indoc! {"
        Prefix: o: <https://example.com/ontology#>
        Prefix: : <https://example.com/ontology#>

        Ontology:
        Class: <https://example.com/things#beta>
            SubClassOf: <https://example.com/things#beta>, <https://example.com/things#beta>, <https://example.com/things#beta>
        Class: <https://example.com/things#beta>
    "};

    backend_rename_helper(
        ontology,
        new_ontology,
        Position::new(4, 9),
        "https://example.com/things#beta",
    )
    .await;
}

async fn backend_rename_helper(
    old_ontology: &str,
    new_ontology: &str,
    position: Position,
    new_name: &str,
) {
    // Arrange
    let service = arrange_backend(None, vec![("https://example.com/ontology", "dummy")]).await;

    let dir = TempDir::new("owl-ms-test").unwrap();
    let url = Url::from_file_path(dir.path().join("foo.omn")).unwrap();

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: old_ontology.to_string(),
            },
        })
        .await;

    let sync = service.inner().read_sync().await;
    let (doc, _) = sync.get_internal_document(&url).unwrap();

    let pos = position
        .into_lsp(doc.rope(), &PositionEncodingKind::UTF16)
        .unwrap();

    drop(sync);

    // Act
    let result = service
        .inner()
        .rename(RenameParams {
            text_document_position: TextDocumentPositionParams {
                text_document: TextDocumentIdentifier { uri: url.clone() },
                position: pos,
            },
            new_name: new_name.to_string(),
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
        })
        .await;

    // Assert
    assert_empty_diagnostics(&service).await;
    let result = result.unwrap();
    let result = result.unwrap();

    let changes = result.changes.unwrap();
    for (url, edits) in changes {
        service
            .inner()
            .did_change(DidChangeTextDocumentParams {
                text_document: VersionedTextDocumentIdentifier {
                    uri: url.clone(),
                    version: 1,
                },
                content_changes: edits
                    .iter()
                    .sorted_by_key(|e| e.range.start)
                    .rev()
                    .map(|e| TextDocumentContentChangeEvent {
                        range: Some(e.range),
                        range_length: None,
                        text: e.new_text.clone(),
                    })
                    .collect(),
            })
            .await;
    }

    let sync = service.inner().read_sync().await;
    let workspaces = sync.workspaces();
    let workspace = workspaces.iter().exactly_one().unwrap();
    let doc = workspace
        .get_internal_document(&url.to_file_path().unwrap())
        .unwrap();
    let doc_content = doc.rope().to_string();

    assert_eq!(doc_content, new_ontology);
}

#[test(tokio::test)]
async fn backend_rename_should_work_for_functinal() {
    setup();
    // Arrange
    let tmp_dir = arrange_workspace_folders(|dir| {
        vec![
            WorkspaceMember::CatalogFile(
                Catalog::new(dir.join("catalog-v001.xml").to_str().unwrap())
                    .with_uri("http://example/func", "func.ofn")
                    .with_uri("http://example/func-2", "func-2.ofn")
                    .with_uri("http://example/turtle", "turtle.ttl"),
            ),
            WorkspaceMember::OfnFile {
                name: "func.ofn".into(),
                content: indoc! {r#"
                    Prefix(:=<http://example/onto#>)


                    Ontology(<http://example/onto>
                    <http://example/onto>

                    Import(<http://example/func-2>)
                    Declaration(Class(:class-in-func))

                    )
                "#}
                .into(),
            },
            WorkspaceMember::OfnFile {
                name: "func-2.ofn".into(),
                content: indoc! {r#"
                    Prefix(:=<http://example/onto#>)


                    Ontology(<http://example/onto>
                    <http://example/onto>

                    Import(<http://example/turtle>)
                    Declaration(Class(:class-in-func))

                    )
                "#}
                .into(),
            },
            WorkspaceMember::TtlFile {
                name: "turtle.ttl".into(),
                content: indoc! {r#"
                    @prefix : <http://example/onto#> .
                    @base <http://example/onto> .

                    <http://example/onto> rdf:type owl:Ontology ;
                        owl:versionIRI <http://example/onto> .

                    :class-in-turtle rdf:type owl:Class ;
                                     rdfs:subClassOf :class-in-func .
                "#}
                .into(),
            },
        ]
    });

    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(tmp_dir.path()).unwrap(),
            name: "test workspace".into(),
        }),
        vec![
            ("http://www.w3.org/2000/01/rdf-schema", ""), //dummy
        ],
    )
    .await;

    let url = arrange_main_omn(
        &tmp_dir,
        &service,
        indoc! {"
            Prefix: : <http://example/onto#>

            Ontology: <http://example/onto> <http://example/onto>
            Import: <http://example/func>

            Class: class-in-main
                SubClassOf: class-in-func
    "},
    )
    .await;

    // Act
    let result = service
        .inner()
        .rename(RenameParams {
            text_document_position: TextDocumentPositionParams {
                text_document: TextDocumentIdentifier { uri: url.clone() },
                position: lsp_types::Position {
                    line: 6,
                    character: 20,
                },
            },
            new_name: "class-in-func-2".to_string(),
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
        })
        .await;

    // Assert
    assert_empty_diagnostics(&service).await;
    let result = result.unwrap();
    let result = result.unwrap();

    info!("{result:#?}");

    let changes = result.changes.unwrap();
    for (url, edits) in changes {
        service
            .inner()
            .did_change(DidChangeTextDocumentParams {
                text_document: VersionedTextDocumentIdentifier {
                    uri: url.clone(),
                    version: 1,
                },
                content_changes: edits
                    .iter()
                    .sorted_by_key(|e| e.range.start)
                    .rev()
                    .map(|e| TextDocumentContentChangeEvent {
                        range: Some(e.range),
                        range_length: None,
                        text: e.new_text.clone(),
                    })
                    .collect(),
            })
            .await;
    }

    let sync = service.inner().read_sync().await;
    let workspaces = sync.workspaces();
    let workspace = workspaces.iter().exactly_one().unwrap();
    info!("{:#?}", workspace.internal_documents());

    // func
    let doc_func = workspace
        .get_internal_document(&tmp_dir.path().join("func.ofn"))
        .unwrap();
    let doc_func_content = doc_func.rope().to_string();

    assert_eq!(
        doc_func_content,
        indoc! {"
            Prefix(:=<http://example/onto#>)


            Ontology(<http://example/onto>
            <http://example/onto>

            Import(<http://example/func-2>)
            Declaration(Class(:class-in-func-2))

            )
        "}
    );

    // func-2
    let doc_func_2 = workspace
        .get_internal_document(&tmp_dir.path().join("func-2.ofn"))
        .unwrap();
    let doc_func_2_content = doc_func_2.rope().to_string();

    assert_eq!(
        doc_func_2_content,
        indoc! {"
            Prefix(:=<http://example/onto#>)


            Ontology(<http://example/onto>
            <http://example/onto>

            Import(<http://example/turtle>)
            Declaration(Class(:class-in-func-2))

            )
        "}
    );

    // turtle
    let doc_turtle = workspace
        .get_internal_document(&tmp_dir.path().join("turtle.ttl"))
        .unwrap();
    let doc_turtle_content = doc_turtle.rope().to_string();

    assert_eq!(
        doc_turtle_content,
        indoc! {"
            @prefix : <http://example/onto#> .
            @base <http://example/onto> .

            <http://example/onto> rdf:type owl:Ontology ;
                owl:versionIRI <http://example/onto> .

            :class-in-turtle rdf:type owl:Class ;
                             rdfs:subClassOf :class-in-func-2 .
        "}
    );
}

#[test(tokio::test)]
async fn backend_rename_on_full_iri_should_work_for_functinal() {
    setup();
    // Arrange
    let tmp_dir = arrange_workspace_folders(|dir| {
        vec![
            WorkspaceMember::CatalogFile(
                Catalog::new(dir.join("catalog-v001.xml").to_str().unwrap())
                    .with_uri("http://example/func", "func.ofn"),
            ),
            WorkspaceMember::OfnFile {
                name: "func.ofn".into(),
                content: indoc! {r#"
                    Prefix(:=<http://example/onto#>)


                    Ontology(<http://example/onto>
                    <http://example/onto>

                    Import(<http://example/func-2>)
                    Declaration(Class(<http://example.com/another-onto#class-in-func>))

                    )
                "#}
                .into(),
            },
        ]
    });

    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(tmp_dir.path()).unwrap(),
            name: "test workspace".into(),
        }),
        vec![
            ("http://www.w3.org/2000/01/rdf-schema", ""), //dummy
        ],
    )
    .await;

    let url = arrange_main_omn(
        &tmp_dir,
        &service,
        indoc! {"
            Prefix: : <http://example/onto#>

            Ontology: <http://example/onto> <http://example/onto>
            Import: <http://example/func>

            Class: class-in-main
                SubClassOf: <http://example.com/another-onto#class-in-func>
    "},
    )
    .await;

    // Act
    let result = service
        .inner()
        .rename(RenameParams {
            text_document_position: TextDocumentPositionParams {
                text_document: TextDocumentIdentifier { uri: url.clone() },
                position: lsp_types::Position {
                    line: 6,
                    character: 20,
                },
            },
            new_name: "http://example.com/another-onto#class-in-func-2".to_string(),
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
        })
        .await;

    // Assert
    assert_empty_diagnostics(&service).await;
    let result = result.unwrap();
    let result = result.unwrap();

    info!("{result:#?}");

    let changes = result.changes.unwrap();
    for (url, edits) in changes {
        service
            .inner()
            .did_change(DidChangeTextDocumentParams {
                text_document: VersionedTextDocumentIdentifier {
                    uri: url.clone(),
                    version: 1,
                },
                content_changes: edits
                    .iter()
                    .sorted_by_key(|e| e.range.start)
                    .rev()
                    .map(|e| TextDocumentContentChangeEvent {
                        range: Some(e.range),
                        range_length: None,
                        text: e.new_text.clone(),
                    })
                    .collect(),
            })
            .await;
    }

    let sync = service.inner().read_sync().await;
    let workspaces = sync.workspaces();
    let workspace = workspaces.iter().exactly_one().unwrap();
    info!("{:#?}", workspace.internal_documents());

    // func
    let doc_func = workspace
        .get_internal_document(&tmp_dir.path().join("func.ofn"))
        .unwrap();
    let doc_func_content = doc_func.rope().to_string();

    assert_eq!(
        doc_func_content,
        indoc! {"
            Prefix(:=<http://example/onto#>)


            Ontology(<http://example/onto>
            <http://example/onto>

            Import(<http://example/func-2>)
            Declaration(Class(<http://example.com/another-onto#class-in-func-2>))

            )
        "}
    );
}

#[test(tokio::test)]
async fn backend_rename_should_work_for_ttl() {
    setup();
    // Arrange
    let tmp_dir = arrange_workspace_folders(|dir| {
        vec![
            WorkspaceMember::CatalogFile(
                Catalog::new(dir.join("catalog-v001.xml").to_str().unwrap())
                    .with_uri("http://example/turtle", "turtle.ttl"),
            ),
            WorkspaceMember::TtlFile {
                name: "turtle.ttl".into(),
                content: indoc! {r#"
                    @prefix : <http://example/onto#> .
                    @base <http://example/onto> .

                    <http://example/onto> rdf:type owl:Ontology ;
                        owl:versionIRI <http://example/onto> .

                    :class-in-turtle rdf:type owl:Class .
                "#}
                .into(),
            },
        ]
    });

    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(tmp_dir.path()).unwrap(),
            name: "test workspace".into(),
        }),
        vec![
            ("http://www.w3.org/2000/01/rdf-schema", ""), //dummy
        ],
    )
    .await;

    let url = arrange_main_omn(
        &tmp_dir,
        &service,
        indoc! {"
            Prefix: : <http://example/onto#>

            Ontology: <http://example/onto> <http://example/onto>
            Import: <http://example/turtle>

            Class: class-in-main
                SubClassOf: class-in-turtle
    "},
    )
    .await;

    // Act
    let result = service
        .inner()
        .rename(RenameParams {
            text_document_position: TextDocumentPositionParams {
                text_document: TextDocumentIdentifier { uri: url.clone() },
                position: lsp_types::Position {
                    line: 6,
                    character: 20,
                },
            },
            new_name: "class-in-turtle-2".to_string(),
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
        })
        .await;

    // Assert
    assert_empty_diagnostics(&service).await;
    let result = result.unwrap();
    let result = result.unwrap();

    info!("{result:#?}");

    let changes = result.changes.unwrap();
    for (url, edits) in changes {
        service
            .inner()
            .did_change(DidChangeTextDocumentParams {
                text_document: VersionedTextDocumentIdentifier {
                    uri: url.clone(),
                    version: 1,
                },
                content_changes: edits
                    .iter()
                    .sorted_by_key(|e| e.range.start)
                    .rev()
                    .map(|e| TextDocumentContentChangeEvent {
                        range: Some(e.range),
                        range_length: None,
                        text: e.new_text.clone(),
                    })
                    .collect(),
            })
            .await;
    }

    let sync = service.inner().read_sync().await;
    let workspaces = sync.workspaces();
    let workspace = workspaces.iter().exactly_one().unwrap();
    info!("{:#?}", workspace.internal_documents());
    let doc_func = workspace
        .get_internal_document(&tmp_dir.path().join("turtle.ttl"))
        .unwrap();
    let doc_func_content = doc_func.rope().to_string();

    assert_eq!(
        doc_func_content,
        indoc! {"
            @prefix : <http://example/onto#> .
            @base <http://example/onto> .

            <http://example/onto> rdf:type owl:Ontology ;
                owl:versionIRI <http://example/onto> .

            :class-in-turtle-2 rdf:type owl:Class .
        "}
    );
}

#[test(tokio::test)]
async fn backend_did_open_should_load_external_documents_recursivly() {
    // Arrange
    let service = arrange_backend(
        None,
        vec![
            (
                "http://a/depth-1",
                indoc! {r#"
                    <?xml version="1.0"?>
                    <Ontology xmlns="http://www.w3.org/2002/07/owl#"
                     xml:base="http://a/depth-1#"
                     xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
                     xmlns:xml="http://www.w3.org/XML/1998/namespace"
                     xmlns:xsd="http://www.w3.org/2001/XMLSchema#"
                     xmlns:rdfs="http://www.w3.org/2000/01/rdf-schema#"
                     ontologyIRI="http://a/depth-1#">
                        <Prefix name="" IRI="http://a/depth-1#"/>
                        <Prefix name="owl" IRI="http://www.w3.org/2002/07/owl#"/>
                        <Prefix name="rdf" IRI="http://www.w3.org/1999/02/22-rdf-syntax-ns#"/>
                        <Prefix name="xml" IRI="http://www.w3.org/XML/1998/namespace"/>
                        <Prefix name="xsd" IRI="http://www.w3.org/2001/XMLSchema#"/>
                        <Prefix name="rdfs" IRI="http://www.w3.org/2000/01/rdf-schema#"/>
                        <Prefix name="d-2" IRI="http://a/depth-2#"/>

                        <Declaration>
                            <Class IRI="Depth1Class"/>
                        </Declaration>

                        <AnnotationAssertion>
                            <AnnotationProperty abbreviatedIRI="d-2:Depth2Annotation"/>
                            <IRI>Depth1Class</IRI>
                            <Literal xml:lang="en">Tutor</Literal>
                        </AnnotationAssertion>

                    </Ontology>
                "#},
            ),
            (
                "http://a/depth-2",
                indoc! {r#"
                    <?xml version="1.0"?>
                    <Ontology xmlns="http://www.w3.org/2002/07/owl#"
                     xml:base="http://a/depth-2"
                     xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
                     xmlns:xml="http://www.w3.org/XML/1998/namespace"
                     xmlns:xsd="http://www.w3.org/2001/XMLSchema#"
                     xmlns:rdfs="http://www.w3.org/2000/01/rdf-schema#"
                     ontologyIRI="http://a/depth-2">
                        <Prefix name="" IRI="http://a/depth-2#"/>
                        <Prefix name="owl" IRI="http://www.w3.org/2002/07/owl#"/>
                        <Prefix name="rdf" IRI="http://www.w3.org/1999/02/22-rdf-syntax-ns#"/>
                        <Prefix name="xml" IRI="http://www.w3.org/XML/1998/namespace"/>
                        <Prefix name="xsd" IRI="http://www.w3.org/2001/XMLSchema#"/>
                        <Prefix name="rdfs" IRI="http://www.w3.org/2000/01/rdf-schema#"/>
                    </Ontology>
                "#},
            ),
        ],
    )
    .await;

    let dir = TempDir::new("owl-ms-test").unwrap();
    let url = Url::from_file_path(dir.path().join("foo.omn")).unwrap();

    let ontology = "
        Prefix: d-1: <http://a/depth-1#>
        Ontology: depth-0
    ";

    // Act

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.into(),
            },
        })
        .await;

    // Assert
    assert_empty_diagnostics(&service).await;

    let sync = service.inner().read_sync().await;
    let workspaces = sync.workspaces();
    let workspace = workspaces.iter().exactly_one().unwrap();

    assert_eq!(workspace.external_documents().len(), 2);
}

///////////////////////////////////////////
// Missing IRI Diagnostics Tests
///////////////////////////////////////////

#[test(tokio::test)]
async fn diagnostics_missing_class_with_external_document_should_report_error() {
    setup();
    // Arrange
    let tmp_dir = arrange_workspace_folders(|dir| {
        vec![WorkspaceMember::CatalogFile(
            Catalog::new(dir.join("catalog-v001.xml").to_str().unwrap()).with_uri(
                "http://example.org/external",
                "http://example.org/external.owx",
            ),
        )]
    });

    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(tmp_dir.path()).unwrap(),
            name: "test workspace".into(),
        }),
        vec![(
            "http://example.org/external.owx",
            r##"
            <?xml version="1.0"?>
            <Ontology xmlns="http://www.w3.org/2002/07/owl#"
                 xml:base="http://example.org/external"
                 xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
                 ontologyIRI="http://example.org/external">

                <Declaration>
                    <Class IRI="#DefinedClass"/>
                </Declaration>

            </Ontology>
            "##,
        )],
    )
    .await;

    let url = Url::from_file_path(tmp_dir.path().join("main.omn")).unwrap();

    let ontology = r#"
        Ontology: <http://example.org/main>
            Import: <http://example.org/external>

            Class: LocalClass
                SubClassOf: DefinedClass, UndefinedClass
    "#;

    // Act
    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Assert
    let diagnostics = service_diagnostics(&service).await;
    let diagnostic_labels: Vec<String> = diagnostics.iter().map(|d| d.label()).collect();
    let diagnostic_text = diagnostic_labels.join("\n");

    assert!(
        !diagnostics.is_empty(),
        "Should have at least one diagnostic for UndefinedClass"
    );
    assert!(
        diagnostic_text.contains("UndefinedClass"),
        "Diagnostic should mention UndefinedClass. Found diagnostics:\n{}",
        diagnostic_text
    );
    assert!(
        diagnostic_text.contains("used but not defined"),
        "Diagnostic should say 'used but not defined'. Found diagnostics:\n{}",
        diagnostic_text
    );
}

#[test(tokio::test)]
async fn diagnostics_missing_datatype_with_external_document_should_report_error() {
    setup();
    // Arrange
    let tmp_dir = arrange_workspace_folders(|dir| {
        vec![WorkspaceMember::CatalogFile(
            Catalog::new(dir.join("catalog-v001.xml").to_str().unwrap()).with_uri(
                "http://example.org/external",
                "http://example.org/external.owx",
            ),
        )]
    });

    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(tmp_dir.path()).unwrap(),
            name: "test workspace".into(),
        }),
        vec![(
            "http://example.org/external.owx",
            r##"
            <?xml version="1.0"?>
            <Ontology xmlns="http://www.w3.org/2002/07/owl#"
                 xml:base="http://example.org/external"
                 xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
                 ontologyIRI="http://example.org/external">

                <Declaration>
                    <Datatype IRI="#DefinedDatatype"/>
                </Declaration>

            </Ontology>
            "##,
        )],
    )
    .await;

    let url = Url::from_file_path(tmp_dir.path().join("main.omn")).unwrap();

    let ontology = r#"
        Ontology: <http://example.org/main>
            Import: <http://example.org/external>

            Datatype: LocalDatatype

            DataProperty: hasValue
                Range: DefinedDatatype, UndefinedDatatype
    "#;

    // Act
    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Assert
    let diagnostics = service_diagnostics(&service).await;
    let diagnostic_labels: Vec<String> = diagnostics.iter().map(|d| d.label()).collect();
    let diagnostic_text = diagnostic_labels.join("\n");

    assert!(
        !diagnostics.is_empty(),
        "Should have at least one diagnostic for UndefinedDatatype"
    );
    assert!(
        diagnostic_text.contains("UndefinedDatatype"),
        "Diagnostic should mention UndefinedDatatype. Found diagnostics:\n{}",
        diagnostic_text
    );
    assert!(
        diagnostic_text.contains("used but not defined"),
        "Diagnostic should say 'used but not defined'. Found diagnostics:\n{}",
        diagnostic_text
    );
}

#[test(tokio::test)]
async fn diagnostics_missing_object_property_with_external_document_should_report_error() {
    setup();
    // Arrange
    let tmp_dir = arrange_workspace_folders(|dir| {
        vec![WorkspaceMember::CatalogFile(
            Catalog::new(dir.join("catalog-v001.xml").to_str().unwrap()).with_uri(
                "http://example.org/external",
                "http://example.org/external.owx",
            ),
        )]
    });

    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(tmp_dir.path()).unwrap(),
            name: "test workspace".into(),
        }),
        vec![(
            "http://example.org/external.owx",
            r##"
            <?xml version="1.0"?>
            <Ontology xmlns="http://www.w3.org/2002/07/owl#"
                 xml:base="http://example.org/external"
                 xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
                 ontologyIRI="http://example.org/external">

                <Declaration>
                    <ObjectProperty IRI="#definedProperty"/>
                </Declaration>

            </Ontology>
            "##,
        )],
    )
    .await;

    let url = Url::from_file_path(tmp_dir.path().join("main.omn")).unwrap();

    let ontology = r#"
        Ontology: <http://example.org/main>
            Import: <http://example.org/external>

            Class: MyClass
                SubClassOf: definedProperty some MyClass, undefinedProperty some MyClass
    "#;

    // Act
    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Assert
    let diagnostics = service_diagnostics(&service).await;
    let diagnostic_labels: Vec<String> = diagnostics.iter().map(|d| d.label()).collect();
    let diagnostic_text = diagnostic_labels.join("\n");

    assert!(
        !diagnostics.is_empty(),
        "Should have at least one diagnostic for undefinedProperty"
    );
    assert!(
        diagnostic_text.contains("undefinedProperty"),
        "Diagnostic should mention undefinedProperty. Found diagnostics:\n{}",
        diagnostic_text
    );
    assert!(
        diagnostic_text.contains("used but not defined"),
        "Diagnostic should say 'used but not defined'. Found diagnostics:\n{}",
        diagnostic_text
    );
}

#[test(tokio::test)]
async fn diagnostics_missing_data_property_with_external_document_should_report_error() {
    setup();
    // Arrange
    let tmp_dir = arrange_workspace_folders(|dir| {
        vec![WorkspaceMember::CatalogFile(
            Catalog::new(dir.join("catalog-v001.xml").to_str().unwrap()).with_uri(
                "http://example.org/external",
                "http://example.org/external.owx",
            ),
        )]
    });

    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(tmp_dir.path()).unwrap(),
            name: "test workspace".into(),
        }),
        vec![(
            "http://example.org/external.owx",
            r##"
            <?xml version="1.0"?>
            <Ontology xmlns="http://www.w3.org/2002/07/owl#"
                 xml:base="http://example.org/external"
                 xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
                 xmlns:xsd="http://www.w3.org/2001/XMLSchema#"
                 ontologyIRI="http://example.org/external">

                <Declaration>
                    <DataProperty IRI="#definedDataProperty"/>
                </Declaration>

            </Ontology>
            "##,
        )],
    )
    .await;

    let url = Url::from_file_path(tmp_dir.path().join("main.omn")).unwrap();

    let ontology = r#"
        Ontology: <http://example.org/main>
            Import: <http://example.org/external>

            DataProperty: localDataProperty

            Class: MyClass
                SubClassOf: definedDataProperty some xsd:string, undefinedDataProperty some xsd:string
    "#;

    // Act
    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Assert
    let diagnostics = service_diagnostics(&service).await;
    let diagnostic_labels: Vec<String> = diagnostics.iter().map(|d| d.label()).collect();
    let diagnostic_text = diagnostic_labels.join("\n");

    assert!(
        !diagnostics.is_empty(),
        "Should have at least one diagnostic for undefinedDataProperty"
    );
    assert!(
        diagnostic_text.contains("undefinedDataProperty"),
        "Diagnostic should mention undefinedDataProperty. Found diagnostics:\n{}",
        diagnostic_text
    );
    assert!(
        diagnostic_text.contains("used but not defined"),
        "Diagnostic should say 'used but not defined'. Found diagnostics:\n{}",
        diagnostic_text
    );
}

#[test(tokio::test)]
async fn diagnostics_missing_annotation_property_with_external_document_should_report_error() {
    setup();
    // Arrange
    let tmp_dir = arrange_workspace_folders(|dir| {
        vec![WorkspaceMember::CatalogFile(
            Catalog::new(dir.join("catalog-v001.xml").to_str().unwrap()).with_uri(
                "http://example.org/external",
                "http://example.org/external.owx",
            ),
        )]
    });

    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(tmp_dir.path()).unwrap(),
            name: "test workspace".into(),
        }),
        vec![(
            "http://example.org/external.owx",
            r##"
            <?xml version="1.0"?>
            <Ontology xmlns="http://www.w3.org/2002/07/owl#"
                 xml:base="http://example.org/external"
                 xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
                 ontologyIRI="http://example.org/external">

                <Declaration>
                    <AnnotationProperty IRI="#definedAnnotation"/>
                </Declaration>

            </Ontology>
            "##,
        )],
    )
    .await;

    let url = Url::from_file_path(tmp_dir.path().join("main.omn")).unwrap();

    let ontology = r#"
        Ontology: <http://example.org/main>
            Import: <http://example.org/external>

            AnnotationProperty: localAnnotation

            Class: MyClass
                Annotations:
                    definedAnnotation "This works",
                    undefinedAnnotation "This should error"
    "#;

    // Act
    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Assert
    let diagnostics = service_diagnostics(&service).await;
    let diagnostic_labels: Vec<String> = diagnostics.iter().map(|d| d.label()).collect();
    let diagnostic_text = diagnostic_labels.join("\n");

    assert!(
        !diagnostics.is_empty(),
        "Should have at least one diagnostic for undefinedAnnotation"
    );
    assert!(
        diagnostic_text.contains("undefinedAnnotation"),
        "Diagnostic should mention undefinedAnnotation. Found diagnostics:\n{}",
        diagnostic_text
    );
    assert!(
        diagnostic_text.contains("used but not defined"),
        "Diagnostic should say 'used but not defined'. Found diagnostics:\n{}",
        diagnostic_text
    );
}

#[test(tokio::test)]
async fn diagnostics_missing_individual_with_external_document_should_report_error() {
    setup();
    // Arrange
    let tmp_dir = arrange_workspace_folders(|dir| {
        vec![WorkspaceMember::CatalogFile(
            Catalog::new(dir.join("catalog-v001.xml").to_str().unwrap()).with_uri(
                "http://example.org/external",
                "http://example.org/external.owx",
            ),
        )]
    });

    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(tmp_dir.path()).unwrap(),
            name: "test workspace".into(),
        }),
        vec![(
            "http://example.org/external.owx",
            r##"
            <?xml version="1.0"?>
            <Ontology xmlns="http://www.w3.org/2002/07/owl#"
                 xml:base="http://example.org/external"
                 xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
                 ontologyIRI="http://example.org/external">

                <Declaration>
                    <NamedIndividual IRI="#definedIndividual"/>
                </Declaration>

            </Ontology>
            "##,
        )],
    )
    .await;

    let url = Url::from_file_path(tmp_dir.path().join("main.omn")).unwrap();

    let ontology = r#"
        Ontology: <http://example.org/main>
            Import: <http://example.org/external>

            Individual: localIndividual

            Individual: definedIndividual
                DifferentFrom: undefinedIndividual
    "#;

    // Act
    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Assert
    let diagnostics = service_diagnostics(&service).await;
    let diagnostic_labels: Vec<String> = diagnostics.iter().map(|d| d.label()).collect();
    let diagnostic_text = diagnostic_labels.join("\n");

    assert!(
        !diagnostics.is_empty(),
        "Should have at least one diagnostic for undefinedIndividual"
    );
    assert!(
        diagnostic_text.contains("undefinedIndividual"),
        "Diagnostic should mention undefinedIndividual. Found diagnostics:\n{}",
        diagnostic_text
    );
    assert!(
        diagnostic_text.contains("used but not defined"),
        "Diagnostic should say 'used but not defined'. Found diagnostics:\n{}",
        diagnostic_text
    );
}

#[test(tokio::test)]
async fn diagnostics_all_defined_in_external_document_should_have_no_errors() {
    setup();
    // Arrange
    let tmp_dir = arrange_workspace_folders(|dir| {
        vec![WorkspaceMember::CatalogFile(
            Catalog::new(dir.join("catalog-v001.xml").to_str().unwrap()).with_uri(
                "http://example.org/external",
                "http://example.org/external.owx",
            ),
        )]
    });

    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(tmp_dir.path()).unwrap(),
            name: "test workspace".into(),
        }),
        vec![(
            "http://example.org/external.owx",
            r##"
            <?xml version="1.0"?>
            <Ontology xmlns="http://www.w3.org/2002/07/owl#"
                 xml:base="http://example.org/external"
                 xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
                 xmlns:rdfs="http://www.w3.org/2000/01/rdf-schema#"
                 xmlns:xsd="http://www.w3.org/2001/XMLSchema#"
                 ontologyIRI="http://example.org/external">

                <Declaration>
                    <Class IRI="http://example.org/external/ExternalClass"/>
                </Declaration>
                <Declaration>
                    <ObjectProperty IRI="http://example.org/external/externalObjectProperty"/>
                </Declaration>
                <Declaration>
                    <NamedIndividual IRI="http://example.org/external/externalIndividual"/>
                </Declaration>

            </Ontology>
            "##,
        )],
    )
    .await;

    let url = Url::from_file_path(tmp_dir.path().join("main.omn")).unwrap();

    let ontology = r#"
        Prefix: : <http://example.org/main#>
        Ontology: <http://example.org/main>
            Import: <http://example.org/external>

            Class: <http://example.org/external/ExternalClass>

            Class: LocalClass
                SubClassOf: <http://example.org/external/ExternalClass>

            ObjectProperty: <http://example.org/external/externalObjectProperty>

            Individual: <http://example.org/external/externalIndividual>
                Types: LocalClass
    "#;

    // Act
    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Assert
    let diagnostics = service_diagnostics(&service).await;
    assert_eq!(
        diagnostics.len(),
        0,
        "Should have no diagnostics when all entities are defined in external document. Found: {:#?}",
        diagnostics
    );
}

#[test(tokio::test)]
async fn diagnostics_multiple_missing_iris_with_external_document_should_report_all_errors() {
    setup();
    // Arrange
    let tmp_dir = arrange_workspace_folders(|dir| {
        vec![WorkspaceMember::CatalogFile(
            Catalog::new(dir.join("catalog-v001.xml").to_str().unwrap()).with_uri(
                "http://example.org/external",
                "http://example.org/external.owx",
            ),
        )]
    });

    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(tmp_dir.path()).unwrap(),
            name: "test workspace".into(),
        }),
        vec![(
            "http://example.org/external.owx",
            r##"
            <?xml version="1.0"?>
            <Ontology xmlns="http://www.w3.org/2002/07/owl#"
                 xml:base="http://example.org/external"
                 xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
                 ontologyIRI="http://example.org/external">

                <Declaration>
                    <Class IRI="#DefinedClass"/>
                </Declaration>

            </Ontology>
            "##,
        )],
    )
    .await;

    let url = Url::from_file_path(tmp_dir.path().join("main.omn")).unwrap();

    let ontology = r#"
        Ontology: <http://example.org/main>
            Import: <http://example.org/external>

            Class: LocalClass
                SubClassOf: DefinedClass, UndefinedClass1, UndefinedClass2, undefinedProperty some UndefinedClass3
    "#;

    // Act
    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Assert
    let diagnostics = service_diagnostics(&service).await;
    assert!(
        diagnostics.len() >= 4,
        "Should have at least 4 diagnostics for undefined entities. Found: {}",
        diagnostics.len()
    );

    let diagnostic_labels: Vec<String> = diagnostics.iter().map(|d| d.label()).collect();
    let diagnostic_text = diagnostic_labels.join(", ");

    assert!(
        diagnostic_text.contains("UndefinedClass1"),
        "Should report UndefinedClass1"
    );
    assert!(
        diagnostic_text.contains("UndefinedClass2"),
        "Should report UndefinedClass2"
    );
    assert!(
        diagnostic_text.contains("UndefinedClass3"),
        "Should report UndefinedClass3"
    );
    assert!(
        diagnostic_text.contains("undefinedProperty"),
        "Should report undefinedProperty"
    );
}

#[test(tokio::test)]
async fn backend_goto_definition_on_import_iri_should_navigate_to_imported_file() {
    setup();
    // Arrange
    let (service, tmp_dir) = arrange_multi_file_ontology().await;

    let url = Url::from_file_path(tmp_dir.path().join("ontology-a").join("a1.omn")).unwrap();

    // Act - position cursor on the import IRI at line 4 (Import: <http://ontology-a.org/a2.omn>)
    let result = service
        .inner()
        .goto_definition(GotoDefinitionParams {
            text_document_position_params: TextDocumentPositionParams {
                text_document: TextDocumentIdentifier { uri: url.clone() },
                position: lsp_types::Position::new(4, 30), // cursor on the IRI
            },
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
            partial_result_params: PartialResultParams {
                partial_result_token: None,
            },
        })
        .await
        .unwrap();

    // Assert
    let expected_url =
        Url::from_file_path(tmp_dir.path().join("ontology-a").join("a2.omn")).unwrap();
    let result = result.unwrap();
    match result {
        GotoDefinitionResponse::Scalar(location) => {
            assert_eq!(location.uri, expected_url);
            // Import IRIs navigate to the start of the file
            assert_eq!(location.range.start.line, 0);
            assert_eq!(location.range.start.character, 0);
        }
        _ => panic!("Expected Scalar response for import IRI goto definition"),
    }
}

#[test(tokio::test)]
async fn backend_goto_definition_on_import_iri_not_in_catalog_should_return_none() {
    setup();
    // Arrange
    let tmp_dir = arrange_workspace_folders(|dir| {
        vec![WorkspaceMember::CatalogFile(
            Catalog::new(dir.join("catalog-v001.xml").to_str().unwrap())
                .with_uri("http://example.org/other.omn", "other.omn"),
        )]
    });

    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(tmp_dir.path()).unwrap(),
            name: "test workspace".into(),
        }),
        // Provide a dummy response for the unknown URL to avoid panic
        vec![("http://unknown.org/not-in-catalog.omn", "dummy")],
    )
    .await;

    let url = Url::from_file_path(tmp_dir.path().join("test.omn")).unwrap();

    // Open a document with an import that is NOT in the catalog
    let ontology = indoc! {r#"
        Prefix: : <http://example.org/ontology#>
        Ontology: <http://example.org/test.omn>
            Import: <http://unknown.org/not-in-catalog.omn>
            Class: TestClass
    "#};

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Act - position cursor on the import IRI
    let result = service
        .inner()
        .goto_definition(GotoDefinitionParams {
            text_document_position_params: TextDocumentPositionParams {
                text_document: TextDocumentIdentifier { uri: url.clone() },
                position: lsp_types::Position::new(2, 20), // cursor on the unknown IRI
            },
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
            partial_result_params: PartialResultParams {
                partial_result_token: None,
            },
        })
        .await
        .unwrap();

    // Assert - should return None since the IRI cannot be resolved
    assert!(result.is_none());
}

#[test(tokio::test)]
async fn backend_goto_definition_on_import_iri_with_nested_catalog_should_work() {
    setup();
    // Arrange - create a nested folder structure with catalog
    let tmp_dir = arrange_workspace_folders(|dir| {
        vec![WorkspaceMember::Folder {
            name: "sub".into(),
            children: vec![
                WorkspaceMember::CatalogFile(
                    Catalog::new(dir.join("sub").join("catalog-v001.xml").to_str().unwrap())
                        .with_uri("http://example.org/imported.omn", "imported.omn"),
                ),
                WorkspaceMember::OmnFile {
                    name: "imported.omn".into(),
                    content: indoc! {r#"
                            Prefix: : <http://example.org/imported#>
                            Ontology: <http://example.org/imported.omn>
                                Class: ImportedClass
                        "#}
                    .into(),
                },
            ],
        }]
    });

    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(tmp_dir.path()).unwrap(),
            name: "test workspace".into(),
        }),
        vec![],
    )
    .await;

    let url = Url::from_file_path(tmp_dir.path().join("sub").join("main.omn")).unwrap();

    let ontology = indoc! {r#"
        Prefix: : <http://example.org/main#>
        Ontology: <http://example.org/main.omn>
            Import: <http://example.org/imported.omn>
            Class: MainClass
    "#};

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Act - position cursor on the import IRI
    let result = service
        .inner()
        .goto_definition(GotoDefinitionParams {
            text_document_position_params: TextDocumentPositionParams {
                text_document: TextDocumentIdentifier { uri: url.clone() },
                position: lsp_types::Position::new(2, 20), // cursor on the import IRI
            },
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
            partial_result_params: PartialResultParams {
                partial_result_token: None,
            },
        })
        .await
        .unwrap();

    // Assert
    let expected_url =
        Url::from_file_path(tmp_dir.path().join("sub").join("imported.omn")).unwrap();
    let result = result.unwrap();
    match result {
        GotoDefinitionResponse::Scalar(location) => {
            assert_eq!(location.uri, expected_url);
        }
        _ => panic!("Expected Scalar response for import IRI goto definition"),
    }
}

#[test(tokio::test)]
async fn backend_code_action_on_missing_iri_should_create_frame() {
    setup();
    // Arrange

    let tmp_dir = arrange_workspace_folders(|_| vec![]);

    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(tmp_dir.path()).unwrap(),
            name: "test workspace".into(),
        }),
        vec![],
    )
    .await;

    let url = Url::from_file_path(tmp_dir.path().join("main.omn")).unwrap();

    let ontology = indoc! {r#"
        Prefix: : <http://example.org/main#>
        Ontology: <http://example.org/main.omn>
            Class: SomeClass
                SubClassOf: UndefinedClass # Cursor is on UndefinedClass
    "#};

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Act
    let result = service
        .inner()
        .code_action(CodeActionParams {
            text_document: TextDocumentIdentifier { uri: url.clone() },
            range: lsp_types::Range {
                start: lsp_types::Position::new(3, 26),
                end: lsp_types::Position::new(3, 26),
            },
            context: CodeActionContext::default(),
            work_done_progress_params: WorkDoneProgressParams::default(),
            partial_result_params: PartialResultParams::default(),
        })
        .await
        .unwrap();

    // Assert
    let result = result.expect("Sould be some some");
    assert!(result.iter().any(|action| match action {
        CodeActionOrCommand::Command(_) => false,
        CodeActionOrCommand::CodeAction(code_action) => {
            code_action.title.to_lowercase().contains("create")
                && code_action
                    .edit
                    .as_ref()
                    .unwrap()
                    .changes
                    .as_ref()
                    .expect("Changes should have one change, the new class")
                    .get(&url)
                    .is_some()
        }
    }));
}

#[test(tokio::test)]
async fn backend_code_action_on_iri_without_label_should_create_label() {
    setup();
    // Arrange
    let (_tmp, service, url) = arrange_main_omn_backend(indoc! {"
        Prefix: : <http://example.org/main#>
        Ontology: <http://example.org/main.omn>
            Class: BatteryAcid
    "})
    .await;

    // Act
    let result = service
        .inner()
        .code_action(CodeActionParams {
            text_document: TextDocumentIdentifier { uri: url.clone() },
            range: lsp_types::Range {
                start: lsp_types::Position::new(2, 15),
                end: lsp_types::Position::new(2, 15),
            },
            context: CodeActionContext::default(),
            work_done_progress_params: WorkDoneProgressParams::default(),
            partial_result_params: PartialResultParams::default(),
        })
        .await
        .unwrap();

    info!("result={result:#?}");

    // Assert
    let result = result.expect("Sould be some some");
    assert!(result.iter().any(|action| match action {
        CodeActionOrCommand::Command(_) => false,
        CodeActionOrCommand::CodeAction(code_action) => {
            code_action.title.to_lowercase().contains("create label")
                && code_action
                    .edit
                    .as_ref()
                    .unwrap()
                    .changes
                    .as_ref()
                    .expect("Changes should have one change, the new label")
                    .get(&url)
                    .is_some()
        }
    }));

    let edit = result
        .into_iter()
        .filter_map(|ca| match ca {
            CodeActionOrCommand::CodeAction(CodeAction { title, edit, .. }) => {
                if title.contains("label") {
                    Some(edit.unwrap())
                } else {
                    None
                }
            }
            _ => None,
        })
        .exactly_one()
        .unwrap();

    apply_text_edits(edit.changes.unwrap(), &service).await;

    let sync = service.inner().read_sync().await;
    let (doc, _) = sync.get_internal_document(&url).unwrap();

    let new_ontology = &doc.rope().to_string()[..];
    assert_eq!(
        new_ontology,
        indoc! { r#"
            Prefix: : <http://example.org/main#>
            Ontology: <http://example.org/main.omn>
                Class: BatteryAcid
                Annotations: http://www.w3.org/2000/01/rdf-schema#label "Battery Acid"
        "# } //              ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
             //    This will get resolved if a prefix is defined
    );
}

#[test(tokio::test)]
async fn backend_code_action_on_full_iri_should_create_prefix() {
    setup();
    // Arrange

    let tmp_dir = arrange_workspace_folders(|_| vec![]);

    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(tmp_dir.path()).unwrap(),
            name: "test workspace".into(),
        }),
        vec![],
    )
    .await;

    let url = Url::from_file_path(tmp_dir.path().join("main.omn")).unwrap();

    let ontology = indoc! {r#"
        Prefix: : <http://example.org/main#>
        Ontology: <http://example.org/main>
            Class: <http://example.org/other#Developer>
    "#};

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Act
    let result = service
        .inner()
        .code_action(CodeActionParams {
            text_document: TextDocumentIdentifier { uri: url.clone() },
            range: lsp_types::Range {
                start: lsp_types::Position::new(2, 26),
                end: lsp_types::Position::new(2, 26),
            },
            context: CodeActionContext::default(),
            work_done_progress_params: WorkDoneProgressParams::default(),
            partial_result_params: PartialResultParams::default(),
        })
        .await
        .unwrap();

    // Assert
    let result = result.expect("Sould be some some");
    assert!(result.iter().any(|action| match action {
        CodeActionOrCommand::CodeAction(code_action) => {
            code_action.title.to_lowercase().contains("create")
                && !code_action
                    .edit
                    .as_ref()
                    .unwrap()
                    .changes
                    .as_ref()
                    .expect("Changes should have one change, the new class")
                    .get(&url)
                    .unwrap()
                    .is_empty()
        }
        _ => todo!(),
    }));
}

#[test(tokio::test)]
async fn backend_code_action_on_multiple_full_iri_should_shorten_all_prefixed_iris() {
    setup();
    // Arrange

    let tmp_dir = arrange_workspace_folders(|_| vec![]);

    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(tmp_dir.path()).unwrap(),
            name: "test workspace".into(),
        }),
        vec![],
    )
    .await;

    let url = Url::from_file_path(tmp_dir.path().join("main.omn")).unwrap();

    let ontology = indoc! {r#"
        Prefix: : <http://example.org/main#>
        Ontology: <http://example.org/main>
            Class: <http://example.org/other#Developer>
            Class: B
                SubClassOf: <http://example.org/other#Developer>
            Class: C
                SubClassOf: <http://example.org/other#Developer>
            Class: D
                SubClassOf: <http://example.org/other#Developer>
            Class: E
                SubClassOf: <http://example.org/other#Person>
            Class: F
                SubClassOf: <http://example.org/other-2#Janek>
    "#};

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Act
    let result = service
        .inner()
        .code_action(CodeActionParams {
            text_document: TextDocumentIdentifier { uri: url.clone() },
            range: lsp_types::Range {
                start: lsp_types::Position::new(2, 26),
                end: lsp_types::Position::new(2, 26),
            },
            context: CodeActionContext::default(),
            work_done_progress_params: WorkDoneProgressParams::default(),
            partial_result_params: PartialResultParams::default(),
        })
        .await
        .unwrap();

    // Assert

    let edit = result
        .unwrap()
        .into_iter()
        .filter_map(|ca| match ca {
            CodeActionOrCommand::CodeAction(CodeAction { title, edit, .. }) => {
                if title.contains("new-prefix:Developer") {
                    Some(edit.unwrap())
                } else {
                    None
                }
            }
            _ => None,
        })
        .exactly_one()
        .unwrap();

    apply_text_edits(edit.changes.unwrap(), &service).await;

    let sync = service.inner().read_sync().await;
    let (doc, _) = sync.get_internal_document(&url).unwrap();

    let new_ontology = &doc.rope().to_string()[..];

    assert_eq!(
        new_ontology,
        indoc! { r#"
        Prefix: new-prefix: <http://example.org/other#>
        Prefix: : <http://example.org/main#>
        Ontology: <http://example.org/main>
            Class: new-prefix:Developer
            Class: B
                SubClassOf: new-prefix:Developer
            Class: C
                SubClassOf: new-prefix:Developer
            Class: D
                SubClassOf: new-prefix:Developer
            Class: E
                SubClassOf: new-prefix:Person
            Class: F
                SubClassOf: <http://example.org/other-2#Janek>
    "# }
    );
}

// TODO
#[test(tokio::test)]
async fn backend_code_action_for_keywords_should_work() {
    setup();
    // Arrange

    let tmp_dir = arrange_workspace_folders(|_| vec![]);

    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(tmp_dir.path()).unwrap(),
            name: "test workspace".into(),
        }),
        vec![],
    )
    .await;

    let url = Url::from_file_path(tmp_dir.path().join("main.omn")).unwrap();

    let ontology = indoc! {r#"
        Prefix: : <http://example.org/main#>
        Ontology: <http://example.org/main.omn>
            Class: SomeClass
                SubClassOf: OtherClass
    "#};

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Act
    let result = service
        .inner()
        .code_action(CodeActionParams {
            text_document: TextDocumentIdentifier { uri: url.clone() },
            range: lsp_types::Range {
                start: lsp_types::Position::new(3, 26),
                end: lsp_types::Position::new(3, 26),
            },
            context: CodeActionContext::default(),
            work_done_progress_params: WorkDoneProgressParams::default(),
            partial_result_params: PartialResultParams::default(),
        })
        .await
        .unwrap();

    // Assert
    let result = result.expect("Sould be some some");

    let results = result.iter().counts_by(|action| match action {
        CodeActionOrCommand::CodeAction(x) => x.title.clone(),
        _ => todo!(),
    });

    assert!(results.iter().any(|(k, _)| k.contains("Class:")));
    assert!(results.iter().any(|(k, _)| k.contains("SubClassOf:")));
    assert!(results.iter().any(|(k, _)| k.contains("Annotations:")));
    assert!(!results.iter().any(|(k, _)| k.contains("Inverse")));
}

#[test(tokio::test)]
async fn backend_did_change_should_update_ontology_id() {
    setup();
    // Arrange
    let service = arrange_backend(None, vec![]).await;

    let dir = TempDir::new("owl-ms-test").unwrap();
    let ontology_url = Url::from_file_path(dir.path().join("file.omn")).unwrap();

    let ontology = indoc! { r#"
        Ontology: <http://example.com/ontology> <http://example.com/ontology/123>
            Class: SomeClass
                Annotations: rdfs:label "Some Class annotation"
    "#};

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: ontology_url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Act

    service
        .inner()
        .did_change(DidChangeTextDocumentParams {
            text_document: VersionedTextDocumentIdentifier {
                uri: ontology_url.clone(),
                version: 1,
            },
            content_changes: vec![TextDocumentContentChangeEvent {
                text: "othername".into(),
                range: Some(lsp_types::Range {
                    start: lsp_types::Position::new(0, 30),
                    end: lsp_types::Position::new(0, 38),
                }),
                range_length: None,
            }],
        })
        .await;

    // Assert

    let sync = service.inner().read_sync().await;
    let workspaces = sync.workspaces();
    let workspace = workspaces.iter().exactly_one().unwrap();
    let document = workspace
        .internal_documents()
        .exactly_one()
        .unwrap_or_else(|_| panic!("Multiple documents"));

    assert_eq!(
        document.rope().to_string(),
        indoc! { r#"
            Ontology: <http://example.com/othername> <http://example.com/ontology/123>
                Class: SomeClass
                    Annotations: rdfs:label "Some Class annotation"
        "#}
    );

    assert_eq!(
        document.ontology_iri(),
        Some("http://example.com/othername".to_iri_unchecked())
    );
    assert_eq!(
        document.version_iri(),
        Some("http://example.com/ontology/123".to_iri_unchecked())
    );
}

#[test(tokio::test)]
async fn backend_did_change_with_syntax_change_should_update_ontology_id() {
    setup();
    // Arrange
    let service = arrange_backend(None, vec![]).await;
    let dir = TempDir::new("owl-ms-test").unwrap();
    let ontology_url = Url::from_file_path(dir.path().join("file.omn")).unwrap();

    let ontology = indoc! { r#"
        Ontology: <http://example.com/ontology> <http://example.com/ontology/123>
            Class: SomeClass
                Annotations: rdfs:label "Some Class annotation"
    "#};

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: ontology_url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Act

    service
        .inner()
        .did_change(DidChangeTextDocumentParams {
            text_document: VersionedTextDocumentIdentifier {
                uri: ontology_url.clone(),
                version: 1,
            },
            content_changes: vec![TextDocumentContentChangeEvent {
                text: "Class: Foo".into(),
                range: Some(lsp_types::Range {
                    start: lsp_types::Position::new(0, 40),
                    end: lsp_types::Position::new(0, 73),
                }),
                range_length: None,
            }],
        })
        .await;

    // Assert

    let sync = service.inner().read_sync().await;
    let workspaces = sync.workspaces();
    let workspace = workspaces.iter().exactly_one().unwrap();
    let document = workspace
        .internal_documents()
        .exactly_one()
        .unwrap_or_else(|_| panic!("Multiple documents"));

    assert_eq!(
        document.rope().to_string(),
        indoc! { r#"
            Ontology: <http://example.com/ontology> Class: Foo
                Class: SomeClass
                    Annotations: rdfs:label "Some Class annotation"
        "#}
    );

    assert_eq!(
        document.ontology_iri(),
        Some("http://example.com/ontology".to_iri_unchecked())
    );
    assert_eq!(document.version_iri(), None);
}

#[test(tokio::test)]
async fn backend_did_change_with_large_syntax_change_should_update_ontology_id() {
    setup();
    // Arrange
    let service = arrange_backend(None, vec![]).await;
    let dir = TempDir::new("owl-ms-test").unwrap();
    let ontology_url = Url::from_file_path(dir.path().join("file.omn")).unwrap();

    let ontology = indoc! { r#"
        Prefix: foo: <http://example.com/foo>
        Prefix: bar: <http://example.com/bar>
        Ontology: <http://example.com/ontology> <http://example.com/ontology/123>
            Class: SomeClass
                Annotations: rdfs:label "Some Class annotation"
    "#};

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: ontology_url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Act

    service
        .inner()
        .did_change(DidChangeTextDocumentParams {
            text_document: VersionedTextDocumentIdentifier {
                uri: ontology_url.clone(),
                version: 1,
            },
            content_changes: vec![
                TextDocumentContentChangeEvent {
                    text: "Ontology: <http://example.com/othername> <http://example.com/ontology/321>\n"
                        .into(),
                    range: Some(lsp_types::Range {
                        start: lsp_types::Position::new(1, 0),
                        end: lsp_types::Position::new(1, 0),
                    }),
                    range_length: None,
                },
                TextDocumentContentChangeEvent {
                    text: "#".into(),
                    range: Some(lsp_types::Range {
                        start: lsp_types::Position::new(2, 0),
                        end: lsp_types::Position::new(2, 0),
                    }),
                    range_length: None,
                },
                TextDocumentContentChangeEvent {
                    text: "#".into(),
                    range: Some(lsp_types::Range {
                        start: lsp_types::Position::new(3, 0),
                        end: lsp_types::Position::new(3, 0),
                    }),
                    range_length: None,
                },
            ],
        })
        .await;

    // Assert

    let sync = service.inner().read_sync().await;
    let workspaces = sync.workspaces();
    let workspace = workspaces.iter().exactly_one().unwrap();
    let document = workspace
        .internal_documents()
        .exactly_one()
        .unwrap_or_else(|_| panic!("Multiple documents"));

    assert_eq!(
        document.rope().to_string(),
        indoc! { r#"
            Prefix: foo: <http://example.com/foo>
            Ontology: <http://example.com/othername> <http://example.com/ontology/321>
            #Prefix: bar: <http://example.com/bar>
            #Ontology: <http://example.com/ontology> <http://example.com/ontology/123>
                Class: SomeClass
                    Annotations: rdfs:label "Some Class annotation"
        "#}
    );

    assert_eq!(
        document.ontology_iri(),
        Some("http://example.com/othername".to_iri_unchecked())
    );
    assert_eq!(
        document.version_iri(),
        Some("http://example.com/ontology/321".to_iri_unchecked())
    );
}

#[test(tokio::test)]
async fn backend_did_change_with_large_syntax_change_should_update_imports() {
    setup();
    // Arrange
    let service = arrange_backend(None, vec![]).await;
    let dir = TempDir::new("owl-ms-test").unwrap();
    let ontology_url = Url::from_file_path(dir.path().join("file.omn")).unwrap();

    let ontology = indoc! { r#"
        Ontology: <http://example.com/ontology> <http://example.com/ontology/123>
            Import: <http://example.com/some-other-ontology>
            Class: SomeClass
                Annotations: rdfs:label "Some Class annotation"
    "#};

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: ontology_url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Act

    service
        .inner()
        .did_change(DidChangeTextDocumentParams {
            text_document: VersionedTextDocumentIdentifier {
                uri: ontology_url.clone(),
                version: 1,
            },
            content_changes: vec![TextDocumentContentChangeEvent {
                text: "#".into(),
                range: Some(lsp_types::Range {
                    start: lsp_types::Position::new(1, 0),
                    end: lsp_types::Position::new(1, 0),
                }),
                range_length: None,
            }],
        })
        .await;

    // Assert

    let sync = service.inner().read_sync().await;
    let workspaces = sync.workspaces();
    let workspace = workspaces.iter().exactly_one().unwrap();
    let document = workspace
        .internal_documents()
        .exactly_one()
        .unwrap_or_else(|_| panic!("Multiple documents"));

    assert_eq!(
        document.rope().to_string(),
        indoc! { r#"
            Ontology: <http://example.com/ontology> <http://example.com/ontology/123>
            #    Import: <http://example.com/some-other-ontology>
                Class: SomeClass
                    Annotations: rdfs:label "Some Class annotation"
        "#}
    );

    let imports = document
        .directly_imports()
        .iter()
        .map(|url| url.to_string())
        .collect_vec();

    assert_eq!(imports, Vec::<String>::new());
}

#[test(tokio::test)]
async fn backend_did_change_with_large_syntax_change_should_update_imports_2() {
    setup();
    // Arrange
    let service = arrange_backend(None, vec![]).await;
    let dir = TempDir::new("owl-ms-test").unwrap();
    let ontology_url = Url::from_file_path(dir.path().join("file.omn")).unwrap();

    let ontology = indoc! { r#"
        Ontology: <http://example.com/ontology> <http://example.com/ontology/123>
        #    Import: <http://example.com/some-other-ontology>

        #    Import: <http://example.com/some-other-ontology>
            Import: <http://example.com/A>
        #    Import: <http://example.com/B>
        #    Import: <http://example.com/some-other-ontology>

            Class: SomeClass
                Annotations: rdfs:label "Some Class annotation"
    "#};

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: ontology_url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Act

    service
        .inner()
        .did_change(DidChangeTextDocumentParams {
            text_document: VersionedTextDocumentIdentifier {
                uri: ontology_url.clone(),
                version: 1,
            },
            content_changes: vec![
                TextDocumentContentChangeEvent {
                    text: "".into(),
                    range: Some(lsp_types::Range {
                        start: lsp_types::Position::new(1, 0),
                        end: lsp_types::Position::new(1, 1),
                    }),
                    range_length: None,
                },
                TextDocumentContentChangeEvent {
                    text: "#".into(),
                    range: Some(lsp_types::Range {
                        start: lsp_types::Position::new(4, 0),
                        end: lsp_types::Position::new(4, 0),
                    }),
                    range_length: None,
                },
                TextDocumentContentChangeEvent {
                    text: "".into(),
                    range: Some(lsp_types::Range {
                        start: lsp_types::Position::new(5, 0),
                        end: lsp_types::Position::new(5, 1),
                    }),
                    range_length: None,
                },
            ],
        })
        .await;

    // Assert

    let sync = service.inner().read_sync().await;
    let workspaces = sync.workspaces();
    let workspace = workspaces.iter().exactly_one().unwrap();
    let document = workspace
        .internal_documents()
        .exactly_one()
        .unwrap_or_else(|_| panic!("Multiple documents"));

    assert_eq!(
        document.rope().to_string(),
        indoc! { r#"
            Ontology: <http://example.com/ontology> <http://example.com/ontology/123>
                Import: <http://example.com/some-other-ontology>

            #    Import: <http://example.com/some-other-ontology>
            #    Import: <http://example.com/A>
                Import: <http://example.com/B>
            #    Import: <http://example.com/some-other-ontology>

                Class: SomeClass
                    Annotations: rdfs:label "Some Class annotation"
        "#}
    );

    let imports = document
        .directly_imports()
        .iter()
        .map(|url| url.to_string())
        .collect_vec();

    assert_eq!(
        imports,
        vec![
            "http://example.com/some-other-ontology",
            "http://example.com/B"
        ]
    );
}

#[test(tokio::test)]
async fn backend_did_change_with_large_syntax_change_should_update_prefixes() {
    setup();
    // Arrange
    let service = arrange_backend(None, vec![]).await;
    let dir = TempDir::new("owl-ms-test").unwrap();
    let ontology_url = Url::from_file_path(dir.path().join("file.omn")).unwrap();

    let ontology = indoc! { r#"
        # -----------
        #    Prefix: c: <http://example.com/some-other-ontology>

        #    Prefix: d: <http://example.com/some-other-ontology>
            Prefix: a: <http://example.com/A>
        #    Prefix: b: <http://example.com/B>
        #    Prefix: e: <http://example.com/some-other-ontology>

        Ontology: <http://example.com/ontology> <http://example.com/ontology/123>
            Class: SomeClass
                Annotations: rdfs:label "Some Class annotation"
    "#};

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: ontology_url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Act

    service
        .inner()
        .did_change(DidChangeTextDocumentParams {
            text_document: VersionedTextDocumentIdentifier {
                uri: ontology_url.clone(),
                version: 1,
            },
            content_changes: vec![
                TextDocumentContentChangeEvent {
                    text: "".into(),
                    range: Some(lsp_types::Range {
                        start: lsp_types::Position::new(1, 0),
                        end: lsp_types::Position::new(1, 1),
                    }),
                    range_length: None,
                },
                TextDocumentContentChangeEvent {
                    text: "#".into(),
                    range: Some(lsp_types::Range {
                        start: lsp_types::Position::new(4, 0),
                        end: lsp_types::Position::new(4, 0),
                    }),
                    range_length: None,
                },
                TextDocumentContentChangeEvent {
                    text: "".into(),
                    range: Some(lsp_types::Range {
                        start: lsp_types::Position::new(5, 0),
                        end: lsp_types::Position::new(5, 1),
                    }),
                    range_length: None,
                },
            ],
        })
        .await;

    // Assert

    let sync = service.inner().read_sync().await;
    let workspaces = sync.workspaces();
    let workspace = workspaces.iter().exactly_one().unwrap();
    let document = workspace
        .internal_documents()
        .exactly_one()
        .unwrap_or_else(|_| panic!("Multiple documents"));

    assert_eq!(
        document.rope().to_string(),
        indoc! { r#"
            # -----------
                Prefix: c: <http://example.com/some-other-ontology>

            #    Prefix: d: <http://example.com/some-other-ontology>
            #    Prefix: a: <http://example.com/A>
                Prefix: b: <http://example.com/B>
            #    Prefix: e: <http://example.com/some-other-ontology>

            Ontology: <http://example.com/ontology> <http://example.com/ontology/123>
                Class: SomeClass
                    Annotations: rdfs:label "Some Class annotation"
        "#}
    );

    let prefixes = document.prefixes().into_iter().sorted().collect_vec();

    assert_eq!(
        prefixes,
        vec![
            ("b".to_string(), "http://example.com/B".to_string()),
            (
                "c".to_string(),
                "http://example.com/some-other-ontology".to_string()
            ),
        ]
    );
}

/// bug #168 wront diagnostics
#[test(tokio::test)]
async fn backend_did_change_with_some_should_prune_diagnostics() {
    setup();
    // Arrange
    let service = arrange_backend(None, vec![]).await;
    let dir = TempDir::new("owl-ms-test").unwrap();
    let ontology_url = Url::from_file_path(dir.path().join("file.omn")).unwrap();

    let ontology = indoc! { r#"
        Ontology: Dev

            Class: Janek
                SubClassOf: Person, Developer

            Class: Person

            Class: Developer
                SubClassOf: Person some X #
    "#};

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: ontology_url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Act

    service
        .inner()
        .did_change(DidChangeTextDocumentParams {
            text_document: VersionedTextDocumentIdentifier {
                uri: ontology_url.clone(),
                version: 1,
            },
            content_changes: vec![TextDocumentContentChangeEvent {
                text: "".into(),
                range: Some(lsp_types::Range {
                    // Deletes the X
                    start: lsp_types::Position::new(8, 32),
                    end: lsp_types::Position::new(8, 33),
                }),
                range_length: None,
            }],
        })
        .await;

    // Assert

    let sync = service.inner().read_sync().await;
    let workspaces = sync.workspaces();
    let workspace = workspaces.iter().exactly_one().unwrap();
    let document = workspace
        .internal_documents()
        .exactly_one()
        .unwrap_or_else(|_| panic!("Multiple documents"));

    assert_eq!(
        document.rope().to_string(),
        indoc! { r#"
        Ontology: Dev

            Class: Janek
                SubClassOf: Person, Developer

            Class: Person

            Class: Developer
                SubClassOf: Person some  #
        "#} //                         ^^
            // This has trailing whitespace
    );

    let diagnostics = ws_diagnostics(document, workspace);

    assert!(!diagnostics.iter().any(|d| d.label().contains('X')));
}

#[test(tokio::test)]
async fn backend_diagnostics_with_syntax_error_should_report_nice_message() {
    setup();
    // Arrange
    let service = arrange_backend(None, vec![]).await;
    let dir = TempDir::new("owl-ms-test").unwrap();
    let ontology_url = Url::from_file_path(dir.path().join("file.omn")).unwrap();

    let ontology = indoc! { r#"
        Ontology: Dev

            Class: Janek
                SubClassOf: Person Developer
        #           Syntax Error  ^
            Class: Developer
    "#};

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: ontology_url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Act
    let sync = service.inner().read_sync().await;
    let workspaces = sync.workspaces();
    let workspace = workspaces.iter().exactly_one().unwrap();
    let document = workspace
        .internal_documents()
        .exactly_one()
        .unwrap_or_else(|_| panic!("Multiple documents"));

    // Assert
    let diagnostics = ws_diagnostics(document, workspace);
    info!("{:#?}", diagnostics);
    assert!(diagnostics
        .iter()
        .filter(|d| d.label().contains("Some")
            && d.label().contains("Value")
            && d.label().contains("Self"))
        .exactly_one()
        .is_ok());
}

#[test(tokio::test)]
async fn backend_diagnostics_with_deprecated_entity_should_return_diagnostic() {
    setup();
    // Arrange
    let service = arrange_backend(None, vec![]).await;
    let dir = TempDir::new("owl-ms-test").unwrap();
    let ontology_url = Url::from_file_path(dir.path().join("file.omn")).unwrap();

    let ontology = indoc! { r#"
        Prefix: : <http://dev.dev/dev#> Prefix: owl: <http://www.w3.org/2002/07/owl#>
        Ontology: Dev

            Class: Janek
                SubClassOf: Developer
            Class: Developer
                Annotations: owl:deprecated "true"

        AnnotationProperty: owl:deprecated
    "#};

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: ontology_url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Act
    let sync = service.inner().read_sync().await;
    let workspaces = sync.workspaces();
    let workspace = workspaces.iter().exactly_one().unwrap();
    let document = workspace
        .internal_documents()
        .exactly_one()
        .unwrap_or_else(|_| panic!("Multiple documents"));

    // Assert
    let diagnostics = ws_diagnostics(document, workspace);
    info!("{:#?}", diagnostics);
    for d in diagnostics {
        match &d.kind {
            DiagnosticKind::Deprecated(iri) => {
                assert_eq!(iri.as_str(), "http://dev.dev/dev#Developer")
            }
            k => panic!("Kind was {k:?}"),
        };
    }
}

#[test(tokio::test)]
async fn backend_completion_with_deprecated_entity_should_show_in_completions() {
    setup();
    // Arrange
    let service = arrange_backend(None, vec![]).await;
    let dir = TempDir::new("owl-ms-test").unwrap();
    let ontology_url = Url::from_file_path(dir.path().join("file.omn")).unwrap();

    let ontology = indoc! { r#"
        Prefix: owl: <http://www.w3.org/2002/07/owl#>
        Ontology: Dev

            Class: Janek
                SubClassOf: Dev
        #                      ^
        #             Place cursor here

            Class: Developer
                Annotations: owl:deprecated "true"

        AnnotationProperty: owl:deprecated
    "#};

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: ontology_url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Act
    let completions = service
        .inner()
        .completion(CompletionParams {
            text_document_position: TextDocumentPositionParams {
                text_document: TextDocumentIdentifier {
                    uri: ontology_url.clone(),
                },
                position: lsp_types::Position {
                    line: 4,
                    character: 23,
                },
            },
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
            partial_result_params: PartialResultParams {
                partial_result_token: None,
            },
            context: None,
        })
        .await;

    // Assert
    let completions = completions.unwrap().unwrap();
    match completions {
        CompletionResponse::Array(completion_items) => {
            info!("{:?}", completion_items);
            assert!(completion_items.iter().any(|i| i.deprecated == Some(true)
                && i.tags
                    .as_ref()
                    .unwrap()
                    .iter()
                    .any(|t| t == &CompletionItemTag::DEPRECATED)));
        }
        CompletionResponse::List(_completion_list) => todo!(),
    }
}

#[test(tokio::test)]
async fn backend_diagnostics_with_undefined_prefix_should_report() {
    setup();
    // Arrange
    let service = arrange_backend(None, vec![]).await;
    let dir = TempDir::new("owl-ms-test").unwrap();
    let ontology_url = Url::from_file_path(dir.path().join("file.omn")).unwrap();

    let ontology = indoc! { r#"
        # Missing default prefix
        Ontology: Dev

            Class: Janek
                SubClassOf: und:Developer
            #               ^^^
            #             Not defined
                SubClassOf: :Person
            #               ^
            #            Default prefix (also not defined but other diagnostic)

            Class: Person
    "#};

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: ontology_url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Act
    let sync = service.inner().read_sync().await;
    let workspaces = sync.workspaces();
    let workspace = workspaces.iter().exactly_one().unwrap();
    let document = workspace
        .internal_documents()
        .exactly_one()
        .unwrap_or_else(|_| panic!("Multiple documents"));

    // Assert
    let diagnostics = ws_diagnostics(document, workspace);
    info!("{}", diagnostics.iter().map(|d| d.label()).join(", "));
    assert!(diagnostics
        .iter()
        .filter(|d| d.label().contains("Prefix") && d.label().contains("is not defined"))
        .all(|d| d.label().contains("und")));
}

#[test(tokio::test)]
async fn backend_diagnostics_with_undefined_default_prefix_should_report() {
    setup();
    // Arrange
    let service = arrange_backend(None, vec![]).await;
    let dir = TempDir::new("owl-ms-test").unwrap();
    let ontology_url = Url::from_file_path(dir.path().join("file.omn")).unwrap();

    let ontology = indoc! { r#"
        # Missing default prefix
        Ontology: Dev
            Class: Janek
    "#};

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: ontology_url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Act
    let sync = service.inner().read_sync().await;
    let workspaces = sync.workspaces();
    let workspace = workspaces.iter().exactly_one().unwrap();
    let document = workspace
        .internal_documents()
        .exactly_one()
        .unwrap_or_else(|_| panic!("Multiple documents"));

    // Assert
    let diagnostics = ws_diagnostics(document, workspace);
    info!(
        "Diagnostics: {}",
        diagnostics.iter().map(|d| d.label()).join(", ")
    );
    assert!(diagnostics
        .iter()
        .exactly_one()
        .unwrap()
        .label()
        .contains("The default prefix (:) is not defined"));
}

#[test(tokio::test)]
async fn backend_symbol_with_deprecated_entity_should_show_in_symbols() {
    setup();
    // Arrange
    let service = arrange_backend(None, vec![]).await;
    let dir = TempDir::new("owl-ms-test").unwrap();
    let ontology_url = Url::from_file_path(dir.path().join("file.omn")).unwrap();

    let ontology = indoc! { r#"
        Prefix: owl: <http://www.w3.org/2002/07/owl#>
        Ontology: Dev

            Class: Janek
                SubClassOf: Developer

            Class: Developer
                Annotations: owl:deprecated "true"

        AnnotationProperty: owl:deprecated
    "#};

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: ontology_url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Act
    let symbols = service
        .inner()
        .symbol(WorkspaceSymbolParams {
            partial_result_params: PartialResultParams {
                partial_result_token: None,
            },
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
            query: "Dev".into(),
        })
        .await;

    // Assert
    let symbols = symbols.unwrap().unwrap();

    assert!(symbols.iter().filter(|s| s.name == "Developer").all(
        #[allow(deprecated)]
        |s| s
            .tags
            .as_ref()
            .unwrap()
            .iter()
            .any(|t| t == &SymbolTag::DEPRECATED)
            && s.deprecated == Some(true)
    ));
}

#[test(tokio::test)]
async fn backend_document_symbol_with_deprecated_entity_should_show_in_document_symbols() {
    setup();
    // Arrange
    let service = arrange_backend(None, vec![]).await;
    let dir = TempDir::new("owl-ms-test").unwrap();
    let ontology_url = Url::from_file_path(dir.path().join("file.omn")).unwrap();

    let ontology = indoc! { r#"
        Prefix: owl: <http://www.w3.org/2002/07/owl#>
        Ontology: Dev

            Class: Janek
                SubClassOf: Developer

            Class: Developer
                Annotations: owl:deprecated "true"

        AnnotationProperty: owl:deprecated
    "#};

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: ontology_url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Act
    let symbols = service
        .inner()
        .document_symbol(DocumentSymbolParams {
            text_document: TextDocumentIdentifier {
                uri: ontology_url.clone(),
            },
            partial_result_params: PartialResultParams {
                partial_result_token: None,
            },
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
        })
        .await;

    // Assert
    let symbols = symbols.unwrap().unwrap();
    match symbols {
        DocumentSymbolResponse::Flat(symbol_informations) => {
            assert!(symbol_informations
                .iter()
                .filter(|s| s.name == "Developer")
                .all(
                    #[allow(deprecated)]
                    |s| s
                        .tags
                        .as_ref()
                        .unwrap()
                        .iter()
                        .any(|t| t == &SymbolTag::DEPRECATED)
                        && s.deprecated == Some(true)
                ));
        }
        DocumentSymbolResponse::Nested(_document_symbols) => todo!(),
    }
}

#[test(tokio::test)]
async fn backend_symbol_with_file_protocol_import_should_work() {
    setup();
    // Arrange
    let dir = arrange_workspace_folders(|dir| {
        let other_path = dir.join("other.omn");
        let other2_path = dir.join("other-2.omn");
        vec![
            WorkspaceMember::OmnFile {
                name: "main.omn".into(),
                content: format!(
                    indoc! { r#"
                        Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>

                        Ontology: <http://a.b/multi-file>

                        Import: <file://{}>

                        Class: class-in-first-file
                            Annotations: rdfs:label "This class is in the first file"

                            SubClassOf: class-in-other-file, class-in-other-2-file
                "#},
                    other_path.to_str().unwrap()
                ),
            },
            WorkspaceMember::OmnFile {
                name: "other.omn".into(),
                content: format!(
                    indoc! { r#"
                    Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>

                    Ontology: <http://a.b/multi-file/other>

                    Import: <file://{}>

                    Class: class-in-other-file
                        Annotations: rdfs:label "This class is in the other file"
                        SubClassOf: class-in-other-2-file
                "#},
                    other2_path.to_str().unwrap()
                ),
            },
            WorkspaceMember::OmnFile {
                name: "other-2.omn".into(),
                content: r#"
                    Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>

                    Ontology: <http://a.b/multi-file/other>

                    Class: class-in-other-2-file
                        Annotations: rdfs:label "This class is in the other 2 file"
                "#
                .to_string(),
            },
        ]
    });

    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(dir.path()).unwrap(),
            name: "test wosrkpace".into(),
        }),
        vec![],
    )
    .await;

    let ontology_path = dir.path().join("main.omn");
    let ontology_url = Url::from_file_path(&ontology_path).unwrap();

    info!("{}", ontology_path.display());
    let ontology = std::fs::read_to_string(ontology_path).unwrap();

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: ontology_url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Act
    let symbols = service
        .inner()
        .symbol(WorkspaceSymbolParams {
            query: "".into(),
            partial_result_params: PartialResultParams {
                partial_result_token: None,
            },
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
        })
        .await;

    // Assert
    let symbols = symbols.unwrap().unwrap();
    info!("{:?}", symbols);
    symbols.iter().any(|s| s.name == "class-in-other-file");
    symbols.iter().any(|s| s.name == "class-in-other-2-file");
}

#[test(tokio::test)]
async fn backend_goto_definition_with_file_protocol_import_should_work() {
    setup();
    // Arrange
    let dir = arrange_workspace_folders(|dir| {
        let other_path = dir.join("other.omn");
        let other2_path = dir.join("other-2.omn");
        vec![
            WorkspaceMember::OmnFile {
                name: "main.omn".into(),
                content: format!(
                    indoc! { r#"
                        Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>

                        Ontology: <http://a.b/multi-file>

                        Import: <{}>

                        Class: class-in-first-file
                            Annotations: rdfs:label "This class is in the first file"

                            SubClassOf: class-in-other-file, class-in-other-2-file
                "#},
                    Url::from_file_path(other_path).unwrap()
                ),
            },
            WorkspaceMember::OmnFile {
                name: "other.omn".into(),
                content: format!(
                    indoc! { r#"
                    Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>

                    Ontology: <http://a.b/multi-file/other>

                    Import: <{}>

                    Class: class-in-other-file
                        Annotations: rdfs:label "This class is in the other file"
                        SubClassOf: class-in-other-2-file
                "#},
                    Url::from_file_path(other2_path).unwrap()
                ),
            },
            WorkspaceMember::OmnFile {
                name: "other-2.omn".into(),
                content: r#"
                    Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>

                    Ontology: <http://a.b/multi-file/other>

                    Class: class-in-other-2-file
                        Annotations: rdfs:label "This class is in the other 2 file"
                "#
                .to_string(),
            },
        ]
    });

    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(dir.path()).unwrap(),
            name: "test wosrkpace".into(),
        }),
        vec![],
    )
    .await;

    let ontology_path = dir.path().join("main.omn");
    let ontology_url = Url::from_file_path(&ontology_path).unwrap();

    info!("{}", ontology_path.display());
    let ontology = std::fs::read_to_string(&ontology_path).unwrap();

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: ontology_url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: ontology.to_string(),
            },
        })
        .await;

    // Act
    let res = service
        .inner()
        .goto_definition(GotoDefinitionParams {
            text_document_position_params: TextDocumentPositionParams {
                text_document: TextDocumentIdentifier {
                    uri: ontology_url.clone(),
                },
                position: lsp_types::Position {
                    line: 4,
                    character: 10,
                },
            },
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
            partial_result_params: PartialResultParams {
                partial_result_token: None,
            },
        })
        .await;

    // Assert
    let goto_def_res = res.unwrap().unwrap();

    info!("{:#?}", goto_def_res);
    match goto_def_res {
        GotoDefinitionResponse::Scalar(location) => {
            let other_uri =
                Url::from_file_path(ontology_path.parent().unwrap().join("other.omn")).unwrap();
            assert_eq!(location.uri, other_uri);
        }
        GotoDefinitionResponse::Array(_locations) => todo!(),
        GotoDefinitionResponse::Link(_location_links) => todo!(),
    }
}

#[test(tokio::test(flavor = "multi_thread"))]
async fn backend_execute_command_shorten_iris_should_shorten_iris() {
    setup();
    let ontology = indoc! {"
        Prefix: new-prefix: <http://example.org/other#>
        Prefix: : <http://example.org/main#>
        Ontology: <http://example.org/main>
            Class: <http://example.org/other#Developer>
            Class: B
                SubClassOf: <http://example.org/other#Developer>
            Class: C
                SubClassOf: <http://example.org/other#Developer>
            Class: D
                SubClassOf: <http://example.org/other#Developer>
            Class: E
                SubClassOf: <http://example.org/other#Person>
            Class: F
                SubClassOf: <http://example.org/other-2#Janek>

        Class: <http://example.org/other#Person>

        Class: <http://example.org/other-2#Janek>
    "};
    let new_ontology = indoc! {"
        Prefix: new-prefix: <http://example.org/other#>
        Prefix: : <http://example.org/main#>
        Ontology: <http://example.org/main>
            Class: new-prefix:Developer
            Class: B
                SubClassOf: new-prefix:Developer
            Class: C
                SubClassOf: new-prefix:Developer
            Class: D
                SubClassOf: new-prefix:Developer
            Class: E
                SubClassOf: new-prefix:Person
            Class: F
                SubClassOf: <http://example.org/other-2#Janek>

        Class: new-prefix:Person

        Class: <http://example.org/other-2#Janek>
    "};

    backend_command_helper(ontology, new_ontology, "shorten-iris").await;
}

async fn backend_command_helper(old_ontology: &str, new_ontology: &str, command: &str) {
    // Arrange
    let (service, cs) = arrange_backend_with_client(
        None,
        vec![("https://example.com/ontology", "dummy")],
        Value::Null,
    )
    .await;

    // Because the client needs to handle stuff async we use a channel here
    // and with that we call test if workspace commands change the doc
    // correctly!
    let (tx, mut rx) = tokio::sync::mpsc::channel(1024);
    tokio::spawn(async move {
        let (request_stream, response_sink) = &mut cs.split();
        while let Some(x) = request_stream.next().await {
            let (method, id, params) = x.into_parts();
            info!("client: {method} {id:?} {params:?}");
            // panic!();
            match &method[..] {
                "workspace/inlayHint/refresh" => {
                    response_sink
                        .send(Response::from_ok(id.unwrap(), json!(null)))
                        .await
                        .unwrap();
                }
                "textDocument/publishDiagnostics" => {
                    // Do nothing for now
                }
                "workspace/applyEdit" => {
                    let params =
                        serde_json::from_value::<ApplyWorkspaceEditParams>(params.unwrap())
                            .unwrap();

                    info!("Sending {params:#?}");
                    tx.send(params).await.unwrap();

                    response_sink
                        .send(Response::from_ok(
                            id.unwrap(),
                            serde_json::to_value(ApplyWorkspaceEditResponse {
                                applied: true,
                                failure_reason: None,
                                failed_change: None,
                            })
                            .unwrap(),
                        ))
                        .await
                        .unwrap();
                }

                x => todo!("method not implemtented {x}"),
            }
        }
    });

    let dir = TempDir::new("owl-ms-test").unwrap();
    let url = Url::from_file_path(dir.path().join("foo.omn")).unwrap();

    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: old_ontology.to_string(),
            },
        })
        .await;

    // Act

    // This triggers a "workspace/applyEdit" notification
    let result = service
        .inner()
        .execute_command(ExecuteCommandParams {
            command: command.into(),
            arguments: vec![],
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
        })
        .await;

    // // Assert
    assert_empty_diagnostics(&service).await;
    let _ = result.unwrap();

    info!("Waiting for params...");
    let params = rx.recv().await.unwrap();
    apply_text_edits(params.edit.changes.unwrap(), &service).await;

    let sync = service.inner().read_sync().await;
    let workspaces = sync.workspaces();
    let workspace = workspaces.iter().exactly_one().unwrap();
    let doc = workspace
        .get_internal_document(&url.to_file_path().unwrap())
        .unwrap();
    let doc_content = doc.rope().to_string();

    assert_eq!(doc_content, new_ontology);
}

#[test(tokio::test)]
async fn backend_did_open_with_international_import_should_work() {
    setup();
    // Arrange
    let tmp_dir = arrange_workspace_folders(|dir| {
        vec![
            WorkspaceMember::CatalogFile(
                Catalog::new(dir.join("catalog-v001.xml").to_str().unwrap()).with_uri(
                    Url::parse("http://example.org/ä").unwrap().as_ref(),
                    "other.omn",
                ),
            ),
            WorkspaceMember::OmnFile {
                name: "other.omn".into(),
                content: indoc! {r#"
                    Prefix: : <http://example.org/ontology#>
                    Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>
                    Ontology: <http://example.org/ontology>
                        Class: ClassInOther
                            Annotations:
                                rdfs:label "Class in Other"
                        AnnotationProperty: rdfs:label
                    
                "#}
                .into(),
            },
        ]
    });

    let service = arrange_backend(
        Some(WorkspaceFolder {
            uri: Url::from_directory_path(tmp_dir.path()).unwrap(),
            name: "test wosrkpace".into(),
        }),
        vec![],
    )
    .await;

    let url = Url::from_file_path(tmp_dir.path().join("main.omn")).unwrap();

    // Act
    service
        .inner()
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: url.clone(),
                language_id: "manchester".to_string(),
                version: 0,
                text: indoc! {r#"
                    Prefix: : <http://example.org/ontology#>
                    Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>
                    Ontology: <http://example.org/ontology>
                        Import: <http://example.org/ä>
                        Class: ClassInMain
                            Annotations:
                                rdfs:label "Class in Main"
                            SubClassOf: ClassInOther
                        AnnotationProperty: rdfs:label
                "#}
                .to_string(),
            },
        })
        .await;

    // Assert
    let hover_result = service
        .inner()
        .hover(HoverParams {
            text_document_position_params: TextDocumentPositionParams {
                text_document: TextDocumentIdentifier { uri: url.clone() },
                position: lsp_types::Position::new(7, 25), // ClassInOther
            },
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
        })
        .await
        .unwrap();

    assert_empty_diagnostics(&service).await;

    let hover_result = hover_result.unwrap();

    let contents = match hover_result.contents {
        HoverContents::Scalar(MarkedString::String(str)) => str,
        _ => panic!("Did not think of that"),
    };
    // info!("{:#?}", service.inner().workspaces.read());
    info!("contents={contents}");
    assert!(!contents.contains("**ClassInOther**"));
    assert!(contents.contains("Class in Other"));

    let sync = service.inner().read_sync().await;
    let (doc_main, _) = sync.get_internal_document(&url).unwrap();
    assert!(doc_main
        .directly_imports()
        .contains(&&"http://example.org/ä".to_iri_unchecked()));
}

#[test(tokio::test)]
async fn backend_folding_range_should_create_document() {
    setup();
    // Arrange
    let (_tmp, service, url) = arrange_single_file_backend(indoc! { r#"
        Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>
        Prefix: : <http://small/ontology#>

        Ontology: <http://small/ontology>

        AnnotationProperty: rdfs:label


        Datatype: bool
            Annotations: rdfs:label "Wahrheitswert"@de

        Class: ClassA

        Class: ClassB
            SubClassOf: ClassA

        AnnotationProperty: AnnotationPropertyC

        DataProperty: DataPropertyD

        ObjectProperty: ObjectPropertyE

        Individual: IndividualF


        DisjointClasses: ClassA,ClassA

        DisjointProperties: AnnotationPropertyC, AnnotationPropertyC

        DifferentIndividuals: IndividualF,IndividualF
        "# })
    .await;

    // Act
    let result = service
        .inner()
        .folding_range(FoldingRangeParams {
            text_document: TextDocumentIdentifier { uri: url.clone() },
            work_done_progress_params: WorkDoneProgressParams {
                work_done_token: None,
            },
            partial_result_params: PartialResultParams {
                partial_result_token: None,
            },
        })
        .await;

    // Assert
    assert_empty_diagnostics(&service).await;
    let folding_ranges = result.unwrap().unwrap();
    assert_eq!(
        folding_ranges,
        vec![
            FoldingRange {
                start_line: 3,
                end_line: 29,
                ..FoldingRange::default()
            },
            FoldingRange {
                start_line: 5,
                end_line: 5,
                ..FoldingRange::default()
            },
            FoldingRange {
                start_line: 8,
                end_line: 9,
                ..FoldingRange::default()
            },
            FoldingRange {
                start_line: 11,
                end_line: 11,
                ..FoldingRange::default()
            },
            FoldingRange {
                start_line: 13,
                end_line: 14,
                ..FoldingRange::default()
            },
            FoldingRange {
                start_line: 16,
                end_line: 16,
                ..FoldingRange::default()
            },
            FoldingRange {
                start_line: 18,
                end_line: 18,
                ..FoldingRange::default()
            },
            FoldingRange {
                start_line: 20,
                end_line: 20,
                ..FoldingRange::default()
            },
            FoldingRange {
                start_line: 22,
                end_line: 22,
                ..FoldingRange::default()
            },
            FoldingRange {
                start_line: 25,
                end_line: 25,
                ..FoldingRange::default()
            },
            FoldingRange {
                start_line: 27,
                end_line: 27,
                ..FoldingRange::default()
            },
            FoldingRange {
                start_line: 29,
                end_line: 29,
                ..FoldingRange::default()
            },
        ]
    );
}

/////////////////////////
// Fuzz / property-based tests
/////////////////////////

mod fuzz {
    use crate::{
        workspace::{diagnostics as ws_diagnostics, FrameInfo, OntologyDocument},
        Backend,
    };

    use super::{
        arrange_backend, lsp_types, setup, DidChangeTextDocumentParams, DidOpenTextDocumentParams,
        LanguageServer, TempDir, TextDocumentContentChangeEvent, TextDocumentItem, Url,
        VersionedTextDocumentIdentifier,
    };
    use indoc::indoc;
    use itertools::Itertools;
    use proptest::prelude::*;
    use tower_lsp::LspService;

    /// A simple single-file ontology used as the base for all fuzz cases.
    const ONTOLOGY: &str = indoc!(
        r#"
        Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>
        Prefix: oth: <http://invalis/other/>
        Ontology: <http://example.org/fuzz-test>
            Import: <http://example.com/ontology>

            Class: Foo
                Annotations: rdfs:label "Foo Label"

            Class: Bar
                Annotations: rdfs:label "Bar Label"

            Class: other:Bar
                Annotations: rdfs:label "Other Bar Label"

            Class: <http://example.org/full/bar>
                Annotations: rdfs:label "Full Bar Label"

            Datatype: D
                Annotations: rdfs:label "D"

            SomeSyntaxError
        "#
    );

    /// Returns the (end_line, end_col) position that a `text` insertion at
    /// (start_line, start_col) occupies in the post-edit document.
    fn compute_end_after_insert(start_line: u32, start_col: u32, text: &str) -> (u32, u32) {
        let parts: Vec<&str> = text.split('\n').collect();
        if parts.len() == 1 {
            (start_line, start_col + text.len() as u32)
        } else {
            let end_line = start_line + (parts.len() - 1) as u32;
            let end_col = parts.last().unwrap().len() as u32;
            (end_line, end_col)
        }
    }

    /// Generates either random printable text or a complete frame, or comment.
    fn insert_text_strategy() -> impl Strategy<Value = String> {
        prop_oneof![
            3 => "[a-zA-Z0-9 \t\n]{0,60}",
            1 => "[p{L}]{0,60}",
            1 => Just("\nClass: FuzzClass\n    Annotations: rdfs:label \"fuzz label\"\n"
                .to_string()),
            1 => Just("\nClass: AnotherFuzzClass\n".to_string()),
            1 => Just("\nDatatype: SomeDatatype\n".to_string()),
            1 => Just("\nAnnotations: rdfs:label \"Fuzzing annotation label\"\n".to_string()),
            1 => Just("\nPrefix: x: <http://invalis/x/>\"\n".to_string()),
            1 => Just("#".to_string()), // Just a comment
        ]
    }

    type DocumentState = String;

    /// We use this "state" to compare if two documents are congruent when the text is eq
    async fn capture_document_state(
        service: &LspService<Backend>,
        ontology_url: &Url,
    ) -> DocumentState {
        let sync = service.inner().read_sync().await;
        let (doc, ws) = sync.get_internal_document(ontology_url).unwrap();
        let initial_rope = doc.rope().to_string();
        let initial_frame_infos = doc
            .frame_infos()
            .iter()
            .map(
                |FrameInfo {
                     iri,
                     annotations,
                     frame_type,
                     definitions,
                 }| {
                    format!(
                        "- Frame Info for `{iri}` of kind `{frame_type}`\n  - Annotations\n{annotations:#?}\n  - Definitions \n{:#?}",
                        definitions.iter().map(|d| d.range).collect_vec()
                    )
                },
            )
            .sorted()
            .join("\n");

        let diagnostics = ws_diagnostics(doc, ws);
        let prefixes = doc.prefixes().into_iter().sorted().collect_vec();
        let ontology_id = (doc.ontology_iri(), doc.version_iri());
        let imports = doc
            .directly_imports()
            .iter()
            .map(|url| url.to_string())
            .sorted()
            .collect_vec();

        let definitions = doc
            .definitions()
            .into_iter()
            .sorted_by_key(|rb| rb.value().iri.clone())
            .collect_vec();
        let references = doc
            .references()
            .into_iter()
            .sorted_by_key(|rb| rb.value())
            .collect_vec();

        // Annotations should be part of the frame infos

        format!("# Internal Document\n{initial_rope}\n\n---\n\n# Frame Infos\n{initial_frame_infos}\n\n# Diagnostics\n{diagnostics:#?}\n\n# Prefixes\n{prefixes:#?}\n\n# Ontology ID\n{ontology_id:#?}\n\n# Imports\n{imports:#?}\n\n# Definitions\n{definitions:#?}\n\n# References\n{references:#?}")
    }

    proptest! {
        #![proptest_config(ProptestConfig::with_cases(200))]

        /// Insert arbitrary text at a random position, then undo the insertion.
        /// The document state (rope content and extracted frame IRIs) must be
        /// identical to the state before the insertion.
        #[test]
        // #[ignore = "active later! to much clutter"]
        fn fuzz_insert_and_undo_preserves_document(
            line in 0u32..8u32,
            col  in 0u32..53u32,
            insert_text in insert_text_strategy(),
        ) {
            let rt = tokio::runtime::Builder::new_current_thread()
                .build()
                .unwrap();

            let (initial_state, final_state) =
                rt.block_on(async {
                    setup();
                    let service = arrange_backend(None, vec![]).await;
                    let dir = TempDir::new("owl-ms-fuzz").unwrap();
                    let ontology_url =
                        Url::from_file_path(dir.path().join("fuzz.omn")).unwrap();

                    // Open the document
                    service
                        .inner()
                        .did_open(DidOpenTextDocumentParams {
                            text_document: TextDocumentItem {
                                uri: ontology_url.clone(),
                                language_id: "manchester".to_string(),
                                version: 0,
                                text: ONTOLOGY.to_string(),
                            },
                        })
                        .await;

                    // Capture initial state
                    let initial_state = capture_document_state(&service, &ontology_url).await;

                    // Clamp (line, col) to the actual document boundaries
                    let lines: Vec<&str> = ONTOLOGY.lines().collect();
                    let line = line.min(lines.len() as u32 - 1);
                    let line_len = lines[line as usize].chars().count() as u32;
                    let col = col.min(line_len);

                    // Apply insert change
                    service
                        .inner()
                        .did_change(DidChangeTextDocumentParams {
                            text_document: VersionedTextDocumentIdentifier {
                                uri: ontology_url.clone(),
                                version: 1,
                            },
                            content_changes: vec![TextDocumentContentChangeEvent {
                                range: Some(lsp_types::Range {
                                    start: lsp_types::Position::new(line, col),
                                    end: lsp_types::Position::new(line, col),
                                }),
                                range_length: None,
                                text: insert_text.clone(),
                            }],
                        })
                        .await;

                    // Compute the range occupied by the inserted text in the
                    // post-edit document, then delete it to undo the change
                    let (end_line, end_col) =
                        compute_end_after_insert(line, col, &insert_text);

                    service
                        .inner()
                        .did_change(DidChangeTextDocumentParams {
                            text_document: VersionedTextDocumentIdentifier {
                                uri: ontology_url.clone(),
                                version: 2,
                            },
                            content_changes: vec![TextDocumentContentChangeEvent {
                                range: Some(lsp_types::Range {
                                    start: lsp_types::Position::new(line, col),
                                    end: lsp_types::Position::new(end_line, end_col),
                                }),
                                range_length: None,
                                text: String::new(),
                            }],
                        })
                        .await;

                    // Capture final state
                    let final_state = capture_document_state(&service, &ontology_url).await;

                    (initial_state, final_state)
                });


            print!("{}", pretty_assertions::StrComparison::new(&initial_state, &final_state));
            print!("{}", initial_state == final_state);
            prop_assert!(
                initial_state == final_state,
                "state mismatch after insert+undo of {:?} at ({}, {})",
                insert_text,
                line,
                col
            );
        }

        /// Insert arbitrary text at a random position, then undo the insertion.
        /// The document state (rope content and extracted frame IRIs) must be
        /// identical to the state before the insertion.
        #[test]
        // #[ignore = "active later! to much clutter"]
        fn fuzz_undo_after_reopen_document(
            line in 0u32..8u32,
            col  in 0u32..53u32,
            insert_text in insert_text_strategy(),
        ) {
            // Clamp (line, col) to the actual document boundaries
            let lines: Vec<&str> = ONTOLOGY.lines().collect();
            let line = line.min(lines.len() as u32 - 1);
            let line_len = lines[line as usize].chars().count() as u32;
            let col = col.min(line_len);

            let rt = tokio::runtime::Builder::new_current_thread()
                .build()
                .unwrap();

            let (initial_state, final_state) =
                rt.block_on(async {
                    setup();
                    let (initial_state, ontology_after_edit, (end_line, end_col)) = {
                        let service = arrange_backend(None, vec![]).await;
                        let dir = TempDir::new("owl-ms-fuzz").unwrap();
                        let ontology_url =
                            Url::from_file_path(dir.path().join("fuzz.omn")).unwrap();

                        // Open the document
                        service
                            .inner()
                            .did_open(DidOpenTextDocumentParams {
                                text_document: TextDocumentItem {
                                    uri: ontology_url.clone(),
                                    language_id: "manchester".to_string(),
                                    version: 0,
                                    text: ONTOLOGY.to_string(),
                                },
                            })
                            .await;

                        // Capture initial state
                        let initial_state = capture_document_state(&service, &ontology_url).await;


                        // Apply insert change
                        service
                            .inner()
                            .did_change(DidChangeTextDocumentParams {
                                text_document: VersionedTextDocumentIdentifier {
                                    uri: ontology_url.clone(),
                                    version: 1,
                                },
                                content_changes: vec![TextDocumentContentChangeEvent {
                                    range: Some(lsp_types::Range {
                                        start: lsp_types::Position::new(line, col),
                                        end: lsp_types::Position::new(line, col),
                                    }),
                                    range_length: None,
                                    text: insert_text.clone(),
                                }],
                            })
                            .await;

                        // Compute the range occupied by the inserted text in the
                        // post-edit document, then delete it to undo the change
                        let (end_line, end_col) =
                            compute_end_after_insert(line, col, &insert_text);

                        let ontology_after_edit = {

                            let sync = service.inner().read_sync().await;
                            let (doc, _) = sync.get_internal_document(&ontology_url).unwrap();
                            doc.rope().to_string()
                        };

                        (initial_state, ontology_after_edit, (end_line, end_col))
                    };


                    let service = arrange_backend(None, vec![]).await;
                    let dir = TempDir::new("owl-ms-fuzz").unwrap();
                    let ontology_url =
                        Url::from_file_path(dir.path().join("fuzz.omn")).unwrap();

                    // Reopen the changed as if it where new document
                    service
                        .inner()
                        .did_open(DidOpenTextDocumentParams {
                            text_document: TextDocumentItem {
                                uri: ontology_url.clone(),
                                language_id: "manchester".to_string(),
                                version: 0,
                                text: ontology_after_edit,
                            },
                        })
                        .await;

                    // Undo after reopen

                    service
                        .inner()
                        .did_change(DidChangeTextDocumentParams {
                            text_document: VersionedTextDocumentIdentifier {
                                uri: ontology_url.clone(),
                                version: 2,
                            },
                            content_changes: vec![TextDocumentContentChangeEvent {
                                range: Some(lsp_types::Range {
                                    start: lsp_types::Position::new(line, col),
                                    end: lsp_types::Position::new(end_line, end_col),
                                }),
                                range_length: None,
                                text: String::new(),
                            }],
                        })
                        .await;

                    // Capture final state
                    let final_state = capture_document_state(&service, &ontology_url).await;

                    (initial_state, final_state)
                });


            print!("{}", pretty_assertions::StrComparison::new(&initial_state, &final_state));

            print!("{}", initial_state == final_state);
            prop_assert!(
                initial_state== final_state,
                "state mismatch after insert+reopen+undo of {:?} at ({}, {})",
                insert_text,
                line,
                col
            );
        }
    }
}
