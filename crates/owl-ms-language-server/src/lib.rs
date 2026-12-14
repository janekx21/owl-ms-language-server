mod catalog;
mod consts;
pub mod debugging;
mod error;
mod functional;
mod iri;
mod manchester;
mod pos;
mod queries;
mod range;
pub mod rope_provider;
mod sync_backend;
#[cfg(test)]
#[allow(clippy::pedantic)]
mod test_helpers;
#[cfg(test)]
#[allow(clippy::pedantic)]
mod tests;
mod turtle;
pub mod web;
mod workspace;

use debugging::timeit;
use error::{Error, ResultExt, ResultIterator};
use itertools::Itertools;
use log::{debug, error, info, warn};
use pos::Position;
use range::Range;
use ropey::Rope;
use serde_json::Value;
use std::collections::{HashMap, HashSet, LinkedList};
use std::path::Path;
use std::sync::{Arc, LazyLock};
use tokio::sync::{OnceCell, RwLock, RwLockReadGuard, RwLockWriteGuard};
use tokio::task::{self, JoinHandle};
use tower_lsp::jsonrpc::Result;
// There are too many LSP types
#[allow(clippy::wildcard_imports)]
use tower_lsp::lsp_types::{self, *};
use tower_lsp::{Client, LanguageServer};
use tree_sitter_c2rust::Language;
use workspace::Workspace;

use crate::consts::{LABEL_IRI, STRING_IRI};
use crate::iri::{Iri, ToIriUnchecked, REUSE_IRI};
use crate::sync_backend::SyncBackend;
use crate::web::HttpClient;
use crate::workspace::{
    cache_used, inlay_hint as document_inlay_hint, publish_lsp_diagnostics,
    reachable_docs_recursive, Document, DocumentReference, FormattingSettings, FrameType,
    Highlights, HoverResult, InternalDocument, IriAtPosition, IriCompletion, KeywordAction, Lang,
    OntologyDocument,
};

// Re-export for benchmarks
pub use crate::workspace::clear_caches;

// Constants

pub static LANGUAGE_OMN: LazyLock<Language> = LazyLock::new(|| tree_sitter_owl_ms::LANGUAGE.into());

// Model

#[derive(Clone)]
pub struct Backend {
    pub client: Client,
    pub http_client: Arc<dyn HttpClient>,
    position_encoding: OnceCell<PositionEncodingKind>,
    options: OnceCell<Options>,
    sync: SyncRef,
}

pub type SyncRef = Arc<RwLock<SyncBackend>>;

impl Backend {
    /// Creates a new [`Backend`] with a Ureq http client and UTF16 encoding.
    /// The workspaces are created empty.
    #[must_use]
    pub fn new(client: Client, http_client: Box<dyn HttpClient>) -> Self {
        Backend {
            client,
            http_client: http_client.into(),
            position_encoding: OnceCell::new(),
            sync: Arc::new(RwLock::new(SyncBackend::default())),
            options: OnceCell::new(),
        }
    }

    /// Take a document with the profided file url and generate diagnostics for it.
    /// Then do the same thing with documents that depend on this one.
    /// # Panics
    /// If an documents path is not convertable into an URL
    pub fn update_diagnostics_for_url_and_dependent(&self, file_url: Url) {
        let mini_backend = self.clone();

        task::spawn(async move {
            let encoding = mini_backend.encoding();
            let sync = mini_backend.sync.read().await;

            // So my error type is not send and terefore we need the conversion to ok()
            #[allow(clippy::match_result_ok)]
            if let Some((document, workspace)) = sync.get_internal_document(&file_url).ok() {
                publish_lsp_diagnostics(document, workspace, encoding, &mini_backend.client).await;

                // Create diagnostics for files that depend on this file
                for other_internal_doc in workspace.internal_documents() {
                    let depends_on_me = other_internal_doc.directly_imports().iter().any(|iri| {
                        workspace.document_by_url(&iri.to_url().unwrap())
                            == Some(DocumentReference::Internal(document))
                    });

                    if depends_on_me {
                        mini_backend.update_diagnostics_for_url_and_dependent(
                            Url::from_file_path(other_internal_doc.path())
                                .expect("Document path should be convertable into file url"),
                        );
                    }
                }
            }
        });
    }

    /// Loads all documents that can be reached by this internal document path
    /// # Panics
    /// When the path is not a file path
    pub fn load_dependencies(&self, path: &Path) -> tokio::task::JoinHandle<()> {
        let mini_backend = self.clone();
        let path = path.to_owned();
        tokio::spawn(async move {
            let mut todo: LinkedList<(_, u32)> = { build_todo_list(&mini_backend, &path).await };

            let mut done = HashSet::<_>::new();

            debug!(
                "Loading dependencies of {} len = {}",
                path.display(),
                todo.len()
            );

            while let Some((iri, depth)) = todo.pop_front() {
                debug!("Indexing {iri} ...");
                if done.contains(&iri) {
                    debug!("URL {iri} was indexed. Skip");
                    continue;
                }
                if depth > 2 {
                    debug!("Depth {depth} exceeded 2 for {iri}. Skip");
                    continue;
                }

                let resolved_doc_or_err = {
                    let sync = mini_backend.sync.read().await;
                    let workspace = sync
                        .get_workspace(
                            &Url::from_file_path(&path)
                                .expect("File path should be convertable to URL"),
                        )
                        .expect("Workspace for document should exist");

                    // TODO well the Error is not Send. That's why we convert to Option
                    if let Some(url) = iri.to_url() {
                        Workspace::resolve_url_to_document(
                            workspace,
                            &url,
                            mini_backend.http_client.clone(),
                        )
                        .await
                    } else {
                        Ok(None)
                    }
                };

                let resolved_doc = match resolved_doc_or_err {
                    Ok(resolved_doc) => resolved_doc,
                    Err(e) => {
                        warn!("Resolving {iri} did not work: {e}");
                        None
                    }
                };

                if let Some(doc) = resolved_doc {
                    match doc {
                        Document::Internal(doc_variant) => {
                            for ele in doc_variant.directly_references_doc() {
                                todo.push_back((ele.clone(), 1));
                            }
                            let file_url = Url::from_file_path(doc_variant.path())
                                .expect("Path should also be a Url");
                            {
                                let mut sync = mini_backend.sync.write().await;
                                let workspace = sync.get_or_insert_workspace_mut(
                                    &Url::from_file_path(&path)
                                        .expect("File path should be convertable to URL"),
                                );
                                workspace.insert_internal_document(doc_variant);
                            }

                            mini_backend.update_diagnostics_for_url_and_dependent(file_url);
                        }
                        Document::External(external_document) => {
                            // TODO maybe remove this?
                            // Lets not do that yet
                            for ele in external_document.reachable_urls() {
                                todo.push_back((ele.clone(), depth + 1));
                            }
                            {
                                let mut sync = mini_backend.sync.write().await;
                                let workspace = sync.get_or_insert_workspace_mut(
                                    &Url::from_file_path(&path)
                                        .expect("File path should be convertable to URL"),
                                );
                                workspace.insert_external_document(external_document);
                            }
                        }
                    }
                } else {
                    // The doc is already resolved
                }

                // Refresh the inline hints, because we got new information now
                refresh_inlay_hints(&mini_backend).await;

                done.insert(iri);
            }

            // Every dependency is loaded
        })
    }

    /// Waits for all background indexing tasks to complete.
    /// Useful for benchmarks to ensure no background work interferes with measurements.
    pub async fn wait_for_indexing(&self) {
        let mut sync = self.write_sync().await;
        let mut all_handles = Vec::<JoinHandle<()>>::new();
        for workspace in sync.workspaces_mut() {
            let handles = std::mem::take(&mut workspace.index_handles);
            all_handles.extend(handles);
        }
        drop(sync);
        for handle in all_handles {
            let _ = handle.await;
        }
    }

    fn server_capabilities(position_encoding_kind: PositionEncodingKind) -> ServerCapabilities {
        ServerCapabilities {
            text_document_sync: Some(TextDocumentSyncCapability::Kind(
                TextDocumentSyncKind::INCREMENTAL,
            )),
            hover_provider: Some(HoverProviderCapability::Simple(true)),
            document_formatting_provider: Some(OneOf::Left(true)),
            position_encoding: Some(position_encoding_kind),
            inlay_hint_provider: Some(OneOf::Left(true)),
            definition_provider: Some(OneOf::Left(true)),
            code_action_provider: Some(CodeActionProviderCapability::Simple(true)),
            completion_provider: Some(CompletionOptions {
                ..Default::default()
            }),
            semantic_tokens_provider: Some(
                SemanticTokensServerCapabilities::SemanticTokensOptions(SemanticTokensOptions {
                    legend: SemanticTokensLegend {
                        token_types: vec![
                            SemanticTokenType::NAMESPACE,
                            SemanticTokenType::TYPE,
                            SemanticTokenType::CLASS,
                            SemanticTokenType::ENUM,
                            SemanticTokenType::INTERFACE,
                            SemanticTokenType::STRUCT,
                            SemanticTokenType::TYPE_PARAMETER,
                            SemanticTokenType::PARAMETER,
                            SemanticTokenType::VARIABLE,
                            SemanticTokenType::PROPERTY,
                            SemanticTokenType::ENUM_MEMBER,
                            SemanticTokenType::EVENT,
                            SemanticTokenType::FUNCTION,
                            SemanticTokenType::METHOD,
                            SemanticTokenType::MACRO,
                            SemanticTokenType::KEYWORD,
                            SemanticTokenType::MODIFIER,
                            SemanticTokenType::COMMENT,
                            SemanticTokenType::STRING,
                            SemanticTokenType::NUMBER,
                            SemanticTokenType::REGEXP,
                            SemanticTokenType::OPERATOR,
                            SemanticTokenType::DECORATOR,
                        ],
                        token_modifiers: vec![],
                    },
                    full: Some(SemanticTokensFullOptions::Bool(true)),
                    range: Some(true),
                    ..Default::default()
                }),
            ),
            document_symbol_provider: Some(OneOf::Left(true)),
            workspace_symbol_provider: Some(OneOf::Right(WorkspaceSymbolOptions {
                work_done_progress_options: WorkDoneProgressOptions {
                    work_done_progress: Some(false),
                },
                resolve_provider: Some(false),
            })),
            references_provider: Some(OneOf::Left(true)),
            rename_provider: Some(OneOf::Right(RenameOptions {
                prepare_provider: Some(true),
                work_done_progress_options: WorkDoneProgressOptions {
                    work_done_progress: None,
                },
            })),
            workspace: Some(WorkspaceServerCapabilities {
                workspace_folders: Some(WorkspaceFoldersServerCapabilities {
                    supported: Some(true),
                    change_notifications: Some(OneOf::Left(false)), // TODO set true, handle notifications
                }),
                file_operations: None,
            }),
            execute_command_provider: Some(ExecuteCommandOptions {
                commands: vec!["shorten-iris".into()],
                work_done_progress_options: WorkDoneProgressOptions {
                    work_done_progress: Some(false),
                },
            }),
            folding_range_provider: Some(FoldingRangeProviderCapability::Simple(true)),
            ..Default::default()
        }
    }

    fn set_options(&self, options: Option<Value>) {
        let options = parse_options(options);
        debug!("Setting options: {options:?}");
        self.options
            .set(options)
            .unwrap_or_else(|e| error!("Options error: {e}"));
    }

    fn get_options(&self) -> &Options {
        self.options.get().expect("Options should be set")
    }
}

#[derive(Debug, Clone, Default, serde::Deserialize)]
#[serde(rename_all = "camelCase", default)]
struct Options {
    omn: OmnOptions,
    preferred_languages: Vec<String>,
}

#[derive(Debug, Clone, Default, serde::Deserialize)]
#[serde(rename_all = "camelCase", default)]
struct OmnOptions {
    order_frames: bool,
}

fn parse_options(options: Option<serde_json::Value>) -> Options {
    options
        .and_then(|o| serde_json::from_value(o).ok())
        .unwrap_or_default()
}

async fn refresh_inlay_hints(mini_backend: &Backend) {
    // Dot to confuse with inline value!
    match mini_backend.client.inlay_hint_refresh().await {
        Ok(()) => {
            debug!("Refresh inline hints");
        }
        // Looks like I dont have a specific tower lsp error variant.
        // Buts thats not that bad. Just log it.
        Err(err) => {
            error!("Inlay hint refresh error: {err}");
        }
    }
}

async fn build_todo_list(
    mini_backend: &Backend,
    path: &std::path::PathBuf,
) -> LinkedList<(Iri, u32)> {
    let sync = mini_backend.sync.read().await;
    let workspace = sync
        .get_workspace(&Url::from_file_path(path).expect("File path should be convertable to URL"))
        .expect("Workspace for document should exist");

    let document = workspace.get_internal_document(path).unwrap();
    document
        .directly_references_doc()
        .into_iter()
        .map(|u| (u.clone(), 1))
        .collect()
}

/// This is the main language server implamentation. It is the entry point for all requests to the language server.
#[tower_lsp::async_trait]
impl LanguageServer for Backend {
    /// Initilizes the language server and loads the workspaces with catalog files.
    ///
    /// Does not load or index the files inside the workspaces.
    async fn initialize(&self, params: InitializeParams) -> Result<InitializeResult> {
        info!("Initialize language server -----------------------------");
        info!("Client info:\n{:#?}", params.client_info);
        debug!("Client capabilities:\n{:#?}", params.capabilities);
        info!("Options: {:?}", params.initialization_options);

        self.set_options(params.initialization_options);

        let encodings = params
            .capabilities
            .general
            .and_then(|g| g.position_encodings)
            .unwrap_or_default();

        self.position_encoding
            .set(if encodings.contains(&PositionEncodingKind::UTF8) {
                PositionEncodingKind::UTF8
            } else {
                // TODO test this case
                PositionEncodingKind::UTF16
            })
            .expect("the encoding to be unset");

        let mut sync = self.write_sync().await;

        for wf in params.workspace_folders.iter().flatten() {
            sync.push_workspace(Workspace::new(wf.clone()));
        }

        // Done with init, lets return the findings

        let position_encoding_kind = self
            .position_encoding
            .get()
            .expect("encoding should be set")
            .clone();

        Ok(InitializeResult {
            server_info: Some(ServerInfo {
                name: "owl-ms-language-server".to_string(),
                version: None,
            }),
            capabilities: Backend::server_capabilities(position_encoding_kind),
            offset_encoding: None,
        })
    }

    async fn initialized(&self, _params: InitializedParams) {
        let sync = self.read_sync().await;
        let workspace_paths = sync
            .workspaces()
            .iter()
            .map(|w| format!("{w}"))
            .collect_vec();

        info!("Initialized languag server with workspaces: {workspace_paths:?}");
    }

    async fn did_open(&self, params: DidOpenTextDocumentParams) {
        async {
            let file_url = params.text_document.uri;
            let language_id = params.text_document.language_id;
            info!("Did open {file_url} {language_id} ...");

            let lang = match &language_id[..] {
                "manchester" => Some(Lang::Omn),
                "owl-functional" => Some(Lang::Ofn),
                "turtle" => Some(Lang::Ttl),
                // TODO test this case
                _ => None,
            };

            if let Some(lang) = lang {
                let mut sync = self.write_sync().await;

                let workspace = sync.get_or_insert_workspace_mut(&file_url);
                let internal_document = InternalDocument::new(
                    file_url.clone(),
                    params.text_document.version,
                    params.text_document.text,
                    &lang,
                );

                let doc = workspace.insert_internal_document(internal_document);
                let path = doc.path().to_path_buf();

                let handle = self.load_dependencies(&path);

                #[cfg(test)]
                {
                    // This is just for tests, so that they dont produce a race condition
                    drop(sync);
                    handle.await.unwrap();
                }
                #[cfg(not(test))]
                {
                    workspace.index_handles.push(handle);
                }

                self.update_diagnostics_for_url_and_dependent(file_url);

                debug!("Did open!");

                Ok(())
            } else {
                Err(Error::DocumentNotSupported(language_id))
            }
        }
        .await
        .log_if_error();
    }

    async fn did_change(&self, params: DidChangeTextDocumentParams) {
        async {
            debug!(
                "Did change at {} with version {}",
                params
                    .text_document
                    .uri
                    .path_segments()
                    .ok_or(Error::InvalidUrl(params.text_document.uri.clone()))?
                    .next_back()
                    .ok_or(Error::InvalidUrl(params.text_document.uri.clone()))?,
                params.text_document.version
            );

            let url = params.text_document.uri.clone();

            // Do the document edit
            let mut sync = self.write_sync().await;
            let (document, workspace) = sync.take_internal_document(&url)?;

            let new_document = timeit("document.edit", || document.edit(params, self.encoding()))?;

            debug!("Document statistic {}", new_document.statistic());

            debug!(
                "Workspace statistic, index handles len: {}, internal docs: {}, external docs: {}",
                workspace.index_handles.len(),
                workspace.internal_documents().len(),
                workspace.external_documents().len(),
            );

            debug!(
                "Language server statistic, interned strings {}, cache {}",
                REUSE_IRI.used(),
                cache_used()
            );

            workspace.insert_internal_document(new_document);

            // TODO make this join handle one of a kind maybe. So no two diagnostics threads at the same time.
            // Async diagnostics
            self.update_diagnostics_for_url_and_dependent(url);

            Ok(())
        }
        .await
        .log_if_error();
    }

    async fn did_close(&self, params: DidCloseTextDocumentParams) {
        (|| {
            debug!(
                "Did close at {}",
                params
                    .text_document
                    .uri
                    .path_segments()
                    .ok_or(Error::InvalidUrl(params.text_document.uri.clone()))?
                    .next_back()
                    .ok_or(Error::InvalidUrl(params.text_document.uri.clone()))?
            );

            Ok(())
        })()
        .log_if_error();

        // We do not close yet :> because of refences
        // TODO should data be deleted if a file is closed?
    }

    async fn formatting(&self, params: DocumentFormattingParams) -> Result<Option<Vec<TextEdit>>> {
        info!("formatting {params:#?}");
        let url = params.text_document.uri;

        let tab_size = params.options.tab_size;

        let order_frames = {
            let x = self.options.get().expect("Options should be set");
            x.omn.order_frames
        };

        let sync = self.read_sync().await;
        let (doc, _) = sync.get_internal_document(&url)?;

        let options = FormattingSettings {
            tab_size: if tab_size == 0 { 4 } else { tab_size },
            ruler_width: 80,
            order_frames,
        };
        // TODO just send the diff
        let text = doc.formatted(&options);

        let range = doc.range();

        return Ok(Some(vec![TextEdit {
            range: range.into_lsp(doc.rope(), self.encoding())?,
            new_text: text,
        }]));
    }

    async fn hover(&self, params: HoverParams) -> Result<Option<Hover>> {
        let url = params.text_document_position_params.text_document.uri;
        info!(
            "Hover at {:?} in file {url}",
            params.text_document_position_params.position
        );

        let sync = self.read_sync().await;
        let (doc, ws) = sync.get_internal_document(&url)?;

        let pos: Position = Position::from_lsp(
            params.text_document_position_params.position,
            doc.rope(),
            self.encoding(),
        )?;

        Ok(match doc.hover(pos) {
            None => None,
            // TODO test this case
            Some(HoverResult::Keyword { text, range }) => Some(Hover {
                contents: HoverContents::Scalar(MarkedString::String(text)),
                range: Some(range.into_lsp(doc.rope(), self.encoding())?),
            }),
            Some(HoverResult::Iri { iri, range }) => {
                let info = ws
                    .get_frame_info(&iri)
                    .map(|fi| fi.info_display(ws))
                    .unwrap_or(iri.to_string());
                if info.is_empty() {
                    // TODO test this case
                    None
                } else {
                    Some(Hover {
                        contents: HoverContents::Scalar(MarkedString::String(info)),
                        range: Some(range.into_lsp(doc.rope(), self.encoding())?),
                    })
                }
            }
        })
    }

    async fn inlay_hint(&self, params: InlayHintParams) -> Result<Option<Vec<InlayHint>>> {
        let url = params.text_document.uri;
        info!("Inlay hint at {url}");

        let sync = self.read_sync().await;
        let (document, workspace) = sync.get_internal_document(&url)?;

        let range = Range::from_lsp(&params.range, document.rope(), self.encoding())?;

        debug!(
            "inlay_hint at {}:{range}",
            url.path_segments()
                .ok_or(Error::InvalidUrl(url.clone()))?
                .next_back()
                .ok_or(Error::InvalidUrl(url.clone()))?
        );

        let preferred_languages = self
            .get_options()
            .preferred_languages
            .iter()
            .filter_map(|lang_str| language::Language::try_from(lang_str.as_str()).ok())
            .collect_vec();

        let hints = document_inlay_hint(
            document,
            range,
            self.encoding(),
            workspace,
            &preferred_languages,
        );

        Ok(Some(hints))
    }

    async fn goto_definition(
        &self,
        params: GotoDefinitionParams,
    ) -> Result<Option<GotoDefinitionResponse>> {
        let url = params.text_document_position_params.text_document.uri;
        debug!("goto_definition at {url}");

        let sync = self.read_sync().await;
        let (doc, workspace) = sync.get_internal_document(&url)?;
        let pos: Position = Position::from_lsp(
            params.text_document_position_params.position,
            doc.rope(),
            self.encoding(),
        )?;

        let reachable_docs = reachable_docs_recursive(doc, workspace, true);

        if let Some(iri_at) = doc
            .iri_at(pos)
            .or_else(|| doc.iri_at(pos.moved_left(1, doc.rope())))
        {
            let IriAtPosition {
                full_iri: iri,
                is_import,
                ..
            } = iri_at.value();
            debug!("Try goto definition of {iri}");

            if is_import.to_owned() {
                let url = Url::parse(iri.as_str()).map_err(|_| Error::InvalidUrl(url.clone()))?;
                // This does not work for external documents from prefixes

                let path = workspace.url_to_path_with_catalog(&url).or_else(|| {
                    url.to_file_path()
                        .inspect_err(|()| warn!("invalid import file path: {url}"))
                        .ok()
                });
                if let Some(path) = path {
                    return Ok(Some(single_path_response(&path)));
                }
            } else {
                let frame_info =
                    Workspace::get_frame_info_recursive(workspace, &iri, &reachable_docs);
                if let Some(frame_info) = frame_info {
                    let locations = frame_info
                        .definitions
                        .iter()
                        .sorted_by_key(|l| {
                            if l.range == Range::ZERO {
                                // TODO test this case
                                u32::MAX // No range? Then put this at the end
                            } else {
                                l.range.start.line()
                            }
                        })
                        .map(|l| l.clone().into_lsp(doc.rope(), self.encoding()))
                        .filter_and_log()
                        .collect_vec();

                    return Ok(Some(GotoDefinitionResponse::Array(locations)));
                }
            }
        }
        Ok(None)
    }

    async fn code_action(&self, params: CodeActionParams) -> Result<Option<CodeActionResponse>> {
        debug!("code_action at {}", params.text_document.uri);
        let url = params.text_document.uri;
        let sync = self.read_sync().await;
        let (doc, ws) = sync.get_internal_document(&url)?;

        // pos is just the range start. Ignore range end for now.
        let pos: Position = Position::from_lsp(params.range.start, doc.rope(), self.encoding())?;

        let mut actions = vec![];

        actions.extend(missin_iri_actions(pos, doc, ws, self.encoding())?);
        actions.extend(create_prefix_from_iri(pos, doc, self.encoding())?);
        actions.extend(create_label_code_action(pos, doc, self.encoding())?);
        actions.extend(keyword_actions(pos, doc, self.encoding())?);

        Ok(Some(actions))
    }

    async fn completion(&self, params: CompletionParams) -> Result<Option<CompletionResponse>> {
        debug!(
            "completion at {} {:?} {:?}",
            params.text_document_position.text_document.uri,
            params.text_document_position.position,
            self.encoding()
        );
        let url = params.text_document_position.text_document.uri;
        let sync = self.read_sync().await;
        let (doc, workspace) = sync.get_internal_document(&url)?;
        let pos: Position = Position::from_lsp(
            params.text_document_position.position,
            doc.rope(),
            self.encoding(),
        )?;

        let kws = timeit("lookahead iterator keywords", || {
            doc.get_keyword_competions_at(pos)
        });

        debug!("The resultingn kws are {kws:#?}");

        let iri_completions = doc.get_iri_completions_at(pos, workspace);

        debug!("The resulting iris are {iri_completions:#?}");

        let keywords_completion_items = kws.into_iter().map(|keyword| CompletionItem {
            label: keyword,
            kind: Some(CompletionItemKind::KEYWORD),
            ..Default::default()
        });

        let iri_completion_items = iri_completions.into_iter().map(
            |IriCompletion {
                 label,
                 details,
                 edit,
                 deprecated,
             }| {
                CompletionItem {
                    label,
                    kind: Some(CompletionItemKind::REFERENCE),
                    detail: Some(details),
                    insert_text: Some(edit.value().clone()),
                    text_edit: Some(CompletionTextEdit::Edit(TextEdit {
                        range: edit
                            .range()
                            .into_lsp(doc.rope(), self.encoding())
                            .expect("valid edit range"),
                        new_text: edit.value().clone(),
                    })),
                    deprecated: Some(deprecated),
                    tags: if deprecated {
                        Some(vec![CompletionItemTag::DEPRECATED])
                    } else {
                        Some(vec![])
                    },
                    // TODO #29 add details from the frame
                    ..Default::default()
                }
            },
        );

        let items: Vec<CompletionItem> = iri_completion_items
            .chain(keywords_completion_items)
            .collect();

        debug!("completion item count {}", items.len());

        Ok(Some(CompletionResponse::Array(items)))
    }

    // TODO test this request
    async fn semantic_tokens_full(
        &self,
        params: SemanticTokensParams,
    ) -> Result<Option<SemanticTokensResult>> {
        let url = params.text_document.uri;
        debug!("semantic_tokens_full at {url}");

        let sync = self.read_sync().await;
        let (doc, _) = sync.get_internal_document(&url)?;

        let highlights = doc.highlights(Range::FULL_RANGE);
        let tokens = highlights_to_semantic_tokens(&highlights, doc.rope(), self.encoding())?;

        Ok(Some(SemanticTokensResult::Tokens(SemanticTokens {
            result_id: None,
            data: tokens,
        })))
    }

    // TODO test this request
    async fn semantic_tokens_range(
        &self,
        params: SemanticTokensRangeParams,
    ) -> Result<Option<SemanticTokensRangeResult>> {
        let url = params.text_document.uri;
        let sync = self.read_sync().await;
        let (doc, _) = sync.get_internal_document(&url)?;
        let range = Range::from_lsp(&params.range, doc.rope(), self.encoding())?;
        debug!("semantic_tokens_range at {url}:{range}");

        let highlights = doc.highlights(range);
        let tokens = highlights_to_semantic_tokens(&highlights, doc.rope(), self.encoding())?;

        return Ok(Some(SemanticTokensRangeResult::Tokens(SemanticTokens {
            result_id: None,
            data: tokens,
        })));
    }

    async fn document_symbol(
        &self,
        params: DocumentSymbolParams,
    ) -> Result<Option<DocumentSymbolResponse>> {
        let url = params.text_document.uri;
        let sync = self.read_sync().await;
        let (doc, workspace) = sync.get_internal_document(&url)?;
        let infos = doc.frame_infos();
        return Ok(Some(DocumentSymbolResponse::Flat(
            infos
                .iter()
                .flat_map(|fi| {
                    let name = fi.label(workspace).unwrap_or_else(|| {
                        doc.full_iri_to_abbreviated_iri(&fi.iri)
                            .unwrap_or(fi.iri.to_string())
                    });
                    let kind: SymbolKind = fi.frame_type.into();
                    let url = url.clone();
                    fi.definitions.iter().map(move |def| {
                        #[allow(deprecated)] // All fields need to be specified
                        Ok(SymbolInformation {
                            name: name.clone(),
                            kind,
                            tags: if fi.is_deprecated() {
                                Some(vec![SymbolTag::DEPRECATED])
                            } else {
                                Some(vec![])
                            },
                            deprecated: if fi.is_deprecated() {
                                Some(true)
                            } else {
                                Some(false)
                            },
                            location: Location {
                                uri: url.clone(),
                                range: def.range.into_lsp(doc.rope(), self.encoding())?,
                            },
                            container_name: None,
                        })
                    })
                })
                .filter_and_log()
                .filter(|s| !s.name.is_empty())
                .sorted_by_cached_key(|s| format!("{:?}{}", s.kind, s.name))
                .collect_vec(),
        )));
    }

    async fn symbol(
        &self,
        params: WorkspaceSymbolParams,
    ) -> Result<Option<Vec<SymbolInformation>>> {
        let query = params.query;
        info!("symbol with query: {query}");

        let sync = self.read_sync().await;
        let workspaces = sync.workspaces();
        let symbols = workspaces
            .iter()
            .flat_map(|ws| {
                ws.all_frame_infos()
                    .filter_map(|fi| {
                        let score = fi.matches(&query);
                        if score > 0 {
                            Some((score, fi))
                        } else {
                            None
                        }
                    })
                    // TODO minor. This is not applied correctly. It needs to be done after the workspaces merge the results.
                    .sorted_by_key(|(score, _)| *score)
                    .rev()
                    .flat_map(|(_, fi)| {
                        let name = fi.label(ws).unwrap_or(fi.iri.to_string());

                        #[allow(deprecated)] // All fields need to be specified
                        fi.definitions
                            .iter()
                            .map(|definition| {
                                let url = &definition.uri;
                                let location = sync
                                    .get_internal_document(url)
                                    .map(|(doc, _)| {
                                        definition.clone().into_lsp(doc.rope(), self.encoding())
                                    })
                                    .and_then(|r| r.inspect_err(|e| error!("{e}")))
                                    .unwrap_or(Location {
                                        uri: url.clone(),
                                        range: lsp_types::Range::default(),
                                    });

                                SymbolInformation {
                                    name: name.clone(),
                                    kind: fi.frame_type.into(),
                                    tags: if fi.is_deprecated() {
                                        Some(vec![SymbolTag::DEPRECATED])
                                    } else {
                                        Some(vec![])
                                    },
                                    deprecated: if fi.is_deprecated() {
                                        Some(true)
                                    } else {
                                        Some(false)
                                    },
                                    location,
                                    container_name: None,
                                }
                            })
                            .collect_vec()
                    })
            })
            .collect_vec();

        Ok(Some(symbols))
    }

    async fn references(&self, params: ReferenceParams) -> Result<Option<Vec<Location>>> {
        info!(
            "references {}:{}:{} {:?}",
            params.text_document_position.text_document.uri,
            params.text_document_position.position.line,
            params.text_document_position.position.character,
            params.context
        );

        let url = params.text_document_position.text_document.uri;
        let sync = self.read_sync().await;
        let (doc, workspace) = sync.get_internal_document(&url)?;

        let pos: Position = Position::from_lsp(
            params.text_document_position.position,
            doc.rope(),
            self.encoding(),
        )?;

        Ok(
            if let Some(full_iri) = doc
                .iri_at(pos)
                .or_else(|| doc.iri_at(pos.moved_left(1, doc.rope())))
                .map(|rb| rb.value().full_iri.clone())
            {
                let locations = workspace
                    .internal_documents()
                    .flat_map(|doc| {
                        doc.find_iri_references(&full_iri, params.context.include_declaration)
                            .into_iter()
                            .filter_map(|range| {
                                range
                                    .into_lsp(doc.rope(), self.encoding())
                                    .inspect_log()
                                    .ok()
                            })
                            .map(|range| Location {
                                uri: Url::from_file_path(doc.path())
                                    .expect("File path should be a valid URL"),
                                range,
                            })
                    })
                    .collect_vec();
                Some(locations)
            } else {
                None
            },
        )
    }

    // TODO test this request
    async fn prepare_rename(
        &self,
        params: TextDocumentPositionParams,
    ) -> Result<Option<PrepareRenameResponse>> {
        let url = params.text_document.uri;

        let sync = self.read_sync().await;
        let (doc, _) = sync.get_internal_document(&url)?;
        let pos: Position = Position::from_lsp(params.position, doc.rope(), self.encoding())?;

        let range = doc
            .rename_range(pos)
            .or_else(|| {
                // check one position left because renames should work when cursor is at end (inclusive) of a word
                debug!("prepare rename try one position left");
                doc.rename_range(pos.moved_left(1, doc.rope()))
            })
            .map(|range| {
                Ok(PrepareRenameResponse::Range(
                    range.into_lsp(doc.rope(), self.encoding())?,
                ))
            })
            .and_then(|r| r.inspect_err(|e: &Error| error!("{e}")).ok());
        debug!("prepare rename found range {range:?}");

        Ok(range)
    }

    async fn rename(&self, params: RenameParams) -> Result<Option<WorkspaceEdit>> {
        debug!("rename {params:?}");
        let url = params.text_document_position.text_document.uri;
        let new_name = params.new_name;

        let sync = self.read_sync().await;
        let (doc, workspace) = sync.get_internal_document(&url)?;

        let pos: Position = Position::from_lsp(
            params.text_document_position.position,
            doc.rope(),
            self.encoding(),
        )?;

        let rename_info = doc.rename_info_at(pos, &new_name)?.or_else(|| {
            // check one position left because renames should work when cursor is at end (inclusive) of a word
            debug!("prepare rename try one position left");
            doc.rename_info_at(pos.moved_left(1, doc.rope()), &new_name)
                .inspect_err(|e: &Error| error!("{e}"))
                .ok()
                .flatten()
        });

        if let Some(rename_info) = rename_info {
            debug!("renaming resolved iris from {rename_info:?}");
            let changes = workspace
                .internal_documents()
                .map(|doc| {
                    let edits = doc
                        .rename_edits(&rename_info)
                        .into_iter()
                        .filter_map(|rb| {
                            rb.range()
                                .into_lsp(doc.rope(), self.encoding())
                                .inspect_log()
                                .ok()
                                .map(|range| TextEdit {
                                    range,
                                    new_text: rb.value().clone(),
                                })
                        })
                        .collect_vec();
                    (
                        Url::from_file_path(doc.path()).expect("path should be valid url"),
                        edits,
                    )
                })
                .collect();

            Ok(Some(WorkspaceEdit {
                changes: Some(changes),
                document_changes: None,
                change_annotations: None,
            }))
        } else {
            warn!("no rename info at {pos} for {new_name}");
            Ok(None)
        }
    }

    async fn execute_command(&self, params: ExecuteCommandParams) -> Result<Option<Value>> {
        let ExecuteCommandParams {
            command, arguments, ..
        } = params;
        info!("Workspace command: {command} {arguments:#?}");

        // Can get extended
        #[allow(clippy::single_match)]
        match &command[..] {
            "shorten-iris" => {
                let sync = self.read_sync().await;
                let changes = sync
                    .workspaces()
                    .iter()
                    .flat_map(|ws| {
                        ws.internal_documents().map(|ele| {
                            let edits = ele
                                .prefixes()
                                .keys()
                                .flat_map(|p| {
                                    // Rename each prefix to itself
                                    ele.rename_edits(&workspace::RenameInfo::Prefix(
                                        p.into(),
                                        p.into(),
                                    ))
                                })
                                .map(|r| TextEdit {
                                    range: r
                                        .range()
                                        .into_lsp(ele.rope(), self.encoding())
                                        // This should always be inbound, becaucuse the range originates
                                        // from the server side refrences
                                        .expect("range should be inbound"),
                                    new_text: r.value().clone(),
                                })
                                .collect_vec();

                            (ele.uri().clone(), edits)
                        })
                    })
                    .collect();

                self.client
                    .apply_edit(WorkspaceEdit {
                        changes: Some(changes),
                        document_changes: None,
                        change_annotations: None,
                    })
                    .await?;
            }
            _ => {}
        }
        Ok(None)
    }

    async fn folding_range(&self, params: FoldingRangeParams) -> Result<Option<Vec<FoldingRange>>> {
        let url = params.text_document.uri;
        info!("Request: folding range of {url}");
        let sync = self.read_sync().await;
        let (doc, _) = sync.get_internal_document(&url)?;
        let folding_range = doc.folding_range();
        Ok(Some(
            folding_range
                .iter()
                .map(|lr| FoldingRange {
                    start_line: lr.start,
                    end_line: lr.end,
                    ..Default::default()
                })
                .collect(),
        ))
    }

    async fn shutdown(&self) -> Result<()> {
        info!("Shutdown");
        // TODO
        // let mut workspaces = self.workspaces.write();
        // workspaces.clear();
        Ok(())
    }
}

fn single_path_response(path: &Path) -> GotoDefinitionResponse {
    GotoDefinitionResponse::Scalar(Location {
        uri: Url::from_file_path(path).expect("path should be valid url"),
        range: lsp_types::Range {
            start: lsp_types::Position {
                line: 0,
                character: 0,
            },
            end: lsp_types::Position {
                line: 0,
                character: 0,
            },
        },
    })
}

fn missin_iri_actions(
    pos: Position,
    doc: &InternalDocument,
    ws: &Workspace,
    encoding: &PositionEncodingKind,
) -> Result<Vec<CodeActionOrCommand>> {
    // TODO This could be from the parameter, but then the parsing from lsp diagnostics
    // to internal one should take place somehow. Not needed now I think.
    // Also I dont know how they are matched

    let frame_type = doc.iri_at(pos).and_then(|rb| rb.value().frame_type);

    let diagnostics = workspace::diagnostics(doc, ws);
    let diagnostics_under_cursor = diagnostics
        .into_iter()
        .filter(|diagnostic| diagnostic.range.contains(pos));

    let end_lsp = doc.range().end.into_lsp(doc.rope(), encoding)?;
    let create_missing_iri_actions = diagnostics_under_cursor.filter_map(|d| match &d.kind {
        workspace::DiagnosticKind::MissingIri(full_iri) => {
            let iri = doc.full_iri_to_shorter_iri(full_iri);
            let ft = frame_type?;
            let definition_str = ft.to_definition()?;

            Some(CodeActionOrCommand::CodeAction(CodeAction {
                title: format!("Create {ft} for {iri}"),
                edit: Some(WorkspaceEdit {
                    changes: Some(HashMap::from([(
                        doc.uri().clone(),
                        vec![TextEdit {
                            range: lsp_types::Range {
                                start: end_lsp,
                                end: end_lsp,
                            },
                            new_text: format!("\n{definition_str} {iri}\n"),
                        }],
                    )])),
                    ..Default::default()
                }),
                // TODO from above diagnostics: Some(vec![d]),
                ..Default::default()
            }))
        }
        _ => None,
    });
    Ok(create_missing_iri_actions.collect())
}

fn create_prefix_from_iri(
    pos: Position,
    doc: &InternalDocument,
    encoding: &PositionEncodingKind,
) -> Result<Vec<CodeActionOrCommand>> {
    let Some(iri_under_cursor) = doc.iri_at(pos) else {
        return Ok(vec![]);
    };

    if iri_under_cursor.value().is_import || iri_under_cursor.value().is_ontology {
        return Ok(vec![]);
    }

    if doc
        .full_iri_to_abbreviated_iri(&iri_under_cursor.value().full_iri)
        .is_some()
    {
        return Ok(vec![]);
    }

    let (prefix_start, prefix_end, split_char) = split_iri(&iri_under_cursor.value().full_iri)?;

    let prefix_name = "new-prefix".to_string();

    let prefix_url = &format!("{prefix_start}{split_char}")[..];

    let mut text_edits = vec![];
    for ele in doc.references() {
        if ele.value().as_str().starts_with(prefix_url) {
            let prefix_end = ele.value().as_str().trim_start_matches(prefix_url);
            let te = TextEdit {
                range: ele.range().into_lsp(doc.rope(), encoding)?,
                new_text: format!("{prefix_name}:{prefix_end}"),
            };
            text_edits.push(te);
        }
    }

    text_edits.push(TextEdit {
        range: Range::ZERO.into_lsp(doc.rope(), encoding)?,
        new_text: format!("Prefix: {prefix_name}: <{prefix_start}{split_char}>\n"),
    });

    let code_action = CodeActionOrCommand::CodeAction(CodeAction {
        title: format!(
            "Replace with {prefix_name}:{prefix_end}, create {prefix_name}: <{prefix_start}{split_char}>",
        ),
        edit: Some(WorkspaceEdit {
            changes: Some(HashMap::from([(
                doc.uri().clone(),
                text_edits
            )])),
            ..Default::default()
        }),
        ..Default::default()
    });
    Ok(vec![code_action])
}

fn split_iri(iri: &Iri) -> Result<(&str, &str, char)> {
    let (split_char, (prefix_start, prefix_end)) = iri
        .as_str()
        .rsplit_once('#')
        .map(|t| ('#', t))
        .or_else(|| iri.as_str().rsplit_once('/').map(|t| ('/', t)))
        .ok_or(Error::InvalidIri(iri.to_string()))?;
    Ok((prefix_start, prefix_end, split_char))
}

fn create_label_code_action(
    pos: Position,
    doc: &InternalDocument,
    encoding: &PositionEncodingKind,
) -> Result<Vec<CodeActionOrCommand>> {
    let Some(iri_under_cursor) = doc.iri_at(pos) else {
        return Ok(vec![]);
    };

    if iri_under_cursor.value().is_import || iri_under_cursor.value().is_ontology {
        // TODO do the same for ontrology iri
        return Ok(vec![]);
    }

    let (_prefix_start, prefix_end, _split_char) = split_iri(&iri_under_cursor.value().full_iri)?;

    let label = stringcase::title_case(prefix_end);

    let text_edits = doc.add_annotation_edits(workspace::Annotation {
        frame_iri: iri_under_cursor.value().full_iri.clone(),
        iri: LABEL_IRI.to_iri_unchecked(),
        string_value: label.clone(),
        language: None,
        datatype: STRING_IRI.to_iri_unchecked(),
    });

    if text_edits.is_empty() {
        return Ok(vec![]);
    }

    let shorter_iri_under_cursor = doc.full_iri_to_shorter_iri(&iri_under_cursor.value().full_iri);
    let kind = iri_under_cursor
        .value()
        .frame_type
        .unwrap_or(FrameType::Unknown);

    let text_edits = text_edits
        .into_iter()
        .map(|rb| {
            TextEdit::new(
                rb.range()
                    .into_lsp(doc.rope(), encoding)
                    .expect("valid range"),
                rb.value().clone(),
            )
        })
        .collect_vec();

    let code_action = CodeActionOrCommand::CodeAction(CodeAction {
        title: format!("Create label \"{label}\" for {kind} `{shorter_iri_under_cursor}`"),
        edit: Some(WorkspaceEdit {
            changes: Some(HashMap::from([(doc.uri().clone(), text_edits)])),
            ..Default::default()
        }),
        ..Default::default()
    });
    Ok(vec![code_action])
}

fn keyword_actions(
    pos: Position,
    doc: &InternalDocument,
    encoding: &PositionEncodingKind,
) -> Result<Vec<CodeActionOrCommand>> {
    doc.keyword_actions_at(pos)
        .into_iter()
        .map(
            |KeywordAction {
                 parent_name,
                 new_text,
                 range,
             }| {
                let lsp_range = range.into_lsp(doc.rope(), encoding)?;
                Ok(CodeActionOrCommand::CodeAction(CodeAction {
                    title: format!("In {parent_name} add {}", new_text.trim()),
                    edit: Some(WorkspaceEdit {
                        changes: Some(HashMap::from([(
                            doc.uri().clone(),
                            vec![TextEdit {
                                range: lsp_types::Range {
                                    start: lsp_range.end,
                                    end: lsp_range.end,
                                },
                                new_text,
                            }],
                        )])),
                        ..Default::default()
                    }),
                    ..Default::default()
                }))
            },
        )
        .collect()
}

impl Backend {
    async fn read_sync(&self) -> RwLockReadGuard<'_, SyncBackend> {
        self.sync.read().await
    }
    async fn write_sync(&self) -> RwLockWriteGuard<'_, SyncBackend> {
        self.sync.write().await
    }

    fn encoding(&self) -> &PositionEncodingKind {
        self.position_encoding
            .get()
            .expect("position should be set")
    }
}

pub trait USizeextra
where
    Self: Sized + TryInto<u32>,
{
    fn to_u32(self) -> u32 {
        TryInto::<u32>::try_into(self).unwrap_or(u32::MAX)
    }
}

impl USizeextra for usize {}

/// Takes an ordered list of highlights and returns a likst of delta semantic tokens
fn highlights_to_semantic_tokens(
    highlights: &Highlights,
    rope: &Rope,
    encoding: &PositionEncodingKind,
) -> Result<Vec<SemanticToken>> {
    let mut tokens = Vec::new();
    let mut last_line = 0;
    let mut last_character = 0;
    for rb in highlights.iter().sorted_unstable() {
        let range = rb.range();
        // This is the index of the semantic token.
        let token_type = *rb.value();
        #[allow(clippy::cast_possible_truncation)]
        let length = range.len_lsp(rope, encoding) as u32;
        let range = range.into_lsp(rope, encoding)?;
        let start = range.start;

        let delta_line = start.line - last_line;
        let delta_start = if delta_line == 0 {
            start.character.saturating_sub(last_character)
        } else {
            start.character
        };

        tokens.push(SemanticToken {
            delta_line,
            delta_start,
            length,
            token_type,
            token_modifiers_bitset: 0,
        });

        last_line = start.line;
        last_character = start.character;
    }
    Ok(tokens)
}
