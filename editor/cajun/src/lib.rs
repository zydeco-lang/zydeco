mod analysis;
mod completion;
mod configuration;
mod cursor;
mod document_links;
mod format;
mod hover;
mod progress;
mod punning;
mod rename;
mod semantic;
mod span_index;
mod type_links;

use analysis::{ProjectFailure, ProjectState};
use completion::Completer;
use configuration::Configuration;
use document_links::ImportDocumentLinks;
use format::{DocumentFormatter, FormattingOutcome};
use progress::{AnalysisProgressReporter, AnalysisProgressSession};
use rename::RenameRejection;
use semantic::SemanticHighlighter;
use std::{
    collections::HashMap,
    panic::{self, AssertUnwindSafe},
    path::{Path, PathBuf},
    sync::{
        Arc,
        atomic::{AtomicBool, AtomicU64, Ordering},
    },
};
use tokio::sync::{Mutex, RwLock};
use tower_lsp::{
    Client, LanguageServer,
    jsonrpc::Result,
    lsp_types::{
        CompletionOptions, CompletionParams, CompletionResponse, DidChangeConfigurationParams,
        DidChangeTextDocumentParams, DidCloseTextDocumentParams, DidOpenTextDocumentParams,
        DidSaveTextDocumentParams, DocumentFormattingParams, DocumentLink, DocumentLinkOptions,
        DocumentLinkParams, DocumentSymbolParams, DocumentSymbolResponse, GotoDefinitionParams,
        GotoDefinitionResponse, Hover, HoverParams, HoverProviderCapability, InitializeParams,
        InitializeResult, InitializedParams, Location, MessageType, OneOf, PositionEncodingKind,
        PrepareRenameResponse, ReferenceParams, Registration, RenameOptions, RenameParams,
        SemanticTokens, SemanticTokensFullOptions, SemanticTokensOptions, SemanticTokensParams,
        SemanticTokensResult, ServerCapabilities, ServerInfo, TextDocumentPositionParams,
        TextDocumentSyncCapability, TextDocumentSyncKind, TextDocumentSyncOptions,
        TextDocumentSyncSaveOptions, TextEdit, Url, WorkDoneProgressOptions, WorkspaceEdit,
    },
};
use zydeco_session::{CompilerSession, SourceGraph, source::SourcePath};

struct ZydecoDocument;

impl ZydecoDocument {
    fn accepts(uri: &Url) -> bool {
        uri.to_file_path()
            .ok()
            .is_some_and(|path| zydeco_session::source::SourceKind::recognize(&path).is_some())
    }
}

enum AnalysisTask<T> {
    Completed(T),
    Cancelled,
}

impl<T> AnalysisTask<T> {
    fn run(operation: impl FnOnce() -> T) -> Self {
        // The operation owns a disposable Salsa snapshot. Cancellation drops
        // that snapshot, while `Cancelled::catch` resumes every unrelated panic.
        match salsa::Cancelled::catch(AssertUnwindSafe(operation)) {
            | Ok(output) => Self::Completed(output),
            | Err(salsa::Cancelled::Local | salsa::Cancelled::PendingWrite) => Self::Cancelled,
            | Err(cancelled) => panic::resume_unwind(Box::new(cancelled)),
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
struct SourceRevision(u64);

#[derive(Clone)]
struct OpenDocument {
    source: String,
}

struct SessionState {
    compiler: CompilerSession,
    open_documents: HashMap<PathBuf, OpenDocument>,
    next_document_revision: u64,
}

impl Default for SessionState {
    fn default() -> Self {
        Self {
            compiler: CompilerSession::default(),
            open_documents: HashMap::new(),
            next_document_revision: 1,
        }
    }
}

impl SessionState {
    fn advance_revision(&mut self) {
        self.next_document_revision =
            self.next_document_revision.checked_add(1).expect("source revision counter overflowed");
    }

    fn refresh_disk(&mut self, path: &Path) {
        let _ = self.compiler.refresh_disk(path);
        self.advance_revision();
    }

    fn set_document(&mut self, path: &Path, source: String) -> std::result::Result<(), String> {
        self.compiler.set_overlay(path, source.clone()).map_err(|error| error.to_string())?;
        self.advance_revision();
        self.open_documents.insert(path.to_path_buf(), OpenDocument { source });
        Ok(())
    }

    fn close_document(&mut self, path: &Path) {
        self.open_documents.remove(path);
        let _ = self.compiler.clear_overlay(path);
        self.advance_revision();
    }

    fn revision(&self) -> SourceRevision {
        SourceRevision(self.next_document_revision)
    }

    fn source(&self, path: &Path) -> Option<String> {
        self.open_documents.get(path).map(|document| document.source.clone())
    }
}

struct CachedProject {
    revision: SourceRevision,
    project: ProjectState,
}

enum RefreshOutcome {
    Updated(PathBuf),
    Failed(ProjectFailure),
    Superseded,
}

/// The Cajun Zydeco language server.
///
/// Cajun treats every open source file as a potential root term. Its imported
/// files are loaded through the same hygienic source graph as the compiler,
/// with in-memory editor contents overriding the corresponding files on disk.
pub struct Cajun {
    client: Client,
    session: Arc<Mutex<SessionState>>,
    projects: RwLock<HashMap<PathBuf, CachedProject>>,
    uri_paths: RwLock<HashMap<Url, PathBuf>>,
    work_done_progress: AtomicBool,
    semantic_tokens_refresh: AtomicBool,
    watched_files: AtomicBool,
    completion_snippets: AtomicBool,
    completion_label_details: AtomicBool,
    configuration: Configuration,
    next_progress_sequence: AtomicU64,
}

impl Cajun {
    pub fn new(client: Client) -> Self {
        Self {
            client,
            session: Arc::new(Mutex::new(SessionState::default())),
            projects: RwLock::new(HashMap::new()),
            uri_paths: RwLock::new(HashMap::new()),
            work_done_progress: AtomicBool::new(false),
            semantic_tokens_refresh: AtomicBool::new(false),
            watched_files: AtomicBool::new(false),
            completion_snippets: AtomicBool::new(false),
            completion_label_details: AtomicBool::new(false),
            configuration: Configuration::default(),
            next_progress_sequence: AtomicU64::new(1),
        }
    }

    async fn refresh(&self, uri: &Url) -> RefreshOutcome {
        self.refresh_with_progress(uri, AnalysisProgressReporter::default()).await
    }

    async fn source_graph(&self, uri: &Url) -> Option<(PathBuf, Arc<SourceGraph>)> {
        let path = self.resolve_path(uri).await.ok()?;
        let (revision, snapshot) = {
            let session = self.session.lock().await;
            (session.revision(), session.compiler.snapshot())
        };
        let graph_path = path.clone();
        let graph = tokio::task::spawn_blocking(move || {
            AnalysisTask::run(move || snapshot.graph(&graph_path))
        })
        .await
        .ok()?;
        let AnalysisTask::Completed(Ok(graph)) = graph else {
            return None;
        };
        if self.session.lock().await.revision() != revision {
            return None;
        }
        Some((path, graph))
    }

    async fn refresh_with_progress(
        &self, uri: &Url, progress: AnalysisProgressReporter,
    ) -> RefreshOutcome {
        let path = match self.resolve_path(uri).await {
            | Ok(path) => path,
            | Err(error) => return RefreshOutcome::Failed(ProjectFailure::internal(error)),
        };
        let revision = {
            let session = self.session.lock().await;
            session.revision()
        };
        // Every root shares the source revision: an imported edit invalidates
        // consumers too, including roots whose own editor buffer is unchanged.
        // Re-analyzing on every request would both waste the session's
        // memoized queries and replace the project editors are reading.
        {
            let projects = self.projects.read().await;
            if let Some(cached) = projects.get(&path)
                && cached.revision == revision
            {
                return RefreshOutcome::Updated(path);
            }
        }
        let analysis_path = path.clone();
        let snapshot = {
            let session = self.session.lock().await;
            session.compiler.snapshot()
        };
        let analysis = match tokio::task::spawn_blocking(move || {
            AnalysisTask::run(move || {
                ProjectState::load_from_session(&analysis_path, &snapshot, |update| {
                    progress.report(update)
                })
            })
        })
        .await
        {
            | Ok(analysis) => analysis,
            | Err(error) => {
                return self
                    .commit_analysis(
                        path,
                        revision,
                        Err(ProjectFailure::internal(format!("analysis task failed: {error}"))),
                    )
                    .await;
            }
        };
        match analysis {
            | AnalysisTask::Completed(project) => {
                self.commit_analysis(path, revision, project).await
            }
            | AnalysisTask::Cancelled => RefreshOutcome::Superseded,
        }
    }

    async fn commit_analysis(
        &self, path: PathBuf, revision: SourceRevision,
        result: std::result::Result<ProjectState, ProjectFailure>,
    ) -> RefreshOutcome {
        let session = self.session.lock().await;
        if session.revision() != revision {
            return RefreshOutcome::Superseded;
        }
        let mut projects = self.projects.write().await;
        match result {
            | Ok(project) => {
                projects.insert(path.clone(), CachedProject { revision, project });
                RefreshOutcome::Updated(path)
            }
            | Err(error) => {
                projects.remove(&path);
                RefreshOutcome::Failed(error)
            }
        }
    }

    async fn analyze_and_publish(
        &self, uri: Url, version: Option<i32>, mut progress: Option<AnalysisProgressSession>,
    ) {
        let reporter =
            progress.as_mut().map(|progress| progress.take_reporter()).unwrap_or_default();
        let outcome = self.refresh_with_progress(&uri, reporter).await;
        let refresh_semantic_tokens =
            matches!(&outcome, RefreshOutcome::Updated(_) | RefreshOutcome::Failed(_));
        let diagnostics = match outcome {
            | RefreshOutcome::Updated(path) => self
                .projects
                .read()
                .await
                .get(&path)
                .map(|cached| cached.project.diagnostics(&path))
                .unwrap_or_default(),
            | RefreshOutcome::Superseded => Vec::new(),
            | RefreshOutcome::Failed(failure) => {
                let path = self.resolve_path(&uri).await.ok();
                let source = match path.as_deref() {
                    | Some(path) => {
                        let overlay = self.session.lock().await.source(path);
                        overlay.or_else(|| std::fs::read_to_string(path).ok())
                    }
                    | None => None,
                };
                failure.diagnostics(path.as_deref(), source.as_deref())
            }
        };
        if let Some(progress) = progress {
            progress.finish().await;
        }
        self.client.publish_diagnostics(uri, diagnostics, version).await;
        if refresh_semantic_tokens {
            self.request_semantic_tokens_refresh().await;
        }
    }

    async fn request_semantic_tokens_refresh(&self) {
        if !self.semantic_tokens_refresh.load(Ordering::Relaxed) {
            return;
        }
        if let Err(error) = self.client.semantic_tokens_refresh().await {
            self.client
                .log_message(
                    MessageType::WARNING,
                    format!("failed to request a semantic-token refresh: {error}"),
                )
                .await;
        }
    }

    /// Ask the client to report source files that change outside the editor.
    ///
    /// The session reads an unopened import once and keeps its text until it hears of a change.
    async fn watch_source_files(&self) {
        if !self.watched_files.load(Ordering::Relaxed) {
            return;
        }
        let registration = Registration {
            id: "cajun-source-files".to_owned(),
            method: "workspace/didChangeWatchedFiles".to_owned(),
            register_options: Some(serde_json::json!({
                "watchers": [{ "globPattern": "**/*.{zy,zyi,zydeco}" }]
            })),
        };
        if let Err(error) = self.client.register_capability(vec![registration]).await {
            self.client
                .log_message(
                    MessageType::WARNING,
                    format!("Could not watch Zydeco source files for changes: {error}"),
                )
                .await;
        }
    }

    async fn progress_session(&self, uri: &Url) -> Option<AnalysisProgressSession> {
        if !self.work_done_progress.load(Ordering::Relaxed) {
            return None;
        }
        let root = self.resolve_path(uri).await.ok()?;
        let sequence = self.next_progress_sequence.fetch_add(1, Ordering::Relaxed);
        Some(AnalysisProgressSession::new(self.client.clone(), root, sequence))
    }

    async fn set_document(&self, uri: &Url, text: String) -> Option<PathBuf> {
        let path = self.resolve_path(uri).await.ok()?;
        self.session.lock().await.set_document(&path, text).ok()?;
        Some(path)
    }

    async fn document_source(&self, path: &Path) -> Option<String> {
        let source = self.session.lock().await.source(path);
        source.or_else(|| std::fs::read_to_string(path).ok())
    }

    async fn resolve_path(&self, uri: &Url) -> std::result::Result<PathBuf, String> {
        if let Some(path) = self.uri_paths.read().await.get(uri).cloned() {
            return Ok(path);
        }
        let raw = uri
            .to_file_path()
            .map_err(|_| format!("Cajun supports file URIs, but received `{uri}`"))?;
        let resolved = SourcePath::identity(&raw).unwrap_or(raw);
        self.uri_paths.write().await.insert(uri.clone(), resolved.clone());
        Ok(resolved)
    }
}

#[tower_lsp::async_trait]
impl LanguageServer for Cajun {
    async fn initialize(&self, params: InitializeParams) -> Result<InitializeResult> {
        self.configuration.set_client_capabilities(&params.capabilities);
        let work_done_progress = params
            .capabilities
            .window
            .as_ref()
            .and_then(|window| window.work_done_progress)
            .unwrap_or(false);
        let semantic_tokens_refresh = params
            .capabilities
            .workspace
            .as_ref()
            .and_then(|workspace| workspace.semantic_tokens.as_ref())
            .and_then(|semantic_tokens| semantic_tokens.refresh_support)
            .unwrap_or(false);
        let watched_files = params
            .capabilities
            .workspace
            .as_ref()
            .and_then(|workspace| workspace.did_change_watched_files.as_ref())
            .and_then(|watched_files| watched_files.dynamic_registration)
            .unwrap_or(false);
        let completion_item = params
            .capabilities
            .text_document
            .as_ref()
            .and_then(|document| document.completion.as_ref())
            .and_then(|completion| completion.completion_item.as_ref());
        let completion_snippets =
            completion_item.and_then(|item| item.snippet_support).unwrap_or(false);
        let completion_label_details =
            completion_item.and_then(|item| item.label_details_support).unwrap_or(false);
        self.work_done_progress.store(work_done_progress, Ordering::Relaxed);
        self.semantic_tokens_refresh.store(semantic_tokens_refresh, Ordering::Relaxed);
        self.watched_files.store(watched_files, Ordering::Relaxed);
        self.completion_snippets.store(completion_snippets, Ordering::Relaxed);
        self.completion_label_details.store(completion_label_details, Ordering::Relaxed);
        Ok(InitializeResult {
            server_info: Some(ServerInfo {
                name: "Cajun".to_string(),
                version: Some(env!("CARGO_PKG_VERSION").to_string()),
            }),
            capabilities: ServerCapabilities {
                position_encoding: Some(PositionEncodingKind::UTF16),
                text_document_sync: Some(TextDocumentSyncCapability::Options(
                    TextDocumentSyncOptions {
                        open_close: Some(true),
                        change: Some(TextDocumentSyncKind::FULL),
                        will_save: Some(false),
                        will_save_wait_until: Some(false),
                        save: Some(TextDocumentSyncSaveOptions::Supported(true)),
                    },
                )),
                definition_provider: Some(OneOf::Left(true)),
                document_link_provider: Some(DocumentLinkOptions {
                    resolve_provider: Some(false),
                    work_done_progress_options: WorkDoneProgressOptions::default(),
                }),
                references_provider: Some(OneOf::Left(true)),
                rename_provider: Some(OneOf::Right(RenameOptions {
                    prepare_provider: Some(true),
                    work_done_progress_options: WorkDoneProgressOptions::default(),
                })),
                hover_provider: Some(HoverProviderCapability::Simple(true)),
                completion_provider: Some(CompletionOptions {
                    resolve_provider: Some(false),
                    trigger_characters: Some(
                        ["[", "(", ",", "\"", "/", "\\"].map(str::to_owned).to_vec(),
                    ),
                    ..CompletionOptions::default()
                }),
                document_symbol_provider: Some(OneOf::Left(true)),
                document_formatting_provider: Some(OneOf::Left(true)),
                semantic_tokens_provider: Some(
                    SemanticTokensOptions {
                        legend: SemanticHighlighter::legend(),
                        range: None,
                        full: Some(SemanticTokensFullOptions::Bool(true)),
                        ..SemanticTokensOptions::default()
                    }
                    .into(),
                ),
                ..ServerCapabilities::default()
            },
            offset_encoding: None,
        })
    }

    async fn initialized(&self, _: InitializedParams) {
        self.configuration.initialized(&self.client).await;
        self.watch_source_files().await;
        self.client.log_message(MessageType::INFO, "Cajun initialized").await;
    }

    async fn did_change_configuration(&self, params: DidChangeConfigurationParams) {
        self.configuration.did_change(&self.client, params.settings).await;
    }

    async fn shutdown(&self) -> Result<()> {
        Ok(())
    }

    async fn did_open(&self, params: DidOpenTextDocumentParams) {
        let document = params.text_document;
        if !ZydecoDocument::accepts(&document.uri) {
            return;
        }
        self.set_document(&document.uri, document.text).await;
        let progress = self.progress_session(&document.uri).await;
        self.analyze_and_publish(document.uri, Some(document.version), progress).await;
    }

    async fn did_change(&self, params: DidChangeTextDocumentParams) {
        let document = params.text_document;
        if !ZydecoDocument::accepts(&document.uri) {
            return;
        }
        let Some(change) = params.content_changes.into_iter().last() else {
            self.client
                .log_message(
                    MessageType::WARNING,
                    format!("ignored empty change notification for {}", document.uri),
                )
                .await;
            return;
        };
        self.set_document(&document.uri, change.text).await;
        self.analyze_and_publish(document.uri, Some(document.version), None).await;
    }

    async fn did_save(&self, params: DidSaveTextDocumentParams) {
        if !ZydecoDocument::accepts(&params.text_document.uri) {
            return;
        }
        self.uri_paths.write().await.remove(&params.text_document.uri);
        if let Some(text) = params.text {
            self.set_document(&params.text_document.uri, text).await;
        } else if let Ok(path) = self.resolve_path(&params.text_document.uri).await {
            self.session.lock().await.refresh_disk(&path);
        }
        self.analyze_and_publish(params.text_document.uri, None, None).await;
    }

    async fn did_change_watched_files(
        &self, params: tower_lsp::lsp_types::DidChangeWatchedFilesParams,
    ) {
        let mut paths = Vec::new();
        for change in params.changes {
            if ZydecoDocument::accepts(&change.uri)
                && let Ok(path) = self.resolve_path(&change.uri).await
            {
                paths.push(path);
            }
        }
        if paths.is_empty() {
            return;
        }
        let mut session = self.session.lock().await;
        for path in paths {
            session.refresh_disk(&path);
        }
    }

    async fn did_close(&self, params: DidCloseTextDocumentParams) {
        let uri = params.text_document.uri;
        if !ZydecoDocument::accepts(&uri) {
            return;
        }
        if let Ok(path) = self.resolve_path(&uri).await {
            self.uri_paths.write().await.remove(&uri);
            let mut session = self.session.lock().await;
            session.close_document(&path);
            self.projects.write().await.remove(&path);
        }
        self.client.publish_diagnostics(uri, Vec::new(), None).await;
    }

    async fn goto_definition(
        &self, params: GotoDefinitionParams,
    ) -> Result<Option<GotoDefinitionResponse>> {
        let target = params.text_document_position_params;
        if !ZydecoDocument::accepts(&target.text_document.uri) {
            return Ok(None);
        }
        let path = match self.refresh(&target.text_document.uri).await {
            | RefreshOutcome::Updated(path) => path,
            | RefreshOutcome::Failed(_) | RefreshOutcome::Superseded => return Ok(None),
        };
        let projects = self.projects.read().await;
        let location = projects
            .get(&path)
            .and_then(|cached| cached.project.definition(&path, target.position));
        Ok(location.map(GotoDefinitionResponse::Scalar))
    }

    async fn document_link(&self, params: DocumentLinkParams) -> Result<Option<Vec<DocumentLink>>> {
        let uri = params.text_document.uri;
        if !ZydecoDocument::accepts(&uri) {
            return Ok(None);
        }
        match self.refresh(&uri).await {
            | RefreshOutcome::Updated(path) => {
                let projects = self.projects.read().await;
                return Ok(projects.get(&path).map(|cached| cached.project.document_links(&path)));
            }
            | RefreshOutcome::Superseded => return Ok(None),
            | RefreshOutcome::Failed(_) => {}
        }
        let Some((path, graph)) = self.source_graph(&uri).await else {
            return Ok(None);
        };
        Ok(Some(ImportDocumentLinks::new(&graph).for_file(&path)))
    }

    async fn references(&self, params: ReferenceParams) -> Result<Option<Vec<Location>>> {
        let include_declaration = params.context.include_declaration;
        let target = params.text_document_position;
        if !ZydecoDocument::accepts(&target.text_document.uri) {
            return Ok(None);
        }
        let path = match self.refresh(&target.text_document.uri).await {
            | RefreshOutcome::Updated(path) => path,
            | RefreshOutcome::Failed(_) | RefreshOutcome::Superseded => return Ok(None),
        };
        let projects = self.projects.read().await;
        Ok(projects.get(&path).and_then(|cached| {
            cached.project.references(&path, target.position, include_declaration)
        }))
    }

    async fn prepare_rename(
        &self, params: TextDocumentPositionParams,
    ) -> Result<Option<PrepareRenameResponse>> {
        if !ZydecoDocument::accepts(&params.text_document.uri) {
            return Ok(None);
        }
        let path = match self.refresh(&params.text_document.uri).await {
            | RefreshOutcome::Updated(path) => path,
            | RefreshOutcome::Failed(_) | RefreshOutcome::Superseded => return Ok(None),
        };
        let projects = self.projects.read().await;
        Ok(projects
            .get(&path)
            .and_then(|cached| cached.project.prepare_rename(&path, params.position)))
    }

    async fn rename(&self, params: RenameParams) -> Result<Option<WorkspaceEdit>> {
        let target = params.text_document_position;
        if !ZydecoDocument::accepts(&target.text_document.uri) {
            return Ok(None);
        }
        let path = match self.refresh(&target.text_document.uri).await {
            | RefreshOutcome::Updated(path) => path,
            | RefreshOutcome::Failed(_) | RefreshOutcome::Superseded => return Ok(None),
        };
        let projects = self.projects.read().await;
        match projects
            .get(&path)
            .map(|cached| cached.project.rename(&path, target.position, &params.new_name))
        {
            | Some(Ok(edit)) => Ok(Some(edit)),
            | Some(Err(rejection)) => Err(RenameRejection::into_error(rejection)),
            | None => Ok(None),
        }
    }

    async fn hover(&self, params: HoverParams) -> Result<Option<Hover>> {
        let target = params.text_document_position_params;
        if !ZydecoDocument::accepts(&target.text_document.uri) {
            return Ok(None);
        }
        let path = match self.refresh(&target.text_document.uri).await {
            | RefreshOutcome::Updated(path) => path,
            | RefreshOutcome::Failed(_) | RefreshOutcome::Superseded => return Ok(None),
        };
        let options = self.configuration.snapshot().await.hover;
        let snapshot = {
            let session = self.session.lock().await;
            session.compiler.snapshot()
        };
        let projects = self.projects.read().await;
        Ok(projects.get(&path).and_then(|cached| {
            match AnalysisTask::run(|| {
                cached.project.hover(&snapshot, &path, target.position, options)
            }) {
                | AnalysisTask::Completed(hover) => hover,
                | AnalysisTask::Cancelled => None,
            }
        }))
    }

    async fn completion(&self, params: CompletionParams) -> Result<Option<CompletionResponse>> {
        let target = params.text_document_position;
        if !ZydecoDocument::accepts(&target.text_document.uri) {
            return Ok(None);
        }
        let path = match self.resolve_path(&target.text_document.uri).await {
            | Ok(path) => path,
            | Err(_) => return Ok(None),
        };
        let (revision, snapshot) = {
            let session = self.session.lock().await;
            (session.revision(), session.compiler.snapshot())
        };
        let completer = Completer {
            snippets: self.completion_snippets.load(Ordering::Relaxed),
            label_details: self.completion_label_details.load(Ordering::Relaxed),
            line_width: self.configuration.snapshot().await.hover.line_width,
        };
        let completion_path = path.clone();
        let completion = tokio::task::spawn_blocking(move || {
            AnalysisTask::run(move || {
                completer.complete(&snapshot, &completion_path, target.position)
            })
        })
        .await;
        if self.session.lock().await.revision() != revision {
            return Ok(None);
        }
        Ok(match completion {
            | Ok(AnalysisTask::Completed(response)) => response,
            | Ok(AnalysisTask::Cancelled) | Err(_) => None,
        })
    }

    async fn document_symbol(
        &self, params: DocumentSymbolParams,
    ) -> Result<Option<DocumentSymbolResponse>> {
        if !ZydecoDocument::accepts(&params.text_document.uri) {
            return Ok(None);
        }
        let path = match self.refresh(&params.text_document.uri).await {
            | RefreshOutcome::Updated(path) => path,
            | RefreshOutcome::Failed(_) | RefreshOutcome::Superseded => return Ok(None),
        };
        let projects = self.projects.read().await;
        let symbols = projects
            .get(&path)
            .map(|cached| cached.project.document_symbols(&path))
            .unwrap_or_default();
        Ok(Some(DocumentSymbolResponse::Nested(symbols)))
    }

    async fn formatting(&self, params: DocumentFormattingParams) -> Result<Option<Vec<TextEdit>>> {
        let uri = params.text_document.uri;
        if !ZydecoDocument::accepts(&uri) {
            return Ok(None);
        }
        let path = match self.resolve_path(&uri).await {
            | Ok(path) => path,
            | Err(_) => return Ok(None),
        };
        let Some(source) = self.document_source(&path).await else {
            return Ok(None);
        };
        let formatter = DocumentFormatter;
        match formatter.format(&source) {
            | FormattingOutcome::Edit(edit) => Ok(Some(vec![edit])),
            | FormattingOutcome::Unchanged => Ok(Some(Vec::new())),
            | FormattingOutcome::Skipped(reason) => {
                self.client
                    .log_message(
                        MessageType::WARNING,
                        format!("skipped formatting {uri}: {}", reason.message()),
                    )
                    .await;
                Ok(None)
            }
        }
    }

    async fn semantic_tokens_full(
        &self, params: SemanticTokensParams,
    ) -> Result<Option<SemanticTokensResult>> {
        let uri = params.text_document.uri;
        if !ZydecoDocument::accepts(&uri) {
            return Ok(None);
        }
        let path = match self.resolve_path(&uri).await {
            | Ok(path) => path,
            | Err(_) => return Ok(None),
        };
        let (revision, source) = {
            let session = self.session.lock().await;
            (session.revision(), session.source(&path))
        };
        let refined = self
            .projects
            .read()
            .await
            .get(&path)
            .filter(|cached| cached.revision == revision)
            .and_then(|cached| cached.project.semantic_tokens(&path));
        let data = match refined {
            | Some(tokens) => tokens,
            | None => {
                let source = match source {
                    | Some(source) => Some(source),
                    | None => std::fs::read_to_string(&path).ok(),
                };
                source.map(|source| SemanticHighlighter::lexical(&source)).unwrap_or_default()
            }
        };
        Ok(Some(SemanticTokens { result_id: None, data }.into()))
    }
}

#[cfg(test)]
mod tests {
    use super::{AnalysisTask, ZydecoDocument};
    use std::panic;
    use tower_lsp::lsp_types::Url;

    #[test]
    fn pending_write_cancellation_is_an_analysis_outcome() {
        let outcome: AnalysisTask<()> =
            AnalysisTask::run(|| panic::resume_unwind(Box::new(salsa::Cancelled::PendingWrite)));

        assert!(matches!(outcome, AnalysisTask::Cancelled));
    }

    #[test]
    fn accepts_only_zydeco_source_extensions() {
        [
            "file:///workspace/main.zy",
            "file:///workspace/library.zyi",
            "file:///workspace/main.zydeco",
        ]
        .into_iter()
        .for_each(|uri| assert!(ZydecoDocument::accepts(&Url::parse(uri).unwrap())));

        [
            "file:///workspace/.gitignore",
            "file:///workspace/main",
            "file:///workspace/main.zy.toml",
            "file:///workspace/main.ZY",
            "untitled:main.zy",
        ]
        .into_iter()
        .for_each(|uri| assert!(!ZydecoDocument::accepts(&Url::parse(uri).unwrap())));
    }
}
