use std::{
    borrow::Cow,
    fs,
    path::PathBuf,
    sync::{
        Arc,
        atomic::{AtomicBool, Ordering},
    },
    time::{self, Duration},
};

use itertools::Itertools;
use serde::{Deserialize, Serialize};
use tokio::sync::RwLock;
use tower_lsp_server::{
    Bounded, Client, LanguageServer, NotCancellable, OngoingProgress,
    gen_lsp_types::*,
    jsonrpc::{self, Result},
};

use crate::{
    ast::AstNode,
    db::{Database, FileId},
    doc::{self, Doc},
    features::{format::Indent, *},
    hir::decl::DeclSource,
    tree_builder::Severity,
    workspace,
};

#[derive(Debug)]
pub struct Backend {
    client: Client,
    /// The folders that the client has open, which are the workspace.
    folders: Arc<RwLock<Vec<PathBuf>>>,
    /// Whether the client shows the progress of what the server does.
    work_done_progress: AtomicBool,
    /// Whether the client completes with snippets.
    snippets: AtomicBool,
    /// Whether the server shut down when the client asked it to, which
    /// whoever runs the server wants to know when it ends.
    shut_down: Arc<AtomicBool>,
    db: Arc<RwLock<Database>>,
}

impl Backend {
    pub fn new(client: Client, shut_down: Arc<AtomicBool>) -> Self {
        // What the game and its plugins declare is known to every script,
        // whether or not the client opens a folder.
        let mut db = Database::new();
        db.load_json();

        Self {
            client,
            folders: Arc::new(vec![].into()),
            work_done_progress: AtomicBool::new(false),
            snippets: AtomicBool::new(false),
            shut_down,
            db: Arc::new(db.into()),
        }
    }

    pub async fn load_folders(&self, paths: &[PathBuf]) {
        let mut db = self.db.write().await;
        let files = workspace::script_files(paths);

        let total = files.len();
        let start = time::Instant::now();
        let progress =
            self.progress("loadWorkspace", "Loading Workspace", format!("0 / {total}")).await;

        for (i, path) in files.iter().enumerate() {
            progress
                .report(format!("{}: {i} / {total}", path.display()), (i * 100 / total) as u32)
                .await;

            match fs::read_to_string(path) {
                Ok(text) => {
                    if workspace::is_script(path, &text) {
                        db.add_doc(workspace::text_document(path, text));
                    }
                }
                Err(err) => {
                    self.client
                        .log_message(
                            MessageType::Error,
                            format!("failed to load '{}': {err}", path.display()),
                        )
                        .await;
                }
            }
        }

        progress
            .end(format!("Finished loading workspace {} ms", start.elapsed().as_millis()))
            .await;

        let start = time::Instant::now();
        let progress =
            self.progress("analyzeWorkspace", "Analyzing Workspace", format!("0 / {total}")).await;

        let mut i = 0usize;
        for (total, _doc) in db.analyze_workspace() {
            i += 1;
            progress.report(format!("{i} / {total}"), (i * 100 / total) as _).await;
        }

        progress
            .end(format!("Finished analyzing workspace {} ms", start.elapsed().as_millis()))
            .await;

        for (i, _) in db.files.iter().enumerate() {
            self.publish_diagnostics(&db.doc(FileId(i))).await;
        }
    }

    /// Starts a progress. A client shows it when it says that it shows any,
    /// and then makes room for this one when it is asked to.
    async fn progress(&self, token: &str, title: &str, message: String) -> ProgressReporter {
        if !self.work_done_progress.load(Ordering::Relaxed) {
            return ProgressReporter(None);
        }

        let token = ProgressToken::String(token.into());
        let created = self.client.create_work_done_progress(token.clone());
        match tokio::time::timeout(PROGRESS_CREATE_TIMEOUT, created).await {
            Ok(Ok(())) => (),
            Ok(Err(_)) => return ProgressReporter(None),
            // It isn't asked again, to wait for it only once.
            Err(_) => {
                self.work_done_progress.store(false, Ordering::Relaxed);
                return ProgressReporter(None);
            }
        }

        let progress = self.client.progress(token, title).with_percentage(0).with_message(message);
        ProgressReporter(Some(progress.begin().await))
    }

    pub async fn add_doc(&self, doc: TextDocumentItem) {
        let mut db = self.db.write().await;
        // The file is the client's from here on, under the URI that the
        // client has for it. What was published under another one stays with
        // a client that doesn't take the two for the same file.
        let old_uri = db.find_file(&doc.uri).map(|x| db[x].meta.uri.clone());
        if let Some(old_uri) = old_uri.filter(|x| *x != doc.uri) {
            self.client.publish_diagnostics(old_uri, vec![], None).await;
        }

        let file_id = db.add_doc(doc);
        let analyzed = db.analyze_workspace().map(|x| x.1).collect::<Vec<_>>();
        for file_id in analyzed {
            self.publish_diagnostics(&db.doc(file_id)).await;
        }
        self.send_ast(&db.doc(file_id)).await;
    }

    pub async fn update_doc(
        &self,
        uri: Uri,
        changes: Vec<TextDocumentContentChangeEvent>,
    ) -> Result<()> {
        let mut db = self.db.write().await;

        let file_id = Self::find_file(&db, &uri)?;
        for change in changes {
            // The server asks for whole documents, so a part of one comes
            // from a client that doesn't listen.
            let TextDocumentContentChangeEvent::TextDocumentContentChangeWholeDocument(change) =
                change
            else {
                return Err(request_failed("the server takes whole documents, not parts of them"));
            };
            db.update_doc_text(file_id, change.text)
        }
        let analyzed = db.analyze_workspace().map(|x| x.1).collect::<Vec<_>>();
        for file_id in analyzed {
            self.publish_diagnostics(&db.doc(file_id)).await;
        }
        self.send_ast(&db.doc(file_id)).await;
        Ok(())
    }

    /// The syntax tree of a document, which `:NvseInspect` of the Neovim
    /// plugin shows. Only a debug build sends it.
    async fn send_ast(&self, doc: &Doc<'_>) {
        if cfg!(debug_assertions) {
            self.client.send_notification::<AstNotification>(AstNotificationParams::new(doc)).await;
        }
    }

    pub async fn publish_diagnostics(&self, doc: &Doc<'_>) {
        self.client.publish_diagnostics(doc.meta.uri.clone(), lsp_diagnostics(doc), None).await;
    }

    pub fn find_file(db: &Database, uri: &Uri) -> Result<FileId> {
        db.find_file(uri).ok_or_else(|| request_failed(format!("failed to get document {uri}")))
    }
}

impl LanguageServer for Backend {
    async fn initialize(&self, params: InitializeParams) -> Result<InitializeResult> {
        *self.folders.write().await = workspace_folders(&params);

        let window = params.capabilities.window;
        let work_done_progress = window.and_then(|x| x.work_done_progress).unwrap_or(false);
        self.work_done_progress.store(work_done_progress, Ordering::Relaxed);

        let completion = params.capabilities.text_document.and_then(|x| x.completion);
        let snippets = completion.and_then(|x| x.completion_item?.snippet_support).unwrap_or(false);
        self.snippets.store(snippets, Ordering::Relaxed);

        Ok(InitializeResult {
            capabilities: ServerCapabilities {
                text_document_sync: Some(TextDocumentSync::Kind(TextDocumentSyncKind::Full)),
                completion_provider: Some(CompletionOptions {
                    trigger_characters: Some(vec![".".into()]),
                    completion_item: Some(ServerCompletionItemOptions {
                        label_details_support: Some(true),
                    }),
                    ..Default::default()
                }),
                definition_provider: Some(DefinitionProvider::Bool(true)),
                document_formatting_provider: Some(DocumentFormattingProvider::Bool(true)),
                hover_provider: Some(HoverProvider::Bool(true)),
                references_provider: Some(ReferencesProvider::Bool(true)),
                rename_provider: Some(RenameProvider::RenameOptions(RenameOptions {
                    prepare_provider: Some(true),
                    work_done_progress_options: Default::default(),
                })),
                semantic_tokens_provider: Some(semantic_tokens::capabilities()),
                ..Default::default()
            },
            server_info: Some(ServerInfo {
                name: env!("CARGO_PKG_NAME").into(),
                version: Some(env!("CARGO_PKG_VERSION").into()),
            }),
        })
    }

    async fn initialized(&self, _: InitializedParams) {
        let folders = self.folders.read().await.clone();
        if !folders.is_empty() {
            self.load_folders(&folders).await;
        }

        self.client.log_message(MessageType::Info, "NVSE LSP initialized").await;
    }

    async fn did_open(&self, params: DidOpenTextDocumentParams) {
        self.add_doc(params.text_document).await;
    }

    async fn did_change(&self, params: DidChangeTextDocumentParams) {
        let uri = params.text_document.text_document_identifier.uri;
        if let Err(err) = self.update_doc(uri, params.content_changes).await {
            self.client.show_message(MessageType::Error, err.message).await;
        }
    }

    async fn completion(&self, params: CompletionParams) -> Result<Option<CompletionResponse>> {
        let db = self.db.read().await;
        let pos_params = params.text_document_position_params;
        let doc = db.doc(Self::find_file(&db, &pos_params.text_document.uri)?);

        Ok(doc.completion(pos_params.position, self.snippets.load(Ordering::Relaxed)))
    }

    async fn formatting(&self, params: DocumentFormattingParams) -> Result<Option<Vec<TextEdit>>> {
        let db = self.db.read().await;
        let doc = db.doc(Self::find_file(&db, &params.text_document.uri)?);

        // The text only changes when the client applies the edit and says so.
        let res = format_edit(&doc, &params.options);
        drop(db);

        match res {
            Ok(edit) => Ok(Some(edit.into_iter().collect())),
            Err(err) => {
                let level = match err {
                    format::FormatError::SyntaxErrors => MessageType::Info,
                    format::FormatError::TokensChanged => MessageType::Error,
                };
                let uri = params.text_document.uri;
                self.client.log_message(level, format!("not formatting {uri}: {err}")).await;

                Ok(None)
            }
        }
    }

    async fn hover(&self, params: HoverParams) -> Result<Option<Hover>> {
        let db = self.db.read().await;
        let pos_params = params.text_document_position_params;
        let doc = db.doc(Self::find_file(&db, &pos_params.text_document.uri)?);

        Ok(doc.hover(pos_params.position))
    }

    async fn goto_definition(
        &self,
        params: DefinitionParams,
    ) -> Result<Option<DefinitionResponse>> {
        let db = self.db.read().await;
        let pos_params = params.text_document_position_params;
        let doc = db.doc(Self::find_file(&db, &pos_params.text_document.uri)?);

        Ok(doc.goto_def(pos_params.position))
    }

    async fn references(&self, params: ReferenceParams) -> Result<Option<Vec<Location>>> {
        let db = self.db.read().await;
        let pos_params = params.text_document_position_params;
        let doc = db.doc(Self::find_file(&db, &pos_params.text_document.uri)?);

        Ok(doc.refs(pos_params.position, params.context.include_declaration))
    }

    async fn prepare_rename(
        &self,
        params: TextDocumentPositionParams,
    ) -> Result<Option<PrepareRenameResult>> {
        let db = self.db.read().await;
        let doc = db.doc(Self::find_file(&db, &params.text_document.uri)?);

        let range = doc.prepare_rename(params.position);
        Ok(range.map_err(|x| request_failed(x.to_string()))?.map(PrepareRenameResult::Range))
    }

    async fn rename(&self, params: RenameParams) -> Result<Option<WorkspaceEdit>> {
        let db = self.db.read().await;
        let pos_params = params.text_document_position_params;
        let doc = db.doc(Self::find_file(&db, &pos_params.text_document.uri)?);

        let edit = doc.rename(pos_params.position, params.new_name);
        edit.map_err(|x| request_failed(x.to_string()))
    }

    async fn semantic_tokens_full(
        &self,
        params: SemanticTokensParams,
    ) -> Result<Option<SemanticTokens>> {
        let db = self.db.read().await;
        let doc = db.doc(Self::find_file(&db, &params.text_document.uri)?);

        Ok(Some(SemanticTokens { data: doc.semantic_tokens(), ..Default::default() }))
    }

    async fn shutdown(&self) -> Result<()> {
        self.shut_down.store(true, Ordering::Relaxed);
        Ok(())
    }
}

fn request_failed(msg: impl Into<Cow<'static, str>>) -> jsonrpc::Error {
    jsonrpc::Error {
        code: jsonrpc::ErrorCode::ServerError(i32::from(LspErrorCodes::RequestFailed).into()),
        message: msg.into(),
        data: None,
    }
}

/// The folders that a client has open when it starts the server. A client
/// that knows nothing of folders has at most the one root that the protocol
/// had before them.
fn workspace_folders(params: &InitializeParams) -> Vec<PathBuf> {
    let folders = match &params.workspace_folders_initialize_params.workspace_folders {
        Some(WorkspaceFolders::WorkspaceFolderList(folders)) => folders.as_slice(),
        Some(WorkspaceFolders::Null) | None => &[],
    };
    let mut uris = folders.iter().map(|x| &x.uri).collect_vec();
    if uris.is_empty() {
        #[expect(deprecated)]
        uris.extend(&params.root_uri);
    }

    // Only a file has a path to look for scripts in.
    let files = uris.into_iter().filter(|x| x.scheme() == "file");
    files.filter_map(|x| x.to_file_path().ok()).collect()
}

/// What the server has against a document, as a client takes it: each
/// diagnostic with what says so.
fn lsp_diagnostics(doc: &Doc<'_>) -> Vec<Diagnostic> {
    let lsp = |d: doc::Diagnostic| Diagnostic {
        range: Range::new(doc.pos_at(d.offset), doc.pos_at(d.offset + d.len)),
        severity: Some(match d.severity {
            Severity::Error => DiagnosticSeverity::Error,
            Severity::Warning => DiagnosticSeverity::Warning,
        }),
        message: d.msg.to_string().into(),
        source: Some(
            match d.source {
                DeclSource::User => "nvse-lsp",
                DeclSource::Bundled => "nvse-lsp (bundled declaration)",
                DeclSource::Override => "nvse-lsp (override)",
            }
            .into(),
        ),
        ..Default::default()
    };
    doc.diagnostics().map(lsp).collect()
}

/// The edit that formats a document, which a formatted document has none of.
fn format_edit(
    doc: &Doc<'_>,
    opts: &FormattingOptions,
) -> std::result::Result<Option<TextEdit>, format::FormatError> {
    let indent = if opts.insert_spaces { Indent::Spaces(opts.tab_size) } else { Indent::Tab };
    let formatted = doc.format(indent)?;
    // The edit replaces the whole text, so its end has to be exact: a
    // client would keep what a shorter range leaves.
    let range = Range::new(Position::new(0, 0), doc.lines.end());

    Ok(formatted.map(|new_text| TextEdit { range, new_text }))
}

/// How long a client has to make room for a progress. One that takes longer
/// is gone or doesn't answer at all, and nothing else ends the wait for it:
/// the server finishes what it is doing before it exits, also when the
/// client tells it to or closes its input.
const PROGRESS_CREATE_TIMEOUT: Duration = Duration::from_secs(1);

/// The progress of something the server does, if the client shows it.
#[derive(Debug)]
struct ProgressReporter(Option<OngoingProgress<Bounded, NotCancellable>>);

impl ProgressReporter {
    pub async fn report(&self, message: String, percentage: u32) {
        if let Some(progress) = &self.0 {
            progress.report_with_message(message, percentage).await;
        }
    }

    pub async fn end(self, message: String) {
        if let Some(progress) = self.0 {
            progress.finish_with_message(message).await;
        }
    }
}

struct AstNotification;

impl Notification for AstNotification {
    type Params = AstNotificationParams;

    const MESSAGE_DIRECTION: MessageDirection = MessageDirection::ServerToClient;
    const METHOD: LspNotificationMethod<'static> = LspNotificationMethod::Custom("nvse-lsp/ast");
}

#[derive(Serialize, Deserialize)]
struct AstNotificationParams {
    uri: Uri,
    ast: String,
}

impl AstNotificationParams {
    pub fn new(doc: &Doc<'_>) -> Self {
        Self { uri: doc.meta.uri.clone(), ast: doc.hir.node.syntax().tree_string(&doc.text) }
    }
}

#[cfg(test)]
mod tests {
    use std::path::PathBuf;

    use tower_lsp_server::gen_lsp_types::{
        Diagnostic, DiagnosticSeverity, FormattingOptions, InitializeParams, Message, Position,
        Range, Uri, WorkspaceFolder, WorkspaceFolders, WorkspaceFoldersInitializeParams,
    };

    use super::{format_edit, lsp_diagnostics, workspace_folders};
    use crate::{db::Database, test_support::add_doc};

    #[test]
    #[expect(deprecated)]
    fn the_workspace_is_the_folders_of_the_client() {
        let uri = |x: &str| Uri::parse(x).unwrap();
        let folder = |x: &str| WorkspaceFolder { uri: uri(x), name: "folder".into() };
        let params = |root: Option<&str>, folders: Option<WorkspaceFolders>| InitializeParams {
            root_uri: root.map(uri),
            workspace_folders_initialize_params: WorkspaceFoldersInitializeParams {
                workspace_folders: folders,
            },
            ..Default::default()
        };
        let list = |x: &[&str]| {
            Some(WorkspaceFolders::WorkspaceFolderList(x.iter().map(|x| folder(x)).collect()))
        };
        let paths = |x: &[&str]| x.iter().map(PathBuf::from).collect::<Vec<_>>();
        // A path that is one on Windows and elsewhere.
        let (a, b, c) = ("file:///C:/ws/a", "file:///C:/ws/b%20(x86)", "file:///C:/ws/c");
        let path = |x: &str| uri(x).to_file_path().unwrap();

        // Every folder, whatever the root is.
        let folders = workspace_folders(&params(Some(c), list(&[a, b])));
        assert_eq!(folders, [path(a), path(b)]);
        assert_eq!(workspace_folders(&params(None, list(&[a]))), [path(a)]);

        // A client without folders has a root, or nothing.
        for folders in [None, Some(WorkspaceFolders::Null), list(&[])] {
            assert_eq!(workspace_folders(&params(Some(c), folders.clone())), [path(c)]);
            assert_eq!(workspace_folders(&params(None, folders)), paths(&[]));
        }

        // What isn't a file has no scripts to look for.
        let folders = workspace_folders(&params(None, list(&["untitled:ws", a])));
        assert_eq!(folders, [path(a)]);
        assert_eq!(workspace_folders(&params(Some("vscode-vfs://github/a/b"), None)), paths(&[]));
    }

    /// What the client is told of a script: where, how bad, what, and what
    /// says so.
    fn published(
        db: &mut Database,
        text: &str,
    ) -> Vec<(Range, DiagnosticSeverity, String, Option<String>)> {
        let file_id = add_doc(db, "a", text);
        for _ in db.analyze_workspace() {}
        let doc = db.doc(file_id);
        let parts = |x: Diagnostic| {
            let Message::String(message) = x.message else { panic!("{:?}", x.message) };
            (x.range, x.severity.expect("no severity"), message, x.source)
        };
        lsp_diagnostics(&doc).into_iter().map(parts).collect()
    }

    #[test]
    fn a_diagnostic_is_published_with_where_it_is_and_what_says_it() {
        let at = |line, from, to| Range::new(Position::new(line, from), Position::new(line, to));
        let (error, warning) = (DiagnosticSeverity::Error, DiagnosticSeverity::Warning);
        let server = |of: &str| Some(format!("nvse-lsp{of}"));

        // What the parser has, as bad as it says.
        let text = "name a;\nfn () {\n  int x = 0b1a; ShowMessage(msg, 5.5);\n}";
        let said = published(&mut Database::new(), text);
        assert_eq!(said.len(), 2, "{said:?}");
        let msg = "'0b1a' is the number 1: the compiler reads no more of it".to_string();
        assert_eq!(said[0], (at(2, 10, 14), warning, msg, server("")));
        let msg = "parsing error: the duration of a message is a whole number".to_string();
        assert_eq!(said[1], (at(2, 33, 36), error, msg, server("")));

        // A name that is declared again, and what a script can't have.
        let said = published(&mut Database::new(), "name a;\nfn () { int count; string count; }");
        let msg = "Variable with this name already exists in this scope".to_string();
        assert_eq!(said, [(at(1, 26, 31), error, msg, server(""))]);
        let said = published(&mut Database::new(), "name a;\nfn () {}\n  GameMode {}");
        let msg = "Cannot have a function block and an event block in the same script";
        assert_eq!(said, [(at(2, 2, 10), error, msg.to_string(), server(""))]);

        // What the checker has, as far as what it rests on is to be trusted.
        let mut db = Database::new();
        db.load_functions();
        let text = "name a;\nfn () {\n  string s = 12;\n  Print(34);\n  ar_Append(56, 2);\n}";
        let said = published(&mut db, text);
        assert_eq!(said.len(), 3, "{said:?}");
        assert_eq!((said[0].0, said[0].1, &said[0].3), (at(2, 13, 15), error, &server("")));
        let bundled = server(" (bundled declaration)");
        assert_eq!((said[1].0, said[1].1, &said[1].3), (at(3, 8, 10), warning, &bundled));
        let overridden = server(" (override)");
        assert_eq!((said[2].0, said[2].1, &said[2].3), (at(4, 12, 14), error, &overridden));
        assert_eq!(said[0].2, "Cannot convert from 12 to string");
    }

    #[test]
    fn the_edit_covers_the_whole_text() {
        let mut db = Database::new();
        let file_id = add_doc(&mut db, "test", "name a;\r\nfn () {}   // 🙂!");

        let opts = FormattingOptions { tab_size: 4, insert_spaces: true, ..Default::default() };
        let edit = format_edit(&db.doc(file_id), &opts).unwrap().expect("an edit");
        // The emoji is two UTF-16 units.
        assert_eq!(edit.range, Range::new(Position::new(0, 0), Position::new(1, 17)));
        assert_eq!(edit.new_text, "name a;\r\nfn () {} // 🙂!\r\n");

        // A client counts the lines that a `\r` alone ends, and keeps what an
        // edit that ends on the first one leaves.
        let file_id = add_doc(&mut db, "test", "name a;\rfn () {}   // c\r\r");
        let edit = format_edit(&db.doc(file_id), &opts).unwrap().expect("an edit");
        assert_eq!(edit.range, Range::new(Position::new(0, 0), Position::new(3, 0)));
        assert_eq!(edit.new_text, "name a;\rfn () {} // c\r");
    }

    #[test]
    fn a_document_is_indented_with_what_the_client_asks_for() {
        let mut db = Database::new();
        let file_id = add_doc(&mut db, "test", "name a;\n\nfn () {\n\tfoo();\n}\n");
        let doc = db.doc(file_id);

        // A formatted document has no edit.
        let tabs = FormattingOptions { tab_size: 4, insert_spaces: false, ..Default::default() };
        assert_eq!(format_edit(&doc, &tabs), Ok(None));
        let spaces = FormattingOptions { tab_size: 2, insert_spaces: true, ..Default::default() };
        let edit = format_edit(&doc, &spaces).unwrap().expect("an edit");
        assert_eq!(edit.new_text, "name a;\n\nfn () {\n  foo();\n}\n");
    }
}
