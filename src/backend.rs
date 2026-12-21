use std::{
    borrow::Cow,
    fs,
    path::{Path, PathBuf},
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

        for file_id in db.files.ids() {
            self.publish_diagnostics(&db.doc(file_id)).await;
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

    pub async fn open_doc(&self, doc: TextDocumentItem) {
        let mut db = self.db.write().await;
        let synced = client_doc(&mut db, doc);
        self.publish_synced(&mut db, &synced).await;
        if let Some(file_id) = synced.file_id {
            self.send_ast(&db.doc(file_id)).await;
        }
    }

    pub async fn update_doc(
        &self,
        doc: VersionedTextDocumentIdentifier,
        changes: Vec<TextDocumentContentChangeEvent>,
    ) -> Result<()> {
        let mut db = self.db.write().await;
        let TextDocumentIdentifier { uri } = doc.text_document_identifier;
        // A `.txt` file that was no script when the client opened it is one
        // that the server doesn't have.
        if db.find_file(&uri).is_none() && !is_text_file(&uri) {
            return Err(request_failed(format!("failed to get document {uri}")));
        }

        let mut text = None;
        for change in changes {
            // The server asks for whole documents, so a part of one comes
            // from a client that doesn't listen.
            let TextDocumentContentChangeEvent::TextDocumentContentChangeWholeDocument(change) =
                change
            else {
                return Err(request_failed("the server takes whole documents, not parts of them"));
            };
            text = Some(change.text);
        }
        let Some(text) = text else { return Ok(()) };

        let language_id = workspace::LANGUAGE_ID.into();
        let doc = TextDocumentItem { uri, language_id, version: doc.version, text };
        let synced = client_doc(&mut db, doc);
        self.publish_synced(&mut db, &synced).await;
        if let Some(file_id) = synced.file_id {
            self.send_ast(&db.doc(file_id)).await;
        }
        Ok(())
    }

    pub async fn close_doc(&self, uri: Uri) {
        let folders = self.folders.read().await;
        let mut db = self.db.write().await;
        let synced = disk_doc(&mut db, &folders, &uri);
        self.publish_synced(&mut db, &synced).await;
    }

    /// Tells the client what follows from a document that it opened, changed
    /// or closed: no diagnostics under a URI that has none any more, and the
    /// ones of every file that is analyzed again for it.
    async fn publish_synced(&self, db: &mut Database, synced: &Synced) {
        if let Some(uri) = &synced.stale_uri {
            self.client.publish_diagnostics(uri.clone(), vec![], None).await;
        }

        let analyzed = db.analyze_workspace().map(|x| x.1).collect::<Vec<_>>();
        for file_id in analyzed {
            self.publish_diagnostics(&db.doc(file_id)).await;
        }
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

    /// The file of a document that a request is about, or none for a `.txt`
    /// file that is no script: the server has nothing to say of one. Any
    /// other document that the server doesn't have is one that the client
    /// never opened.
    pub fn find_file(db: &Database, uri: &Uri) -> Result<Option<FileId>> {
        match db.find_file(uri) {
            Some(file_id) => Ok(Some(file_id)),
            None if is_text_file(uri) => Ok(None),
            None => Err(request_failed(format!("failed to get document {uri}"))),
        }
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
        self.open_doc(params.text_document).await;
    }

    async fn did_change(&self, params: DidChangeTextDocumentParams) {
        if let Err(err) = self.update_doc(params.text_document, params.content_changes).await {
            self.client.show_message(MessageType::Error, err.message).await;
        }
    }

    async fn did_close(&self, params: DidCloseTextDocumentParams) {
        self.close_doc(params.text_document.uri).await;
    }

    async fn completion(&self, params: CompletionParams) -> Result<Option<CompletionResponse>> {
        let db = self.db.read().await;
        let pos_params = params.text_document_position_params;
        let Some(file_id) = Self::find_file(&db, &pos_params.text_document.uri)? else {
            return Ok(None);
        };

        let snippets = self.snippets.load(Ordering::Relaxed);
        Ok(db.doc(file_id).completion(pos_params.position, snippets))
    }

    async fn formatting(&self, params: DocumentFormattingParams) -> Result<Option<Vec<TextEdit>>> {
        let db = self.db.read().await;
        let Some(file_id) = Self::find_file(&db, &params.text_document.uri)? else {
            return Ok(None);
        };

        // The text only changes when the client applies the edit and says so.
        let res = format_edit(&db.doc(file_id), &params.options);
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
        let Some(file_id) = Self::find_file(&db, &pos_params.text_document.uri)? else {
            return Ok(None);
        };

        Ok(db.doc(file_id).hover(pos_params.position))
    }

    async fn goto_definition(
        &self,
        params: DefinitionParams,
    ) -> Result<Option<DefinitionResponse>> {
        let db = self.db.read().await;
        let pos_params = params.text_document_position_params;
        let Some(file_id) = Self::find_file(&db, &pos_params.text_document.uri)? else {
            return Ok(None);
        };

        Ok(db.doc(file_id).goto_def(pos_params.position))
    }

    async fn references(&self, params: ReferenceParams) -> Result<Option<Vec<Location>>> {
        let db = self.db.read().await;
        let pos_params = params.text_document_position_params;
        let Some(file_id) = Self::find_file(&db, &pos_params.text_document.uri)? else {
            return Ok(None);
        };

        Ok(db.doc(file_id).refs(pos_params.position, params.context.include_declaration))
    }

    async fn prepare_rename(
        &self,
        params: TextDocumentPositionParams,
    ) -> Result<Option<PrepareRenameResult>> {
        let db = self.db.read().await;
        let Some(file_id) = Self::find_file(&db, &params.text_document.uri)? else {
            return Ok(None);
        };

        let range = db.doc(file_id).prepare_rename(params.position);
        Ok(range.map_err(|x| request_failed(x.to_string()))?.map(PrepareRenameResult::Range))
    }

    async fn rename(&self, params: RenameParams) -> Result<Option<WorkspaceEdit>> {
        let db = self.db.read().await;
        let pos_params = params.text_document_position_params;
        let Some(file_id) = Self::find_file(&db, &pos_params.text_document.uri)? else {
            return Ok(None);
        };

        let edit = db.doc(file_id).rename(pos_params.position, params.new_name);
        edit.map_err(|x| request_failed(x.to_string()))
    }

    async fn semantic_tokens_full(
        &self,
        params: SemanticTokensParams,
    ) -> Result<Option<SemanticTokens>> {
        let db = self.db.read().await;
        let Some(file_id) = Self::find_file(&db, &params.text_document.uri)? else {
            return Ok(None);
        };

        let data = db.doc(file_id).semantic_tokens();
        Ok(Some(SemanticTokens { data, ..Default::default() }))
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

/// What became of a document that the client opened, changed or closed.
#[derive(Debug, PartialEq)]
struct Synced {
    /// The file of the document, if it is a script.
    file_id: Option<FileId>,
    /// The URI that the client has the diagnostics of the file under and is
    /// to have none under: the file is gone, or the client spells its URI
    /// another way now.
    stale_uri: Option<Uri>,
}

/// Whether a document is a `.txt` file, which only its text makes a script.
fn is_text_file(uri: &Uri) -> bool {
    workspace::is_text_file(Path::new(uri.path()))
}

/// Makes the database have a document as the client has it: its file with
/// the text for a script, and no file for what is none.
fn client_doc(db: &mut Database, doc: TextDocumentItem) -> Synced {
    if workspace::is_open_script(Path::new(doc.uri.path()), &doc.text) {
        // The file is the client's from here on, under the URI that the
        // client has for it. What was published under another one stays with
        // a client that doesn't take the two for the same file.
        let old_uri = db.find_file(&doc.uri).map(|x| db[x].meta.uri.clone());
        let stale_uri = old_uri.filter(|x| *x != doc.uri);
        Synced { file_id: Some(db.add_doc(doc)), stale_uri }
    } else {
        remove_doc(db, &doc.uri)
    }
}

/// Makes the database have a document as the disk has it, which is what a
/// document is once the client closes it: the file that a search of the
/// folders finds, with its text, and no file for what none finds.
fn disk_doc(db: &mut Database, folders: &[PathBuf], uri: &Uri) -> Synced {
    let path = uri.to_file_path().ok();
    let text = path.as_ref().and_then(|x| workspace::script_text(folders, x));
    let (Some(path), Some(text)) = (path, text) else { return remove_doc(db, uri) };

    let file_id = match db.find_file(uri) {
        Some(file_id) => {
            // What the client saved is what the server has already.
            if *db[file_id].text != *text {
                db.update_doc_text(file_id, text);
            }
            file_id
        }
        None => db.add_doc(workspace::text_document(&path, text)),
    };
    Synced { file_id: Some(file_id), stale_uri: None }
}

/// Takes the file of a document that is no script out of the database, if it
/// is in it.
fn remove_doc(db: &mut Database, uri: &Uri) -> Synced {
    let file_id = db.find_file(uri);
    let stale_uri = file_id.map(|x| db[x].meta.uri.clone());
    if let Some(file_id) = file_id {
        db.remove_doc(file_id);
    }
    Synced { file_id: None, stale_uri }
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
        Range, TextDocumentItem, Uri, WorkspaceFolder, WorkspaceFolders,
        WorkspaceFoldersInitializeParams,
    };

    use super::{
        Backend, Synced, client_doc, disk_doc, format_edit, lsp_diagnostics, workspace_folders,
    };
    use crate::{
        db::Database,
        test_support::{Folder, add_doc},
    };

    /// A document as a client has it.
    fn doc(uri: &Uri, text: &str) -> TextDocumentItem {
        let language_id = "nvsescript".into();
        TextDocumentItem { uri: uri.clone(), language_id, version: 1, text: text.into() }
    }

    #[test]
    fn a_text_file_is_a_script_for_as_long_as_its_text_is_one() {
        let uri = |x: &str| Uri::parse(&format!("file:///C:/ws/{x}")).unwrap();
        let mut db = Database::new();
        let caller = client_doc(&mut db, doc(&uri("a.gek"), "name a;\nfn () { lib(\"\"); }"));
        let caller = caller.file_id.expect("a script");
        let nothing = Synced { file_id: None, stale_uri: None };

        // Notes are nothing to the server, and nothing is said of them.
        let notes = uri("lib.txt");
        assert_eq!(client_doc(&mut db, doc(&notes, "Name: My Mod")), nothing);
        assert_eq!(db.find_file(&notes), None);
        assert!(matches!(Backend::find_file(&db, &notes), Ok(None)));
        assert_eq!(client_doc(&mut db, doc(&notes, "name lib")), nothing);

        // They are a script from the edit that makes them one, which the
        // files that call it are checked against.
        let synced = client_doc(&mut db, doc(&notes, "name lib;\nfn (int x) {}"));
        let lib = synced.file_id.expect("a script");
        assert_eq!(synced.stale_uri, None);
        assert!(matches!(Backend::find_file(&db, &notes), Ok(Some(x)) if x == lib));
        for _ in db.analyze_workspace() {}
        assert_eq!(db[caller].type_diagnostics.len(), 1);

        // And none from the edit that makes them something else, which
        // leaves the client with diagnostics of a script to forget.
        let gone = Synced { file_id: None, stale_uri: Some(notes.clone()) };
        assert_eq!(client_doc(&mut db, doc(&notes, "name lib\nfn (int x) {}")), gone);
        assert_eq!(db.find_file(&notes), None);
        for _ in db.analyze_workspace() {}
        assert_eq!(db[caller].type_diagnostics, []);
        assert_eq!(client_doc(&mut db, doc(&notes, "")), nothing);
    }

    #[test]
    fn a_file_of_scripts_alone_is_a_script_whatever_its_text_is() {
        let uri = |x: &str| Uri::parse(&format!("file:///C:/ws/{x}")).unwrap();
        let mut db = Database::new();

        // A script that is still being typed, and what a client takes for
        // one.
        for file in ["a.gek", "b.GECK", "c", "untitled.esp"] {
            for text in ["", "nam", "Name: My Mod", "name a;"] {
                let synced = client_doc(&mut db, doc(&uri(file), text));
                assert!(synced.file_id.is_some() && synced.stale_uri.is_none(), "{file}: {text:?}");
            }
        }
        // A document that the client never opened is its mistake.
        assert!(Backend::find_file(&db, &uri("never.gek")).is_err());
        assert!(matches!(Backend::find_file(&db, &uri("never.txt")), Ok(None)));
    }

    #[test]
    fn a_file_that_is_opened_under_another_uri_is_forgotten_under_the_old_one() {
        let mut db = Database::new();
        let server = Uri::parse("file:///C:/ws%20(x86)/a.txt").unwrap();
        let client = Uri::parse("file:///C%3A/ws%20%28x86%29/a.txt").unwrap();
        let file_id = db.add_doc(doc(&server, "name a;"));

        let synced = client_doc(&mut db, doc(&client, "name a;"));
        assert_eq!(synced, Synced { file_id: Some(file_id), stale_uri: Some(server.clone()) });
        assert_eq!(client_doc(&mut db, doc(&client, "name a;")).stale_uri, None);
        // A file that is gone is forgotten under the URI that it has.
        let synced = client_doc(&mut db, doc(&server, "notes"));
        assert_eq!(synced, Synced { file_id: None, stale_uri: Some(client) });
    }

    #[test]
    fn a_closed_document_is_what_the_disk_has_of_it() {
        let script = "name a;\nfn () {}";
        let folder = Folder::new("close", &[
            ("ws/a.gek", script),
            ("ws/b.txt", "name b;\nfn () {}"),
            ("ws/notes.txt", "Name: My Mod"),
            ("other/c.gek", "name c;\nfn () {}"),
        ]);
        let folders = [folder.0.join("ws")];
        let uri = |x: &str| Uri::from_file_path(folder.0.join(x)).unwrap();
        let close = |db: &mut Database, file: &str| disk_doc(db, &folders, &uri(file));
        let gone = |file: &str| Synced { file_id: None, stale_uri: Some(uri(file)) };
        let nothing = Synced { file_id: None, stale_uri: None };
        let mut db = Database::new();

        // What the client did not save is gone with the document.
        let a = client_doc(&mut db, doc(&uri("ws/a.gek"), "name a;\nfn () { x = 1; }")).file_id;
        assert_eq!(close(&mut db, "ws/a.gek"), Synced { file_id: a, stale_uri: None });
        assert_eq!(&*db[a.unwrap()].text, script);
        // And what it saved is what the server has, which is not analyzed
        // again for it.
        for _ in db.analyze_workspace() {}
        assert_eq!(close(&mut db, "ws/a.gek"), Synced { file_id: a, stale_uri: None });
        assert!(!db[a.unwrap()].meta.modified);

        // A file that no search of the folders finds is no file of the
        // server: one of another folder, and one that is no more.
        assert!(client_doc(&mut db, doc(&uri("other/c.gek"), "name c;")).file_id.is_some());
        assert_eq!(close(&mut db, "other/c.gek"), gone("other/c.gek"));
        std::fs::remove_file(folder.0.join("ws/a.gek")).unwrap();
        assert_eq!(close(&mut db, "ws/a.gek"), gone("ws/a.gek"));
        assert_eq!(db.files.ids().count(), 0);

        // A text file is what the disk has of it too: notes that were a
        // script to the client, and a script that was notes to it.
        assert!(client_doc(&mut db, doc(&uri("ws/notes.txt"), "name notes;")).file_id.is_some());
        assert_eq!(close(&mut db, "ws/notes.txt"), gone("ws/notes.txt"));
        assert_eq!(client_doc(&mut db, doc(&uri("ws/b.txt"), "to do")), nothing);
        let b = close(&mut db, "ws/b.txt").file_id.expect("a script");
        assert_eq!(&*db[b].text, "name b;\nfn () {}");
        // And nothing, for what was nothing and is nothing.
        assert_eq!(close(&mut db, "ws/notes.txt"), nothing);
        assert_eq!(close(&mut db, "ws/never.gek"), nothing);
    }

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
