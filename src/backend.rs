use std::{
    borrow::Cow,
    fs,
    path::{Path, PathBuf},
    sync::{
        Arc,
        atomic::{AtomicBool, Ordering},
    },
    time,
};

use itertools::Itertools;
use serde::{Deserialize, Serialize};
use tokio::sync::RwLock;
use tower_lsp::{
    Client, LanguageServer,
    jsonrpc::{self, Result},
    lsp_types::{
        notification::{Notification, Progress},
        request::WorkDoneProgressCreate,
        *,
    },
};

use crate::{
    ast::AstNode,
    db::{Database, FileId},
    doc::Doc,
    features::*,
};

#[derive(Debug)]
pub struct Backend {
    client: Client,
    root_path: Arc<RwLock<Option<PathBuf>>>,
    /// Whether the client shows the progress of what the server does.
    work_done_progress: AtomicBool,
    db: Arc<RwLock<Database>>,
}

impl Backend {
    pub fn new(client: Client) -> Self {
        // What the game and its plugins declare is known to every script,
        // whether or not the client opens a folder.
        let mut db = Database::new();
        db.load_json();

        Self {
            client,
            root_path: Arc::new(None.into()),
            work_done_progress: AtomicBool::new(false),
            db: Arc::new(db.into()),
        }
    }

    pub async fn load_folder(&self, path: impl AsRef<Path>) {
        let mut db = self.db.write().await;
        let files = walkdir::WalkDir::new(path)
            .into_iter()
            .filter_map(|x| x.ok())
            .filter(|x| x.path().is_file() && has_extension(x.path(), &SCRIPT_EXTENSIONS))
            .collect_vec();

        let total = files.len();
        let start = time::Instant::now();
        let progress =
            self.progress("loadWorkspace", "Loading Workspace", Some(format!("0 / {total}"))).await;

        for (i, e) in files.iter().enumerate() {
            let path = e.path();

            progress
                .report(
                    Some(format!("{}: {i} / {total}", path.display())),
                    Some((i * 100 / total) as u32),
                )
                .await;

            match fs::read_to_string(path) {
                Ok(text) => {
                    if is_script(path, &text) {
                        db.add_doc(TextDocumentItem {
                            uri: Url::from_file_path(path).unwrap(),
                            language_id: "NVSEScript".into(),
                            version: 0,
                            text,
                        });
                    }
                }
                Err(err) => {
                    self.client
                        .log_message(
                            MessageType::ERROR,
                            format!("failed to load '{}': {err}", path.display()),
                        )
                        .await;
                }
            }
        }

        progress
            .end(Some(format!("Finished loading workspace {} ms", start.elapsed().as_millis())))
            .await;

        let start = time::Instant::now();
        let progress = self
            .progress("analyzeWorkspace", "Analyzing Workspace", Some(format!("0 / {total}")))
            .await;

        let mut i = 0usize;
        for (total, _doc) in db.analyze_workspace() {
            i += 1;
            progress.report(Some(format!("{i} / {total}")), Some((i * 100 / total) as _)).await;
        }

        progress
            .end(Some(format!("Finished analyzing workspace {} ms", start.elapsed().as_millis())))
            .await;

        for (i, _) in db.files.iter().enumerate() {
            self.publish_diagnostics(&db.doc(FileId(i))).await;
        }
    }

    async fn progress(
        &self,
        token: &str,
        title: &str,
        message: Option<String>,
    ) -> ProgressReporter<'_> {
        let shown = self.work_done_progress.load(Ordering::Relaxed);
        ProgressReporter::start(&self.client, shown, token, title.into(), message, Some(0)).await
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
        #[cfg(debug_assertions)]
        self.client
            .send_notification::<AstNotification>(AstNotificationParams::new(&db.doc(file_id)))
            .await;
    }

    pub async fn update_doc(
        &self,
        uri: Url,
        changes: Vec<TextDocumentContentChangeEvent>,
    ) -> Result<()> {
        let mut db = self.db.write().await;

        let file_id = Self::find_file(&db, &uri)?;
        for change in changes {
            db.update_doc_text(file_id, change.text)
        }
        let analyzed = db.analyze_workspace().map(|x| x.1).collect::<Vec<_>>();
        for file_id in analyzed {
            self.publish_diagnostics(&db.doc(file_id)).await;
        }
        let doc = db.doc(file_id);
        #[cfg(debug_assertions)]
        self.client.send_notification::<AstNotification>(AstNotificationParams::new(&doc)).await;
        Ok(())
    }

    pub async fn publish_diagnostics(&self, doc: &Doc<'_>) {
        self.client
            .publish_diagnostics(doc.meta.uri.clone(), doc.diagnostics().collect(), None)
            .await;
    }

    pub fn find_file(db: &Database, uri: &Url) -> Result<FileId> {
        db.find_file(uri).ok_or_else(|| request_failed(format!("failed to get document {uri}")))
    }
}

#[tower_lsp::async_trait]
impl LanguageServer for Backend {
    async fn initialize(&self, params: InitializeParams) -> Result<InitializeResult> {
        *self.root_path.write().await = params.root_uri.and_then(|x| x.to_file_path().ok());

        let window = params.capabilities.window;
        let work_done_progress = window.and_then(|x| x.work_done_progress).unwrap_or(false);
        self.work_done_progress.store(work_done_progress, Ordering::Relaxed);

        Ok(InitializeResult {
            capabilities: ServerCapabilities {
                text_document_sync: Some(TextDocumentSyncCapability::Kind(
                    TextDocumentSyncKind::FULL,
                )),
                completion_provider: Some(CompletionOptions {
                    trigger_characters: Some(vec![".".into()]),
                    completion_item: Some(CompletionOptionsCompletionItem {
                        label_details_support: Some(true),
                    }),
                    ..Default::default()
                }),
                definition_provider: Some(OneOf::Left(true)),
                document_formatting_provider: Some(OneOf::Left(true)),
                hover_provider: Some(HoverProviderCapability::Simple(true)),
                references_provider: Some(OneOf::Left(true)),
                rename_provider: Some(OneOf::Right(RenameOptions {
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
        if let Some(root_path) = self.root_path.read().await.as_ref() {
            self.load_folder(root_path).await;
        }

        self.client.log_message(MessageType::INFO, "NVSE LSP initialized").await;
    }

    async fn did_open(&self, params: DidOpenTextDocumentParams) {
        self.add_doc(params.text_document).await;
    }

    async fn did_change(&self, params: DidChangeTextDocumentParams) {
        if let Err(err) = self.update_doc(params.text_document.uri, params.content_changes).await {
            self.client.show_message(MessageType::ERROR, err.message).await;
        }
    }

    async fn completion(&self, params: CompletionParams) -> Result<Option<CompletionResponse>> {
        let db = self.db.read().await;
        let pos_params = params.text_document_position;
        let doc = db.doc(Self::find_file(&db, &pos_params.text_document.uri)?);

        Ok(doc.completion(pos_params.position))
    }

    async fn formatting(&self, params: DocumentFormattingParams) -> Result<Option<Vec<TextEdit>>> {
        let db = self.db.read().await;
        let doc = db.doc(Self::find_file(&db, &params.text_document.uri)?);

        // The text only changes when the client applies the edit and says so.
        let res = doc.format(&params.options);
        drop(db);

        match res {
            Ok(edit) => Ok(Some(edit.into_iter().collect())),
            Err(err) => {
                let level = match err {
                    format::FormatError::SyntaxErrors => MessageType::INFO,
                    format::FormatError::TokensChanged => MessageType::ERROR,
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
        params: GotoDefinitionParams,
    ) -> Result<Option<GotoDefinitionResponse>> {
        let db = self.db.read().await;
        let pos_params = params.text_document_position_params;
        let doc = db.doc(Self::find_file(&db, &pos_params.text_document.uri)?);

        Ok(doc.goto_def(pos_params.position))
    }

    async fn references(&self, params: ReferenceParams) -> Result<Option<Vec<Location>>> {
        let db = self.db.read().await;
        let doc = db.doc(Self::find_file(&db, &params.text_document_position.text_document.uri)?);

        Ok(doc.refs(params.text_document_position.position, params.context.include_declaration))
    }

    async fn prepare_rename(
        &self,
        params: TextDocumentPositionParams,
    ) -> Result<Option<PrepareRenameResponse>> {
        let db = self.db.read().await;
        let doc = db.doc(Self::find_file(&db, &params.text_document.uri)?);

        let range = doc.prepare_rename(params.position);
        Ok(range.map_err(|x| request_failed(x.to_string()))?.map(PrepareRenameResponse::Range))
    }

    async fn rename(&self, params: RenameParams) -> Result<Option<WorkspaceEdit>> {
        let db = self.db.read().await;
        let doc = db.doc(Self::find_file(&db, &params.text_document_position.text_document.uri)?);

        let edit = doc.rename(params.text_document_position.position, params.new_name);
        edit.map_err(|x| request_failed(x.to_string()))
    }

    async fn semantic_tokens_full(
        &self,
        params: SemanticTokensParams,
    ) -> Result<Option<SemanticTokensResult>> {
        let db = self.db.read().await;
        let doc = db.doc(Self::find_file(&db, &params.text_document.uri)?);

        Ok(Some(SemanticTokensResult::Tokens(SemanticTokens {
            data: doc.semantic_tokens(),
            ..Default::default()
        })))
    }

    async fn shutdown(&self) -> Result<()> {
        Ok(())
    }
}

fn request_failed(msg: impl Into<Cow<'static, str>>) -> jsonrpc::Error {
    jsonrpc::Error {
        code: jsonrpc::ErrorCode::ServerError(lsp_types::error_codes::REQUEST_FAILED),
        message: msg.into(),
        data: None,
    }
}

/// The extensions of the files that scripts are kept in.
const SCRIPT_EXTENSIONS: [&str; 3] = ["gek", "geck", "txt"];

fn has_extension(path: &Path, extensions: &[&str]) -> bool {
    let extension = path.extension().and_then(|x| x.to_str());
    extension.is_some_and(|x| extensions.iter().any(|y| x.eq_ignore_ascii_case(y)))
}

/// Whether a file that scripts are kept in has a script in the new syntax.
/// xNVSE gives a script to the new compiler when its text starts with `name`,
/// in any case and with nothing before it, which no script in the old syntax
/// does. A `.txt` file can be anything, like a readme that starts with
/// `Name: My Mod`, so it also has to go on as a script does: with a word and
/// a `;`.
fn is_script(path: &Path, text: &str) -> bool {
    let Some((name, after_name)) = text.split_at_checked(4) else { return false };
    if !name.eq_ignore_ascii_case("name") {
        return false;
    }
    if !has_extension(path, &["txt"]) {
        return true;
    }

    let word = after_name.trim_start();
    let after_word = word.trim_start_matches(|x: char| x.is_alphanumeric() || x == '_');
    word.len() < after_name.len()
        && after_word.len() < word.len()
        && after_word.trim_start().starts_with(';')
}

/// The progress of something the server does, as the client shows it.
#[derive(Debug)]
struct ProgressReporter<'a> {
    /// What the client knows the progress by, if it shows it.
    token: Option<NumberOrString>,
    client: &'a Client,
}

impl<'a> ProgressReporter<'a> {
    /// Starts a progress. A client shows it when it says that it shows any
    /// (`shown`), and then makes room for this one when it is asked to.
    pub async fn start(
        client: &'a Client,
        shown: bool,
        token: &str,
        title: String,
        message: Option<String>,
        percentage: Option<u32>,
    ) -> Self {
        let token = NumberOrString::String(token.into());
        let params = WorkDoneProgressCreateParams { token: token.clone() };
        let created = shown && client.send_request::<WorkDoneProgressCreate>(params).await.is_ok();

        let this = Self { token: created.then_some(token), client };
        this.send(WorkDoneProgress::Begin(WorkDoneProgressBegin {
            title,
            cancellable: Some(false),
            message,
            percentage,
        }))
        .await;

        this
    }

    pub async fn report(&self, message: Option<String>, percentage: Option<u32>) {
        self.send(WorkDoneProgress::Report(WorkDoneProgressReport {
            cancellable: Some(false),
            message,
            percentage,
        }))
        .await;
    }

    pub async fn end(self, message: Option<String>) {
        self.send(WorkDoneProgress::End(WorkDoneProgressEnd { message })).await;
    }

    async fn send(&self, value: WorkDoneProgress) {
        let Some(token) = self.token.clone() else { return };
        let value = ProgressParamsValue::WorkDone(value);
        self.client.send_notification::<Progress>(ProgressParams { token, value }).await;
    }
}

struct AstNotification;

impl Notification for AstNotification {
    type Params = AstNotificationParams;

    const METHOD: &'static str = "nvse-lsp/ast";
}

#[derive(Serialize, Deserialize)]
struct AstNotificationParams {
    uri: Url,
    ast: String,
}

impl AstNotificationParams {
    pub fn new(doc: &Doc<'_>) -> Self {
        Self { uri: doc.meta.uri.clone(), ast: doc.hir.node.syntax().tree_string(&doc.text) }
    }
}

#[cfg(test)]
mod test {
    use std::path::Path;

    use super::is_script;

    #[test]
    fn a_script_starts_with_name() {
        for text in ["name a;\nfn () {}", "Name a;", "NAME a", "name"] {
            assert!(is_script(Path::new("a.gek"), text), "{text:?}");
            assert!(is_script(Path::new("a.GECK"), text), "{text:?}");
        }

        // The game gives every one of these to the old compiler.
        let old = "scn a\nbegin GameMode\nend";
        for text in ["", "nam", old, "ScriptName a", "// A header.\nname a;", "\nname a;"] {
            assert!(!is_script(Path::new("a.gek"), text), "{text:?}");
            assert!(!is_script(Path::new("a.txt"), text), "{text:?}");
        }
        assert!(!is_script(Path::new("a.gek"), "\u{feff}name a;"));
    }

    #[test]
    fn a_text_file_goes_on_as_a_script_does() {
        // A block type is as good a name as any to the game.
        for text in ["name a;\nfn () {}", "Name a ;", "name\na;", "name OnSell;", "name счёт_2;"]
        {
            assert!(is_script(Path::new("a.txt"), text), "{text:?}");
            assert!(is_script(Path::new("a.TXT"), text), "{text:?}");
        }

        let readmes = ["Name: My Mod", "name of the game: notes", "Names\n", "name—a;"];
        for text in readmes.into_iter().chain(["names a;", "name a", "name;", "name ;", "name"]) {
            assert!(!is_script(Path::new("a.txt"), text), "{text:?}");
        }
    }
}
