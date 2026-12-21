//! What the tests of more than one module set a script up with.

use std::{
    env, fs,
    path::{Path, PathBuf},
    process,
};

use itertools::Itertools;
use tower_lsp_server::gen_lsp_types::{Position, TextDocumentItem, Uri};
use walkdir::WalkDir;

use crate::db::{Database, FileId};

/// Where the cursor is in a script of [`open_files`].
const MARKER: char = '§';

/// A script whose function has the statements.
pub fn in_fn(stmts: &str) -> String {
    format!("name a; fn () {{ {stmts} }}")
}

/// Opens a script as the file of a name. A file that has the name already
/// takes the text in place of its own.
pub fn add_doc(db: &mut Database, name: &str, text: &str) -> FileId {
    db.add_doc(TextDocumentItem {
        uri: Uri::parse(&format!("file:///{name}")).unwrap(),
        language_id: "NVSEScript".into(),
        version: 0,
        text: text.into(),
    })
}

/// Opens the files of a workspace, named `a`, `b` and so on, in a database
/// that has what the workspace knows, and analyzes them. One of the files
/// has a marker, whose position comes with its file.
pub fn open_files(db: &mut Database, files: &[&str]) -> (FileId, Position) {
    let mut marker = None;

    for (file, name) in files.iter().zip('a'..) {
        let file_id = add_doc(db, &name.to_string(), &file.replace(MARKER, ""));

        if let Some((before, _)) = file.split_once(MARKER) {
            let line = before.matches('\n').count() as u32;
            let character = before.rsplit('\n').next().unwrap().encode_utf16().count() as u32;
            marker = Some((file_id, Position { line, character }));
        }
    }
    for _ in db.analyze_workspace() {}

    marker.expect("no marker")
}

/// A workspace of the files of [`open_files`] that knows the commands.
pub fn workspace(files: &[&str]) -> (Database, FileId, Position) {
    let mut db = Database::new();
    db.load_functions();
    let (file_id, pos) = open_files(&mut db, files);

    (db, file_id, pos)
}

/// A script for every way a rule contains itself, each nested `n` times.
pub fn nested_scripts(n: usize) -> Vec<String> {
    let nest = |open: &str, inner: &str, close: &str| {
        format!("{}{inner}{}", open.repeat(n), close.repeat(n))
    };
    let exprs = [
        nest("(", "1", ")"),
        nest("!", "1", ""),
        nest("", "1", " + 1"),
        nest("y = ", "1", ""),
        nest("", "a", " ? 1 : 2"),
        nest("a ? 1 : (", "2", ")"),
        nest("", "f", ".a()"),
        nest("", "f", ".a"),
        nest("", "f", "[0]"),
        nest("f(", "1", ")"),
        nest("[", "1", "]"),
        nest("{1::", "2", "}"),
        nest("fn () -> ", "1", ""),
        nest("fn () { return ", "1", "; }"),
        nest("\"${", "1", "}\""),
    ];
    let stmts = [
        nest("{", "", "}"),
        nest("if (x) {", "", "}"),
        nest("if (x) {} else ", "{}", ""),
        nest("while (x) {", "", "}"),
    ];

    let exprs = exprs.iter().map(|x| format!("x = {x};"));
    exprs.chain(stmts).map(|x| in_fn(&x)).collect()
}

/// A folder of files to point a command or a server at, which is gone when
/// the test that made it is done.
pub struct Folder(pub PathBuf);

impl Folder {
    /// Makes a folder of a name that no other test has, and the files of it.
    pub fn new(name: &str, files: &[(&str, &str)]) -> Self {
        let folder = Self(env::temp_dir().join(format!("nvse-lsp-{}-{name}", process::id())));
        for (file, text) in files {
            folder.write(file, text.as_bytes());
        }
        folder
    }

    pub fn write(&self, file: &str, text: &[u8]) {
        let path = self.0.join(file);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, text).unwrap();
    }
}

impl Drop for Folder {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

/// A file of `test_data`.
pub struct Fixture {
    /// Its path from `test_data`, with a `/` between its parts.
    pub name: String,
    pub text: String,
}

/// The files of `test_data` with an extension, in the order of their names:
/// `gek` for the scripts, and `txt` for the ones in the old syntax.
pub fn fixtures(extension: &str) -> Vec<Fixture> {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("test_data");
    let files = WalkDir::new(&root)
        .sort_by_file_name()
        .into_iter()
        .map(|x| x.expect("failed to read `test_data`"))
        .filter(|x| x.file_type().is_file())
        .filter(|x| x.path().extension().is_some_and(|x| x == extension));

    let fixtures = files
        .map(|x| {
            let path = x.path().strip_prefix(&root).unwrap();
            let name = path.components().map(|x| x.as_os_str().to_string_lossy()).join("/");
            let text = fs::read_to_string(x.path()).expect("failed to read a file of `test_data`");
            Fixture { name, text }
        })
        .collect_vec();
    assert!(!fixtures.is_empty(), "`test_data` has no `.{extension}` file");
    fixtures
}
