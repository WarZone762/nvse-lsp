pub mod completion;
pub mod format;
pub mod goto;
pub mod hover;
pub mod rename;
pub mod semantic_tokens;

#[cfg(test)]
mod test {
    use std::thread;

    use tower_lsp_server::gen_lsp_types::{FormattingOptions, Position, TextDocumentItem, Uri};

    use crate::{
        STACK_SIZE,
        db::{Database, FileId},
        parser::{Parser, test::nested_scripts},
        tree_builder::parse_str,
    };

    const MARKER: char = '§';

    /// A workspace of the files, named `a`, `b` and so on, that knows the
    /// commands. One of the files has a marker, whose position comes with
    /// its file.
    pub fn workspace(files: &[&str]) -> (Database, FileId, Position) {
        let mut db = Database::new();
        db.load_functions();
        let (file_id, pos) = open_files(&mut db, files);

        (db, file_id, pos)
    }

    /// Opens the files of a workspace in a database that has what the
    /// workspace knows.
    pub fn open_files(db: &mut Database, files: &[&str]) -> (FileId, Position) {
        let mut marker = None;

        for (file, name) in files.iter().zip('a'..) {
            let file_id = db.add_doc(TextDocumentItem {
                uri: Uri::parse(&format!("file:///{name}")).unwrap(),
                language_id: "NVSEScript".into(),
                version: 0,
                text: file.replace(MARKER, ""),
            });

            if let Some((before, _)) = file.split_once(MARKER) {
                let line = before.matches('\n').count() as u32;
                let character = before.rsplit('\n').next().unwrap().encode_utf16().count() as u32;
                marker = Some((file_id, Position { line, character }));
            }
        }
        for _ in db.analyze_workspace() {}

        marker.expect("no marker")
    }

    /// Opens a script and asks for everything a client asks for, at the end
    /// of the script and on its last character.
    fn open(text: &str) {
        let mut db = Database::new();
        let file_id = db.add_doc(TextDocumentItem {
            uri: Uri::parse("file:///a").unwrap(),
            language_id: "NVSEScript".into(),
            version: 0,
            text: text.into(),
        });
        for _ in db.analyze_workspace() {}
        let doc = db.doc(file_id);

        let _ = doc.diagnostics().count();
        let _ = doc.semantic_tokens();
        let _ = doc.format(&FormattingOptions {
            tab_size: 4,
            insert_spaces: true,
            ..Default::default()
        });

        let end = doc.pos_at(text.chars().count() as u32);
        for character in [end.character, end.character.saturating_sub(1)] {
            let pos = Position { character, ..end };
            let _ = doc.completion(pos, true);
            let _ = doc.hover(pos);
            let _ = doc.goto_def(pos);
            let _ = doc.refs(pos, true);
            let _ = doc.prepare_rename(pos);
            let _ = doc.rename(pos, "renamed".into());
        }
    }

    #[test]
    fn a_script_can_be_typed() {
        let text = r#"name Скрипт;
#version("nvse", 6, 3, 5)
int count, total;
fn () {
fn helper(int a, array arr) {
    for (int i = 0; i < a; i++) { count += arr[i] * -2; }
    for ([int k, _] in arr) { if (k in [1, 2] && !-$k) { continue; } else if (k not in arr) { break; } }
    match (a) { 1 -> { return "a\nb ${count + 1} мир\\"; } n: n > 0xFF -> {} _ -> {} }
    счёт = count ? {1::2} : player.GetAV("Health");
    ref f = fn (string s) -> s + "привет" + player; // конец
    while (count) { count--; }
};
helper(1, [2]);
}
GameMode { count = null; // ок
}
MenuMode::1012 {}
"#;
        // The whole script parses, which is what it takes for the formatter
        // to run on it.
        assert!(parse_str(text).1.is_empty());

        for (end, _) in text.char_indices() {
            open(&text[..end]);
        }
        open(text);
    }

    #[test]
    fn a_script_with_errors_can_be_typed() {
        // What the compiler rejects is still a script to the server.
        let text = r#"name OnSell;
#version("nvse" 6)
int count = 0;
fn () {
    /* ок */ string s = "a\tb ${count +
1} мир\
";
    ++count; x = +count; y = [1 2,]; f()().g[0].h++ ++;
    for (i = 0;; ) { match (i) { int n -> {} _ -> {} _ -> {} } }
    for ([[int k], int v, int w] in a) {}
};
MenuMode:1012 { /* не закрыт
"#;
        assert!(!parse_str(text).1.is_empty());

        for (end, _) in text.char_indices() {
            open(&text[..end]);
        }
        open(text);
    }

    #[test]
    fn the_deepest_script_fits_the_stack() {
        let scripts = nested_scripts(2 * Parser::MAX_DEPTH);
        // Half of what the server has.
        let thread = thread::Builder::new().stack_size(STACK_SIZE / 2).spawn(move || {
            for text in scripts {
                open(&text);
            }
        });
        thread.unwrap().join().unwrap();
    }
}
