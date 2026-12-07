use std::fmt;

use tower_lsp_server::gen_lsp_types::*;

use crate::{doc::Doc, hir::ty::Symbol, lexer::Lexer, syntax_node::TokenKind};

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum RenameError {
    /// The game or a plugin declares the name, and keeps it whatever the
    /// scripts call it.
    Declared(String),
    /// The new name isn't an identifier.
    InvalidName(String),
}

impl fmt::Display for RenameError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Declared(name) => {
                write!(f, "{name} is declared by the game or a plugin, and can't be renamed")
            }
            Self::InvalidName(name) => write!(f, "`{name}` is not a valid name"),
        }
    }
}

impl Doc<'_> {
    /// The range of the name at a position, if there is one to rename.
    pub fn prepare_rename(&self, pos: Position) -> Result<Option<Range>, RenameError> {
        Ok(self.renamed_symbol(pos)?.map(|x| x.1))
    }

    /// The edit that renames what is at a position, in every file that names
    /// it.
    pub fn rename(
        &self,
        pos: Position,
        new_name: String,
    ) -> Result<Option<WorkspaceEdit>, RenameError> {
        let Some((symbol, _)) = self.renamed_symbol(pos)? else { return Ok(None) };
        // A word that is a keyword in one place is a name in every other one.
        let kinds = Lexer::new(&new_name)
            .map(|x| if x.kind.is_contextual() { TokenKind::IDENT } else { x.kind });
        if !kinds.eq([TokenKind::IDENT, TokenKind::EOF]) {
            return Err(RenameError::InvalidName(new_name));
        }

        let references = self.db.references(&symbol);
        let changes = references.chunk_by(|a, b| a.file_id == b.file_id).map(|references| {
            let edits = references.iter();
            let edits = edits.map(|x| TextEdit { range: x.range, new_text: new_name.clone() });
            (self.db[references[0].file_id].meta.uri.clone(), edits.collect())
        });

        Ok(Some(WorkspaceEdit { changes: Some(changes.collect()), ..Default::default() }))
    }

    fn renamed_symbol(&self, pos: Position) -> Result<Option<(Symbol, Range)>, RenameError> {
        let Some((symbol, range)) = self.symbol_at(pos) else { return Ok(None) };

        // A name that nothing declares is all in its uses, which the
        // workspace has.
        if let Symbol::Global(gdb_id, name) = &symbol
            && self.db[*gdb_id].get(name).is_some()
        {
            return Err(RenameError::Declared(name.clone()));
        }

        Ok(Some((symbol, range)))
    }
}

#[cfg(test)]
mod test {
    use tower_lsp_server::gen_lsp_types::Range;

    use super::RenameError;
    use crate::features::test::workspace;

    /// The files after the name at the marker is renamed.
    fn renamed_to(files: &[&str], new_name: &str) -> Result<Vec<String>, RenameError> {
        let (db, file_id, pos) = workspace(files);
        let doc = db.doc(file_id);
        let mut texts = db.files.iter().map(|x| x.text.to_string()).collect::<Vec<_>>();

        // A client asks for the name before it asks for another one.
        let name = doc.prepare_rename(pos)?.expect("no name to rename");
        assert!(name.start <= pos && pos <= name.end, "{name:?}");

        let edit = doc.rename(pos, new_name.into())?.expect("no rename");
        for (uri, mut edits) in edit.changes.expect("no changes") {
            let file = &db[db.find_file(&uri).expect("no file")];
            let text = &mut texts[db.find_file(&uri).unwrap().0];
            let offset = |text: &str, offset| {
                text.char_indices().nth(offset as usize).map_or(text.len(), |x| x.0)
            };

            edits.sort_by_key(|x| x.range.start);
            for edit in edits.iter().rev() {
                let Range { start, end } = edit.range;
                let (start, end) = (file.lines.offset_at(start), file.lines.offset_at(end));
                text.replace_range(offset(text, start)..offset(text, end), &edit.new_text);
            }
        }

        Ok(texts)
    }

    fn renamed_files(files: &[&str]) -> Vec<String> {
        renamed_to(files, "new").unwrap()
    }

    fn renamed(text: &str) -> String {
        renamed_files(&[text]).remove(0)
    }

    #[test]
    fn loop_variables_are_renamed_in_their_loop() {
        let second = "for (string i in a) { i; }";
        assert_eq!(
            renamed(&format!(
                "name a; fn () {{ for (int §i = 0; i < 3; i += 1) {{ i; }} {second} }}"
            )),
            format!("name a; fn () {{ for (int new = 0; new < 3; new += 1) {{ new; }} {second} }}")
        );

        let first = "for (int i = 0; i < 3; i += 1) { i; }";
        assert_eq!(
            renamed(&format!("name a; fn () {{ {first} for (string i in a) {{ §i; }} }}")),
            format!("name a; fn () {{ {first} for (string new in a) {{ new; }} }}")
        );
    }

    #[test]
    fn params_are_renamed_with_their_uses() {
        assert_eq!(
            renamed("name a; fn () { fn foo(int §x) { x; }; fn bar(string x) { x; }; }"),
            "name a; fn () { fn foo(int new) { new; }; fn bar(string x) { x; }; }"
        );
        assert_eq!(
            renamed("name a; fn () { fn foo(int x) { x; }; fn bar(string x) { §x; }; }"),
            "name a; fn () { fn foo(int x) { x; }; fn bar(string new) { new; }; }"
        );
    }

    #[test]
    fn fields_keep_their_name() {
        assert_eq!(
            renamed("name a; fn () { int §x; r.x; x; }"),
            "name a; fn () { int new; r.x; new; }"
        );
        assert_eq!(renamed_files(&["name a; fn () { §lib(); r.lib; r.lib(); }", "name lib;"]), [
            "name a; fn () { new(); r.lib; r.lib(); }",
            "name new;"
        ]);
    }

    #[test]
    fn a_script_is_renamed_in_every_file() {
        let lib = "// A header.\n\nname lib;\nfn (int x) { lib; }";
        let renamed_lib = "// A header.\n\nname new;\nfn (int x) { new; }";
        let user = "name c;\nfn () {\n  LIB(2);\n  привет = lib;\n}";
        let renamed_user = "name c;\nfn () {\n  new(2);\n  привет = new;\n}";

        assert_eq!(renamed_files(&["name a;\nfn () { §lib(1); }", lib, user]), [
            "name a;\nfn () { new(1); }",
            renamed_lib,
            renamed_user
        ]);
        // From its declaration, in a file that doesn't use it.
        assert_eq!(
            renamed_files(&["name a;\nfn () {}", &lib.replace("name lib", "name §lib"), user]),
            ["name a;\nfn () {}", renamed_lib, renamed_user]
        );
    }

    #[test]
    fn variables_of_other_scripts_keep_their_name() {
        assert_eq!(
            renamed_files(&["name a;\nint x;\nfn () { §x; }", "name b;\nint x;\nfn () { x; }"]),
            ["name a;\nint new;\nfn () { new; }", "name b;\nint x;\nfn () { x; }"]
        );
    }

    #[test]
    fn a_name_that_nothing_declares_is_renamed_where_it_is_used() {
        assert_eq!(
            renamed_files(&[
                "name a; fn () { §MyQuest = 1; r.MyQuest; }",
                "name b; fn () { myquest; r.MyQuest(); }"
            ]),
            ["name a; fn () { new = 1; r.MyQuest; }", "name b; fn () { new; r.new(); }"]
        );
        // The parameter of a block is a use like any other.
        assert_eq!(
            renamed_files(&["name a; OnActivate::§MyRef {}", "name b; GameMode { myref.Kill(); }"]),
            ["name a; OnActivate::new {}", "name b; GameMode { new.Kill(); }"]
        );
    }

    #[test]
    fn what_the_game_declares_keeps_its_name() {
        let declared = RenameError::Declared("GetSelf".into());
        assert_eq!(
            declared.to_string(),
            "GetSelf is declared by the game or a plugin, and can't be renamed"
        );
        assert_eq!(renamed_to(&["name a; fn () { §GetSelf; }"], "new"), Err(declared.clone()));
        assert_eq!(renamed_to(&["name a; fn () { r.§getself(); }"], "new"), Err(declared));
    }

    #[test]
    fn a_new_name_is_an_identifier() {
        let rename = |new_name: &str| renamed_to(&["name a; fn () { int §x; }"], new_name);

        let invalid =
            ["", "two words", "1", "0xFF", "int", "bool", "null", "_", "x;", "x // y", "a.b"];
        for new_name in invalid {
            assert_eq!(rename(new_name), Err(RenameError::InvalidName(new_name.into())));
        }
        assert_eq!(rename("счёт_2").unwrap(), ["name a; fn () { int счёт_2; }"]);
        // A digit starts a name that has a letter which is no hex digit.
        assert_eq!(rename("1st").unwrap(), ["name a; fn () { int 1st; }"]);
        // The name of a block type is one only where a block starts.
        assert_eq!(rename("GameMode").unwrap(), ["name a; fn () { int GameMode; }"]);
    }

    #[test]
    fn a_cursor_after_a_name_renames_it() {
        assert_eq!(renamed("name a; fn () { int x§; x; }"), "name a; fn () { int new; new; }");
        assert_eq!(renamed_files(&["name a; fn () { lib§(1); }", "name lib;"]), [
            "name a; fn () { new(1); }",
            "name new;"
        ]);
    }

    #[test]
    fn the_name_of_a_match_arm_is_renamed_in_its_arm() {
        assert_eq!(
            renamed("name a; fn () { match (v) { n: §n > 1 -> { n; } n: n < 0 -> { n; } } n; }"),
            "name a; fn () { match (v) { new: new > 1 -> { new; } n: n < 0 -> { n; } } n; }"
        );
    }

    #[test]
    fn only_names_are_renamed() {
        let (db, file_id, pos) = workspace(&["name a; §fn () { 1 + 2; }"]);
        let doc = db.doc(file_id);
        assert_eq!(doc.prepare_rename(pos), Ok(None));
        assert_eq!(doc.rename(pos, "new".into()), Ok(None));
    }
}
