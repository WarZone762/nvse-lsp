use tower_lsp_server::gen_lsp_types::*;

use crate::{ast::AstNode, db::Lookup, doc::Doc, hir::ty::Symbol};

impl Doc<'_> {
    pub fn goto_def(&self, pos: Position) -> Option<DefinitionResponse> {
        let (file_id, name) = match self.symbol_at(pos)?.0 {
            Symbol::Local(file_id, x) => (file_id, x),
            Symbol::Command(_) | Symbol::Form(_) | Symbol::Unknown(_) => return None,
        };
        // The name belongs to the file that declares it, which is another one
        // for a script.
        let doc = self.db.doc(file_id);
        let range = doc.range_of(name.lookup(&doc.script_db).node.syntax());

        let locations = vec![Location { uri: doc.meta.uri.clone(), range }];
        Some(DefinitionResponse::Definition(Definition::LocationList(locations)))
    }

    /// Where the workspace names what is at a position. A name that no file
    /// declares still has its uses.
    pub fn refs(&self, pos: Position, incl_def: bool) -> Option<Vec<Location>> {
        let (symbol, _) = self.symbol_at(pos)?;
        let references = self.db.references(&symbol).into_iter();

        Some(
            references
                .filter(|x| incl_def || !x.is_decl)
                .map(|x| Location { uri: self.db[x.file_id].meta.uri.clone(), range: x.range })
                .collect(),
        )
    }
}

#[cfg(test)]
mod test {
    use tower_lsp_server::gen_lsp_types::{Definition, DefinitionResponse, Location};

    use crate::features::test::workspace;

    /// `file line:start-end` of a location.
    fn show(location: &Location) -> String {
        let (start, end) = (location.range.start, location.range.end);
        assert_eq!(start.line, end.line);
        let file = location.uri.path().trim_start_matches('/');
        format!("{file} {}:{}-{}", start.line, start.character, end.character)
    }

    fn goto_def(files: &[&str]) -> Option<String> {
        let (db, file_id, pos) = workspace(files);
        match db.doc(file_id).goto_def(pos)? {
            DefinitionResponse::Definition(Definition::LocationList(x)) => {
                Some(x.iter().map(show).collect())
            }
            x => panic!("{x:?}"),
        }
    }

    fn refs(files: &[&str], incl_def: bool) -> Vec<String> {
        let (db, file_id, pos) = workspace(files);
        db.doc(file_id).refs(pos, incl_def).unwrap_or_default().iter().map(show).collect()
    }

    const LIB: &str = "// A header.\n\nname lib;\nfn (int x) { lib; }";

    #[test]
    fn a_script_is_defined_in_its_file() {
        assert_eq!(goto_def(&["name a;\nfn () { §lib(1); }", LIB]).unwrap(), "b 2:5-8");
        // The other file has fewer names than this one, and no line 9.
        assert_eq!(
            goto_def(&["name b;", "name a;\n\n\n\n\n\n\n\n\nfn (int x, int y) { §y; }"]).unwrap(),
            "b 9:15-16"
        );
    }

    #[test]
    fn a_cursor_after_a_name_is_at_the_name() {
        assert_eq!(goto_def(&["name a;\nfn () { lib§(1); }", LIB]).unwrap(), "b 2:5-8");
        assert_eq!(refs(&["name a;\nfn () { int x; x§ + 1; }"], true), ["a 1:12-13", "a 1:15-16"]);
        // At the end of the file, too.
        assert_eq!(goto_def(&["name a;\nfn () { int x; x§"]).unwrap(), "a 1:12-13");

        assert_eq!(goto_def(&["name a;\nfn () { r.lib§; }", "name lib;"]), None);
        assert_eq!(goto_def(&["name a;\nfn () { int x; x §+ 1; }"]), None);
    }

    #[test]
    fn the_name_of_a_match_arm_is_defined_in_its_arm() {
        let text = "name a;\nfn () { match (v) { n: n > 1 -> { §n; } } }";
        assert_eq!(goto_def(&[text]).unwrap(), "a 1:20-21");
        assert_eq!(refs(&[text], true), ["a 1:20-21", "a 1:23-24", "a 1:34-35"]);
    }

    #[test]
    fn names_without_a_file_have_no_definition() {
        assert_eq!(goto_def(&["name a;\nfn () { §GetSelf; }"]), None);
        assert_eq!(goto_def(&["name a;\nfn () { §unknown; }"]), None);
    }

    #[test]
    fn a_script_is_referenced_from_every_file() {
        let files = ["name a;\nfn () { §lib(1); lib; }", LIB, "name c;\nfn () {\n  LIB(2);\n}"];
        assert_eq!(refs(&files, true), [
            "a 1:8-11",
            "a 1:16-19",
            "b 2:5-8",
            "b 3:13-16",
            "c 2:2-5"
        ]);
        assert_eq!(refs(&files, false), ["a 1:8-11", "a 1:16-19", "b 3:13-16", "c 2:2-5"]);

        // From its declaration, too.
        let files = ["name a;\nfn () { lib(1); }", "name §lib;\nfn (int x) {}"];
        assert_eq!(refs(&files, true), ["a 1:8-11", "b 0:5-8"]);
    }

    #[test]
    fn a_variable_is_referenced_from_its_file() {
        let files = ["name a;\nint x;\nfn () { §x; }", "name b;\nint x;\nfn () { x; a.x; }"];
        assert_eq!(refs(&files, true), ["a 1:4-5", "a 2:8-9"]);
    }

    #[test]
    fn a_script_that_lost_its_name_has_no_uses() {
        let files = ["name §lib;", "name lib;", "name c;\nfn () { lib(); }"];
        assert_eq!(refs(&files, true), ["a 0:5-8"]);
    }

    #[test]
    fn names_without_a_file_are_referenced_by_their_uses() {
        let files = ["name a;\nfn () { §GetSelf; }", "name b;\nfn () { r.getself(); GetSelf(); }"];
        assert_eq!(refs(&files, true), ["a 1:8-15", "b 1:10-17", "b 1:21-28"]);

        let files = ["name a;\nfn () { §quest = 1; }", "name b;\nfn () { Quest; }"];
        assert_eq!(refs(&files, true), ["a 1:8-13", "b 1:8-13"]);
    }

    #[test]
    fn the_parameter_of_a_block_is_a_use_of_its_form() {
        // The variable of the script is another name.
        let block = "name a;\nint Player;\nOnActivate::§Player { Player = 1; }";
        let files = [block, "name b;\nGameMode { player.Kill(); }"];
        assert_eq!(refs(&files, true), ["a 2:12-18", "b 1:11-17"]);
        assert_eq!(goto_def(&files), None);

        // From another use of the form, too.
        let files = ["name a;\nGameMode { §player.Kill(); }", "name b;\nOnActivate::Player {}"];
        assert_eq!(refs(&files, true), ["a 1:11-17", "b 1:12-18"]);
    }

    #[test]
    fn fields_are_not_globals() {
        // A field is a variable of another script, whatever shares its name.
        let files = ["name a;\nfn () { §lib; r.lib; r.lib(); }", "name lib;"];
        assert_eq!(refs(&files, false), ["a 1:8-11"]);
        let files = ["name a;\nfn () { §unk; r.unk; r.unk(); }"];
        assert_eq!(refs(&files, false), ["a 1:8-11", "a 1:22-25"]);
        let files = ["name a;\nfn () { §GetSelf; r.GetSelf; r.GetSelf(); }"];
        assert_eq!(refs(&files, false), ["a 1:8-15", "a 1:30-37"]);

        assert_eq!(goto_def(&["name a;\nfn () { r.§lib; }", "name lib;"]), None);
    }
}
