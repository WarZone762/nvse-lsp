use std::collections::HashMap;

use tower_lsp::lsp_types::*;

use crate::{
    ast::AstNode,
    db::Lookup,
    doc::Doc,
    hir::{Expr, HirNode},
};

impl Doc<'_> {
    pub fn rename(&self, pos: Position, new_name: String) -> Option<WorkspaceEdit> {
        let node = self.syntax_to_hir(
            self.hir.node.syntax().token_at_offset(self.offset_at(pos))?.parent()?,
        )?;

        let sym = self.resolve(node)?;

        let script_db = &self.script_db;

        let mut changes = HashMap::new();
        let mut edits = vec![];

        for e in self.references(sym).filter_map(|x| match x {
            HirNode::Expr(x) => match x.lookup(script_db) {
                Expr::NameRef(x) => Some(x.node.syntax()),
                _ => None,
            },
            HirNode::Name(x) => Some(x.lookup(script_db).node.syntax()),
            _ => None,
        }) {
            let start = self.pos_at(e.offset);
            let end = self.pos_at(e.end());
            edits.push(TextEdit { range: Range::new(start, end), new_text: new_name.clone() })
        }

        changes.insert(self.meta.uri.clone(), edits);

        Some(WorkspaceEdit {
            changes: Some(changes),
            document_changes: None,
            change_annotations: None,
        })
    }
}

#[cfg(test)]
mod test {
    use tower_lsp::lsp_types::{Position, TextDocumentItem, Url};

    use crate::db::Database;

    const MARKER: char = '§';

    /// A line of ASCII after the name at the marker is renamed to `new`.
    fn renamed(text: &str) -> String {
        let mut renamed = text.replace(MARKER, "");
        let mut db = Database::new();
        let file_id = db.add_doc(TextDocumentItem {
            uri: Url::parse("file://a").unwrap(),
            language_id: "NVSEScript".into(),
            version: 0,
            text: renamed.clone(),
        });
        for _ in db.analyze_workspace() {}

        let character = text.find(MARKER).expect("no marker") as u32;
        let edit = db.doc(file_id).rename(Position { line: 0, character }, "new".into());
        let mut edits = edit.and_then(|x| x.changes).expect("no rename").into_values().flatten();
        let mut edits = edits.by_ref().collect::<Vec<_>>();
        edits.sort_by_key(|x| x.range.start);
        for edit in edits.iter().rev() {
            let range = edit.range.start.character as usize..edit.range.end.character as usize;
            renamed.replace_range(range, &edit.new_text);
        }

        renamed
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
    }
}
