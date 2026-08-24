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
