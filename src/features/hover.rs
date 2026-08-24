use tower_lsp::lsp_types::*;

use crate::{ast::AstNode, db::Lookup, doc::Doc, hir::ty::Symbol};

impl Doc<'_> {
    pub fn hover(&self, pos: Position) -> Option<Hover> {
        let token = self.hir.node.syntax().token_at_offset(self.offset_at(pos))?;
        let node = self.syntax_to_hir(token.parent()?)?;

        let string = match self.resolve(node)? {
            Symbol::Local(file_id, x) => {
                x.type_(self).to_string_with_name(&x.lookup(&self.db[file_id].script_db).name, 0)
            }
            Symbol::Global(gdb, name) => gdb
                .lookup(self.db)
                .globals
                .get(&name)
                .unwrap()
                .to_string_with_name(token.text(&self.text), 0),
        };

        Some(Hover {
            contents: HoverContents::Scalar(MarkedString::String(string)),
            range: Some(Range::new(
                self.pos_at(token.offset),
                self.pos_at(token.offset + token.len),
            )),
        })
    }
}
