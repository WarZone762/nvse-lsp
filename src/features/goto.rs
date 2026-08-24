use tower_lsp::lsp_types::*;

use crate::{
    ast::AstNode,
    db::Lookup,
    doc::Doc,
    hir::{Expr, HirNode, ty::Symbol},
};

impl Doc<'_> {
    pub fn goto_def(&self, pos: Position) -> Option<GotoDefinitionResponse> {
        let node = self.syntax_to_hir(
            self.hir.node.syntax().token_at_offset(self.offset_at(pos))?.parent()?,
        )?;

        let (doc, name) = match self.resolve(node)? {
            Symbol::Local(file_id, x) => (self.db.doc(file_id), x),
            Symbol::Global(..) => return None,
        };
        let script_db = &self.script_db;
        let name_node = name.lookup(script_db).node.syntax();

        let start = doc.pos_at(name_node.offset);
        let end = doc.pos_at(name_node.end());
        let res = vec![Location { uri: doc.meta.uri.clone(), range: Range::new(start, end) }];

        Some(GotoDefinitionResponse::Array(res))
    }

    pub fn refs(&self, pos: Position, incl_def: bool) -> Option<Vec<Location>> {
        let node = self.syntax_to_hir(
            self.hir.node.syntax().token_at_offset(self.offset_at(pos))?.parent()?,
        )?;

        let sym = self.resolve(node)?;

        let script_db = &self.script_db;
        let (doc, name) = match sym {
            Symbol::Local(file_id, x) => (self.db.doc(file_id), x),
            Symbol::Global(..) => return None,
        };

        let uri = doc.meta.uri.clone();
        let mut res = vec![];

        for e in doc.references(sym) {
            if let HirNode::Name(e) = e
                && e == name
                && incl_def
            {
                let name = e.lookup(script_db).node.syntax();
                let start = doc.pos_at(name.offset);
                let end = doc.pos_at(name.end());
                res.push(Location { uri: uri.clone(), range: Range::new(start, end) });
            } else {
                let name_ref = match e {
                    HirNode::Expr(x) => match x.lookup(script_db) {
                        Expr::NameRef(x) => x,
                        _ => continue,
                    },
                    _ => continue,
                }
                .node
                .syntax();

                let start = doc.pos_at(name_ref.offset);
                let end = doc.pos_at(name_ref.end());
                res.push(Location { uri: uri.clone(), range: Range::new(start, end) });
            }
        }

        Some(res)
    }
}
