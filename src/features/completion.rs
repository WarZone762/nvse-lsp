use tower_lsp::lsp_types::{
    CompletionItem, CompletionItemKind, CompletionList, CompletionResponse, Position,
};

use crate::{
    ast::AstNode,
    db::Lookup,
    doc::Doc,
    hir::{
        HirNode,
        constraint::TyVar,
        ty::{Symbol, Ty},
    },
    syntax_node::TokenKind,
};

impl Doc<'_> {
    pub fn completion(&self, pos: Position) -> Option<CompletionResponse> {
        let root = &self.hir;
        let offset = self.offset_at(pos);
        let token = root.node.syntax().nearest_token(offset)?;
        let hir_node = self.syntax_to_hir(token.parent()?)?;

        let mut items = vec![];

        let offset = offset.saturating_sub(1);
        let prev_token = root.node.syntax().token_at_offset(offset);
        let prev_text = prev_token
            .filter(|x| x.kind == TokenKind::IDENT)
            .map(|x| &x.text(&self.text)[..(offset - x.offset + 1) as usize]);

        for (name, sym) in self.collect_visible_symbols(&hir_node, prev_text) {
            let (ty, detail) = match sym {
                Symbol::Local(file_id, x) => {
                    let ty = x.type_(&self.db.doc(file_id));
                    let detail = ty.to_string_with_name(&name);
                    (ty, detail)
                }
                Symbol::Global(gdb_id, name) => {
                    let gdb = &self.db[gdb_id];
                    let ty = gdb.get(&name).unwrap_or_else(|| {
                        self.db.solution.resolve(&Ty::Any, Some(&TyVar::global(&name))).ty
                    });
                    let detail = format!("{}\n\nFrom: {}", ty.to_string_with_name(&name), gdb.name);
                    (ty, detail)
                }
            };
            items.push(CompletionItem {
                kind: Some(if ty.as_func().is_some() {
                    CompletionItemKind::FUNCTION
                } else if ty.is_form() {
                    CompletionItemKind::CONSTANT
                } else {
                    CompletionItemKind::VARIABLE
                }),
                detail: Some(detail),
                label: name,
                ..Default::default()
            })
        }

        Some(CompletionResponse::List(CompletionList { is_incomplete: false, items }))
    }

    fn collect_visible_symbols(
        &self,
        hir_node: &HirNode,
        starts_with: Option<&str>,
    ) -> Vec<(String, Symbol)> {
        let script_db = &self.script_db;

        let mut symbols = vec![];

        match hir_node {
            HirNode::Script(x) => symbols.extend(self.db[*x].hir.sym_table.map.clone()),
            HirNode::Block(x) => symbols.extend(x.lookup(script_db).sym_table.map.clone()),
            _ => (),
        }

        if let Some(ast_node) = hir_node.node(self.db, script_db) {
            for ancestor in ast_node.syntax().clone().ancestors() {
                match self.syntax_to_hir(ancestor) {
                    Some(HirNode::Script(x)) => {
                        symbols.extend(self.db[x].hir.sym_table.map.clone())
                    }
                    Some(HirNode::Block(x)) => {
                        symbols.extend(x.lookup(script_db).sym_table.map.clone())
                    }
                    _ => (),
                }
            }
        }

        symbols.extend(
            self.db
                .globals
                .iter()
                .filter(|x| x.0.starts_with(starts_with.unwrap_or("")))
                .map(|(k, v)| (k.clone(), v.clone())),
        );

        symbols
    }
}
