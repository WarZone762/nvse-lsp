use tower_lsp::lsp_types::{
    CompletionItem, CompletionItemKind, CompletionList, CompletionResponse, Position,
};

use crate::{
    ast::AstNode,
    db::{Lookup, fold_name},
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
        let prev_text = prev_token.filter(|x| x.kind == TokenKind::IDENT).map(|x| {
            let text = x.text(&self.text);
            // The offsets count characters, which aren't all one byte long.
            let typed = (offset - x.offset + 1) as usize;
            text.char_indices().nth(typed).map_or(text, |(end, _)| &text[..end])
        });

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

        let prefix = fold_name(starts_with.unwrap_or(""));
        // The keys are folded, so the labels come from the symbols.
        symbols.extend(self.db.globals.iter().filter(|x| x.0.starts_with(&prefix)).map(
            |(k, v)| match v {
                Symbol::Global(_, name) => (name.clone(), v.clone()),
                Symbol::Local(file_id, _) => {
                    let file = &self.db[*file_id];
                    let name = file.hir.name.map(|x| x.lookup(&file.script_db).name.clone());
                    (name.unwrap_or_else(|| k.clone()), v.clone())
                }
            },
        ));

        symbols
    }
}

#[cfg(test)]
mod test {
    use tower_lsp::lsp_types::{CompletionResponse, Position, TextDocumentItem, Url};

    use crate::db::{Database, FileId};

    fn add_doc(db: &mut Database, name: &str, text: &str) -> FileId {
        db.add_doc(TextDocumentItem {
            uri: Url::parse(&format!("file://{name}")).unwrap(),
            language_id: "NVSEScript".into(),
            version: 0,
            text: text.into(),
        })
    }

    #[test]
    fn global_names_complete_as_they_are_spelled() {
        let mut db = Database::new();
        let text = "name a; fn () { MyGlobal = 1; My; }";
        let file_id = add_doc(&mut db, "a", text);
        add_doc(&mut db, "b", "name MyScript; fn () {}");
        for _ in db.analyze_workspace() {}

        let character = text.find("My;").unwrap() as u32 + 2;
        let completion = db.doc(file_id).completion(Position { line: 0, character });
        let Some(CompletionResponse::List(list)) = completion else { panic!("no completion") };
        let labels = list.items.iter().map(|x| x.label.as_str()).collect::<Vec<_>>();
        assert!(labels.contains(&"MyGlobal"), "{labels:?}");
        assert!(labels.contains(&"MyScript"), "{labels:?}");
    }

    #[test]
    fn names_outside_ascii_complete() {
        let mut db = Database::new();
        let text = "name a; fn () { Привет = 1; Other = 2; При; }";
        let file_id = add_doc(&mut db, "a", text);
        for _ in db.analyze_workspace() {}

        let typed = &text[..text.find("При;").unwrap() + "При".len()];
        let character = typed.chars().count() as u32;
        let completion = db.doc(file_id).completion(Position { line: 0, character });
        let Some(CompletionResponse::List(list)) = completion else { panic!("no completion") };
        let labels = list.items.iter().map(|x| x.label.as_str()).collect::<Vec<_>>();
        assert!(labels.contains(&"Привет"), "{labels:?}");
        assert!(!labels.contains(&"Other"), "{labels:?}");
    }
}
