use std::{ops::Deref, sync::Arc};

use tower_lsp::lsp_types::*;

use crate::{
    ast::{self, AstNode},
    db::{
        BlockId, Database, ExprId, FileData, FileId, ItemId, Lookup, NameId, StmtId, StrShardId,
        VarDeclId, fold_name,
    },
    hir::{self, Expr, HirNode, decl::DeclSource, ty::Symbol},
    syntax_node::Node,
    tree_builder,
};

#[derive(Debug)]
pub struct Doc<'a> {
    pub file_id: FileId,
    pub db: &'a Database,
}

impl Deref for Doc<'_> {
    type Target = FileData;

    fn deref(&self) -> &Self::Target {
        &self.db[self.file_id]
    }
}

impl Doc<'_> {
    pub fn diagnostics<'a>(&'a self) -> impl Iterator<Item = Diagnostic> + 'a {
        let range = |offset, len| Range::new(self.pos_at(offset), self.pos_at(offset + len));

        let syntax = self.meta.diagnostics.iter().map(move |d| Diagnostic {
            range: range(d.offset, d.len),
            severity: Some(d.severity),
            message: d.msg.clone(),
            ..Default::default()
        });
        let types = self.type_diagnostics.iter().map(move |d| Diagnostic {
            range: range(d.offset, d.len),
            severity: Some(match d.source {
                DeclSource::User | DeclSource::Override => DiagnosticSeverity::ERROR,
                // The bundled declarations have known mistakes.
                DeclSource::Bundled => DiagnosticSeverity::WARNING,
            }),
            message: d.msg.clone(),
            source: Some(
                match d.source {
                    DeclSource::User => "nvse-lsp",
                    DeclSource::Bundled => "nvse-lsp (bundled declaration)",
                    DeclSource::Override => "nvse-lsp (override)",
                }
                .into(),
            ),
            ..Default::default()
        });

        syntax.chain(types)
    }

    pub fn resolve(&self, node: HirNode) -> Option<Symbol> {
        let script_db = &self.script_db;

        match node {
            HirNode::Expr(x) => match x.lookup(script_db) {
                Expr::NameRef(x) => self.resolve_name_ref(x).cloned(),
                _ => None,
            },
            HirNode::Name(x) => Some(Symbol::Local(self.file_id, x)),
            _ => None,
        }
    }

    pub fn resolve_name_ref(&self, name_ref: &hir::NameRef) -> Option<&Symbol> {
        let script_db = &self.script_db;
        name_ref
            .node
            .syntax()
            .clone()
            .ancestors()
            .find_map(|x| match self.syntax_to_hir(x)? {
                HirNode::Block(x) => x.lookup(script_db).sym_table.map.get(&name_ref.name),
                HirNode::Script(x) => self.db[x].hir.sym_table.map.get(&name_ref.name),
                _ => None,
            })
            .or_else(|| self.db.globals.get(&fold_name(&name_ref.name)))
    }

    pub fn references(&self, sym: Symbol) -> impl Iterator<Item = HirNode> {
        let script_db = &self.script_db;

        HirNode::Script(self.file_id)
            .dfs(self.db, script_db)
            .filter(move |x| self.resolve(*x).as_ref() == Some(&sym))
    }

    pub fn script_to_hir(&self, node: &ast::Script) -> Option<FileId> {
        match self.syntax_to_hir(node.syntax().clone())? {
            HirNode::Script(x) => Some(x),
            _ => None,
        }
    }

    pub fn item_to_hir(&self, node: &ast::Item) -> Option<ItemId> {
        match self.syntax_to_hir(node.syntax().clone())? {
            HirNode::Item(x) => Some(x),
            _ => None,
        }
    }

    pub fn stmt_to_hir(&self, node: &ast::Stmt) -> Option<StmtId> {
        match self.syntax_to_hir(node.syntax().clone())? {
            HirNode::Stmt(x) => Some(x),
            _ => None,
        }
    }

    pub fn expr_to_hir(&self, node: &ast::Expr) -> Option<ExprId> {
        match self.syntax_to_hir(node.syntax().clone())? {
            HirNode::Expr(x) => Some(x),
            _ => None,
        }
    }

    pub fn var_decl_to_hir(&self, node: ast::VarDecl) -> Option<VarDeclId> {
        match self.syntax_to_hir(node.syntax().clone())? {
            HirNode::VarDecl(x) => Some(x),
            _ => None,
        }
    }

    pub fn block_to_hir(&self, node: ast::BlockStmt) -> Option<BlockId> {
        match self.syntax_to_hir(node.syntax().clone())? {
            HirNode::Block(x) => Some(x),
            _ => None,
        }
    }

    pub fn name_to_hir(&self, node: ast::Name) -> Option<NameId> {
        match self.syntax_to_hir(node.syntax().clone())? {
            HirNode::Name(x) => Some(x),
            _ => None,
        }
    }

    pub fn str_shard_to_hir(&self, node: ast::StrShard) -> Option<StrShardId> {
        match self.syntax_to_hir(node.syntax().clone())? {
            HirNode::StrShard(x) => Some(x),
            _ => None,
        }
    }

    pub fn syntax_to_hir(&self, node: Arc<Node>) -> Option<HirNode> {
        if node.parent.is_none() {
            return Some(HirNode::Script(self.file_id));
        }

        self.script_db.syntax_to_hir(&node)
    }

    pub fn offset_at(&self, mut pos: Position) -> u32 {
        let mut offset = 0;
        let mut chars = self.text.chars();
        while let Some(c) = chars.next()
            && pos.line != 0
        {
            offset += 1;
            if c == '\n' {
                pos.line -= 1;
            }
        }

        offset + pos.character
    }

    pub fn pos_at(&self, offset: u32) -> Position {
        let (mut line, mut character) = (0, 0);

        for (_, c) in self.text.chars().enumerate().take_while(|(i, _)| (*i as u32) < offset) {
            if c == '\n' {
                character = 0;
                line += 1;
            } else {
                character += 1;
            }
        }

        Position { line, character }
    }
}

#[derive(Debug)]
pub struct DocMeta {
    pub uri: Url,
    pub language_id: String,
    pub version: i32,
    pub diagnostics: Vec<tree_builder::Diagnostic>,
    pub modified: bool,
}

impl DocMeta {
    pub fn new(uri: Url, language_id: String) -> Self {
        Self { uri, language_id, version: 0, diagnostics: vec![], modified: true }
    }
}
