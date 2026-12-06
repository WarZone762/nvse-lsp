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
        let redeclarations = self.script_db.redeclarations.iter().map(move |name| {
            let node = name.lookup(&self.script_db).node.syntax();
            Diagnostic {
                range: range(node.offset, node.end() - node.offset),
                severity: Some(DiagnosticSeverity::ERROR),
                message: "Variable with this name already exists in this scope".into(),
                source: Some("nvse-lsp".into()),
                ..Default::default()
            }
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

        syntax.chain(redeclarations).chain(types)
    }

    pub fn resolve(&self, node: HirNode) -> Option<Symbol> {
        let script_db = &self.script_db;

        match node {
            HirNode::Expr(x) => match x.lookup(script_db) {
                Expr::NameRef(x) => self.resolve_name_ref(x),
                _ => None,
            },
            HirNode::Name(x) => Some(Symbol::Local(self.file_id, x)),
            _ => None,
        }
    }

    pub fn resolve_name_ref(&self, name_ref: &hir::NameRef) -> Option<Symbol> {
        if let Some(name) = name_ref.decl {
            return Some(Symbol::Local(self.file_id, name));
        }
        let symbol = self.db.globals.get(&fold_name(&name_ref.name))?;

        // The name after a `.` is a variable of the script on the left, which
        // has nothing to do with a global of the same name. Unless it is
        // called: only a command is called on a reference, and a name that
        // nothing declares might be one.
        let is_bound = match name_ref.node.field_of() {
            None => true,
            Some(field) => match symbol {
                Symbol::Global(gdb_id, name) if field.is_callee() => {
                    let gdb = &self.db[*gdb_id];
                    gdb.fns.contains_key(name) || gdb.get(name).is_none()
                }
                _ => false,
            },
        };

        is_bound.then(|| symbol.clone())
    }

    /// The symbol that the name at a position is bound to, and the range of
    /// the name. A cursor that is right after a name is at it, as that is
    /// where typing the name leaves it.
    pub fn symbol_at(&self, pos: Position) -> Option<(Symbol, Range)> {
        let offset = self.offset_at(pos);

        [Some(offset), offset.checked_sub(1)].into_iter().flatten().find_map(|offset| {
            let node = self.hir.node.syntax().token_at_offset(offset)?.parent()?;
            let symbol = self.resolve(self.syntax_to_hir(node.clone())?)?;

            Some((symbol, self.range_of(&node)))
        })
    }

    pub fn range_of(&self, node: &Node) -> Range {
        Range::new(self.pos_at(node.offset), self.pos_at(node.end()))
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

    pub fn offset_at(&self, pos: Position) -> u32 {
        self.lines.offset_at(pos)
    }

    pub fn pos_at(&self, offset: u32) -> Position {
        self.lines.pos_at(offset)
    }
}

/// Where the lines of a text start, which is what turns an offset into a
/// position and back. Both count characters.
#[derive(Debug)]
pub struct LineIndex {
    starts: Vec<u32>,
    len: u32,
}

impl LineIndex {
    pub fn new(text: &str) -> Self {
        let mut starts = vec![0];
        let mut len = 0;
        for c in text.chars() {
            len += 1;
            if c == '\n' {
                starts.push(len);
            }
        }
        Self { starts, len }
    }

    /// The offset of a position. A line past the last one starts where the
    /// text ends.
    pub fn offset_at(&self, pos: Position) -> u32 {
        self.starts.get(pos.line as usize).copied().unwrap_or(self.len) + pos.character
    }

    /// The position of an offset, or of the end of the text for an offset
    /// past it.
    pub fn pos_at(&self, offset: u32) -> Position {
        let offset = offset.min(self.len);
        let line = self.starts.partition_point(|x| *x <= offset) - 1;
        Position { line: line as u32, character: offset - self.starts[line] }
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

#[cfg(test)]
mod test {
    use tower_lsp::lsp_types::{DiagnosticSeverity, Position, Range, TextDocumentItem, Url};

    use super::LineIndex;
    use crate::db::Database;

    #[test]
    fn redeclarations_are_errors_at_the_new_name() {
        let mut db = Database::new();
        let file_id = db.add_doc(TextDocumentItem {
            uri: Url::parse("file://a").unwrap(),
            language_id: "NVSEScript".into(),
            version: 0,
            text: "name a;\nfn () { int x; string x; }".into(),
        });
        for _ in db.analyze_workspace() {}

        let diagnostics = db.doc(file_id).diagnostics().collect::<Vec<_>>();
        assert_eq!(diagnostics.len(), 1, "{diagnostics:?}");
        let diagnostic = &diagnostics[0];
        assert_eq!(diagnostic.message, "Variable with this name already exists in this scope");
        assert_eq!(diagnostic.severity, Some(DiagnosticSeverity::ERROR));
        assert_eq!(diagnostic.range, Range::new(Position::new(1, 22), Position::new(1, 23)));

        // The file still parses, which is what it takes to format it.
        assert!(db[file_id].meta.diagnostics.is_empty());
    }

    #[test]
    fn positions_and_offsets_turn_into_each_other() {
        let text = "ab\n\nпривет\n";
        let lines = LineIndex::new(text);

        assert_eq!(lines.pos_at(2), Position::new(0, 2));
        assert_eq!(lines.pos_at(3), Position::new(1, 0));
        assert_eq!(lines.pos_at(10), Position::new(2, 6));
        assert_eq!(lines.pos_at(11), Position::new(3, 0));
        for offset in 0..=text.chars().count() as u32 {
            assert_eq!(lines.offset_at(lines.pos_at(offset)), offset);
        }

        // Past the end of the text.
        assert_eq!(lines.pos_at(100), Position::new(3, 0));
        assert_eq!(lines.offset_at(Position::new(9, 0)), 11);
    }
}
