use std::{collections::HashMap, sync::Arc};

use super::Lookup;
use crate::{
    ast::AstNode,
    doc::Doc,
    hir::{
        ty::{SymbolTable, Ty},
        *,
    },
    syntax_node::Node,
};

#[derive(Debug)]
pub struct ScriptDatabase {
    pub items: Vec<Item>,
    pub stmts: Vec<Stmt>,
    pub exprs: Vec<Expr>,
    pub blocks: Vec<Block>,
    pub var_decls: Vec<VarDecl>,
    pub names: Vec<Name>,
    pub str_shards: Vec<StrShard>,

    pub syntax_to_hir_map: HashMap<usize, HirNode>,
    /// What each scope declares, by the syntax node that opens it. A scope
    /// that declares nothing isn't here.
    scopes: HashMap<usize, SymbolTable>,
    /// The names that are declared again in the scope that already declares
    /// them, which NVSE doesn't compile.
    pub redeclarations: Vec<NameId>,
    /// The blocks and functions that NVSE doesn't compile next to the ones
    /// before them.
    pub item_errors: Vec<ItemError>,
}

/// What NVSE says of an item, and the characters of the item that say what
/// it is.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ItemError {
    pub msg: &'static str,
    pub offset: u32,
    pub len: u32,
}

impl ScriptDatabase {
    pub fn new() -> Self {
        Self {
            items: vec![],
            stmts: vec![],
            exprs: vec![],
            blocks: vec![],
            var_decls: vec![],
            names: vec![],
            str_shards: vec![],
            syntax_to_hir_map: HashMap::new(),
            scopes: HashMap::new(),
            redeclarations: vec![],
            item_errors: vec![],
        }
    }

    pub fn syntax_to_hir(&self, syntax: &Arc<Node>) -> Option<HirNode> {
        self.syntax_to_hir_map.get(&(Arc::as_ptr(syntax) as usize)).copied()
    }

    pub fn add_scope(&mut self, syntax: &Arc<Node>, scope: SymbolTable) {
        if !scope.map.is_empty() {
            self.scopes.insert(Arc::as_ptr(syntax) as usize, scope);
        }
    }

    /// The names that the scope of a syntax node declares, if it opens one.
    pub fn scope(&self, syntax: &Arc<Node>) -> Option<&SymbolTable> {
        self.scopes.get(&(Arc::as_ptr(syntax) as usize))
    }

    pub fn add_item(&mut self, item: Item) -> ItemId {
        self.items.push(item);
        ItemId((self.items.len() - 1) as _)
    }

    pub fn add_stmt(&mut self, stmt: Stmt) -> StmtId {
        self.stmts.push(stmt);
        StmtId((self.stmts.len() - 1) as _)
    }

    pub fn add_expr(&mut self, expr: Expr) -> ExprId {
        self.exprs.push(expr);
        ExprId((self.exprs.len() - 1) as _)
    }

    pub fn add_block(&mut self, block: Block) -> BlockId {
        self.blocks.push(block);
        BlockId((self.blocks.len() - 1) as _)
    }

    pub fn add_var_decl(&mut self, var_decl: VarDecl) -> VarDeclId {
        self.var_decls.push(var_decl);
        VarDeclId((self.var_decls.len() - 1) as _)
    }

    pub fn add_name(&mut self, name: Name) -> NameId {
        self.names.push(name);
        NameId((self.names.len() - 1) as _)
    }

    pub fn add_str_shard(&mut self, str_shard: StrShard) -> StrShardId {
        self.str_shards.push(str_shard);
        StrShardId((self.str_shards.len() - 1) as _)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct ItemId(u32);
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct StmtId(u32);
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct ExprId(u32);
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct BlockId(u32);
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct VarDeclId(pub u32);
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct NameId(u32);
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct StrShardId(u32);

impl Lookup for ItemId {
    type DB = ScriptDatabase;
    type Output = Item;

    fn lookup<'a>(&self, db: &'a Self::DB) -> &'a Self::Output {
        db.items
            .get(self.0 as usize)
            .unwrap_or_else(|| panic!("failed to find {self:?} in Database"))
    }
}

impl Lookup for StmtId {
    type DB = ScriptDatabase;
    type Output = Stmt;

    fn lookup<'a>(&self, db: &'a Self::DB) -> &'a Self::Output {
        db.stmts
            .get(self.0 as usize)
            .unwrap_or_else(|| panic!("failed to find {self:?} in Database"))
    }
}

impl Lookup for ExprId {
    type DB = ScriptDatabase;
    type Output = Expr;

    fn lookup<'a>(&self, db: &'a Self::DB) -> &'a Self::Output {
        db.exprs
            .get(self.0 as usize)
            .unwrap_or_else(|| panic!("failed to find {self:?} in Database"))
    }
}

impl Lookup for BlockId {
    type DB = ScriptDatabase;
    type Output = Block;

    fn lookup<'a>(&self, db: &'a Self::DB) -> &'a Self::Output {
        db.blocks
            .get(self.0 as usize)
            .unwrap_or_else(|| panic!("failed to find {self:?} in Database"))
    }
}

impl Lookup for VarDeclId {
    type DB = ScriptDatabase;
    type Output = VarDecl;

    fn lookup<'a>(&self, db: &'a Self::DB) -> &'a Self::Output {
        db.var_decls
            .get(self.0 as usize)
            .unwrap_or_else(|| panic!("failed to find {self:?} in Database"))
    }
}

impl Lookup for NameId {
    type DB = ScriptDatabase;
    type Output = Name;

    fn lookup<'a>(&self, db: &'a Self::DB) -> &'a Self::Output {
        db.names
            .get(self.0 as usize)
            .unwrap_or_else(|| panic!("failed to find {self:?} in Database"))
    }
}

impl Lookup for StrShardId {
    type DB = ScriptDatabase;
    type Output = StrShard;

    fn lookup<'a>(&self, db: &'a Self::DB) -> &'a Self::Output {
        db.str_shards
            .get(self.0 as usize)
            .unwrap_or_else(|| panic!("failed to find {self:?} in Database"))
    }
}

impl ItemId {
    pub fn children<'a>(&self, db: &'a ScriptDatabase) -> Box<dyn Iterator<Item = HirNode> + 'a> {
        self.lookup(db).children()
    }

    pub fn node<'a>(&self, db: &'a ScriptDatabase) -> Option<&'a dyn AstNode> {
        self.lookup(db).node()
    }
}

impl StmtId {
    pub fn children<'a>(&self, db: &'a ScriptDatabase) -> Box<dyn Iterator<Item = HirNode> + 'a> {
        self.lookup(db).children(db)
    }

    pub fn node<'a>(&self, db: &'a ScriptDatabase) -> Option<&'a dyn AstNode> {
        self.lookup(db).node(db)
    }
}

impl ExprId {
    pub fn children<'a>(&self, db: &'a ScriptDatabase) -> Box<dyn Iterator<Item = HirNode> + 'a> {
        self.lookup(db).children()
    }

    pub fn node<'a>(&self, db: &'a ScriptDatabase) -> Option<&'a dyn AstNode> {
        self.lookup(db).node()
    }

    #[cfg_attr(not(test), expect(dead_code))]
    pub fn type_(&self, doc: &Doc<'_>) -> Ty {
        doc.types.get(self).map(|x| x.ty.clone()).unwrap_or(Ty::Any)
    }
}

impl BlockId {
    pub fn children<'a>(&self, db: &'a ScriptDatabase) -> impl Iterator<Item = HirNode> + 'a {
        Box::new(self.lookup(db).children())
    }

    pub fn node<'a>(&self, db: &'a ScriptDatabase) -> Option<&'a dyn AstNode> {
        Some(&self.lookup(db).node)
    }
}

impl VarDeclId {
    pub fn children<'a>(&self, db: &'a ScriptDatabase) -> Box<dyn Iterator<Item = HirNode> + 'a> {
        Box::new(self.lookup(db).children())
    }

    pub fn node<'a>(&self, db: &'a ScriptDatabase) -> Option<&'a dyn AstNode> {
        Some(&self.lookup(db).node)
    }
}

impl NameId {
    pub fn type_(&self, doc: &Doc<'_>) -> Ty {
        doc.name_types.get(self).cloned().unwrap_or(Ty::Any)
    }

    pub fn node<'a>(&self, db: &'a ScriptDatabase) -> Option<&'a dyn AstNode> {
        Some(&self.lookup(db).node)
    }
}

impl StrShardId {
    pub fn children<'a>(&self, db: &'a ScriptDatabase) -> Box<dyn Iterator<Item = HirNode> + 'a> {
        Box::new(self.lookup(db).children())
    }

    pub fn node<'a>(&self, db: &'a ScriptDatabase) -> Option<&'a dyn AstNode> {
        self.lookup(db).node()
    }
}
