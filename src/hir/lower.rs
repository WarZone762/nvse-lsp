use db::FileId;

use super::*;
use crate::{
    ast,
    syntax_node::{Token, TokenKind},
};

pub fn lower(text: &str, file_id: db::FileId, script: ast::Script) -> (Script, ScriptDatabase) {
    let mut ctx = LowerCtx::new(text, file_id);
    let script = ctx.script(script);
    let script_db = ctx.finish();

    (script, script_db)
}

#[derive(Debug)]
struct LowerCtx<'a> {
    text: &'a str,
    file_id: FileId,
    script_db: ScriptDatabase,
    sym_tbl_stack: Vec<SymbolTable>,
}

impl<'a> LowerCtx<'a> {
    fn new(text: &'a str, file_id: FileId) -> Self {
        Self { text, file_id, script_db: ScriptDatabase::new(), sym_tbl_stack: vec![] }
    }

    fn finish(self) -> ScriptDatabase {
        self.script_db
    }

    fn script(&mut self, node: ast::Script) -> Script {
        self.push_sym_tbl();
        Script {
            name: self.name(node.name()),
            items: self.items(node.items()),
            sym_table: self.pop_sym_tbl(),
            node,
        }
    }

    fn items(&mut self, items: ast::AstChildren<ast::Item>) -> Vec<ItemId> {
        items.filter_map(|x| self.item(x)).collect()
    }

    fn item(&mut self, node: ast::Item) -> Option<ItemId> {
        let item = match node {
            ast::Item::FnDecl(x) => self.fn_decl(x)?.into(),
            ast::Item::BlockType(x) => self.block_type(x)?.into(),
            ast::Item::VarDecl(x) => self.stmt_var_decl(x)?.into(),
        };
        Some(self.script_db.add_item(item))
    }

    fn fn_decl(&mut self, node: ast::FnDeclItem) -> Option<FnDeclItem> {
        let name_id = self.name(node.name());
        if let Some(name_id) = name_id {
            let name = name_id.lookup(&self.script_db).name.clone();
            self.sym_tbl_stack
                .last_mut()
                .expect("LowerCtx::fn_decl: symbol table stack empty")
                .map
                .insert(name, Symbol::Local(self.file_id, name_id));
        }

        Some(FnDeclItem {
            name: name_id,
            params: node
                .param_list()
                .as_ref()?
                .params()
                .filter_map(|x| self.var_decl(Some(x)))
                .collect(),
            block: self.block(node.block())?,
            node,
        })
    }

    fn block_type(&mut self, node: ast::BlockTypeItem) -> Option<BlockTypeItem> {
        Some(BlockTypeItem { blocktype_kind: 0, block: self.block(node.block())?, node })
    }

    fn stmt(&mut self, node: ast::Stmt) -> Option<StmtId> {
        let stmt = match node {
            ast::Stmt::FnDecl(x) => self.fn_decl(x)?.into(),
            ast::Stmt::Block(x) => self.block(Some(x))?.into(),
            ast::Stmt::VarDecl(x) => self.stmt_var_decl(x)?.into(),
            ast::Stmt::Expr(x) => self.stmt_expr(x)?.into(),
            ast::Stmt::For(x) => self.stmt_for(x)?.into(),
            ast::Stmt::ForEach(x) => self.stmt_for_range(x)?.into(),
            ast::Stmt::If(x) => self.stmt_if(x)?.into(),
            ast::Stmt::Match(x) => self.stmt_match(x)?.into(),
            ast::Stmt::While(x) => self.stmt_while(x)?.into(),
            ast::Stmt::Return(x) => self.stmt_return(x).into(),
            ast::Stmt::Break(x) => self.stmt_break(x).into(),
            ast::Stmt::Continue(x) => self.stmt_contiue(x).into(),
            ast::Stmt::Empty(_) => return None,
        };
        Some(self.script_db.add_stmt(stmt))
    }

    fn stmt_var_decl(&mut self, node: ast::VarDeclStmt) -> Option<VarDeclStmt> {
        let decls = self.var_decls(node.var_decl()?);
        if decls.is_empty() {
            return None;
        }

        Some(VarDeclStmt { export: node.export().is_some(), decls, node })
    }

    fn stmt_expr(&mut self, node: ast::ExprStmt) -> Option<ExprStmt> {
        Some(ExprStmt { expr: self.expr(node.expr()), node })
    }

    fn stmt_for(&mut self, node: ast::ForStmt) -> Option<ForStmt> {
        Some(ForStmt {
            init: node.init().and_then(|x| match x {
                ast::ForInit::VarDecl(x) => self.var_decl(Some(x)).map(ForInit::VarDecl),
                ast::ForInit::Expr(x) => Some(ForInit::Expr(self.expr(Some(x)))),
            }),
            cond: node.cond().map(|x| self.expr(Some(x))),
            loop_expr: node.loop_expr().map(|x| self.expr(Some(x))),
            block: self.block(node.block())?,
            node,
        })
    }

    fn stmt_for_range(&mut self, node: ast::ForRangeStmt) -> Option<ForRangeStmt> {
        Some(ForRangeStmt {
            pat: self.pat(node.pat())?,
            iterable: self.expr(node.iterable()),
            block: self.block(node.block())?,
            node,
        })
    }

    fn stmt_if(&mut self, node: ast::IfStmt) -> Option<IfStmt> {
        Some(IfStmt {
            cond: self.expr(node.cond()),
            true_branch: self.block(node.true_branch())?,
            false_branch: match node.false_branch() {
                Some(ast::ElseBranch::Block(x)) => self.block(Some(x)).map(ElseBranch::Block),
                Some(ast::ElseBranch::IfStmt(x)) => self.stmt(ast::Stmt::If(x)).map(ElseBranch::If),
                None => None,
            },
            node,
        })
    }

    fn stmt_match(&mut self, node: ast::MatchStmt) -> Option<MatchStmt> {
        Some(MatchStmt {
            expr: self.expr(node.expr()),
            arms: node
                .arms()
                .filter_map(|x| {
                    Some(MatchArm { pat: self.pat(x.pat())?, block: self.block(x.block())? })
                })
                .collect(),
            node,
        })
    }

    fn stmt_while(&mut self, node: ast::WhileStmt) -> Option<WhileStmt> {
        Some(WhileStmt { cond: self.expr(node.cond()), block: self.block(node.block())?, node })
    }

    fn stmt_return(&mut self, node: ast::ReturnStmt) -> ReturnStmt {
        ReturnStmt { expr: node.expr().map(|x| self.expr(Some(x))), node }
    }

    fn stmt_break(&mut self, node: ast::BreakStmt) -> BreakStmt {
        BreakStmt { node }
    }

    fn stmt_contiue(&mut self, node: ast::ContinueStmt) -> ContinueStmt {
        ContinueStmt { node }
    }

    fn expr(&mut self, node: Option<ast::Expr>) -> ExprId {
        let expr = node
            .and_then(|x| {
                Some(match x {
                    ast::Expr::Binary(x) => self.expr_bin(x).into(),
                    ast::Expr::Ternary(x) => self.expr_ternary(x).into(),
                    ast::Expr::Unary(x) => self.expr_unary(x).into(),
                    ast::Expr::Postfix(x) => self.expr_postfix(x).into(),
                    ast::Expr::Field(x) => self.expr_field(x).into(),
                    ast::Expr::Subscript(x) => self.expr_subscript(x).into(),
                    ast::Expr::Call(x) => self.expr_call(x)?.into(),
                    ast::Expr::Paren(x) => self.expr_paren(x).into(),
                    ast::Expr::Lambda(x) => self.expr_lambda(x)?.into(),
                    ast::Expr::NameRef(x) => self.name_ref(x)?.into(),
                    ast::Expr::Str(x) => self.str(x).into(),
                    ast::Expr::LitArr(x) => self.lit_arr(x)?.into(),
                    ast::Expr::LitMap(x) => self.lit_map(x)?.into(),
                    ast::Expr::Literal(x) => self.literal(x)?.into(),
                })
            })
            .unwrap_or(Expr::Missing);
        self.script_db.add_expr(expr)
    }

    fn expr_bin(&mut self, node: ast::BinExpr) -> BinExpr {
        BinExpr {
            lhs: self.expr(node.lhs()),
            op: node.op().map(|x| BinOpKind::from_token(x.kind)).unwrap_or_default(),
            rhs: self.expr(node.rhs()),
            node,
        }
    }

    fn expr_ternary(&mut self, node: ast::TernaryExpr) -> TernaryExpr {
        TernaryExpr {
            cond: self.expr(node.cond()),
            true_expr: node.true_expr().map(|x| self.expr(Some(x))),
            false_expr: self.expr(node.false_expr()),
            node,
        }
    }

    fn expr_unary(&mut self, node: ast::UnaryExpr) -> UnaryExpr {
        UnaryExpr {
            op: node.op().map(|x| UnaryOpKind::from_token(x.kind)).unwrap_or_default(),
            operand: self.expr(node.operand()),
            node,
        }
    }

    fn expr_postfix(&mut self, node: ast::PostfixExpr) -> PostfixExpr {
        PostfixExpr {
            operand: self.expr(node.operand()),
            op: node.op().map(|x| PostfixOpKind::from_token(x.kind)).unwrap_or_default(),
            node,
        }
    }

    fn expr_field(&mut self, node: ast::FieldExpr) -> FieldExpr {
        FieldExpr {
            lhs: self.expr(node.lhs()),
            field: self.expr(node.field().map(ast::Expr::NameRef)),
            node,
        }
    }

    fn expr_subscript(&mut self, node: ast::SubscriptExpr) -> SubscriptExpr {
        SubscriptExpr { lhs: self.expr(node.lhs()), subscript: self.expr(node.subscript()), node }
    }

    fn expr_call(&mut self, node: ast::CallExpr) -> Option<CallExpr> {
        Some(CallExpr {
            lhs: self.expr(node.lhs()),
            args: node.args().as_ref()?.args().map(|x| self.expr(Some(x))).collect(),
            node,
        })
    }

    fn expr_paren(&mut self, node: ast::ParenExpr) -> ParenExpr {
        ParenExpr { expr: self.expr(node.expr()), node }
    }

    fn expr_lambda(&mut self, node: ast::LambdaExpr) -> Option<LambdaExpr> {
        Some(LambdaExpr {
            params: node
                .params()
                .as_ref()?
                .params()
                .filter_map(|x| self.var_decl(Some(x)))
                .collect(),
            block_or_expr: self.block_or_expr(node.block_or_expr())?,
            node,
        })
    }

    fn block_or_expr(&mut self, node: Option<ast::BlockOrExpr>) -> Option<BlockOrExpr> {
        Some(match node? {
            ast::BlockOrExpr::Block(x) => BlockOrExpr::Block(self.block(Some(x))?),
            ast::BlockOrExpr::Expr(x) => BlockOrExpr::Expr(self.expr(Some(x))),
        })
    }

    fn block(&mut self, node: Option<ast::BlockStmt>) -> Option<BlockId> {
        self.push_sym_tbl();
        let block = Block {
            stmts: node
                .as_ref()
                .into_iter()
                .flat_map(|x| x.stmts())
                .filter_map(|x| self.stmt(x))
                .collect(),
            sym_table: self.pop_sym_tbl(),
            node: node?,
        };
        Some(self.script_db.add_block(block))
    }

    fn pat(&mut self, node: Option<ast::Pat>) -> Option<Pat> {
        Some(match node? {
            ast::Pat::StrExpr(x) => Pat::StrExpr(self.expr(Some(ast::Expr::Str(x)))),
            ast::Pat::Literal(x) => Pat::Literal(self.expr(Some(ast::Expr::Literal(x)))),
            ast::Pat::VarDecl(x) => Pat::VarDecl(self.var_decl(Some(x))?),
            ast::Pat::Arr(x) => {
                Pat::Arr(x.patts().map(|x| self.pat(Some(x))).collect::<Option<_>>()?)
            }
            // NVSE compares against a name that isn't `_`, which binds
            // nothing either.
            ast::Pat::Wildcard(_) => Pat::Wildcard,
        })
    }

    /// The declaration of a parameter or a pattern, which has one name.
    fn var_decl(&mut self, node: Option<ast::VarDecl>) -> Option<VarDeclId> {
        self.var_decls(node?).into_iter().next()
    }

    /// A declaration for each name, each with its own initializer.
    fn var_decls(&mut self, node: ast::VarDecl) -> Vec<VarDeclId> {
        let Some(decl_type) = node.type_().map(|x| VarDeclType::from(x.kind)) else {
            return vec![];
        };

        node.declarators()
            .into_iter()
            .filter_map(|(name, init)| {
                let var_decl = VarDecl {
                    decl_type,
                    name: self.name(Some(name))?,
                    init: init.map(|x| self.expr(Some(x))),
                    node: node.clone(),
                };
                let name = var_decl.name.lookup(&self.script_db).name.clone();
                self.sym_tbl_stack
                    .last_mut()
                    .expect("LowerCtx::var_decls: symbol table stack empty")
                    .map
                    .insert(name, Symbol::Local(self.file_id, var_decl.name));

                Some(self.script_db.add_var_decl(var_decl))
            })
            .collect()
    }

    fn name(&mut self, node: Option<ast::Name>) -> Option<NameId> {
        let name =
            Name { name: self.token_text(node.as_ref()?.ident().as_ref()?).into(), node: node? };
        Some(self.script_db.add_name(name))
    }

    fn name_ref(&mut self, node: ast::NameRef) -> Option<NameRef> {
        Some(NameRef { name: self.token_text(node.ident().as_ref()?).into(), node })
    }

    fn str(&mut self, node: ast::StrExpr) -> StrExpr {
        StrExpr { shards: node.shards().filter_map(|x| self.str_shard(x)).collect(), node }
    }

    fn str_shard(&mut self, node: ast::StrShard) -> Option<StrShardId> {
        let str_shard = match &node {
            ast::StrShard::Literal(x) => {
                StrShard::Str { val: self.token_text(x.token()?.as_ref()).into(), node }
            }
            ast::StrShard::Expr(x) => StrShard::Expr { expr: self.expr(x.expr()), node },
        };
        Some(self.script_db.add_str_shard(str_shard))
    }

    fn lit_arr(&mut self, node: ast::LitArr) -> Option<LitArr> {
        Some(LitArr { exprs: node.exprs().map(|x| self.expr(Some(x))).collect(), node })
    }

    fn lit_map(&mut self, node: ast::LitMap) -> Option<LitMap> {
        Some(LitMap {
            kv_pairs: node.kv_pairs().map(|x| (self.expr(x.key()), self.expr(x.value()))).collect(),
            node,
        })
    }

    fn literal(&mut self, node: ast::Literal) -> Option<Literal> {
        let token = node.literal()?;
        Some(match token.kind {
            TokenKind::NUMBER => Literal::Number(NumberLiteral {
                value: self.token_text(&token).parse().ok()?,
                node,
            }),
            TokenKind::BOOL => {
                Literal::Bool(BoolLiteral { value: self.token_text(&token).parse().ok()?, node })
            }
            _ => unreachable!(),
        })
    }

    fn token_text(&mut self, token: &Token) -> &str {
        token.text(self.text)
    }

    fn push_sym_tbl(&mut self) {
        self.sym_tbl_stack.push(SymbolTable::new())
    }

    fn pop_sym_tbl(&mut self) -> SymbolTable {
        self.sym_tbl_stack.pop().expect("LowerCtx::pop_sym_tbl: symbol table stack empty")
    }
}

#[cfg(test)]
mod test {
    use super::*;
    use crate::tree_builder::parse_str;

    fn lowered(stmts: &str) -> ScriptDatabase {
        let text = format!("name a; fn () {{ {stmts} }}");
        lower(&text, FileId(0), parse_str(&text).0).1
    }

    /// The three parts of the header of a `for`: the operator of each, `decl`
    /// for a declaration and `-` for a part that is left out.
    fn for_header(header: &str) -> String {
        let db = lowered(&format!("for ({header}) {{}}"));
        let Some(Stmt::For(node)) = db.stmts.iter().find(|x| matches!(x, Stmt::For(_))) else {
            panic!("no `for` statement");
        };
        let op = |x: ExprId| match x.lookup(&db) {
            Expr::Bin(x) => format!("{:?}", x.op),
            x => panic!("not a binary expression: {x:?}"),
        };
        let init = node.init.map(|x| match x {
            ForInit::VarDecl(_) => "decl".into(),
            ForInit::Expr(x) => op(x),
        });

        [init, node.cond.map(op), node.loop_expr.map(op)]
            .map(|x| x.unwrap_or("-".into()))
            .join("; ")
    }

    #[test]
    fn for_headers_keep_their_parts_apart() {
        assert_eq!(for_header("int i = 0; i < 10; i += 1"), "decl; Lt; PlusEq");
        assert_eq!(for_header("i = 0; i < 10; i += 1"), "Eq; Lt; PlusEq");
        assert_eq!(for_header("int i = 0; ; i += 1"), "decl; -; PlusEq");
        assert_eq!(for_header("int i = 0; i < 10;"), "decl; Lt; -");
        assert_eq!(for_header("; i < 10;"), "-; Lt; -");
        assert_eq!(for_header(";; i += 1"), "-; -; PlusEq");
        assert_eq!(for_header(";;"), "-; -; -");
    }

    #[test]
    fn every_name_of_a_declaration_is_declared() {
        let db = lowered("int a, b, c = 2;");
        let decls = db
            .var_decls
            .iter()
            .map(|x| (x.name.lookup(&db).name.as_str(), x.decl_type, x.init.is_some()))
            .collect::<Vec<_>>();
        assert_eq!(decls, [
            ("a", VarDeclType::Int, false),
            ("b", VarDeclType::Int, false),
            ("c", VarDeclType::Int, true)
        ]);

        let Some(Stmt::VarDecl(stmt)) = db.stmts.first() else { panic!("no declaration") };
        assert_eq!(stmt.decls.len(), 3);
        let mut declared = db.blocks[0].sym_table.map.keys().collect::<Vec<_>>();
        declared.sort();
        assert_eq!(declared, ["a", "b", "c"]);
    }

    #[test]
    fn wildcards_are_patterns() {
        let db = lowered("match (x) { 1 -> {} _ -> {} } for ([_, int v] in a) {}");

        let Some(Stmt::Match(node)) = db.stmts.iter().find(|x| matches!(x, Stmt::Match(_))) else {
            panic!("no `match` statement");
        };
        assert!(matches!(node.arms.as_slice(), [
            MatchArm { pat: Pat::Literal(_), .. },
            MatchArm { pat: Pat::Wildcard, .. }
        ]));

        let Some(Stmt::ForRange(node)) = db.stmts.iter().find(|x| matches!(x, Stmt::ForRange(_)))
        else {
            panic!("no `for` statement");
        };
        let Pat::Arr(pats) = &node.pat else { panic!("not an array pattern") };
        assert!(matches!(pats.as_slice(), [Pat::Wildcard, Pat::VarDecl(_)]));
    }
}
