use std::{collections::HashSet, num::IntErrorKind};

use db::{FileId, ItemError};

use super::*;
use crate::{
    ast,
    syntax_node::{Node, Token, TokenKind},
};

pub fn lower(text: &str, file_id: db::FileId, script: ast::Script) -> (Script, ScriptDatabase) {
    let mut ctx = LowerCtx::new(text, file_id);
    let script = ctx.script(script);
    let script_db = ctx.finish();

    (script, script_db)
}

/// Names are bound while lowering, in the order of the source and by the
/// scopes of NVSE's `VariableResolution` pass. A name is bound to the last
/// declaration before it, in the innermost scope that has one.
#[derive(Debug)]
struct LowerCtx<'a> {
    text: &'a str,
    file_id: FileId,
    script_db: ScriptDatabase,
    /// The scopes around what is being lowered, the innermost one last.
    scopes: Vec<SymbolTable>,
}

impl<'a> LowerCtx<'a> {
    fn new(text: &'a str, file_id: FileId) -> Self {
        Self { text, file_id, script_db: ScriptDatabase::new(), scopes: vec![] }
    }

    fn finish(self) -> ScriptDatabase {
        self.script_db
    }

    fn script(&mut self, node: ast::Script) -> Script {
        let syntax = node.syntax().clone();
        self.in_scope(&syntax, |ctx| Script {
            name: ctx.name(node.name()),
            items: ctx.items(node.items()),
            node,
        })
    }

    /// The variables of the script are declared before anything that uses
    /// them, wherever they are in it.
    fn items(&mut self, items: ast::AstChildren<ast::Item>) -> Vec<ItemId> {
        let items = items.collect::<Vec<_>>();
        self.item_errors(&items);
        let mut lowered = vec![None; items.len()];

        for is_var_decl in [true, false] {
            for (item, lowered) in items.iter().zip(&mut lowered) {
                if matches!(item, ast::Item::VarDecl(_)) == is_var_decl {
                    *lowered = self.item(item.clone());
                }
            }
        }

        lowered.into_iter().flatten().collect()
    }

    /// A script is a function or it is blocks, as NVSE's type checker has
    /// it, and it has each block once. Two blocks are the same one when their
    /// type and their parameter are spelled the same.
    fn item_errors(&mut self, items: &[ast::Item]) {
        const BOTH: &str = "Cannot have a function block and an event block in the same script";
        const DUPLICATE: &str = "Duplicate block declaration";

        let (mut has_fn, mut has_block) = (false, false);
        let mut blocks = HashSet::new();
        for item in items {
            let (token, is_fn) = match item {
                ast::Item::FnDecl(x) => (x.fn_kw(), true),
                ast::Item::BlockType(x) => (x.blocktype(), false),
                ast::Item::VarDecl(_) => continue,
            };
            let Some(token) = token else { continue };

            let is_duplicate = match item {
                ast::Item::BlockType(x) => {
                    let param = x.param().and_then(|x| x.syntax().first_token().cloned());
                    let param = param.map(|x| x.text(self.text).to_string());
                    !blocks.insert((token.text(self.text).to_string(), param))
                }
                _ => has_fn,
            };
            let errors = [
                (if is_fn { has_block } else { has_fn }).then_some(BOTH),
                is_duplicate.then_some(DUPLICATE),
            ];
            for msg in errors.into_iter().flatten() {
                let (offset, len) = (token.offset, token.len);
                self.script_db.item_errors.push(ItemError { msg, offset, len });
            }

            has_fn |= is_fn;
            has_block |= !is_fn;
        }
    }

    fn item(&mut self, node: ast::Item) -> Option<ItemId> {
        let item = match node {
            ast::Item::FnDecl(x) => self.fn_decl(x, true)?.into(),
            ast::Item::BlockType(x) => self.block_type(x)?.into(),
            ast::Item::VarDecl(x) => self.stmt_var_decl(x)?.into(),
        };
        Some(self.script_db.add_item(item))
    }

    fn fn_decl(&mut self, node: ast::FnDeclItem, is_item: bool) -> Option<FnDeclItem> {
        let name = self.name(node.name());
        if let Some(name) = name {
            self.declare(name);
        }

        let syntax = node.syntax().clone();
        let lower = |ctx: &mut Self| {
            Some(FnDeclItem {
                name,
                params: node
                    .param_list()
                    .as_ref()?
                    .params()
                    .filter_map(|x| ctx.var_decl(Some(x)))
                    .collect(),
                block: ctx.block(node.block())?,
                node,
            })
        };

        // A `fn` of the script is the script as a function, and its
        // parameters are variables of the script. A function that a statement
        // declares is a variable that holds a lambda, which has a scope of
        // its own.
        if is_item { lower(self) } else { self.in_scope(&syntax, lower) }
    }

    fn block_type(&mut self, node: ast::BlockTypeItem) -> Option<BlockTypeItem> {
        let param = node.param().map(|x| self.block_param(x));
        Some(BlockTypeItem { param, block: self.block(node.block())?, node })
    }

    /// A name after the `::` of a block is a form, whatever the script
    /// declares with that name: NVSE looks it up among the forms alone.
    fn block_param(&mut self, node: ast::Expr) -> ExprId {
        match node {
            ast::Expr::NameRef(x) => {
                let name_ref = self.unbound_name_ref(x);
                self.script_db.add_expr(name_ref.map_or(Expr::Missing, Expr::from))
            }
            x => self.expr(Some(x)),
        }
    }

    fn stmt(&mut self, node: ast::Stmt) -> Option<StmtId> {
        let stmt = match node {
            ast::Stmt::FnDecl(x) => self.fn_decl(x, false)?.into(),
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
            ast::Stmt::Continue(x) => self.stmt_continue(x).into(),
            ast::Stmt::Empty(_) => return None,
        };
        Some(self.script_db.add_stmt(stmt))
    }

    fn stmt_var_decl(&mut self, node: ast::VarDeclStmt) -> Option<VarDeclStmt> {
        let decls = self.var_decls(node.var_decl()?);
        if decls.is_empty() {
            return None;
        }

        Some(VarDeclStmt { decls, node })
    }

    fn stmt_expr(&mut self, node: ast::ExprStmt) -> Option<ExprStmt> {
        Some(ExprStmt { expr: self.expr(node.expr()), node })
    }

    fn stmt_for(&mut self, node: ast::ForStmt) -> Option<ForStmt> {
        let syntax = node.syntax().clone();
        self.in_scope(&syntax, |ctx| {
            Some(ForStmt {
                init: node.init().and_then(|x| match x {
                    ast::ForInit::VarDecl(x) => ctx.var_decl(Some(x)).map(ForInit::VarDecl),
                    ast::ForInit::Expr(x) => Some(ForInit::Expr(ctx.expr(Some(x)))),
                }),
                cond: node.cond().map(|x| ctx.expr(Some(x))),
                loop_expr: node.loop_expr().map(|x| ctx.expr(Some(x))),
                block: ctx.block(node.block())?,
                node,
            })
        })
    }

    fn stmt_for_range(&mut self, node: ast::ForRangeStmt) -> Option<ForRangeStmt> {
        let syntax = node.syntax().clone();
        self.in_scope(&syntax, |ctx| {
            Some(ForRangeStmt {
                pat: ctx.pat(node.pat())?,
                iterable: ctx.expr(node.iterable()),
                block: ctx.block(node.block())?,
                node,
            })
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
                    self.in_scope(x.syntax(), |ctx| {
                        Some(MatchArm { pat: ctx.match_pat(&x)?, block: ctx.block(x.block())? })
                    })
                })
                .collect(),
            node,
        })
    }

    fn match_pat(&mut self, node: &ast::MatchArm) -> Option<MatchPat> {
        if node.underscore().is_some() {
            return Some(MatchPat::Default);
        }
        let Some(binding) = node.binding() else {
            return Some(MatchPat::Value(self.expr(node.expr())));
        };

        // The arm is the scope of the name, its condition included.
        let name = self.name(Some(binding))?;
        self.declare(name);
        Some(MatchPat::Cond { name, cond: self.expr(node.expr()) })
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

    fn stmt_continue(&mut self, node: ast::ContinueStmt) -> ContinueStmt {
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
        PostfixExpr { operand: self.expr(node.operand()), node }
    }

    fn expr_field(&mut self, node: ast::FieldExpr) -> FieldExpr {
        let lhs = self.expr(node.lhs());
        // A field is not a variable, whatever is declared with its name.
        let field = node.field().and_then(|x| self.unbound_name_ref(x));
        let field = self.script_db.add_expr(field.map_or(Expr::Missing, Expr::from));

        FieldExpr { lhs, field, node }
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
        let syntax = node.syntax().clone();
        self.in_scope(&syntax, |ctx| {
            Some(LambdaExpr {
                params: node
                    .params()
                    .as_ref()?
                    .params()
                    .filter_map(|x| ctx.var_decl(Some(x)))
                    .collect(),
                block_or_expr: ctx.block_or_expr(node.block_or_expr())?,
                node,
            })
        })
    }

    fn block_or_expr(&mut self, node: Option<ast::BlockOrExpr>) -> Option<BlockOrExpr> {
        Some(match node? {
            ast::BlockOrExpr::Block(x) => BlockOrExpr::Block(self.block(Some(x))?),
            ast::BlockOrExpr::Expr(x) => BlockOrExpr::Expr(self.expr(Some(x))),
        })
    }

    fn block(&mut self, node: Option<ast::BlockStmt>) -> Option<BlockId> {
        let node = node?;
        let syntax = node.syntax().clone();
        let block = self.in_scope(&syntax, |ctx| Block {
            stmts: node.stmts().filter_map(|x| ctx.stmt(x)).collect(),
            node,
        });
        Some(self.script_db.add_block(block))
    }

    fn pat(&mut self, node: Option<ast::Pat>) -> Option<Pat> {
        Some(match node? {
            ast::Pat::VarDecl(x) => Pat::VarDecl(self.var_decl(Some(x))?),
            ast::Pat::Arr(x) => {
                let elem = |x: Option<ast::VarDecl>| match x {
                    Some(x) => self.var_decl(Some(x)).map(Pat::VarDecl),
                    None => Some(Pat::Wildcard),
                };
                Pat::Arr(x.elems().map(elem).collect::<Option<_>>()?)
            }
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
                let name = self.name(Some(name))?;
                // The initializer is in the scope of the variable that it
                // initializes.
                self.declare(name);
                let var_decl = VarDecl {
                    decl_type,
                    name,
                    init: init.map(|x| self.expr(Some(x))),
                    node: node.clone(),
                };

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
        let name_ref = self.unbound_name_ref(node)?;
        Some(NameRef { decl: self.lookup(&name_ref.name), ..name_ref })
    }

    fn unbound_name_ref(&mut self, node: ast::NameRef) -> Option<NameRef> {
        Some(NameRef { name: self.token_text(node.ident().as_ref()?).into(), decl: None, node })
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
                value: number_value(self.token_text(&token)).ok()?.0,
                node,
            }),
            TokenKind::NULL => Literal::Null(node),
            TokenKind::BOOL => Literal::Bool(BoolLiteral {
                value: self.token_text(&token).eq_ignore_ascii_case("true"),
                node,
            }),
            _ => unreachable!(),
        })
    }

    fn token_text(&mut self, token: &Token) -> &str {
        token.text(self.text)
    }

    /// Lowers what is in the scope that a syntax node opens.
    fn in_scope<T>(&mut self, syntax: &Arc<Node>, f: impl FnOnce(&mut Self) -> T) -> T {
        self.scopes.push(SymbolTable::new());
        let res = f(self);
        let scope = self.scopes.pop().expect("LowerCtx::in_scope: no scope left to close");
        self.script_db.add_scope(syntax, scope);

        res
    }

    /// Declares a name in the innermost scope. A declaration that the scope
    /// already has of it is an error, and what follows is bound to the new
    /// one.
    fn declare(&mut self, name_id: NameId) {
        let name = name_id.lookup(&self.script_db).name.clone();
        let scope =
            self.scopes.last_mut().expect("LowerCtx::declare: no scope to declare a name in");

        if scope.map.insert(name, Symbol::Local(self.file_id, name_id)).is_some() {
            self.script_db.redeclarations.push(name_id);
        }
    }

    fn lookup(&self, name: &str) -> Option<NameId> {
        self.scopes.iter().rev().find_map(|x| match x.map.get(name)? {
            Symbol::Local(_, name) => Some(*name),
            Symbol::Command(_) | Symbol::Form(_) | Symbol::Unknown(_) => None,
        })
    }
}

/// The value of a number as NVSE reads it, and whether that is the value of
/// all of it. `0x` and `0b` are for another base, and any other number is as
/// far as it is a decimal one: the lexer takes hex digits in all of them, so
/// `1e5` is a number and so is `1f`. A binary number is as far as its own
/// digits go, too, and is the digits after its `b` alone.
///
/// A number that NVSE can't read has no value, see [`NumberError`].
pub fn number_value(text: &str) -> Result<(f64, bool), NumberError> {
    // NVSE reads a number of another base into 64 bits with a sign.
    let int = |digits: &str, radix| match i64::from_str_radix(digits, radix) {
        Ok(x) => Ok(x as f64),
        Err(x) if *x.kind() == IntErrorKind::PosOverflow => Err(NumberError::TooLarge),
        Err(_) => Err(NumberError::NoDigit),
    };

    let digits = text.get(2..).unwrap_or_default();
    let is_zero = text.starts_with('0');
    match text.as_bytes().get(1) {
        Some(b'x') if is_zero => Ok((int(digits, 16)?, true)),
        Some(b'x') => Ok((text[..1].parse().map_err(|_| NumberError::NoDigit)?, false)),
        Some(b'b') => {
            let len = digits.find(|c: char| !matches!(c, '0' | '1')).unwrap_or(digits.len());
            Ok((int(&digits[..len], 2)?, is_zero && len == digits.len()))
        }
        _ => {
            let read = |len| Some((text.get(..len)?.parse::<f64>().ok()?, len == text.len()));
            match (1..=text.len()).rev().find_map(read) {
                Some((value, _)) if value.is_infinite() => Err(NumberError::TooLarge),
                Some(x) => Ok(x),
                None => Err(NumberError::NoDigit),
            }
        }
    }
}

/// Why NVSE reads no value of a number. Its lexer throws an exception for
/// either, which nothing catches.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum NumberError {
    /// A number of another base has no digit of it after its `0x` or `b`.
    NoDigit,
    /// It is more than what the lexer reads it into holds: 64 bits with a
    /// sign for a number of another base, and a `double` for a decimal one.
    TooLarge,
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{test_support::in_fn, tree_builder::parse_str};

    fn lowered(stmts: &str) -> ScriptDatabase {
        let text = in_fn(stmts);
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
        let scope = db.scope(db.blocks[0].node.syntax()).expect("the block declares nothing");
        let mut declared = scope.map.keys().collect::<Vec<_>>();
        declared.sort();
        assert_eq!(declared, ["a", "b", "c"]);
    }

    /// What each use of a name is bound to, in the order of the source: the
    /// type of its declaration, `Fn` for a function, `Match` for the matched
    /// value of an arm and `-` for a name that nothing in scope declares.
    fn bindings(text: &str, name: &str) -> String {
        let db = lower(text, FileId(0), parse_str(text).0).1;
        let mut uses = db
            .exprs
            .iter()
            .filter_map(|x| match x {
                Expr::NameRef(x) if x.name == name => Some(x),
                _ => None,
            })
            .collect::<Vec<_>>();
        uses.sort_by_key(|x| x.node.syntax().offset);

        let is_matched = |decl: NameId| {
            let arms = db.stmts.iter().filter_map(|x| match x {
                Stmt::Match(x) => Some(&x.arms),
                _ => None,
            });
            arms.flatten().any(|x| matches!(x.pat, MatchPat::Cond { name, .. } if name == decl))
        };
        let binding = |x: &&NameRef| match x.decl {
            Some(decl) => match db.var_decls.iter().find(|x| x.name == decl) {
                Some(var_decl) => format!("{:?}", var_decl.decl_type),
                None if is_matched(decl) => "Match".into(),
                None => "Fn".into(),
            },
            None => "-".into(),
        };
        uses.iter().map(binding).collect::<Vec<_>>().join(" ")
    }

    /// The bindings of a name in the statements of a function.
    fn bindings_in_fn(stmts: &str, name: &str) -> String {
        bindings(&in_fn(stmts), name)
    }

    #[test]
    fn params_are_declared_in_their_function() {
        let stmts = "fn foo(int x) { x; }; fn bar(string x) { x; }; x;";
        assert_eq!(bindings_in_fn(stmts, "x"), "Int String -");
        let stmts = "ref f = fn (int x) -> x + 1; ref g = fn (string x) { x; }; x;";
        assert_eq!(bindings_in_fn(stmts, "x"), "Int String -");
        // A function is declared where its statement is, so that it can call
        // itself.
        assert_eq!(bindings_in_fn("foo; fn foo() { foo; }; foo;", "foo"), "- Fn Fn");
    }

    #[test]
    fn loop_variables_are_declared_in_their_loop() {
        let stmts = "for (int i = 0; i < 3; i += 1) { i; } for (string i in a) { i; } i;";
        assert_eq!(bindings_in_fn(stmts, "i"), "Int Int Int String -");
        let stmts = "for ([int k, string v] in a) { k; } for ([string k, int v] in a) { k; } k;";
        assert_eq!(bindings_in_fn(stmts, "k"), "Int String -");
    }

    #[test]
    fn match_arms_have_their_own_declarations() {
        // The name of the matched value is declared for its condition too.
        let stmts = "match (v) { n: n > 1 -> { n; } 2 -> { n; } } n;";
        assert_eq!(bindings_in_fn(stmts, "n"), "Match Match - -");
        let stmts = "int n; match (v) { n: n > 1 -> { string n; n; } n -> { n; } }";
        assert_eq!(bindings_in_fn(stmts, "n"), "Match String Int Int");
    }

    #[test]
    fn blocks_have_their_own_declarations() {
        assert_eq!(bindings_in_fn("{ int x; x; } { string x; x; } x;", "x"), "Int String -");
    }

    #[test]
    fn names_are_bound_in_source_order() {
        assert_eq!(bindings_in_fn("x; int x; x;", "x"), "- Int");
        assert_eq!(bindings_in_fn("int x; if (c) { x; string x; x; } x;", "x"), "Int String Int");
        assert_eq!(bindings_in_fn("int x; string x; x;", "x"), "String");
        // An initializer is in the scope of its own variable.
        assert_eq!(bindings_in_fn("int x; { string x = x; }", "x"), "String");
    }

    /// The names that are declared again in their scope, in the order that
    /// they are lowered in.
    fn redeclared(text: &str) -> String {
        let db = lower(text, FileId(0), parse_str(text).0).1;
        db.redeclarations.iter().map(|x| x.lookup(&db).name.as_str()).collect::<Vec<_>>().join(" ")
    }

    fn redeclared_in_fn(stmts: &str) -> String {
        redeclared(&in_fn(stmts))
    }

    #[test]
    fn a_scope_declares_a_name_once() {
        assert_eq!(redeclared_in_fn("int x; string x; int a, b, a;"), "x a");
        let stmts = "fn f(int x, string x) {}; ref g = fn (int y, int y) -> 1;";
        assert_eq!(redeclared_in_fn(stmts), "x y");
        assert_eq!(redeclared_in_fn("for ([int k, int k] in a) {}"), "k");
        // A function that a statement declares is a variable.
        assert_eq!(redeclared_in_fn("int f; fn f() {};"), "f");
    }

    #[test]
    fn another_scope_declares_a_name_again() {
        assert_eq!(redeclared_in_fn("int x; { int x; } if (c) { int x; } else { int x; }"), "");
        assert_eq!(redeclared_in_fn("int i; for (int i = 0;;) { int i; } for (int i in a) {}"), "");
        assert_eq!(redeclared_in_fn("int x; fn f(int x) { int x; }; ref g = fn (int x) -> x;"), "");
        assert_eq!(redeclared_in_fn("match (v) { n: n > 1 -> {} n: n < 0 -> {} }"), "");
        // Names are as they are spelled.
        assert_eq!(redeclared_in_fn("int x; int X;"), "");
    }

    #[test]
    fn the_script_declares_a_name_once() {
        assert_eq!(redeclared("name a; int g; GameMode { int g; } int g;"), "g");
        // The parameters of its functions are its variables, which are
        // declared after the ones it declares itself.
        assert_eq!(redeclared("name a; fn (int g) {} int g;"), "g");
        assert_eq!(redeclared("name a; fn (int x) {} fn (string x) {}"), "x");
        assert_eq!(redeclared("name a; fn (int x) { int x; }"), "");
    }

    #[test]
    fn script_variables_are_declared_before_the_blocks() {
        assert_eq!(bindings("name a; GameMode { g; } int g;", "g"), "Int");

        let text = "name a; GameMode {} int g; fn () {}";
        let (script, db) = lower(text, FileId(0), parse_str(text).0);
        let items = script.items.iter().map(|x| x.lookup(&db)).collect::<Vec<_>>();
        assert!(matches!(items.as_slice(), [
            Item::BlockType(_),
            Item::VarDecl(_),
            Item::FnDecl(_)
        ]));
    }

    #[test]
    fn params_of_script_functions_are_script_variables() {
        assert_eq!(bindings("name a; fn (int x) { x; } GameMode { x; }", "x"), "Int Int");
        assert_eq!(bindings("name a; GameMode { x; } fn (int x) { x; }", "x"), "- Int");
        // Each function is lowered before the next one declares the name
        // again.
        assert_eq!(bindings("name a; fn (int x) { x; } fn (string x) { x; }", "x"), "Int String");
    }

    #[test]
    fn the_parameter_of_a_block_is_not_a_variable() {
        // NVSE compiles this, and the block is still the player's.
        assert_eq!(
            bindings("name a; int Player; OnActivate::Player { Player; }", "Player"),
            "- Int"
        );

        let text = "name a; OnActivate::Player {} MenuMode::1012 {} GameMode {}";
        let (script, db) = lower(text, FileId(0), parse_str(text).0);
        let params = script.items.iter().map(|x| match x.lookup(&db) {
            Item::BlockType(x) => x.param.map(|x| x.lookup(&db)),
            _ => None,
        });
        assert!(matches!(params.collect::<Vec<_>>().as_slice(), [
            Some(Expr::NameRef(NameRef { decl: None, .. })),
            Some(Expr::Literal(_)),
            None
        ]));
    }

    #[test]
    fn fields_are_not_variables() {
        assert_eq!(bindings_in_fn("int x; r.x; r.x(); x;", "x"), "- - Int");
    }

    #[test]
    fn match_arms_are_values_conditions_and_a_default() {
        let db = lowered("match (x) { 1 -> {} y -> {} n: n > 3 -> {} _ -> {} }");

        let Some(Stmt::Match(node)) = db.stmts.iter().find(|x| matches!(x, Stmt::Match(_))) else {
            panic!("no `match` statement");
        };
        assert!(matches!(node.arms.as_slice(), [
            MatchArm { pat: MatchPat::Value(_), .. },
            MatchArm { pat: MatchPat::Value(_), .. },
            MatchArm { pat: MatchPat::Cond { .. }, .. },
            MatchArm { pat: MatchPat::Default, .. }
        ]));
    }

    #[test]
    fn wildcards_are_places_of_a_pattern() {
        let db = lowered("for ([_, int v] in a) {}");

        let Some(Stmt::ForRange(node)) = db.stmts.iter().find(|x| matches!(x, Stmt::ForRange(_)))
        else {
            panic!("no `for` statement");
        };
        let Pat::Arr(pats) = &node.pat else { panic!("not an array pattern") };
        assert!(matches!(pats.as_slice(), [Pat::Wildcard, Pat::VarDecl(_)]));
    }
}
