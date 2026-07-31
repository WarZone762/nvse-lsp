use std::collections::HashMap;

use db::{Database, FileId};
use itertools::Itertools;

use super::*;
use crate::game_data::{Form, FormType, GlobalsDatabaseId};

pub fn infer(db: &mut Database, gdb_id: GlobalsDatabaseId, file_id: FileId) -> InferResult {
    let mut ctx = InferCtx::new(db, gdb_id, file_id);
    ctx.script(&db[file_id].hir);
    ctx.into_result()
}

struct InferCtx<'a> {
    db: &'a Database,
    script_db: &'a ScriptDatabase,
    gdb_id: GlobalsDatabaseId,
    file_id: FileId,
    expr_types: HashMap<ExprId, Type>,
    name_types: HashMap<NameId, Type>,
    globals: HashMap<String, (Type, GlobalsDatabaseId)>,
    narrowing_stack: Vec<HashMap<NameId, Type>>,
    return_types: Vec<Vec<Type>>,
}

impl<'a> InferCtx<'a> {
    fn new(db: &'a Database, gdb_id: GlobalsDatabaseId, file_id: FileId) -> Self {
        Self {
            script_db: &db[file_id].script_db,
            db,
            gdb_id,
            file_id,
            expr_types: HashMap::new(),
            name_types: HashMap::new(),
            globals: HashMap::new(),
            narrowing_stack: vec![],
            return_types: vec![],
        }
    }

    fn script(&mut self, node: &Script) {
        if let Some(name) = node.name {
            self.name_types.insert(name, Type::form(Form::Other(FormType::SCPT)));
        }
        for item in &node.items {
            self.item(*item);
        }
    }

    fn item(&mut self, node: ItemId) {
        match node.lookup(self.script_db) {
            Item::FnDecl(x) => {
                self.return_types.push(vec![]);
                for p in &x.params {
                    self.var_decl(*p, None);
                }
                self.block(x.block);
                let params: Vec<Type> = x
                    .params
                    .iter()
                    .map(|p| self.name_types[&p.lookup(self.script_db).name].clone())
                    .collect();
                let returns = self.return_types.pop().unwrap_or_default();
                let ret_ty = returns.into_iter().fold(Type::void(), |acc, ty| acc.union(&ty));
                if let Some(name) = x.name {
                    self.name_types.insert(
                        name,
                        Type::Function(Box::new(FunctionSignature { ret: ret_ty, params })),
                    );
                }
            }
            Item::BlockType(x) => self.block(x.block),
            Item::VarDecl(x) => self.var_decl(x.decl, None),
        }
    }

    fn block(&mut self, node: BlockId) {
        for stmt in &node.lookup(self.script_db).stmts {
            self.stmt(*stmt);
        }
    }

    fn stmt(&mut self, node: StmtId) {
        match node.lookup(self.script_db) {
            Stmt::For(x) => self.stmt_for(x),
            Stmt::ForRange(x) => self.stmt_for_range(x),
            Stmt::If(x) => self.stmt_if(x),
            Stmt::Match(x) => self.stmt_match(x),
            Stmt::While(x) => self.stmt_while(x),
            Stmt::VarDecl(x) => self.var_decl(x.decl, None),
            Stmt::Return(x) => {
                if let Some(expr) = x.expr {
                    let ty = self.expr(expr, None);
                    if let Some(returns) = self.return_types.last_mut() {
                        returns.push(ty);
                    }
                } else if let Some(returns) = self.return_types.last_mut() {
                    returns.push(Type::void());
                }
            }
            Stmt::Break(_) | Stmt::Continue(_) => (),
            Stmt::Block(x) => self.block(*x),
            Stmt::Expr(x) => {
                self.expr(x.expr, None);
            }
        }
    }

    fn stmt_for(&mut self, node: &ForStmt) {
        if let Some(init) = &node.init {
            self.var_decl(*init, None);
        }
        if let Some(cond) = &node.cond {
            self.expr(*cond, Some(&Type::bool_()));
        }
        if let Some(loop_expr) = &node.loop_expr {
            self.expr(*loop_expr, None);
        }
        self.block(node.block);
    }

    fn stmt_for_range(&mut self, node: &ForRangeStmt) {
        let iterable_ty = self.expr(node.iterable, None);
        let elem_ty = iterable_ty.as_map().map(|(_, v)| v.clone()).unwrap_or(Type::Any);
        self.pat_with_type(&node.pat, &elem_ty);
        self.block(node.block);
    }

    fn stmt_if(&mut self, node: &IfStmt) {
        self.expr(node.cond, Some(&Type::bool_()));
        let narrowing = self.extract_narrowing(node.cond);

        self.narrowing_stack.push(HashMap::new());
        if let Some(ref n) = narrowing {
            let name_id = n.name_id();
            let narrowed = n.apply_to(&self.get_name_type(name_id));
            if let Some(scope) = self.narrowing_stack.last_mut() {
                scope.insert(name_id, narrowed);
            }
        }
        self.block(node.true_branch);
        self.narrowing_stack.pop();

        match &node.false_branch {
            Some(ElseBranch::Block(x)) => {
                self.narrowing_stack.push(HashMap::new());
                if let Some(n) = narrowing {
                    let inverted = n.invert();
                    let name_id = inverted.name_id();
                    let narrowed = inverted.apply_to(&self.get_name_type(name_id));
                    if let Some(scope) = self.narrowing_stack.last_mut() {
                        scope.insert(name_id, narrowed);
                    }
                }
                self.block(*x);
                self.narrowing_stack.pop();
            }
            Some(ElseBranch::If(x)) => self.stmt(*x),
            None => (),
        }
    }

    fn stmt_match(&mut self, node: &MatchStmt) {
        self.expr(node.expr, None);
        for arm in &node.arms {
            self.pat(&arm.pat);
            self.block(arm.block);
        }
    }

    fn stmt_while(&mut self, node: &WhileStmt) {
        self.expr(node.cond, Some(&Type::bool_()));
        let narrowing = self.extract_narrowing(node.cond);
        self.narrowing_stack.push(HashMap::new());
        if let Some(ref n) = narrowing {
            let name_id = n.name_id();
            let narrowed = n.apply_to(&self.get_name_type(name_id));
            if let Some(scope) = self.narrowing_stack.last_mut() {
                scope.insert(name_id, narrowed);
            }
        }
        self.block(node.block);
        self.narrowing_stack.pop();
    }

    fn pat(&mut self, node: &Pat) {
        match node {
            Pat::StrExpr(x) | Pat::Literal(x) => {
                self.expr(*x, None);
            }
            Pat::VarDecl(x) => self.var_decl(*x, None),
            Pat::Arr(x) => {
                for p in x {
                    self.pat(p);
                }
            }
        }
    }

    fn pat_with_type(&mut self, node: &Pat, expected: &Type) {
        match node {
            Pat::StrExpr(x) | Pat::Literal(x) => {
                self.expr(*x, Some(expected));
            }
            Pat::VarDecl(x) => self.var_decl(*x, Some(expected)),
            Pat::Arr(x) => {
                let elem_ty = expected.as_map().map(|(_, v)| v).unwrap_or(expected);
                for p in x {
                    self.pat_with_type(p, elem_ty);
                }
            }
        }
    }

    fn var_decl<'b>(&mut self, node: VarDeclId, expected: impl Into<Option<&'b Type>>) {
        let expected = expected.into();
        let var_decl = node.lookup(self.script_db);
        let decl_ty = Type::from(var_decl.decl_type);

        let ty = if let Some(init) = &var_decl.init {
            let init_ty = self.expr(*init, &decl_ty);
            if init_ty != Type::Any && init_ty.is_subtype(&decl_ty) { init_ty } else { decl_ty }
        } else {
            match expected {
                Some(expected) if *expected != Type::Any && expected.is_subtype(&decl_ty) => {
                    expected.clone()
                }
                _ => decl_ty,
            }
        };

        self.name_types.insert(var_decl.name, ty);
    }

    fn expr<'b>(&mut self, node: ExprId, expected: impl Into<Option<&'b Type>>) -> Type {
        let expected = expected.into();
        let ty = match node.lookup(self.script_db) {
            Expr::Missing => Type::Any,
            Expr::Bin(x) => self.expr_bin(x, expected),
            Expr::Ternary(x) => self.expr_ternary(x, expected),
            Expr::Unary(x) => self.expr_unary(x),
            Expr::Postfix(x) => self.expr_postfix(x),
            Expr::Field(x) => self.expr_field(x, expected),
            Expr::Subscript(x) => self.expr_subscript(x, expected),
            Expr::Call(x) => self.expr_call(x),
            Expr::Paren(x) => self.expr(x.expr, expected),
            Expr::Lambda(x) => self.expr_lambda(x, expected),
            Expr::NameRef(x) => self.resolve(x, expected),
            Expr::Str(x) => {
                for shard in &x.shards {
                    if let StrShard::Expr { expr, .. } = shard.lookup(self.script_db) {
                        self.expr(*expr, None);
                    }
                }
                Type::string()
            }
            Expr::LitArr(x) => self.expr_lit_arr(x, expected),
            Expr::LitMap(x) => self.expr_lit_map(x, expected),
            Expr::Literal(x) => match x {
                Literal::Number(_) => Type::number(),
                Literal::Bool(_) => Type::bool_(),
            },
        };
        self.expr_types.insert(node, ty.clone());

        ty
    }

    fn expr_bin<'b>(&mut self, node: &BinExpr, expected: impl Into<Option<&'b Type>>) -> Type {
        match node.op {
            BinOpKind::Eq => {
                let rhs_ty = self.expr(node.rhs, expected);
                self.handle_assignment(node.lhs, &rhs_ty);
                rhs_ty
            }
            BinOpKind::PlusEq
            | BinOpKind::MinusEq
            | BinOpKind::AsteriskEq
            | BinOpKind::SlashEq
            | BinOpKind::PercentEq
            | BinOpKind::CircumflexEq
            | BinOpKind::VbarEq
            | BinOpKind::AmpersandEq => {
                let rhs_ty = self.expr(node.rhs, &Type::number());
                self.handle_assignment(node.lhs, &rhs_ty);
                Type::number()
            }
            BinOpKind::Plus
            | BinOpKind::Minus
            | BinOpKind::Asterisk
            | BinOpKind::Slash
            | BinOpKind::Percent
            | BinOpKind::Circumflex => {
                self.expr(node.lhs, &Type::number());
                self.expr(node.rhs, &Type::number());
                Type::number()
            }
            BinOpKind::Vbar | BinOpKind::Ampersand | BinOpKind::Lt2 | BinOpKind::Gt2 => {
                self.expr(node.lhs, &Type::number());
                self.expr(node.rhs, &Type::number());
                Type::number()
            }
            BinOpKind::Eq2
            | BinOpKind::ExclamationEq
            | BinOpKind::Lt
            | BinOpKind::LtEq
            | BinOpKind::Gt
            | BinOpKind::GtEq => {
                let lhs_ty = self.expr(node.lhs, None);
                self.expr(node.rhs, &lhs_ty);
                Type::bool_()
            }
            BinOpKind::Vbar2 | BinOpKind::Ampersand2 => {
                self.expr(node.lhs, &Type::bool_());
                self.expr(node.rhs, &Type::bool_());
                Type::bool_()
            }
            BinOpKind::Colon | BinOpKind::Colon2 => {
                self.expr(node.lhs, None);
                self.expr(node.rhs, None);
                Type::Any
            }
            BinOpKind::Unknown => {
                self.expr(node.lhs, None);
                self.expr(node.rhs, None);
                Type::Any
            }
        }
    }

    fn handle_assignment(&mut self, lhs: ExprId, ty: &Type) {
        if let Expr::NameRef(name_ref) = lhs.lookup(self.script_db)
            && let Some(Symbol::Local(_, name_id)) = self.db.resolve(self.file_id, name_ref)
        {
            self.name_types
                .entry(*name_id)
                .and_modify(|x| *x = ty.clone())
                .or_insert_with(|| ty.clone());
        } else {
            self.expr(lhs, ty);
        }
    }

    fn expr_unary(&mut self, node: &UnaryExpr) -> Type {
        let operand_ty = self.expr(node.operand, None);
        match node.op {
            UnaryOpKind::Dollar => Type::string(),
            UnaryOpKind::NumSign => Type::number(),
            UnaryOpKind::Exclamation => Type::bool_(),
            UnaryOpKind::Tilde => Type::number(),
            UnaryOpKind::Minus | UnaryOpKind::Plus => Type::number(),
            UnaryOpKind::Plus2 | UnaryOpKind::Minus2 => Type::number(),
            UnaryOpKind::Asterisk | UnaryOpKind::Ampersand => operand_ty,
            UnaryOpKind::Unknown => Type::Any,
        }
    }

    fn expr_postfix(&mut self, node: &PostfixExpr) -> Type {
        self.expr(node.operand, Some(&Type::number()));
        Type::number()
    }

    fn expr_ternary(&mut self, node: &TernaryExpr, expected: Option<&Type>) -> Type {
        self.expr(node.cond, Some(&Type::bool_()));
        let true_ty = self.expr(node.true_expr, expected);
        let false_ty = self.expr(node.false_expr, expected);
        true_ty.union(&false_ty)
    }

    fn expr_field<'b>(&mut self, node: &FieldExpr, expected: impl Into<Option<&'b Type>>) -> Type {
        let rhs_ty = self.expr(node.field, expected);
        let field_name = match node.field.lookup(self.script_db) {
            Expr::NameRef(x) => Some(x.name.clone()),
            _ => None,
        };

        let lhs_ty_expected =
            field_name.as_ref().map(|name| Type::record(vec![(name.clone(), rhs_ty.clone())]));

        self.expr(node.lhs, &lhs_ty_expected);

        rhs_ty
    }

    fn expr_subscript<'b>(
        &mut self,
        node: &SubscriptExpr,
        expected: impl Into<Option<&'b Type>>,
    ) -> Type {
        let key_ty = self.expr(node.subscript, None);
        let lhs_expected = Type::map(key_ty, expected.into().cloned().unwrap_or(Type::Never));

        let lhs_ty = self.expr(node.lhs, &lhs_expected);

        lhs_ty.as_map().map(|(_, v)| v.clone()).unwrap_or(Type::Never)
    }

    fn expr_call(&mut self, node: &CallExpr) -> Type {
        let lhs_ty = self.expr(node.lhs, None);
        match &lhs_ty {
            Type::Function(sig) => {
                for (i, arg) in node.args.iter().enumerate() {
                    self.expr(*arg, sig.params.get(i));
                }
                sig.ret.clone()
            }
            _ => {
                for arg in &node.args {
                    self.expr(*arg, None);
                }
                Type::Never
            }
        }
    }

    fn expr_lambda(&mut self, node: &LambdaExpr, expected: Option<&Type>) -> Type {
        let (expected_params, expected_ret) = match expected {
            Some(Type::Function(sig)) => (Some(&sig.params), Some(&sig.ret)),
            _ => (None, None),
        };
        for (i, p) in node.params.iter().enumerate() {
            self.var_decl(*p, expected_params.and_then(|ps| ps.get(i)));
        }
        let ret = match node.block_or_expr {
            BlockOrExpr::Block(x) => {
                self.return_types.push(vec![]);
                self.block(x);
                let returns = self.return_types.pop().unwrap_or_default();
                returns.into_iter().fold(Type::void(), |acc, ty| acc.union(&ty))
            }
            BlockOrExpr::Expr(x) => self.expr(x, expected_ret),
        };
        let params: Vec<Type> = node
            .params
            .iter()
            .map(|p| self.name_types[&p.lookup(self.script_db).name].clone())
            .collect();
        Type::Function(Box::new(FunctionSignature { ret, params }))
    }

    fn expr_lit_arr(&mut self, node: &LitArr, expected: Option<&Type>) -> Type {
        let expected_elem =
            expected.and_then(|t| t.as_map()).map(|(_, v)| v).unwrap_or(&Type::Never);
        let elem_ty = node
            .exprs
            .iter()
            .map(|x| self.expr(*x, expected_elem))
            .reduce(|acc, x| acc.union(&x))
            .unwrap_or_else(|| expected_elem.clone());

        Type::map(Type::number(), elem_ty)
    }

    fn expr_lit_map(&mut self, node: &LitMap, expected: Option<&Type>) -> Type {
        let expected_kv = expected.and_then(|t| t.as_map());
        let expected_k = expected_kv.map(|(k, _)| k).unwrap_or(&Type::Never);
        let expected_v = expected_kv.map(|(_, v)| v).unwrap_or(&Type::Never);

        let (k_ty, v_ty) = node
            .kv_pairs
            .iter()
            .map(|(k, v)| (self.expr(*k, expected_k), self.expr(*v, expected_v)))
            .reduce(|(acc_k, acc_v), (k, v)| (acc_k.union(&k), acc_v.union(&v)))
            .unwrap_or_else(|| (expected_k.clone(), expected_v.clone()));
        Type::map(k_ty, v_ty)
    }

    fn resolve<'b>(&mut self, name_ref: &NameRef, expected: impl Into<Option<&'b Type>>) -> Type {
        let expected = expected.into().unwrap_or(&Type::Never);

        match self.db.resolve(self.file_id, name_ref) {
            Some(Symbol::Local(_, name_id)) => {
                self.name_types
                    .entry(*name_id)
                    .and_modify(|ty| *ty = ty.union(expected))
                    .or_insert(expected.clone());

                self.get_name_type(*name_id)
            }
            Some(Symbol::Global(gdb, _)) => {
                let ty = self.db[*gdb].globals[&name_ref.name].union(expected);

                self.globals
                    .entry(name_ref.name.clone())
                    .and_modify(|(t, _)| *t = t.union(&ty))
                    .or_insert((ty, *gdb))
                    .0
                    .clone()
            }
            None => self
                .globals
                .entry(name_ref.name.clone())
                .and_modify(|(t, _)| *t = t.union(expected))
                .or_insert((expected.clone(), self.gdb_id))
                .0
                .clone(),
        }
    }

    fn extract_narrowing(&self, expr_id: ExprId) -> Option<Narrowing> {
        match expr_id.lookup(self.script_db) {
            Expr::NameRef(x) => match self.db.resolve(self.file_id, x) {
                Some(Symbol::Local(_, name)) => Some(Narrowing::Truthy(*name)),
                _ => None,
            },
            Expr::Unary(x) if x.op == UnaryOpKind::Exclamation => {
                self.extract_narrowing(x.operand).map(Narrowing::invert)
            }
            Expr::Paren(x) => self.extract_narrowing(x.expr),
            _ => None,
        }
    }

    fn into_result(self) -> InferResult {
        InferResult {
            expr_types: self.expr_types,
            name_types: self.name_types,
            globals: self.globals,
        }
    }

    fn get_name_type(&self, name_id: NameId) -> Type {
        for scope in self.narrowing_stack.iter().rev() {
            if let Some(ty) = scope.get(&name_id) {
                return ty.clone();
            }
        }
        self.name_types.get(&name_id).cloned().unwrap_or(Type::Never)
    }
}

enum Narrowing {
    Truthy(NameId),
    Falsy(NameId),
}

impl Narrowing {
    fn invert(self) -> Self {
        match self {
            Self::Truthy(n) => Self::Falsy(n),
            Self::Falsy(n) => Self::Truthy(n),
        }
    }

    fn apply_to(&self, current_type: &Type) -> Type {
        match self {
            Self::Truthy(_) => match current_type {
                Type::Union(types) => {
                    let filtered: Vec<_> =
                        types.iter().filter(|t| *t != &Type::void()).cloned().collect();
                    match filtered.len() {
                        0 => Type::Never,
                        1 => filtered.into_iter().next().unwrap(),
                        _ => Type::Union(filtered),
                    }
                }
                other => other.clone(),
            },
            Self::Falsy(_) => current_type.clone(),
        }
    }

    fn name_id(&self) -> NameId {
        match self {
            Self::Truthy(n) | Self::Falsy(n) => *n,
        }
    }
}

#[derive(Debug)]
pub struct InferResult {
    expr_types: HashMap<ExprId, Type>,
    name_types: HashMap<NameId, Type>,
    globals: HashMap<String, (Type, GlobalsDatabaseId)>,
}

impl InferResult {
    pub fn apply(self, db: &mut Database, file_id: FileId) {
        let grouped = self.globals.into_iter().into_group_map_by(|x| x.1.1);
        for (gdb, globals) in grouped {
            let file_globals = globals.into_iter().map(|(name, (ty, _))| (name, ty)).collect();
            db.globals_dbs[gdb.0].set_file_globals(file_id, file_globals);
            db.sync_scriptrunner_symbols();
        }

        let file_data = &mut db[file_id];
        file_data.name_types = HashMap::new();
        for (name_id, ty) in self.name_types {
            file_data.name_types.insert(name_id, ty);
        }

        file_data.types = HashMap::new();
        for (expr_id, ty) in self.expr_types {
            file_data.types.insert(expr_id, ty);
        }
    }
}

#[cfg(test)]
mod test {
    use tower_lsp::lsp_types::{TextDocumentItem, Url};

    use super::*;
    use crate::hir::printer::{Print, Printer};

    #[test]
    fn a() {
        let mut db = Database::new();
        let doc = db.add_doc(TextDocumentItem {
            uri: Url::parse("file://test").unwrap(),
            language_id: "NVSEScript".into(),
            version: 0,
            // text: "name foo; fn main() {int bar = 123; int foo = a(bar, \"123\")}".into(),
            text: include_str!("../../test_data/scratch.gek").into(),
            // text: include_str!("../../test_data/cases/test.gek").into(),
        });

        for _ in db.analyze_workspace() {}

        println!("{}", db[doc.0].hir.print_str(Printer::new(*doc, &db, &db[doc.0].script_db)));
    }
}
