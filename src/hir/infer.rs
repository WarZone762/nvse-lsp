use std::collections::HashMap;

use db::{Database, FileId};
use itertools::Itertools;

use super::*;
use crate::{
    doc::Doc,
    game_data::{FormType, GlobalsDatabaseId},
};

pub fn infer(doc: &Doc<'_>, gdb_id: GlobalsDatabaseId) -> InferResult {
    let mut ctx = InferCtx::new(doc, gdb_id);
    ctx.script(&doc.hir);
    ctx.into_result()
}

struct InferCtx<'a> {
    doc: &'a Doc<'a>,
    script_db: &'a ScriptDatabase,
    gdb_id: GlobalsDatabaseId,
    expr_types: HashMap<ExprId, Ty>,
    name_types: HashMap<NameId, Ty>,
    globals: HashMap<String, (Ty, GlobalsDatabaseId)>,
    narrowing_stack: Vec<HashMap<NameId, Ty>>,
    return_types: Vec<Vec<Ty>>,
}

impl<'a> InferCtx<'a> {
    fn new(doc: &'a Doc<'a>, gdb_id: GlobalsDatabaseId) -> Self {
        Self {
            doc,
            script_db: &doc.script_db,
            gdb_id,
            expr_types: HashMap::new(),
            name_types: HashMap::new(),
            globals: HashMap::new(),
            narrowing_stack: vec![],
            return_types: vec![],
        }
    }

    fn script(&mut self, node: &Script) {
        if let Some(name) = node.name {
            self.name_types.insert(name, Ty::form(FormType::SCPT));
        }
        for item in &node.items {
            self.item(*item);
        }
    }

    fn item(&mut self, node: ItemId) {
        match node.lookup(self.script_db) {
            Item::FnDecl(x) => {
                self.fn_decl(x);
            }
            Item::BlockType(x) => self.block(x.block),
            Item::VarDecl(x) => self.var_decl(x.decl, None),
        }
    }

    fn fn_decl(&mut self, node: &FnDeclItem) {
        self.return_types.push(vec![]);
        for p in &node.params {
            self.var_decl(*p, None);
        }
        self.block(node.block);
        let params: Vec<Ty> = node
            .params
            .iter()
            .map(|p| self.name_types[&p.lookup(self.script_db).name].clone())
            .collect();
        let returns = self.return_types.pop().unwrap_or_default();
        let ret_ty = returns.into_iter().fold(Ty::void(), |acc, ty| acc.union(&ty));
        if let Some(name) = node.name {
            self.name_types.insert(name, Ty::func(FunctionSignature { ret: ret_ty, params }));
        }
    }

    fn block(&mut self, node: BlockId) {
        for stmt in &node.lookup(self.script_db).stmts {
            self.stmt(*stmt);
        }
    }

    fn stmt(&mut self, node: StmtId) {
        match node.lookup(self.script_db) {
            Stmt::FnDecl(x) => self.fn_decl(x),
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
                    returns.push(Ty::void());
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
            self.expr(*cond, Some(&Ty::bool_()));
        }
        if let Some(loop_expr) = &node.loop_expr {
            self.expr(*loop_expr, None);
        }
        self.block(node.block);
    }

    fn stmt_for_range(&mut self, node: &ForRangeStmt) {
        let iterable_ty = self.expr(node.iterable, None);
        let elem_ty = iterable_ty.as_array().map(|x| x.elem.clone()).unwrap_or(Ty::Any);
        self.pat_with_type(&node.pat, &elem_ty);
        self.block(node.block);
    }

    fn stmt_if(&mut self, node: &IfStmt) {
        self.expr(node.cond, Some(&Ty::bool_()));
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
        self.expr(node.cond, Some(&Ty::bool_()));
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

    fn pat_with_type(&mut self, node: &Pat, expected: &Ty) {
        match node {
            Pat::StrExpr(x) | Pat::Literal(x) => {
                self.expr(*x, Some(expected));
            }
            Pat::VarDecl(x) => self.var_decl(*x, Some(expected)),
            Pat::Arr(x) => {
                let elem_ty = expected.as_array().map(|x| &x.elem).unwrap_or(expected);
                for p in x {
                    self.pat_with_type(p, elem_ty);
                }
            }
        }
    }

    fn var_decl<'b>(&mut self, node: VarDeclId, expected: impl Into<Option<&'b Ty>>) {
        let expected = expected.into();
        let var_decl = node.lookup(self.script_db);
        let decl_ty = Ty::from(var_decl.decl_type);

        let ty = if let Some(init) = &var_decl.init {
            let init_ty = self.expr(*init, &decl_ty);
            if !init_ty.is_any() && init_ty.is_subset(&decl_ty) { init_ty } else { decl_ty }
        } else {
            match expected {
                Some(expected) if !expected.is_any() && expected.is_subset(&decl_ty) => {
                    expected.clone()
                }
                _ => decl_ty,
            }
        };

        self.name_types.insert(var_decl.name, ty);
    }

    fn expr<'b>(&mut self, node: ExprId, expected: impl Into<Option<&'b Ty>>) -> Ty {
        let expected = expected.into();
        let ty = match node.lookup(self.script_db) {
            Expr::Missing => Ty::Any,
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
                Ty::string()
            }
            Expr::LitArr(x) => self.expr_lit_arr(x, expected),
            Expr::LitMap(x) => self.expr_lit_map(x, expected),
            Expr::Literal(x) => match x {
                Literal::Number(_) => Ty::number(),
                Literal::Bool(_) => Ty::bool_(),
            },
        };
        self.expr_types.insert(node, ty.clone());

        ty
    }

    fn expr_bin<'b>(&mut self, node: &BinExpr, expected: impl Into<Option<&'b Ty>>) -> Ty {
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
                let rhs_ty = self.expr(node.rhs, &Ty::number());
                self.handle_assignment(node.lhs, &rhs_ty);
                Ty::number()
            }
            BinOpKind::Plus
            | BinOpKind::Minus
            | BinOpKind::Asterisk
            | BinOpKind::Slash
            | BinOpKind::Percent
            | BinOpKind::Circumflex => {
                self.expr(node.lhs, &Ty::number());
                self.expr(node.rhs, &Ty::number());
                Ty::number()
            }
            BinOpKind::Vbar | BinOpKind::Ampersand | BinOpKind::Lt2 | BinOpKind::Gt2 => {
                self.expr(node.lhs, &Ty::number());
                self.expr(node.rhs, &Ty::number());
                Ty::number()
            }
            BinOpKind::Eq2
            | BinOpKind::ExclamationEq
            | BinOpKind::Lt
            | BinOpKind::LtEq
            | BinOpKind::Gt
            | BinOpKind::GtEq => {
                let lhs_ty = self.expr(node.lhs, None);
                self.expr(node.rhs, &lhs_ty);
                Ty::bool_()
            }
            BinOpKind::Vbar2 | BinOpKind::Ampersand2 => {
                self.expr(node.lhs, &Ty::bool_());
                self.expr(node.rhs, &Ty::bool_());
                Ty::bool_()
            }
            BinOpKind::Colon | BinOpKind::Colon2 => {
                self.expr(node.lhs, None);
                self.expr(node.rhs, None);
                Ty::Any
            }
            BinOpKind::Unknown => {
                self.expr(node.lhs, None);
                self.expr(node.rhs, None);
                Ty::Any
            }
        }
    }

    fn handle_assignment(&mut self, lhs: ExprId, ty: &Ty) {
        if let Expr::NameRef(name_ref) = lhs.lookup(self.script_db)
            && let Some(Symbol::Local(_, name_id)) = self.doc.resolve_name_ref(name_ref)
        {
            self.name_types
                .entry(*name_id)
                .and_modify(|x| *x = ty.clone())
                .or_insert_with(|| ty.clone());
        } else {
            self.expr(lhs, ty);
        }
    }

    fn expr_unary(&mut self, node: &UnaryExpr) -> Ty {
        let operand_ty = self.expr(node.operand, None);
        match node.op {
            UnaryOpKind::Dollar => Ty::string(),
            UnaryOpKind::NumSign => Ty::number(),
            UnaryOpKind::Exclamation => Ty::bool_(),
            UnaryOpKind::Tilde => Ty::number(),
            UnaryOpKind::Minus | UnaryOpKind::Plus => Ty::number(),
            UnaryOpKind::Plus2 | UnaryOpKind::Minus2 => Ty::number(),
            UnaryOpKind::Asterisk | UnaryOpKind::Ampersand => operand_ty,
            UnaryOpKind::Unknown => Ty::Any,
        }
    }

    fn expr_postfix(&mut self, node: &PostfixExpr) -> Ty {
        self.expr(node.operand, Some(&Ty::number()));
        Ty::number()
    }

    fn expr_ternary(&mut self, node: &TernaryExpr, expected: Option<&Ty>) -> Ty {
        self.expr(node.cond, Some(&Ty::bool_()));
        let true_ty = self.expr(node.true_expr, expected);
        let false_ty = self.expr(node.false_expr, expected);
        true_ty.union(&false_ty)
    }

    fn expr_field<'b>(&mut self, node: &FieldExpr, expected: impl Into<Option<&'b Ty>>) -> Ty {
        let rhs_ty = self.expr(node.field, expected);
        self.expr(node.lhs, None);

        rhs_ty
    }

    fn expr_subscript<'b>(
        &mut self,
        node: &SubscriptExpr,
        expected: impl Into<Option<&'b Ty>>,
    ) -> Ty {
        let key_ty = self.expr(node.subscript, None);
        let lhs_expected = Ty::map(key_ty, expected.into().cloned().unwrap_or(Ty::never()));

        let lhs_ty = self.expr(node.lhs, &lhs_expected);

        lhs_ty.as_array().map(|x| x.elem.clone()).unwrap_or(Ty::Any)
    }

    fn expr_call(&mut self, node: &CallExpr) -> Ty {
        let lhs_ty = self.expr(node.lhs, None);
        match lhs_ty.as_func() {
            Some(sig) => {
                for (i, arg) in node.args.iter().enumerate() {
                    self.expr(*arg, sig.params.get(i));
                }
                sig.ret.clone()
            }
            None => {
                for arg in &node.args {
                    self.expr(*arg, None);
                }
                Ty::Any
            }
        }
    }

    fn expr_lambda(&mut self, node: &LambdaExpr, expected: Option<&Ty>) -> Ty {
        let sig = expected.and_then(Ty::as_func);
        let (expected_params, expected_ret) = (sig.map(|x| &x.params), sig.map(|x| &x.ret));
        for (i, p) in node.params.iter().enumerate() {
            self.var_decl(*p, expected_params.and_then(|ps| ps.get(i)));
        }
        let ret = match node.block_or_expr {
            BlockOrExpr::Block(x) => {
                self.return_types.push(vec![]);
                self.block(x);
                let returns = self.return_types.pop().unwrap_or_default();
                returns.into_iter().fold(Ty::void(), |acc, ty| acc.union(&ty))
            }
            BlockOrExpr::Expr(x) => self.expr(x, expected_ret),
        };
        let params: Vec<Ty> = node
            .params
            .iter()
            .map(|p| self.name_types[&p.lookup(self.script_db).name].clone())
            .collect();
        Ty::func(FunctionSignature { ret, params })
    }

    fn expr_lit_arr(&mut self, node: &LitArr, expected: Option<&Ty>) -> Ty {
        let never = Ty::never();
        let expected_elem = expected.and_then(Ty::as_array).map(|x| &x.elem).unwrap_or(&never);
        let elem_ty = node
            .exprs
            .iter()
            .map(|x| self.expr(*x, expected_elem))
            .reduce(|acc, x| acc.union(&x))
            .unwrap_or_else(|| expected_elem.clone());

        Ty::map(Ty::number(), elem_ty)
    }

    fn expr_lit_map(&mut self, node: &LitMap, expected: Option<&Ty>) -> Ty {
        let never = Ty::never();

        let expected_kv = expected.and_then(Ty::as_array);
        let expected_k = expected_kv.map(|x| &x.key).unwrap_or(&never);
        let expected_v = expected_kv.map(|x| &x.elem).unwrap_or(&never);

        let (k_ty, v_ty) = node
            .kv_pairs
            .iter()
            .map(|(k, v)| (self.expr(*k, expected_k), self.expr(*v, expected_v)))
            .reduce(|(acc_k, acc_v), (k, v)| (acc_k.union(&k), acc_v.union(&v)))
            .unwrap_or_else(|| (expected_k.clone(), expected_v.clone()));

        Ty::map(k_ty, v_ty)
    }

    fn resolve<'b>(&mut self, name_ref: &NameRef, expected: impl Into<Option<&'b Ty>>) -> Ty {
        let expected = expected.into();

        match self.doc.resolve_name_ref(name_ref) {
            Some(Symbol::Local(_, name_id)) => {
                if let Some(expected) = expected {
                    self.name_types
                        .entry(*name_id)
                        .and_modify(|ty| *ty = ty.union(expected))
                        .or_insert(expected.clone());
                }

                self.get_name_type(*name_id)
            }
            Some(Symbol::Global(gdb_id, _)) => {
                let ty = self.doc.db[*gdb_id].get(&name_ref.name);
                self.merge_global(&name_ref.name, *gdb_id, ty, expected)
            }
            None => self.merge_global(&name_ref.name, self.gdb_id, None, expected),
        }
    }

    fn merge_global(
        &mut self,
        name: &str,
        gdb_id: GlobalsDatabaseId,
        base: Option<Ty>,
        expected: Option<&Ty>,
    ) -> Ty {
        let contribution = match (base, expected) {
            (Some(a), Some(b)) => Some(a.union(b)),
            (a, b) => a.or(b.cloned()),
        };

        match (self.globals.get_mut(name), contribution) {
            (Some((ty, _)), Some(x)) => *ty = ty.union(&x),
            (Some(_), None) => (),
            (None, x) => {
                self.globals.insert(name.into(), (x.unwrap_or(Ty::Any), gdb_id));
            }
        }

        self.globals[name].0.clone()
    }

    fn extract_narrowing(&self, expr_id: ExprId) -> Option<Narrowing> {
        match expr_id.lookup(self.script_db) {
            Expr::NameRef(x) => match self.doc.resolve_name_ref(x) {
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

    fn get_name_type(&self, name_id: NameId) -> Ty {
        for scope in self.narrowing_stack.iter().rev() {
            if let Some(ty) = scope.get(&name_id) {
                return ty.clone();
            }
        }
        self.name_types.get(&name_id).cloned().unwrap_or(Ty::Any)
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

    fn apply_to(&self, current_type: &Ty) -> Ty {
        match self {
            Self::Truthy(_) => current_type.diff(&Ty::void()),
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
    expr_types: HashMap<ExprId, Ty>,
    name_types: HashMap<NameId, Ty>,
    globals: HashMap<String, (Ty, GlobalsDatabaseId)>,
}

impl InferResult {
    pub fn apply(self, db: &mut Database, file_id: FileId) {
        let grouped = self.globals.into_iter().into_group_map_by(|x| x.1.1);
        for (gdb_id, globals) in grouped {
            let file_globals = globals.into_iter().map(|(name, (ty, _))| (name, ty)).collect();
            db[gdb_id].set_file_globals(file_id, file_globals);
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
        let file_id = db.add_doc(TextDocumentItem {
            uri: Url::parse("file://test").unwrap(),
            language_id: "NVSEScript".into(),
            version: 0,
            // text: "name foo; fn main() {int bar = 123; int foo = a(bar, \"123\")}".into(),
            text: include_str!("../../test_data/scratch.gek").into(),
            // text: include_str!("../../test_data/cases/test.gek").into(),
        });

        for _ in db.analyze_workspace() {}

        let doc = db.doc(file_id);

        println!("{}", doc.hir.print_str(Printer::new(&doc, &db[file_id].script_db)));
    }
}
