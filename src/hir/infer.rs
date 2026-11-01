use std::collections::{HashMap, HashSet};

use db::{Database, FileId};
use itertools::Itertools;

use super::{
    constraint::{Constraint, ExprTy, TvRoot, TyVar},
    *,
};
use crate::{
    doc::Doc,
    game_data::{FormType, form_sets},
};

pub fn infer(doc: &Doc<'_>) -> InferResult {
    let mut ctx = InferCtx::new(doc);
    ctx.script(&doc.hir);
    ctx.into_result()
}

struct InferCtx<'a> {
    doc: &'a Doc<'a>,
    script_db: &'a ScriptDatabase,
    file_id: FileId,
    declared: HashMap<NameId, Ty>,
    inferred: HashMap<ExprId, ExprTy>,
    constraints: Vec<Constraint>,
    unknowns: HashSet<String>,
    fn_bodies: Vec<FnBody>,
}

struct FnBody {
    tv: Option<TyVar>,
    ret: Ty,
    returned: bool,
}

enum NameBinding {
    Local(NameId),
    Script(FileId, NameId),
    Declared(Ty),
    Unknown,
}

impl<'a> InferCtx<'a> {
    fn new(doc: &'a Doc<'a>) -> Self {
        Self {
            doc,
            script_db: &doc.script_db,
            file_id: doc.file_id,
            declared: declarations(doc),
            inferred: HashMap::new(),
            constraints: vec![],
            unknowns: HashSet::new(),
            fn_bodies: vec![],
        }
    }

    fn lower_bound(&mut self, ty: Ty, tv: TyVar) {
        if !ty.is_any() && !ty.is_never() {
            self.constraints.push(Constraint::Lower(ty, tv));
        }
    }

    fn subtype(&mut self, from: TyVar, to: TyVar) {
        if from != to {
            self.constraints.push(Constraint::Sub(from, to));
        }
    }

    fn upper_bound(&mut self, expr_ty: &ExprTy, ty: Ty) {
        if let Some(tv) = &expr_ty.tv
            && !ty.is_any()
        {
            self.constraints.push(Constraint::Upper(tv.clone(), ty));
        }
    }

    fn sink(&mut self, expr_ty: &ExprTy, to: impl Into<Option<TyVar>>) {
        let Some(to) = to.into() else { return };
        match &expr_ty.tv {
            Some(from) => self.subtype(from.clone(), to),
            None => self.lower_bound(expr_ty.ty.clone(), to),
        }
    }

    /// A function is a value of its own type variable, which carries it to
    /// wherever the function flows. Its signature isn't part of the bound, as
    /// that comes from its parameters and its body.
    fn function_value(&mut self, tv: TyVar) {
        self.lower_bound(any_function(), tv);
    }

    fn temp(&self, node: ExprId, index: u8) -> TyVar {
        TyVar::new(TvRoot::Temp(self.file_id, node, index))
    }

    fn script(&mut self, node: &Script) {
        for item in &node.items {
            self.item(*item, node);
        }
    }

    fn item(&mut self, node: ItemId, script: &Script) {
        match node.lookup(self.script_db) {
            Item::FnDecl(x) => {
                let root = match (x.name, script.name) {
                    (None, Some(name)) => Some(TyVar::global(&name.lookup(self.script_db).name)),
                    _ => None,
                };
                self.fn_decl(x, root);
            }
            Item::BlockType(x) => self.block(x.block),
            Item::VarDecl(x) => self.var_decl(x.decl),
        }
    }

    fn fn_decl(&mut self, node: &FnDeclItem, tv: impl Into<Option<TyVar>>) {
        let tv = tv.into().or(node.name.map(|x| TyVar::new(TvRoot::Local(self.file_id, x))));
        if let Some(tv) = &tv {
            self.function_value(tv.clone());
        }
        self.params(&node.params, tv.as_ref());
        self.fn_bodies.push(FnBody { tv, ret: Ty::never(), returned: false });
        self.block(node.block);
        self.pop_body();
    }

    fn params<'b>(&mut self, params: &'b [VarDeclId], tv: impl Into<Option<&'b TyVar>>) {
        let tv = tv.into();
        for (i, p) in params.iter().enumerate() {
            self.var_decl(*p);
            let var = TyVar::new(TvRoot::Local(self.file_id, p.lookup(self.script_db).name));
            if let Some(param) = tv.and_then(|x| x.param(i)) {
                self.subtype(param, var);
            }
        }
    }

    fn pop_body(&mut self) -> Ty {
        let body = self.fn_bodies.pop().expect("no body left to pop");
        let returns = if body.returned { body.ret } else { Ty::void() };

        if !body.returned
            && let Some(ret) = body.tv.and_then(|x| x.ret())
        {
            self.lower_bound(Ty::void(), ret);
        }

        returns
    }

    fn block(&mut self, node: BlockId) {
        for stmt in &node.lookup(self.script_db).stmts {
            self.stmt(*stmt);
        }
    }

    fn stmt(&mut self, node: StmtId) {
        match node.lookup(self.script_db) {
            Stmt::FnDecl(x) => self.fn_decl(x, None),
            Stmt::For(x) => self.stmt_for(x),
            Stmt::ForRange(x) => self.stmt_for_range(x),
            Stmt::If(x) => self.stmt_if(x),
            Stmt::Match(x) => self.stmt_match(x),
            Stmt::While(x) => self.stmt_while(x),
            Stmt::VarDecl(x) => self.var_decl(x.decl),
            Stmt::Return(x) => self.stmt_return(x),
            Stmt::Break(_) | Stmt::Continue(_) => (),
            Stmt::Block(x) => self.block(*x),
            Stmt::Expr(x) => {
                self.expr(x.expr);
            }
        }
    }

    fn stmt_return(&mut self, node: &ReturnStmt) {
        let expr_ty = match node.expr {
            Some(expr) => self.expr(expr),
            None => ExprTy::from(Ty::void()),
        };

        let Some(body) = self.fn_bodies.last_mut() else { return };
        body.ret = body.ret.union(&expr_ty.ty);
        body.returned = true;

        let ret = body.tv.as_ref().and_then(|x| x.ret());
        self.sink(&expr_ty, ret);
    }

    fn stmt_for(&mut self, node: &ForStmt) {
        if let Some(init) = node.init {
            self.var_decl(init);
        }
        if let Some(cond) = node.cond {
            self.expr(cond);
        }
        if let Some(loop_expr) = node.loop_expr {
            self.expr(loop_expr);
        }
        self.block(node.block);
    }

    fn stmt_for_range(&mut self, node: &ForRangeStmt) {
        let iterable = self.expr(node.iterable);
        self.upper_bound(&iterable, Ty::ref_().union(&array_or_string()));
        let elem = element_of(&iterable);

        match &node.pat {
            Pat::Arr(pats) if pats.len() == 2 => {
                self.pat(&pats[0], &ExprTy::from(key_of(&iterable.ty)));
                self.pat(&pats[1], &elem);
            }
            Pat::Arr(pats) => {
                for pat in pats {
                    self.iterator_pat(pat, &elem);
                }
            }
            pat => self.iterator_pat(pat, &elem),
        }

        self.block(node.block);
    }

    fn iterator_pat(&mut self, node: &Pat, elem: &ExprTy) {
        match node {
            Pat::VarDecl(x) if x.lookup(self.script_db).decl_type == VarDeclType::Array => {
                self.var_decl(*x);
                let var = TyVar::new(TvRoot::Local(self.file_id, x.lookup(self.script_db).name));
                self.sink(elem, var.elem());
            }
            pat => self.pat(pat, elem),
        }
    }

    fn stmt_if(&mut self, node: &IfStmt) {
        self.expr(node.cond);
        self.block(node.true_branch);

        match &node.false_branch {
            Some(ElseBranch::Block(x)) => self.block(*x),
            Some(ElseBranch::If(x)) => self.stmt(*x),
            None => (),
        }
    }

    fn stmt_match(&mut self, node: &MatchStmt) {
        let expr_ty = self.expr(node.expr);
        for arm in &node.arms {
            self.pat(&arm.pat, &expr_ty);
            self.block(arm.block);
        }
    }

    fn stmt_while(&mut self, node: &WhileStmt) {
        self.expr(node.cond);
        self.block(node.block);
    }

    fn pat(&mut self, node: &Pat, expr_ty: &ExprTy) {
        match node {
            Pat::StrExpr(x) | Pat::Literal(x) => {
                self.expr(*x);
            }
            Pat::VarDecl(x) => {
                self.var_decl(*x);
                let var = TyVar::new(TvRoot::Local(self.file_id, x.lookup(self.script_db).name));
                self.sink(expr_ty, var);
            }
            Pat::Arr(x) => {
                let elem = element_of(expr_ty);
                for p in x {
                    self.pat(p, &elem);
                }
            }
        }
    }

    fn var_decl(&mut self, node: VarDeclId) {
        let var_decl = node.lookup(self.script_db);
        let tv = TyVar::new(TvRoot::Local(self.file_id, var_decl.name));

        let decl_ty = self.declared.get(&var_decl.name).cloned().unwrap_or(Ty::Any);
        self.upper_bound(&ExprTy { ty: Ty::Any, tv: Some(tv.clone()) }, decl_ty);

        if let Some(init) = var_decl.init {
            let expr_ty = self.expr(init);
            self.sink(&expr_ty, tv);
        }
    }

    fn expr(&mut self, node: ExprId) -> ExprTy {
        let expr_ty = match node.lookup(self.script_db) {
            Expr::Missing => ExprTy::any(),
            Expr::Bin(x) => self.expr_bin(x),
            Expr::Ternary(x) => self.expr_ternary(x, node),
            Expr::Unary(x) => self.expr_unary(x, node),
            Expr::Postfix(x) => self.expr_postfix(x),
            Expr::Field(x) => self.expr_field(x),
            Expr::Subscript(x) => self.expr_subscript(x),
            Expr::Call(x) => self.expr_call(x),
            Expr::Paren(x) => self.expr(x.expr),
            Expr::Lambda(x) => self.expr_lambda(x, node),
            Expr::NameRef(x) => self.name_ref(x),
            Expr::Str(x) => {
                for shard in &x.shards {
                    if let StrShard::Expr { expr, .. } = shard.lookup(self.script_db) {
                        self.expr(*expr);
                    }
                }
                ExprTy::from(Ty::string())
            }
            Expr::LitArr(x) => self.expr_lit_arr(x, node),
            Expr::LitMap(x) => self.expr_lit_map(x, node),
            Expr::Literal(x) => ExprTy::from(match x {
                Literal::Number(_) => Ty::number(),
                Literal::Bool(_) => Ty::bool_(),
            }),
        };
        self.inferred.insert(node, expr_ty.clone());

        expr_ty
    }

    fn expr_bin(&mut self, node: &BinExpr) -> ExprTy {
        match node.op {
            BinOpKind::Eq => {
                let rhs = self.expr(node.rhs);
                let lhs = self.expr(node.lhs);
                self.assign(node.lhs, &lhs, &rhs);
                rhs
            }
            BinOpKind::PlusEq
            | BinOpKind::MinusEq
            | BinOpKind::AsteriskEq
            | BinOpKind::SlashEq
            | BinOpKind::PercentEq
            | BinOpKind::CircumflexEq
            | BinOpKind::VbarEq
            | BinOpKind::AmpersandEq => {
                let rhs = self.expr(node.rhs);
                let lhs = self.expr(node.lhs);
                let expr_ty = ExprTy::from(self.arithmetic(compound_op(node.op), &lhs, &rhs));
                self.assign(node.lhs, &lhs, &expr_ty);

                expr_ty
            }
            BinOpKind::Plus
            | BinOpKind::Minus
            | BinOpKind::Asterisk
            | BinOpKind::Slash
            | BinOpKind::Percent
            | BinOpKind::Circumflex
            | BinOpKind::Vbar
            | BinOpKind::Ampersand
            | BinOpKind::Lt2
            | BinOpKind::Gt2 => {
                let lhs = self.expr(node.lhs);
                let rhs = self.expr(node.rhs);
                ExprTy::from(self.arithmetic(node.op, &lhs, &rhs))
            }
            BinOpKind::Eq2 | BinOpKind::ExclamationEq => {
                let lhs = self.expr(node.lhs);
                let rhs = self.expr(node.rhs);
                self.upper_bound(&lhs, equality_operand(&rhs.ty));
                self.upper_bound(&rhs, equality_operand(&lhs.ty));
                ExprTy::from(Ty::bool_())
            }
            BinOpKind::Lt | BinOpKind::LtEq | BinOpKind::Gt | BinOpKind::GtEq => {
                let lhs = self.expr(node.lhs);
                let rhs = self.expr(node.rhs);
                self.upper_bound(&lhs, comparison_operand(&rhs.ty));
                self.upper_bound(&rhs, comparison_operand(&lhs.ty));
                ExprTy::from(Ty::bool_())
            }
            BinOpKind::Vbar2 | BinOpKind::Ampersand2 => {
                self.expr(node.lhs);
                self.expr(node.rhs);
                ExprTy::from(Ty::bool_())
            }
            BinOpKind::Colon | BinOpKind::Colon2 | BinOpKind::Unknown => {
                self.expr(node.lhs);
                self.expr(node.rhs);
                ExprTy::any()
            }
        }
    }

    fn arithmetic(&mut self, op: BinOpKind, lhs: &ExprTy, rhs: &ExprTy) -> Ty {
        let number = Ty::number();
        let number_or_string = number.union(&Ty::string());

        match op {
            BinOpKind::Plus => {
                let ty = plus_operand(&lhs.ty).intersect(&plus_operand(&rhs.ty));
                self.upper_bound(lhs, ty.clone());
                self.upper_bound(rhs, ty.clone());
                if ty.is_never() { number_or_string } else { ty }
            }
            BinOpKind::Asterisk => {
                self.upper_bound(lhs, number_or_string.clone());
                self.upper_bound(rhs, number.clone());
                if lhs.ty.is_subset(&Ty::string()) {
                    Ty::string()
                } else if lhs.ty.overlaps(&Ty::string()) {
                    number_or_string
                } else {
                    number
                }
            }
            _ => {
                self.upper_bound(lhs, number.clone());
                self.upper_bound(rhs, number.clone());
                number
            }
        }
    }

    fn assign(&mut self, target: ExprId, lhs: &ExprTy, rhs: &ExprTy) {
        self.sink(rhs, lhs.tv.clone());

        if let Expr::Subscript(x) = target.lookup(self.script_db) {
            let key = self.inferred.get(&x.subscript).map(|x| x.ty.clone()).unwrap_or(Ty::Any);

            if let Some(base) = self.inferred.get(&x.lhs).and_then(|x| x.tv.clone())
                && !key.is_any()
            {
                self.lower_bound(Ty::map(key, Ty::Any), base);
            }
        }
    }

    fn expr_unary(&mut self, node: &UnaryExpr, id: ExprId) -> ExprTy {
        let operand = self.expr(node.operand);
        match node.op {
            UnaryOpKind::Dollar => ExprTy::from(Ty::string()),
            UnaryOpKind::NumSign => {
                self.upper_bound(&operand, Ty::number().union(&Ty::string()));
                ExprTy::from(Ty::number())
            }
            UnaryOpKind::Exclamation => ExprTy::from(Ty::bool_()),
            UnaryOpKind::Tilde
            | UnaryOpKind::Minus
            | UnaryOpKind::Plus
            | UnaryOpKind::Plus2
            | UnaryOpKind::Minus2 => {
                self.upper_bound(&operand, Ty::number());
                ExprTy::from(Ty::number())
            }
            UnaryOpKind::Asterisk => {
                self.upper_bound(&operand, Ty::map(Ty::Any, Ty::Any));
                element_of(&operand)
            }
            UnaryOpKind::Ampersand => {
                let tv = self.temp(id, 0);
                self.sink(&operand, tv.elem());
                ExprTy { ty: Ty::array(Ty::Any), tv: Some(tv) }
            }
            UnaryOpKind::Unknown => ExprTy::any(),
        }
    }

    fn expr_postfix(&mut self, node: &PostfixExpr) -> ExprTy {
        let operand = self.expr(node.operand);
        self.upper_bound(&operand, Ty::number());
        ExprTy::from(Ty::number())
    }

    fn expr_ternary(&mut self, node: &TernaryExpr, id: ExprId) -> ExprTy {
        self.expr(node.cond);
        let true_ty = self.expr(node.true_expr);
        let false_ty = self.expr(node.false_expr);
        let tv = self.temp(id, 0);
        self.sink(&true_ty, tv.clone());
        self.sink(&false_ty, tv.clone());
        ExprTy { ty: true_ty.ty.union(&false_ty.ty), tv: Some(tv) }
    }

    fn expr_field(&mut self, node: &FieldExpr) -> ExprTy {
        let lhs = self.expr(node.lhs);
        self.upper_bound(&lhs, Ty::ref_());
        let Expr::NameRef(name) = node.field.lookup(self.script_db) else {
            return ExprTy::any();
        };

        let base = self.field_base(node.lhs, &lhs);
        let expr_ty = ExprTy { ty: Ty::Any, tv: base.and_then(|x| x.field(&name.name)) };
        self.inferred.insert(node.field, expr_ty.clone());

        expr_ty
    }

    fn field_base(&mut self, lhs: ExprId, expr_ty: &ExprTy) -> Option<TyVar> {
        match lhs.lookup(self.script_db) {
            Expr::NameRef(x) if expr_ty.tv.is_none() => Some(TyVar::global(&x.name)),
            _ => expr_ty.tv.clone(),
        }
    }

    fn expr_subscript(&mut self, node: &SubscriptExpr) -> ExprTy {
        let lhs = self.expr(node.lhs);
        let key = self.expr(node.subscript);

        if matches!(node.subscript.lookup(self.script_db), Expr::Bin(x) if x.op == BinOpKind::Colon)
        {
            self.upper_bound(&lhs, array_or_string());
            return ExprTy::from(lhs.ty.intersect(&array_or_string()));
        }

        if key.ty.is_subset(&Ty::string()) {
            self.upper_bound(&lhs, Ty::map(Ty::Any, Ty::Any));
        } else {
            self.upper_bound(&lhs, array_or_string());
        }

        element_of(&lhs)
    }

    fn expr_call(&mut self, node: &CallExpr) -> ExprTy {
        let (binding, callee) = match node.lhs.lookup(self.script_db) {
            Expr::Field(x) => {
                let receiver = self.expr(x.lhs);
                self.upper_bound(&receiver, Ty::ref_());

                let Expr::NameRef(name) = x.field.lookup(self.script_db) else {
                    for arg in &node.args {
                        self.expr(*arg);
                    }
                    return ExprTy::any();
                };

                let binding = self.global_binding(name);
                let callee = self.binding_ty(&binding, name);

                self.inferred.insert(x.field, callee.clone());
                self.inferred.insert(node.lhs, callee.clone());

                (binding, callee)
            }
            Expr::NameRef(name) => {
                let binding = self.binding(name);
                let callee = self.binding_ty(&binding, name);
                self.inferred.insert(node.lhs, callee.clone());

                (binding, callee)
            }
            _ => (NameBinding::Unknown, self.expr(node.lhs)),
        };

        // A call is what proves that a value is a function.
        self.upper_bound(&callee, any_function());

        let sig = callee.ty.as_func().cloned();
        let params = sig.as_ref().map(|x| x.params.as_slice()).unwrap_or_default();
        let declared = matches!(binding, NameBinding::Declared(_));

        for (i, arg) in node.args.iter().enumerate() {
            let arg = self.expr(*arg);
            if let Some(param) = callee.tv.as_ref().and_then(|x| x.param(i)) {
                self.sink(&arg, param);
            } else if declared && let Some(param) = params.get(i) {
                self.upper_bound(&arg, param.diff(&Ty::void()));
            }
        }

        ExprTy { ty: sig.map(|x| x.ret).unwrap_or(Ty::Any), tv: callee.tv.and_then(|x| x.ret()) }
    }

    fn expr_lambda(&mut self, node: &LambdaExpr, id: ExprId) -> ExprTy {
        let tv = TyVar::new(TvRoot::Lambda(self.file_id, id));
        self.function_value(tv.clone());
        self.params(&node.params, &tv);
        self.fn_bodies.push(FnBody { tv: Some(tv.clone()), ret: Ty::never(), returned: false });

        let ret = match node.block_or_expr {
            BlockOrExpr::Block(x) => {
                self.block(x);
                self.pop_body()
            }
            BlockOrExpr::Expr(x) => {
                let expr_ty = self.expr(x);
                let body = self.fn_bodies.pop().expect("no body left to pop");
                self.sink(&expr_ty, body.tv.and_then(|x| x.ret()));
                expr_ty.ty
            }
        };

        let params = node
            .params
            .iter()
            .map(|p| self.declared.get(&p.lookup(self.script_db).name).cloned().unwrap_or(Ty::Any))
            .collect();

        ExprTy { ty: Ty::func(FunctionSignature { ret, params }), tv: Some(tv) }
    }

    fn expr_lit_arr(&mut self, node: &LitArr, id: ExprId) -> ExprTy {
        let tv = self.temp(id, 0);

        for expr in &node.exprs {
            let expr_ty = self.expr(*expr);
            self.sink(&expr_ty, tv.elem());
        }

        ExprTy { ty: Ty::array(Ty::Any), tv: Some(tv) }
    }

    fn expr_lit_map(&mut self, node: &LitMap, id: ExprId) -> ExprTy {
        let tv = self.temp(id, 0);
        let mut key = Ty::never();

        for (k, v) in &node.kv_pairs {
            key = key.union(&self.expr(*k).ty);
            let expr_ty = self.expr(*v);
            self.sink(&expr_ty, tv.elem());
        }

        let key = if key.is_never() { Ty::Any } else { key };

        ExprTy { ty: Ty::map(key, Ty::Any), tv: Some(tv) }
    }

    fn binding(&mut self, name_ref: &NameRef) -> NameBinding {
        match self.doc.resolve_name_ref(name_ref) {
            Some(Symbol::Local(file_id, name)) if self.is_script_name(*file_id, *name) => {
                NameBinding::Script(*file_id, *name)
            }
            Some(Symbol::Local(_, name)) => NameBinding::Local(*name),
            _ => self.global_binding(name_ref),
        }
    }

    fn global_binding(&mut self, name_ref: &NameRef) -> NameBinding {
        match self.doc.db.globals.get(&name_ref.name) {
            Some(Symbol::Local(file_id, name)) => NameBinding::Script(*file_id, *name),
            Some(Symbol::Global(gdb_id, name)) => match self.doc.db[*gdb_id].get(name) {
                Some(ty) => NameBinding::Declared(ty),
                None => self.unknown(name_ref),
            },
            None => self.unknown(name_ref),
        }
    }

    fn unknown(&mut self, name_ref: &NameRef) -> NameBinding {
        self.unknowns.insert(name_ref.name.clone());
        NameBinding::Unknown
    }

    fn is_script_name(&self, file_id: FileId, name: NameId) -> bool {
        self.doc.db[file_id].hir.name == Some(name)
    }

    fn binding_ty(&mut self, binding: &NameBinding, name_ref: &NameRef) -> ExprTy {
        match binding {
            NameBinding::Local(name) => ExprTy {
                ty: self.declared.get(name).cloned().unwrap_or(Ty::Any),
                tv: Some(TyVar::new(TvRoot::Local(self.file_id, *name))),
            },
            NameBinding::Script(file_id, _) => ExprTy {
                ty: self.doc.db.doc(*file_id).script_ty(),
                tv: Some(TyVar::global(&name_ref.name)),
            },
            NameBinding::Declared(ty) => ExprTy::from(ty.clone()),
            NameBinding::Unknown => ExprTy { ty: Ty::Any, tv: Some(TyVar::global(&name_ref.name)) },
        }
    }

    fn name_ref(&mut self, node: &NameRef) -> ExprTy {
        let binding = self.binding(node);
        self.binding_ty(&binding, node)
    }

    fn into_result(self) -> InferResult {
        InferResult {
            inferred_types: self.inferred,
            name_types: self.declared,
            constraints: self.constraints,
            unknowns: self.unknowns,
        }
    }
}

fn declarations(doc: &Doc<'_>) -> HashMap<NameId, Ty> {
    let script_db = &doc.script_db;
    let mut declared = HashMap::new();

    if let Some(name) = doc.hir.name {
        declared.insert(name, doc.script_ty());
    }

    let fn_decl = |declared: &mut HashMap<NameId, Ty>, node: &FnDeclItem| {
        if let Some(name) = node.name {
            declared.insert(name, fn_decl_ty(node, script_db));
        }
    };

    for node in HirNode::Script(doc.file_id).dfs(doc.db, script_db) {
        match node {
            HirNode::VarDecl(x) => {
                let var_decl = x.lookup(script_db);
                declared.insert(var_decl.name, Ty::from(var_decl.decl_type));
            }
            HirNode::Item(x) => {
                if let Item::FnDecl(x) = x.lookup(script_db) {
                    fn_decl(&mut declared, x);
                }
            }
            HirNode::Stmt(x) => {
                if let Stmt::FnDecl(x) = x.lookup(script_db) {
                    fn_decl(&mut declared, x);
                }
            }
            _ => (),
        }
    }

    declared
}

/// A function with nothing known of its signature. Unlike a script form, it
/// says that the value is one.
fn any_function() -> Ty {
    Ty::func(FunctionSignature { ret: Ty::Any, params: vec![] })
}

fn fn_decl_ty(node: &FnDeclItem, script_db: &ScriptDatabase) -> Ty {
    let params = node.params.iter().map(|p| Ty::from(p.lookup(script_db).decl_type)).collect_vec();
    Ty::func(FunctionSignature { ret: Ty::Any, params })
}

impl Doc<'_> {
    pub fn script_ty(&self) -> Ty {
        let script_db = &self.script_db;
        self.hir
            .items
            .iter()
            .find_map(|x| match x.lookup(script_db) {
                Item::FnDecl(x) if x.name.is_none() => Some(fn_decl_ty(x, script_db)),
                _ => None,
            })
            .unwrap_or(Ty::form(FormType::SCPT))
    }
}

fn array_or_string() -> Ty {
    Ty::map(Ty::Any, Ty::Any).union(&Ty::string())
}

fn element_of(expr_ty: &ExprTy) -> ExprTy {
    let ty = match &expr_ty.ty {
        Ty::Any => Ty::Any,
        ty => {
            let elem = ty.as_array().map(|x| x.elem.clone()).unwrap_or(Ty::never());
            let string = ty.intersect(&Ty::string());
            let forms = Ty::forms(ty.form_set());

            let refs = if forms.is_never() { forms } else { Ty::forms(form_sets::REFERENCE) };
            elem.union(&string).union(&refs)
        }
    };

    ExprTy { ty, tv: expr_ty.tv.as_ref().and_then(|x| x.elem()) }
}

fn key_of(ty: &Ty) -> Ty {
    ty.as_array().map(|x| x.key.clone()).unwrap_or(Ty::Any)
}

fn compound_op(op: BinOpKind) -> BinOpKind {
    match op {
        BinOpKind::PlusEq => BinOpKind::Plus,
        BinOpKind::AsteriskEq => BinOpKind::Asterisk,
        _ => BinOpKind::Minus,
    }
}

fn plus_operand(ty: &Ty) -> Ty {
    let number_or_string = Ty::number().union(&Ty::string());
    let ty = if ty.overlaps(&Ty::bool_()) { ty.union(&Ty::number()) } else { ty.clone() };
    ty.intersect(&number_or_string)
}

fn equality_operand(ty: &Ty) -> Ty {
    // Numbers and bools convert to each other, so one compares with both.
    let number_or_bool = Ty::number().union(&Ty::bool_());
    if ty.is_any() {
        Ty::Any
    } else if ty.overlaps(&number_or_bool) || ty.overlaps(&Ty::ref_()) {
        ty.union(&number_or_bool).union(&Ty::ref_())
    } else {
        ty.clone()
    }
}

fn comparison_operand(ty: &Ty) -> Ty {
    let string = Ty::string();
    if ty.is_any() {
        Ty::number().union(&string)
    } else if ty.overlaps(&string) && !ty.overlaps(&Ty::number()) {
        string
    } else {
        Ty::number()
    }
}

#[derive(Debug)]
pub struct InferResult {
    inferred_types: HashMap<ExprId, ExprTy>,
    name_types: HashMap<NameId, Ty>,
    constraints: Vec<Constraint>,
    unknowns: HashSet<String>,
}

impl InferResult {
    pub fn apply(self, db: &mut Database, file_id: FileId) {
        let file_data = &mut db[file_id];
        file_data.types = self.inferred_types;
        file_data.name_types = self.name_types;
        file_data.constraints = self.constraints;
        db.set_file_unknowns(file_id, self.unknowns);
    }
}

#[cfg(test)]
mod test {
    use tower_lsp::lsp_types::{TextDocumentItem, Url};

    use super::*;
    use crate::hir::{
        constraint::TvProj,
        printer::{Print, Printer},
    };

    fn add_doc(db: &mut Database, name: &str, text: &str) -> FileId {
        db.add_doc(TextDocumentItem {
            uri: Url::parse(&format!("file://{name}")).unwrap(),
            language_id: "NVSEScript".into(),
            version: 0,
            text: text.into(),
        })
    }

    fn constraints(text: &str) -> Vec<Constraint> {
        let mut db = Database::new();
        let file_id = add_doc(&mut db, "test", text);
        for _ in db.analyze_workspace() {}
        db[file_id].constraints.clone()
    }

    #[test]
    fn scratch() {
        let mut db = Database::new();
        let file_id = add_doc(&mut db, "test", include_str!("../../test_data/scratch.gek"));

        for _ in db.analyze_workspace() {}

        let doc = db.doc(file_id);

        println!("{}", doc.hir.print_str(Printer::new(&doc, &db[file_id].script_db)));
    }

    #[test]
    fn unknown_calls_collect_bounds() {
        let constraints = constraints("name a; fn () { int x = Foo(\"s\"); }");
        let foo = TyVar::global("foo");
        assert!(constraints.contains(&Constraint::Lower(Ty::string(), foo.param(0).unwrap())));
        assert!(constraints.iter().any(
            |x| matches!(x, Constraint::Sub(from, _) if from.path == [TvProj::Ret] && from.root == foo.root)
        ));
    }

    #[test]
    fn functions_are_lower_bounds_of_themselves() {
        let constraints = constraints("name a; fn () { x = fn () -> 1; }");
        let is_lambda = |x: &Constraint| match x {
            Constraint::Lower(ty, tv) => {
                *ty == any_function() && matches!(tv.root, TvRoot::Lambda(..))
            }
            _ => false,
        };
        assert!(constraints.iter().any(is_lambda));
        assert!(constraints.contains(&Constraint::Lower(any_function(), TyVar::global("a"))));
    }

    #[test]
    fn bools_compare_with_numbers() {
        let constraints = constraints("name a; fn () { if (x == true) {} }");
        let upper = Ty::bool_().union(&Ty::number()).union(&Ty::ref_());
        assert!(constraints.contains(&Constraint::Upper(TyVar::global("x"), upper)));
    }

    #[test]
    fn never_is_never_a_bound() {
        let constraints = constraints("name a; fn () { x = 5[0]; }");
        assert!(
            !constraints.iter().any(|x| matches!(x, Constraint::Lower(ty, _) if ty.is_never()))
        );
    }

    #[test]
    fn any_is_never_a_bound() {
        let constraints = constraints("name a; fn () { x = y; }");
        assert!(!constraints.iter().any(|x| matches!(x, Constraint::Lower(Ty::Any, _))));
        assert!(!constraints.iter().any(|x| matches!(x, Constraint::Upper(_, Ty::Any))));
    }

    #[test]
    fn constraints_are_a_pure_function_of_the_file() {
        let text = include_str!("../../test_data/test.gek");
        assert_eq!(constraints(text), constraints(text));
    }
}
