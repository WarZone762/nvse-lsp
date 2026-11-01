use std::{
    collections::{HashMap, HashSet},
    mem,
};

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
    ctx.find_writes(HirNode::Script(doc.file_id), None);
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
    env: Env,
    loops: Vec<Loop>,
    quiet: u32,
    /// The function being walked, by its body.
    body: Option<BlockOrExpr>,
    /// The functions that assign each variable, by their bodies.
    writers: HashMap<NameId, Vec<BlockOrExpr>>,
}

const MAX_LOOP_ITERATIONS: usize = 8;

#[derive(Debug, Clone, Default, PartialEq)]
struct Env {
    vars: HashMap<NameId, EnvEntry>,
    dead: bool,
}

#[derive(Debug, Clone, PartialEq)]
struct EnvEntry {
    ty: Ty,
    guarded: bool,
}

#[derive(Debug, Default)]
struct Loop {
    breaks: Option<Env>,
    continues: Option<Env>,
}

#[derive(Debug, Clone)]
enum Narrow {
    Intersect(NameId, Ty),
    Subtract(NameId, Ty),
}

#[derive(Debug, Default)]
struct Guards {
    on_true: Vec<Narrow>,
    on_false: Vec<Narrow>,
}

impl Guards {
    fn invert(self) -> Self {
        Self { on_true: self.on_false, on_false: self.on_true }
    }
}

struct FnBody {
    tv: Option<TyVar>,
    ret: Ty,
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
            env: Env::default(),
            loops: vec![],
            quiet: 0,
            body: None,
            writers: HashMap::new(),
        }
    }

    fn lower_bound(&mut self, ty: Ty, tv: TyVar) {
        if self.quiet == 0 && !ty.is_any() && !ty.is_never() {
            self.constraints.push(Constraint::Lower(ty, tv));
        }
    }

    fn subtype(&mut self, from: TyVar, to: TyVar) {
        if self.quiet == 0 && from != to {
            self.constraints.push(Constraint::Sub(from, to));
        }
    }

    fn upper_bound(&mut self, expr_ty: &ExprTy, ty: Ty) {
        if self.quiet == 0
            && let Some(tv) = &expr_ty.tv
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
            Item::BlockType(x) => self.in_new_body(None, |ctx| ctx.block(x.block)),
            Item::VarDecl(x) => self.var_decl(x.decl),
        }
    }

    fn in_new_body<T>(&mut self, body: Option<BlockOrExpr>, f: impl FnOnce(&mut Self) -> T) -> T {
        let env = mem::take(&mut self.env);
        let loops = mem::take(&mut self.loops);
        let outer = mem::replace(&mut self.body, body);

        let res = f(self);

        self.env = env;
        self.loops = loops;
        self.body = outer;

        res
    }

    /// Records the functions that assign each variable.
    fn find_writes(&mut self, node: HirNode, mut body: Option<BlockOrExpr>) {
        let written = match node {
            HirNode::Item(x) => {
                if let Item::FnDecl(x) = x.lookup(self.script_db) {
                    body = Some(BlockOrExpr::Block(x.block));
                }
                None
            }
            HirNode::Stmt(x) => {
                if let Stmt::FnDecl(x) = x.lookup(self.script_db) {
                    body = Some(BlockOrExpr::Block(x.block));
                }
                None
            }
            HirNode::Expr(x) => match x.lookup(self.script_db) {
                Expr::Lambda(x) => {
                    body = Some(x.block_or_expr);
                    None
                }
                Expr::Bin(x) if is_assignment(x.op) => self.expr_local(x.lhs),
                Expr::Unary(x) if matches!(x.op, UnaryOpKind::Plus2 | UnaryOpKind::Minus2) => {
                    self.expr_local(x.operand)
                }
                Expr::Postfix(x) => self.expr_local(x.operand),
                _ => None,
            },
            _ => None,
        };

        if let (Some(name), Some(body)) = (written, body) {
            let writers = self.writers.entry(name).or_default();
            if !writers.contains(&body) {
                writers.push(body);
            }
        }

        let (db, script_db) = (self.doc.db, self.script_db);
        for child in node.children(db, script_db) {
            self.find_writes(child, body);
        }
    }

    /// Drops what the flow says about the variables that another function
    /// assigns, as a call might have run it.
    fn forget_shared(&mut self) {
        let (writers, body) = (&self.writers, self.body);
        let is_shared =
            |name: &NameId| writers.get(name).is_some_and(|x| x.iter().any(|x| Some(*x) != body));
        self.env.vars.retain(|name, _| !is_shared(name));
    }

    fn fn_decl(&mut self, node: &FnDeclItem, tv: impl Into<Option<TyVar>>) {
        let tv = tv.into().or(node.name.map(|x| TyVar::new(TvRoot::Local(self.file_id, x))));
        if let Some(tv) = &tv {
            self.function_value(tv.clone());
        }
        self.params(&node.params, tv.as_ref());
        self.fn_bodies.push(FnBody { tv, ret: Ty::never() });
        self.in_new_body(Some(BlockOrExpr::Block(node.block)), |ctx| {
            ctx.block(node.block);
            ctx.pop_body();
        });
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
        if self.env.dead {
            return body.ret;
        }

        if let Some(ret) = body.tv.and_then(|x| x.ret()) {
            self.lower_bound(Ty::void(), ret);
        }

        body.ret.union(&Ty::void())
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
            Stmt::Break(_) => self.loop_jump(|x| &mut x.breaks),
            Stmt::Continue(_) => self.loop_jump(|x| &mut x.continues),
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
        self.env.dead = true;

        let Some(body) = self.fn_bodies.last_mut() else { return };
        body.ret = body.ret.union(&expr_ty.ty);

        let ret = body.tv.as_ref().and_then(|x| x.ret());
        self.sink(&expr_ty, ret);
    }

    fn loop_jump(&mut self, exits: impl Fn(&mut Loop) -> &mut Option<Env>) {
        let env = mem::take(&mut self.env);

        if let Some(state) = self.loops.last_mut() {
            let joined = match exits(state).take() {
                Some(earlier) => self.join(&earlier, &env, &env),
                None => env.clone(),
            };

            *self.loops.last_mut().map(exits).expect("no loop left to save state for") =
                Some(joined);
        }

        self.env = Env { dead: true, ..env };
    }

    fn stable_loop(&mut self, mut iteration: impl FnMut(&mut Self) -> Env) {
        let entry = self.env.clone();
        let mut head = entry.clone();

        self.quiet += 1;
        let mut stable = false;
        for _ in 0..MAX_LOOP_ITERATIONS {
            self.env = head.clone();
            iteration(self);
            let next = self.join(&entry, &self.env.clone(), &entry);

            stable = next == head;
            if stable {
                break;
            }

            head = next;
        }
        self.quiet -= 1;

        self.env = if stable { head } else { Env { vars: HashMap::new(), dead: entry.dead } };
        self.env = iteration(self);
    }

    fn loop_body(&mut self, node: BlockId) -> Loop {
        self.loops.push(Loop::default());
        self.block(node);

        let state = self.loops.pop().expect("no loop left to pop");
        if let Some(env) = &state.continues {
            let env = self.join(&self.env.clone(), env, env);
            self.env = env;
        }

        state
    }

    fn loop_exit(&self, exit: Env, state: Loop) -> Env {
        match state.breaks {
            Some(breaks) => self.join(&exit, &breaks, &exit),
            None => exit,
        }
    }

    fn stmt_for(&mut self, node: &ForStmt) {
        if let Some(init) = node.init {
            self.var_decl(init);
        }

        self.stable_loop(|ctx| {
            let guards = node.cond.map(|x| ctx.cond(x)).unwrap_or_default();
            let exit = ctx.env.clone();
            let exit = ctx.narrowed(exit, &guards.on_false);
            ctx.env = ctx.narrowed(ctx.env.clone(), &guards.on_true);
            let state = ctx.loop_body(node.block);
            if let Some(loop_expr) = node.loop_expr {
                ctx.expr(loop_expr);
            }
            ctx.loop_exit(exit, state)
        });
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

        self.stable_loop(|ctx| {
            let exit = ctx.env.clone();
            let state = ctx.loop_body(node.block);
            ctx.loop_exit(exit, state)
        });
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
        let guards = self.cond(node.cond);
        let pre = self.env.clone();

        self.env = self.narrowed(pre.clone(), &guards.on_true);
        self.block(node.true_branch);

        let after_true = mem::take(&mut self.env);

        self.env = self.narrowed(pre.clone(), &guards.on_false);

        match &node.false_branch {
            Some(ElseBranch::Block(x)) => self.block(*x),
            Some(ElseBranch::If(x)) => self.stmt(*x),
            None => (),
        }

        self.env = self.join(&after_true, &self.env.clone(), &pre);
    }

    fn stmt_match(&mut self, node: &MatchStmt) {
        let expr_ty = self.expr(node.expr);
        let pre = self.env.clone();
        let mut after = pre.clone();

        for arm in &node.arms {
            self.env = pre.clone();
            self.pat(&arm.pat, &expr_ty);
            self.block(arm.block);
            after = self.join(&after, &self.env.clone(), &pre);
        }

        self.env = after;
    }

    fn stmt_while(&mut self, node: &WhileStmt) {
        self.stable_loop(|ctx| {
            let guards = ctx.cond(node.cond);
            let exit = ctx.env.clone();
            let exit = ctx.narrowed(exit, &guards.on_false);
            ctx.env = ctx.narrowed(ctx.env.clone(), &guards.on_true);
            let state = ctx.loop_body(node.block);
            ctx.loop_exit(exit, state)
        });
    }

    fn cond(&mut self, node: ExprId) -> Guards {
        self.expr(node);
        self.guards(node)
    }

    fn guards(&self, node: ExprId) -> Guards {
        match node.lookup(self.script_db) {
            Expr::Paren(x) => self.guards(x.expr),
            Expr::Unary(x) if x.op == UnaryOpKind::Exclamation => self.guards(x.operand).invert(),
            Expr::Bin(x) if x.op == BinOpKind::Ampersand2 => Guards {
                on_true: [self.guards(x.lhs).on_true, self.guards(x.rhs).on_true].concat(),
                on_false: vec![],
            },
            Expr::Bin(x) if x.op == BinOpKind::Vbar2 => Guards {
                on_true: vec![],
                on_false: [self.guards(x.lhs).on_false, self.guards(x.rhs).on_false].concat(),
            },
            Expr::NameRef(x) => match self.local_name(x) {
                Some(name) => {
                    Guards { on_true: vec![Narrow::Subtract(name, Ty::void())], on_false: vec![] }
                }
                None => Guards::default(),
            },
            _ => Guards::default(),
        }
    }

    fn local_name(&self, name_ref: &NameRef) -> Option<NameId> {
        match self.doc.resolve_name_ref(name_ref) {
            Some(Symbol::Local(file_id, name))
                if *file_id == self.file_id && !self.is_script_name(*file_id, *name) =>
            {
                Some(*name)
            }
            _ => None,
        }
    }

    fn expr_local(&self, node: ExprId) -> Option<NameId> {
        match node.lookup(self.script_db) {
            Expr::NameRef(x) => self.local_name(x),
            Expr::Paren(x) => self.expr_local(x.expr),
            _ => None,
        }
    }

    fn declared_ty(&self, name: NameId) -> Ty {
        self.declared.get(&name).cloned().unwrap_or(Ty::Any)
    }

    fn entry(&self, env: &Env, name: NameId) -> EnvEntry {
        env.vars
            .get(&name)
            .cloned()
            .unwrap_or(EnvEntry { ty: self.declared_ty(name), guarded: false })
    }

    fn set_entry(&self, env: &mut Env, name: NameId, entry: EnvEntry) {
        if !entry.guarded && entry.ty == self.declared_ty(name) {
            env.vars.remove(&name);
        } else {
            env.vars.insert(name, entry);
        }
    }

    fn narrowed(&self, mut env: Env, narrows: &[Narrow]) -> Env {
        for narrow in narrows {
            let (name, ty) = match narrow {
                Narrow::Intersect(name, ty) => (*name, self.entry(&env, *name).ty.intersect(ty)),
                Narrow::Subtract(name, ty) => (*name, self.entry(&env, *name).ty.diff(ty)),
            };
            // An impossible branch proves nothing worth reporting on.
            if !ty.is_never() && ty != self.entry(&env, name).ty {
                self.set_entry(&mut env, name, EnvEntry { ty, guarded: true });
            }
        }
        env
    }

    fn join(&self, a: &Env, b: &Env, pre: &Env) -> Env {
        match (a.dead, b.dead) {
            (true, false) => return b.clone(),
            (false, true) => return a.clone(),
            (true, true) => return Env { dead: true, ..a.clone() },
            (false, false) => (),
        }

        let mut env = Env::default();
        for name in a.vars.keys().chain(b.vars.keys()).collect::<HashSet<_>>() {
            let (x, y) = (self.entry(a, *name), self.entry(b, *name));
            let before = self.entry(pre, *name);
            let ty = x.ty.union(&y.ty);
            let entry = if ty == before.ty {
                before
            } else {
                EnvEntry { ty, guarded: x.guarded || y.guarded }
            };
            self.set_entry(&mut env, *name, entry);
        }
        env
    }

    /// Records what a variable holds after a value is stored in it. A value
    /// that had to convert leaves the variable with its storage type.
    fn store(&mut self, name: NameId, ty: &Ty) {
        let declared = self.declared_ty(name);
        let stored = ty.intersect(&declared);
        let ty = if stored.is_never() { declared } else { stored };
        let mut env = mem::take(&mut self.env);
        self.set_entry(&mut env, name, EnvEntry { ty: ty.without_elements(), guarded: false });
        self.env = env;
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

        let decl_ty = self.declared_ty(var_decl.name);
        self.upper_bound(&ExprTy { ty: Ty::Any, tv: Some(tv.clone()) }, decl_ty);

        match var_decl.init {
            Some(init) => {
                let expr_ty = self.expr(init);
                self.sink(&expr_ty, tv);
                self.store(var_decl.name, &expr_ty.ty);
            }
            None => {
                self.env.vars.remove(&var_decl.name);
            }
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
            Expr::Call(x) => {
                let expr_ty = self.expr_call(x);
                self.forget_shared();
                expr_ty
            }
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
                let guards = self.cond(node.lhs);
                let pre = self.env.clone();
                let narrows =
                    if node.op == BinOpKind::Ampersand2 { guards.on_true } else { guards.on_false };
                self.env = self.narrowed(pre.clone(), &narrows);
                self.expr(node.rhs);
                // The right side might not run.
                self.env = self.join(&pre, &self.env.clone(), &pre);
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
        // The variable might be narrowed, which doesn't change where it stores.
        if let Expr::NameRef(x) = target.lookup(self.script_db)
            && let Some(name) = self.local_name(x)
        {
            self.sink(rhs, TyVar::new(TvRoot::Local(self.file_id, name)));
            self.store(name, &rhs.ty);

            return;
        }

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
        let guards = self.cond(node.cond);
        let pre = self.env.clone();
        self.env = self.narrowed(pre.clone(), &guards.on_true);

        let true_ty = self.expr(node.true_expr);
        let after_true = mem::take(&mut self.env);
        self.env = self.narrowed(pre.clone(), &guards.on_false);

        let false_ty = self.expr(node.false_expr);
        self.env = self.join(&after_true, &self.env.clone(), &pre);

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
        self.fn_bodies.push(FnBody { tv: Some(tv.clone()), ret: Ty::never() });

        let ret = self.in_new_body(Some(node.block_or_expr), |ctx| match node.block_or_expr {
            BlockOrExpr::Block(x) => {
                ctx.block(x);
                ctx.pop_body()
            }
            BlockOrExpr::Expr(x) => {
                let expr_ty = ctx.expr(x);
                let body = ctx.fn_bodies.pop().expect("no body left to pop");
                ctx.sink(&expr_ty, body.tv.and_then(|x| x.ret()));
                expr_ty.ty
            }
        });

        let params =
            node.params.iter().map(|p| self.declared_ty(p.lookup(self.script_db).name)).collect();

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
            NameBinding::Local(name) => {
                let entry = self.entry(&self.env, *name);
                // Narrowed values contribute their flow type, so that a guarded
                // use doesn't bound the variable everywhere.
                let tv = TyVar::new(TvRoot::Local(self.file_id, *name));
                ExprTy { ty: entry.ty, tv: (!entry.guarded).then_some(tv) }
            }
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

fn is_assignment(op: BinOpKind) -> bool {
    matches!(
        op,
        BinOpKind::Eq
            | BinOpKind::PlusEq
            | BinOpKind::MinusEq
            | BinOpKind::AsteriskEq
            | BinOpKind::SlashEq
            | BinOpKind::PercentEq
            | BinOpKind::CircumflexEq
            | BinOpKind::VbarEq
            | BinOpKind::AmpersandEq
    )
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

    /// The flow types passed to `probe` calls, in source order, and whether
    /// each value still has a type variable.
    fn probes(text: &str) -> Vec<(Ty, bool)> {
        let mut db = Database::new();
        let file_id = add_doc(&mut db, "test", text);
        for _ in db.analyze_workspace() {}
        let file = &db[file_id];
        file.script_db
            .exprs
            .iter()
            .filter_map(|x| match x {
                Expr::Call(x) => Some(x),
                _ => None,
            })
            .filter(
                |x| matches!(x.lhs.lookup(&file.script_db), Expr::NameRef(x) if x.name == "probe"),
            )
            .map(|x| {
                let expr_ty = &file.types[&x.args[0]];
                (expr_ty.ty.clone(), expr_ty.tv.is_some())
            })
            .collect()
    }

    fn lambda() -> Ty {
        Ty::func(FunctionSignature { ret: Ty::number(), params: vec![] })
    }

    fn body(text: &str) -> String {
        format!("name a; fn () {{ {text} }}")
    }

    #[test]
    fn assignment_refines_the_declared_type() {
        let probes =
            probes(&body("ref x; probe(x); x = fn () -> 1; probe(x); x = GetFoo(); probe(x);"));
        assert_eq!(probes[0].0, Ty::ref_());
        assert_eq!(probes[1].0, lambda());
        assert_eq!(probes[2].0, Ty::ref_());
    }

    #[test]
    fn converted_values_leave_the_storage_type() {
        assert_eq!(probes(&body("ref x = 5; probe(x);"))[0].0, Ty::ref_());
        assert_eq!(probes(&body("int x = true; probe(x);"))[0].0, Ty::number());
    }

    #[test]
    fn branches_union_afterwards() {
        let probes = probes(&body(
            "ref x; if (c) { x = fn () -> 1; probe(x); } else { x = GetFoo(); } probe(x);",
        ));
        assert_eq!(probes[0].0, lambda());
        assert_eq!(probes[1].0, Ty::ref_());
    }

    #[test]
    fn branches_that_leave_do_not_join() {
        let probes = probes(&body("ref x; if (c) { x = fn () -> 1; } else { return; } probe(x);"));
        assert_eq!(probes[0].0, lambda());
    }

    #[test]
    fn bodies_that_can_reach_their_end_also_return_nothing() {
        let probes = probes(&body(
            "ref f = fn () { if (c) { return 1; } }; probe(f); ref g = fn () { if (c) { return 1; \
             } else { return 2; } }; probe(g); ref h = fn () {}; probe(h);",
        ));
        let ret = |i: usize| probes[i].0.as_func().unwrap().ret.clone();
        assert_eq!(ret(0), Ty::number().union(&Ty::void()));
        assert_eq!(ret(1), Ty::number());
        assert_eq!(ret(2), Ty::void());

        let ret = TyVar::global("a").ret().unwrap();
        let lower = Constraint::Lower(Ty::void(), ret);
        assert!(constraints("name a; fn () { if (c) { return 1; } }").contains(&lower));
        assert!(!constraints("name a; fn () { return 1; }").contains(&lower));
    }

    #[test]
    fn returns_leave_block_types_too() {
        let probes = probes(
            "name a; ref v; GameMode { if (c) { v = fn () -> 1; } else { return; } probe(v); }",
        );
        assert_eq!(probes[0].0, lambda());
    }

    #[test]
    fn loops_iterate_until_stable() {
        let probes =
            probes(&body("ref x = fn () -> 1; while (c) { probe(x); x = GetFoo(); } probe(x);"));
        assert_eq!(probes[0].0, Ty::ref_());
        assert_eq!(probes[1].0, Ty::ref_());
    }

    #[test]
    fn breaks_reach_the_end_of_the_loop() {
        let probes = probes(&body(
            "ref x = fn () -> 1; for (;;) { if (c) { x = GetFoo(); break; } } probe(x);",
        ));
        assert_eq!(probes[0].0, Ty::ref_());
    }

    #[test]
    fn loops_emit_constraints_once() {
        let once = constraints(&body("while (c) { x = 1; }"));
        let lowers =
            once.iter().filter(|x| matches!(x, Constraint::Lower(ty, _) if *ty == Ty::number()));
        assert_eq!(lowers.count(), 1);
    }

    #[test]
    fn bodies_start_from_the_declared_type() {
        let probes = probes(
            "name a; ref v; begin GameMode { v = fn () -> 1; probe(v); } begin MenuMode { \
             probe(v); }",
        );
        assert_eq!(probes[0].0, lambda());
        assert_eq!(probes[1].0, Ty::ref_());
    }

    #[test]
    fn captured_variables_start_from_the_declared_type() {
        let probes = probes(&body(
            "ref x = fn () -> 1; ref f = fn () { probe(x); x = GetFoo(); }; probe(x);",
        ));
        assert_eq!(probes[0].0, Ty::ref_());
        assert_eq!(probes[1].0, lambda());
    }

    #[test]
    fn calls_forget_what_other_functions_assign() {
        let probes = probes(&body(
            "ref x = fn () -> 1; ref y = fn () -> 1; ref f = fn () { x = GetFoo(); }; probe(x); \
             probe(x); probe(y); x = fn () -> 1; probe(x);",
        ));
        assert_eq!(probes[0].0, lambda());
        // The first `probe` might have called `f`.
        assert_eq!(probes[1].0, Ty::ref_());
        assert_eq!(probes[2].0, lambda());
        assert_eq!(probes[3].0, lambda());
    }

    #[test]
    fn calls_keep_what_only_this_function_assigns() {
        let probes = probes(&body(
            "ref x = fn () -> 1; ref f = fn () { probe(x); x = fn () -> 1; probe(0); probe(x); }; \
             probe(0); probe(x);",
        ));
        // The lambda is the only function to assign `x`, so no call changes it
        // under the lambda. One can under the function that declares it.
        assert_eq!(probes[0].0, Ty::ref_());
        assert_eq!(probes[2].0, lambda());
        assert_eq!(probes[4].0, Ty::ref_());
    }

    #[test]
    fn constraints_are_a_pure_function_of_the_file() {
        let text = include_str!("../../test_data/test.gek");
        assert_eq!(constraints(text), constraints(text));
    }
}
