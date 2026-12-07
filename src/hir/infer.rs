use std::{
    collections::{HashMap, HashSet},
    mem,
    rc::Rc,
};

use db::{Database, FileId, fold_name};
use itertools::Itertools;

use super::{
    constraint::{Constraint, ExprTy, TvRoot, TyVar},
    decl::{
        self, DeclSource, FnDecl, FnDeclRef, FormTypeGuard, Guard, GuardTarget, Overload, TyPat,
    },
    ty::{ArrayKinds, Target},
    *,
};
use crate::{
    doc::Doc,
    game_data::{FormType, form_sets},
    syntax_node::{BlockParam, Node},
};

pub fn infer(doc: &Doc<'_>) -> InferResult {
    let mut ctx = InferCtx::new(doc);
    ctx.find_writes(HirNode::Script(doc.file_id), None);
    ctx.script(&doc.hir);
    ctx.command_names();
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
    diagnostics: Vec<TypeDiagnostic>,
    fn_bodies: Vec<FnBody>,
    env: Env,
    loops: Vec<Loop>,
    quiet: u32,
    /// What the passes over the loops have walked, see [`LOOP_BUDGET`].
    spent: usize,
    /// The function being walked, by its body.
    body: Option<BlockOrExpr>,
    /// The functions that assign each variable, by their bodies.
    writers: HashMap<NameId, Vec<BlockOrExpr>>,
}

const MAX_LOOP_ITERATIONS: usize = 8;
/// How many statements and expressions the passes over the loops of a file
/// walk, the last pass over each loop aside. A loop takes several passes for
/// every pass over the loop around it, so their number multiplies with each
/// level, and so does the time they take. Past this, the loops start from the
/// declared types, which takes one pass.
///
/// A test has less, so that a small script runs out.
const LOOP_BUDGET: usize = if cfg!(test) { 20_000 } else { 2_000_000 };

#[derive(Debug, Clone, Default, PartialEq)]
struct Env {
    /// Shared until it is written. Every branch and every pass over a loop
    /// starts from a copy of the state before it, and what comes after them
    /// from another, and few of the copies get to differ.
    vars: Rc<HashMap<NameId, EnvEntry>>,
    dead: bool,
}

#[derive(Debug, Clone, PartialEq)]
struct EnvEntry {
    ty: Ty,
    guarded: bool,
    source: DeclSource,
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
    Script(FileId),
    Declared(Ty),
    /// A form from a plugin. Without a load order nothing proves that the name
    /// means this form, so all it can do is show on hover.
    PluginForm,
    /// A declared function, which never gets a type variable.
    Fn(FnDeclRef),
    Unknown,
}

/// What NVSE's compiler takes an expression for before anything runs, as far
/// as its checks tell these apart. An element of an array is one whatever is
/// in it, and what is in it is an array to the compiler once it is in a
/// variable of its own.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum StaticTy {
    String,
    Array,
    Element,
}

/// The type variables of a generic function at one call.
struct Generics {
    id: ExprId,
    types: HashMap<u8, Ty>,
    kinds: HashMap<u8, ArrayKinds>,
}

/// Index of the temporary type variable for a generic return type, which comes
/// after the ones for the generic's type variables.
const GENERIC_RET: u8 = u8::MAX;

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
            diagnostics: vec![],
            fn_bodies: vec![],
            env: Env::default(),
            loops: vec![],
            quiet: 0,
            spent: 0,
            body: None,
            writers: HashMap::new(),
        }
    }

    fn lower_bound(&mut self, ty: Ty, tv: TyVar) {
        if self.quiet == 0 && !ty.is_any() && !ty.is_never() {
            self.constraints.push(Constraint::Lower(ty.widened(), tv));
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
            self.constraints.push(Constraint::Upper(tv.clone(), ty.widened()));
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

    /// A new array, whose type variable keeps its kind as a lower bound.
    fn new_array(&mut self, kinds: ArrayKinds, elem: Ty, tv: TyVar) -> ExprTy {
        self.lower_bound(Ty::arrays(kinds, Ty::Any), tv.clone());
        ExprTy::new(Ty::arrays(kinds, elem), Some(tv))
    }

    fn script(&mut self, node: &Script) {
        for item in &node.items {
            self.item(*item, node);
        }
    }

    fn item(&mut self, node: ItemId, script: &Script) {
        match node.lookup(self.script_db) {
            Item::FnDecl(x) => {
                let root = script.name.map(|x| TyVar::global(&x.lookup(self.script_db).name));
                self.fn_decl(x, root);
            }
            Item::BlockType(x) => {
                self.block_param(x);
                self.in_new_body(None, |ctx| ctx.block(x.block));
            }
            Item::VarDecl(x) => self.stmt_var_decl(x),
        }
    }

    /// A block that takes a form says of the name after its `::` that it is
    /// one, like a call says of what it is called on.
    fn block_param(&mut self, node: &BlockTypeItem) {
        let Some(param) = node.param else { return };
        let expr_ty = self.expr(param);

        let block_type = node.node.blocktype().map(|x| x.text(&self.doc.text).to_lowercase());
        if let Some(BlockParam::Form { .. }) = block_type.and_then(|x| BlockParam::of(&x)) {
            self.upper_bound(&expr_ty, Ty::ref_());
            self.block_form(param);
        }
    }

    /// NVSE looks the name after the `::` of a block up among the forms and
    /// nowhere else, and its compiler crashes when it finds none. Whether a
    /// load order has a form is not known here, but a name that is a variable
    /// or a command is likely meant to be what it is not.
    fn block_form(&mut self, param: ExprId) {
        let Expr::NameRef(name_ref) = param.lookup(self.script_db) else { return };
        let db = self.doc.db;
        let name = &name_ref.name;
        if db.has_form(name) {
            return;
        }

        let script = self.script_db.scope(self.doc.hir.node.syntax());
        let what = if script.is_some_and(|x| x.map.contains_key(name)) {
            "a variable of the script".to_string()
        } else if let Some(command) = db.commands.get(&fold_name(name)) {
            format!("a command from {}", db[command.source].name)
        } else {
            return;
        };
        let msg = format!(
            "'{name}' is {what}, and the parameter of a block is the name of a form: xNVSE's \
             compiler crashes when no form has the name"
        );
        self.warn(name_ref.node.syntax(), msg);
    }

    /// A variable can't have the name of a command, or of the alias of one:
    /// NVSE's compiler takes the name for the command, whatever declares it.
    /// That goes for a function that a statement declares, which is a
    /// variable, and not for the name of a matched value, which the compiler
    /// has another one for.
    ///
    /// The game's commands and xNVSE's are in every load order, and their
    /// names here are the ones that the compiler objects to, all of them. A
    /// plugin has its commands where it is loaded.
    fn command_names(&mut self) {
        let (db, script_db) = (self.doc.db, self.script_db);
        let fns = script_db.stmts.iter().filter_map(|x| match x {
            Stmt::FnDecl(x) => x.name,
            _ => None,
        });

        for name_id in script_db.var_decls.iter().map(|x| x.name).chain(fns) {
            let Name { name, node } = name_id.lookup(script_db);
            let Some(command) = db.commands.get(&fold_name(name)) else { continue };

            let mut msg = format!(
                "Variable name '{name}' conflicts with a command with the same name, from {}",
                db[command.source].name
            );
            let is_alias = !command.name.eq_ignore_ascii_case(name);
            let alias = is_alias.then(|| format!("it is another name of '{}'", command.name));
            let plugin = "the script doesn't compile where that plugin is loaded";
            let plugin = command.is_plugin.then(|| plugin.to_string());
            let notes = [alias, plugin].into_iter().flatten().join(", and ");
            if !notes.is_empty() {
                msg += &format!(": {notes}");
            }
            self.report_at(node.syntax(), msg, DeclSource::User, command.is_plugin);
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
        if self.env.vars.keys().any(&is_shared) {
            Rc::make_mut(&mut self.env.vars).retain(|name, _| !is_shared(name));
        }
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

    /// Counts a statement or an expression that a pass over a loop comes to,
    /// unless the pass is the last one over every loop it is in. Returns
    /// whether the pass leaves it out, as one that is [cut
    /// short](Self::cut_short) does.
    fn spend(&mut self) -> bool {
        if self.quiet > 0 {
            self.spent += 1;
        }
        self.cut_short()
    }

    /// Whether the passes are out of [budget](LOOP_BUDGET), and this one is
    /// not the last one over every loop it is in. Such a pass leaves out what
    /// it comes to: it reports nothing, and no loop goes on from the state it
    /// ends with.
    fn cut_short(&self) -> bool {
        self.quiet > 0 && self.spent > LOOP_BUDGET
    }

    fn stmt(&mut self, node: StmtId) {
        if self.spend() {
            return;
        }

        match node.lookup(self.script_db) {
            Stmt::FnDecl(x) => self.fn_decl(x, None),
            Stmt::For(x) => self.stmt_for(x),
            Stmt::ForRange(x) => self.stmt_for_range(x),
            Stmt::If(x) => self.stmt_if(x),
            Stmt::Match(x) => self.stmt_match(x),
            Stmt::While(x) => self.stmt_while(x),
            Stmt::VarDecl(x) => self.stmt_var_decl(x),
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

        // The function can be one that the pass didn't start, and the value
        // one that the pass left out.
        if self.cut_short() {
            return;
        }
        let Some(body) = self.fn_bodies.last_mut() else { return };
        body.ret = body.ret.union(&expr_ty.ty.widened());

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
        let mut exit = Env::default();
        for _ in 0..MAX_LOOP_ITERATIONS {
            self.env = head.clone();
            exit = iteration(self);
            // A pass that was cut short left no state to compare, and the
            // loop is one that never gets stable.
            if self.cut_short() {
                break;
            }
            let next = self.join(&entry, &self.env.clone(), &entry);

            stable = next == head;
            if stable {
                break;
            }

            head = next;
        }
        self.quiet -= 1;

        // A loop around this one is still looking for its own stable state.
        // Nothing is reported until it has one, and the last iteration left
        // what another one would.
        if stable && self.quiet > 0 {
            self.env = exit;
            return;
        }

        self.env = if stable { head } else { Env { vars: Rc::default(), dead: entry.dead } };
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

    fn stmt_var_decl(&mut self, node: &VarDeclStmt) {
        for decl in &node.decls {
            self.var_decl(*decl);
        }
    }

    fn stmt_for(&mut self, node: &ForStmt) {
        match node.init {
            Some(ForInit::VarDecl(x)) => self.var_decl(x),
            Some(ForInit::Expr(x)) => {
                self.expr(x);
            }
            None => (),
        }

        self.stable_loop(|ctx| {
            let guards = node.cond.map(|x| ctx.loop_cond(x, "a 'for'")).unwrap_or_default();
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
        let target = self.iterable_of(&node.pat);
        self.upper_bound(&iterable, target.clone());
        self.check_operand(node.iterable, &iterable, &target);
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

    /// What a `for ... in` goes over. A variable without brackets is the one
    /// of NVSE's `foreach`, which is an iterator over an array, a character
    /// of a string or an item of a container, and of the type that each of
    /// them is. A number is none of them, whatever the loop goes over.
    fn iterable_of(&mut self, pat: &Pat) -> Ty {
        let any = Ty::ref_().union(&array_or_string());
        let Pat::VarDecl(var_decl) = pat else { return any };
        let var_decl = var_decl.lookup(self.script_db);

        match var_decl.decl_type {
            VarDeclType::Array => Ty::any_array(),
            VarDeclType::String => Ty::string(),
            VarDeclType::Ref => Ty::ref_(),
            VarDeclType::Int | VarDeclType::Double | VarDeclType::Float => {
                let ty = var_decl.node.type_().map(|x| x.text(&self.doc.text).to_string());
                let name = &var_decl.name.lookup(self.script_db).name;
                let msg = format!(
                    "A 'for ... in' without brackets takes an 'array', a 'string' or a 'ref' \
                     variable, and no number: 'for ([{} {name}] in ...)' is the loop over the \
                     values of an array",
                    ty.unwrap_or_default()
                );
                self.report_at(var_decl.node.syntax(), msg, DeclSource::User, false);
                any
            }
            VarDeclType::Unknown => any,
        }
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
            match arm.pat {
                MatchPat::Default => (),
                MatchPat::Value(value) => {
                    self.expr(value);
                }
                // The matched value is in the variable while the condition
                // is tested, and in the arm that the condition lets it into.
                MatchPat::Cond { name, cond } => {
                    self.sink(&expr_ty, TyVar::new(TvRoot::Local(self.file_id, name)));
                    self.store(name, &expr_ty);
                    let guards = self.cond(cond);
                    self.env = self.narrowed(self.env.clone(), &guards.on_true);
                }
            }
            self.block(arm.block);
            after = self.join(&after, &self.env.clone(), &pre);
        }

        self.env = after;
    }

    fn stmt_while(&mut self, node: &WhileStmt) {
        self.stable_loop(|ctx| {
            let guards = ctx.loop_cond(node.cond, "a 'while'");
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

    fn loop_cond(&mut self, node: ExprId, of: &str) -> Guards {
        let guards = self.cond(node);
        self.compared_cond(node, of);
        guards
    }

    /// Reports a condition that NVSE has no boolean to compare with. The
    /// condition of a loop and of a `?:` is compared with one, where the one
    /// of an `if` is converted to one, and neither a string nor an array
    /// compares with a boolean.
    fn compared_cond(&mut self, node: ExprId, of: &str) {
        let what = match self.static_ty(node) {
            Some(StaticTy::String) => "a string",
            Some(StaticTy::Array) => "an array",
            Some(StaticTy::Element) | None => return,
        };
        let msg = format!(
            "The condition of {of} can't be {what}: unlike the one of an 'if', it takes a number \
             or a form"
        );
        self.report(node, msg, DeclSource::User);
    }

    /// What the compiler takes an expression for, where that is all it goes
    /// by: an expression that evaluates to a string is no string to it, and
    /// one that it takes for a string is one whatever it evaluates to.
    ///
    /// Only what the script says alone is here. A call is what the command
    /// returns, which the plugin that has it says.
    fn static_ty(&self, node: ExprId) -> Option<StaticTy> {
        Some(match node.lookup(self.script_db) {
            Expr::Paren(x) => self.static_ty(x.expr)?,
            // A `?:` is what its first branch is.
            Expr::Ternary(x) => self.static_ty(x.true_expr?)?,
            Expr::NameRef(x) => match self.declared.get(&x.decl?)? {
                ty if *ty == Ty::string() => StaticTy::String,
                ty if *ty == Ty::any_array() => StaticTy::Array,
                _ => return None,
            },
            Expr::Str(_) => StaticTy::String,
            Expr::Unary(x) if x.op == UnaryOpKind::Dollar => StaticTy::String,
            Expr::LitArr(_) | Expr::LitMap(_) => StaticTy::Array,
            Expr::Subscript(x) => {
                let is_slice = matches!(
                    x.subscript.lookup(self.script_db),
                    Expr::Bin(x) if x.op == BinOpKind::Colon
                );
                match self.static_ty(x.lhs)? {
                    // A slice of an array is an array, and an element of it
                    // is anything.
                    StaticTy::Array if is_slice => StaticTy::Array,
                    StaticTy::Array => StaticTy::Element,
                    // A character of a string is a string, like a slice.
                    StaticTy::String => StaticTy::String,
                    StaticTy::Element => return None,
                }
            }
            _ => return None,
        })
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
            Expr::Call(x) => self.call_guards(x),
            Expr::Bin(x) if matches!(x.op, BinOpKind::Eq2 | BinOpKind::ExclamationEq) => {
                let guards = self
                    .type_code_guards(x.lhs, x.rhs)
                    .or_else(|| self.type_code_guards(x.rhs, x.lhs))
                    .unwrap_or_default();
                if x.op == BinOpKind::Eq2 { guards } else { guards.invert() }
            }
            Expr::NameRef(x) => match x.decl {
                Some(name) => {
                    Guards { on_true: vec![Narrow::Subtract(name, Ty::void())], on_false: vec![] }
                }
                None => Guards::default(),
            },
            _ => Guards::default(),
        }
    }

    /// The function a call runs and the variable a guard would narrow.
    fn guard_call(&self, node: &CallExpr) -> Option<(FnDeclRef, GuardTarget, Option<NameId>)> {
        let (name, receiver) = match node.lhs.lookup(self.script_db) {
            Expr::Field(x) => match x.field.lookup(self.script_db) {
                Expr::NameRef(name) => (name, Some(x.lhs)),
                _ => return None,
            },
            Expr::NameRef(name) => (name, None),
            _ => return None,
        };
        let decl = self.declared_fn(name)?;
        let (target, expr) = match receiver {
            Some(x) => (GuardTarget::Receiver, Some(x)),
            None => (GuardTarget::Arg, node.args.first().copied()),
        };
        let name = expr.and_then(|x| self.expr_local(x));
        Some((decl, target, name))
    }

    fn expr_local(&self, node: ExprId) -> Option<NameId> {
        match node.lookup(self.script_db) {
            Expr::NameRef(x) => x.decl,
            Expr::Paren(x) => self.expr_local(x.expr),
            _ => None,
        }
    }

    fn call_guards(&self, node: &CallExpr) -> Guards {
        let Some((decl, target, Some(name))) = self.guard_call(node) else {
            return Guards::default();
        };
        let (is, set) = match decl.guard {
            Some(Guard::Is { target: x, set }) if x == target => (true, set),
            Some(Guard::IsNot { target: x, set }) if x == target => (false, set),
            _ => return Guards::default(),
        };
        let guards = Guards {
            on_true: vec![Narrow::Intersect(name, Ty::forms(set))],
            on_false: vec![Narrow::Subtract(name, Ty::forms(set))],
        };
        if is { guards } else { guards.invert() }
    }

    /// Guards from comparing a call to `GetType` with a type code.
    fn type_code_guards(&self, call: ExprId, code: ExprId) -> Option<Guards> {
        let Expr::Call(call) = call.lookup(self.script_db) else { return None };
        let Expr::Literal(Literal::Number(code)) = code.lookup(self.script_db) else {
            return None;
        };
        let (decl, target, name) = self.guard_call(call)?;
        if decl.guard != Some(Guard::FormType) {
            return None;
        }
        let name = name?;
        let guard = FormTypeGuard::new(code.value as u32, target)?;
        Some(Guards {
            on_true: vec![Narrow::Intersect(name, Ty::forms(guard.matches))],
            on_false: vec![Narrow::Subtract(name, Ty::forms(guard.excludes))],
        })
    }

    fn declared_fn(&self, name_ref: &NameRef) -> Option<FnDeclRef> {
        match self.doc.db.globals.get(&fold_name(&name_ref.name))? {
            Symbol::Global(gdb_id, name) => self.doc.db[*gdb_id].fns.get(name).cloned(),
            Symbol::Local(..) => None,
        }
    }

    fn declared_ty(&self, name: NameId) -> Ty {
        self.declared.get(&name).cloned().unwrap_or(Ty::Any)
    }

    fn entry(&self, env: &Env, name: NameId) -> EnvEntry {
        env.vars.get(&name).cloned().unwrap_or(EnvEntry {
            ty: self.declared_ty(name),
            guarded: false,
            source: DeclSource::User,
        })
    }

    fn set_entry(&self, env: &mut Env, name: NameId, entry: EnvEntry) {
        if !entry.guarded && entry.source == DeclSource::User && entry.ty == self.declared_ty(name)
        {
            if env.vars.contains_key(&name) {
                Rc::make_mut(&mut env.vars).remove(&name);
            }
        } else if env.vars.get(&name) != Some(&entry) {
            Rc::make_mut(&mut env.vars).insert(name, entry);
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
                let source = self.entry(&env, name).source;
                self.set_entry(&mut env, name, EnvEntry { ty, guarded: true, source });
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

        // Neither of them was written.
        let same_as_pre = Rc::ptr_eq(&a.vars, &pre.vars);
        if same_as_pre && Rc::ptr_eq(&a.vars, &b.vars) {
            return a.clone();
        }

        // What `a` says of a variable stands where the other two say the
        // same, which is of nearly all of them.
        let mut env = a.clone();
        let only_b = b.vars.keys().filter(|x| !a.vars.contains_key(x));
        for name in a.vars.keys().chain(only_b) {
            let in_a = a.vars.get(name);
            if in_a == b.vars.get(name) && (same_as_pre || in_a == pre.vars.get(name)) {
                continue;
            }

            let (x, y) = (self.entry(a, *name), self.entry(b, *name));
            let before = self.entry(pre, *name);
            let ty = x.ty.union(&y.ty);
            let entry = if ty == before.ty {
                before
            } else {
                let source = x.source.least_trusted(y.source);
                EnvEntry { ty, guarded: x.guarded || y.guarded, source }
            };
            self.set_entry(&mut env, *name, entry);
        }
        env
    }

    /// Records what a variable holds after a value is stored in it. A value
    /// that had to convert leaves the variable with its storage type.
    fn store(&mut self, name: NameId, expr_ty: &ExprTy) {
        let declared = self.declared_ty(name);

        let stored = expr_ty.ty.intersect(&declared);
        let ty = if stored.is_never() { declared } else { stored }.without_elements();

        let mut env = mem::take(&mut self.env);
        self.set_entry(&mut env, name, EnvEntry { ty, guarded: false, source: expr_ty.source });
        self.env = env;
    }

    fn report(&mut self, node: ExprId, msg: String, source: DeclSource) {
        if let Some(syntax) = node.node(self.script_db).map(|x| x.syntax().clone()) {
            self.report_at(&syntax, msg, source, false);
        }
    }

    /// Reports what is likely a mistake, and still might compile.
    fn warn(&mut self, syntax: &Node, msg: String) {
        self.report_at(syntax, msg, DeclSource::User, true);
    }

    fn report_at(&mut self, syntax: &Node, msg: String, source: DeclSource, is_warning: bool) {
        if self.quiet == 0 {
            let (offset, len) = (syntax.offset, syntax.end() - syntax.offset);
            self.diagnostics.push(TypeDiagnostic { msg, offset, len, source, is_warning });
        }
    }

    fn check(
        &mut self,
        node: ExprId,
        expr_ty: &ExprTy,
        target: &Ty,
        kind: Target,
        source: DeclSource,
    ) {
        if !expr_ty.ty.reaches(target, kind) {
            let msg = format!("Cannot convert from {} to {target}", expr_ty.ty);
            self.report(node, msg, source.least_trusted(expr_ty.source));
        }
    }

    fn check_operand(&mut self, node: ExprId, expr_ty: &ExprTy, target: &Ty) {
        self.check(node, expr_ty, target, Target::Value, DeclSource::User);
    }

    fn check_operator(&mut self, node: ExprId, valid: bool, lhs: &ExprTy, rhs: &ExprTy) {
        if !valid {
            let (a, b) = (lhs.ty.to_string(), rhs.ty.to_string());
            let msg = format!("Invalid operand types {a} and {b}");
            self.report(node, msg, lhs.source.least_trusted(rhs.source));
        }
    }

    fn pat(&mut self, node: &Pat, expr_ty: &ExprTy) {
        match node {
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
            Pat::Wildcard => (),
        }
    }

    fn var_decl(&mut self, node: VarDeclId) {
        let var_decl = node.lookup(self.script_db);
        let tv = TyVar::new(TvRoot::Local(self.file_id, var_decl.name));

        let decl_ty = self.declared_ty(var_decl.name);
        self.upper_bound(&ExprTy::new(Ty::Any, Some(tv.clone())), decl_ty);

        match var_decl.init {
            Some(init) => {
                let expr_ty = self.expr(init);
                let declared = self.declared_ty(var_decl.name);
                self.check(init, &expr_ty, &declared, Target::Variable, DeclSource::User);
                self.sink(&expr_ty, tv);
                self.store(var_decl.name, &expr_ty);
            }
            None => {
                if self.env.vars.contains_key(&var_decl.name) {
                    Rc::make_mut(&mut self.env.vars).remove(&var_decl.name);
                }
            }
        }
    }

    fn expr(&mut self, node: ExprId) -> ExprTy {
        if self.spend() {
            return ExprTy::any();
        }

        let expr_ty = match node.lookup(self.script_db) {
            Expr::Missing => ExprTy::any(),
            Expr::Bin(x) => self.expr_bin(x, node),
            Expr::Ternary(x) => self.expr_ternary(x, node),
            Expr::Unary(x) => self.expr_unary(x, node),
            Expr::Postfix(x) => self.expr_postfix(x),
            Expr::Field(x) => self.expr_field(x),
            Expr::Subscript(x) => self.expr_subscript(x),
            Expr::Call(x) => {
                let expr_ty = self.expr_call(x, node);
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
                ExprTy::from(self.str_ty(x))
            }
            Expr::LitArr(x) => self.expr_lit_arr(x, node),
            Expr::LitMap(x) => self.expr_lit_map(x, node),
            Expr::Literal(x) => ExprTy::from(match x {
                Literal::Number(x) => Ty::number_lit(x.value),
                Literal::Bool(x) => Ty::bool_lit(x.value),
                // A number where a number goes and no reference where a
                // reference goes, so it says nothing about either.
                Literal::Null(_) => Ty::Any,
            }),
        };
        self.inferred.insert(node, expr_ty.clone());

        expr_ty
    }

    /// A string is only a literal without interpolation.
    fn str_ty(&self, node: &StrExpr) -> Ty {
        let mut text = String::new();
        for shard in &node.shards {
            match shard.lookup(self.script_db) {
                StrShard::Str { val, .. } => text.push_str(val),
                StrShard::Expr { .. } => return Ty::string(),
            }
        }
        Ty::string_lit(&text)
    }

    fn expr_bin(&mut self, node: &BinExpr, id: ExprId) -> ExprTy {
        match node.op {
            BinOpKind::Eq => {
                let rhs = self.expr(node.rhs);
                let lhs = self.expr(node.lhs);
                self.assign(node.lhs, node.rhs, &lhs, &rhs);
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
                let expr_ty =
                    ExprTy::from(self.arithmetic(compound_op(node.op), id, node, &lhs, &rhs));
                self.assign(node.lhs, node.rhs, &lhs, &expr_ty);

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
                ExprTy::from(self.arithmetic(node.op, id, node, &lhs, &rhs))
            }
            BinOpKind::Eq2 | BinOpKind::ExclamationEq => {
                let lhs = self.expr(node.lhs);
                let rhs = self.expr(node.rhs);
                self.equality(id, &lhs, &rhs);
                ExprTy::from(Ty::bool_())
            }
            BinOpKind::In | BinOpKind::NotIn => {
                let lhs = self.expr(node.lhs);
                match node.rhs.lookup(self.script_db) {
                    // The values of a list in brackets are compared with the
                    // left side one by one, and no array is made of them.
                    Expr::LitArr(list) => {
                        for value in &list.exprs {
                            let rhs = self.expr(*value);
                            self.equality(*value, &lhs, &rhs);
                        }
                    }
                    _ => self.searched_array(node.rhs),
                }
                ExprTy::from(Ty::bool_())
            }
            BinOpKind::Lt | BinOpKind::LtEq | BinOpKind::Gt | BinOpKind::GtEq => {
                let lhs = self.expr(node.lhs);
                let rhs = self.expr(node.rhs);
                self.upper_bound(&lhs, comparison_operand(&rhs.ty));
                self.upper_bound(&rhs, comparison_operand(&lhs.ty));
                self.check_operator(id, comparison_is_valid(&lhs.ty, &rhs.ty), &lhs, &rhs);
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
            BinOpKind::Colon2 => {
                let key = self.expr(node.lhs);
                let value = self.expr(node.rhs);
                let tv = self.temp(id, 0);
                self.sink(&value, tv.elem());
                // A pair is a value of its own type variable, like a function.
                let ty = Ty::pair(key.ty.widened(), value.ty.widened());
                self.lower_bound(ty.clone(), tv.clone());
                ExprTy::new(ty, Some(tv))
            }
            BinOpKind::Colon | BinOpKind::Unknown => {
                self.expr(node.lhs);
                self.expr(node.rhs);
                ExprTy::any()
            }
        }
    }

    /// What `==` and `!=` take for operands, and an `in [...]` for each of
    /// its values next to its left side.
    fn equality(&mut self, id: ExprId, lhs: &ExprTy, rhs: &ExprTy) {
        self.upper_bound(lhs, equality_operand(&rhs.ty));
        self.upper_bound(rhs, equality_operand(&lhs.ty));
        self.check_operator(id, equality_is_valid(&lhs.ty, &rhs.ty), lhs, rhs);
    }

    /// The right side of an `in` without a list, which is an array. It is all
    /// that follows the `in`, whatever binds looser than it: the `b && c` of
    /// `a in b && c`, which is no array.
    fn searched_array(&mut self, node: ExprId) {
        let expr_ty = self.expr(node);
        let target = Ty::any_array();
        self.upper_bound(&expr_ty, target.clone());
        // An element is anything to the compiler, and so no array for it to
        // search, even when it holds one.
        if self.static_ty(node) == Some(StaticTy::Element) {
            let msg = "An 'in' doesn't take an element of an array for its right side, even one \
                       that is an array: put it in an 'array' variable first";
            return self.report(node, msg.into(), DeclSource::User);
        }
        if expr_ty.ty.reaches(&target, Target::Value) {
            return;
        }

        let mut msg = format!("Cannot convert from {} to {target}", expr_ty.ty);
        if matches!(node.lookup(self.script_db), Expr::Bin(_) | Expr::Ternary(_)) {
            msg += ": the right side of an 'in' is all that follows it, unless the 'in' and its \
                    operands are in parentheses";
        }
        self.report(node, msg, expr_ty.source);
    }

    fn arithmetic(
        &mut self,
        op: BinOpKind,
        id: ExprId,
        node: &BinExpr,
        lhs: &ExprTy,
        rhs: &ExprTy,
    ) -> Ty {
        let number = Ty::number();
        let number_or_string = number.union(&Ty::string());

        match op {
            BinOpKind::Plus => {
                let ty = plus_operand(&lhs.ty).intersect(&plus_operand(&rhs.ty));
                self.upper_bound(lhs, ty.clone());
                self.upper_bound(rhs, ty.clone());
                let valid = !ty.is_never() || lhs.ty.is_never() || rhs.ty.is_never();
                self.check_operator(id, valid, lhs, rhs);
                if ty.is_never() { number_or_string } else { ty }
            }
            BinOpKind::Asterisk => {
                self.upper_bound(lhs, number_or_string.clone());
                self.upper_bound(rhs, number.clone());
                self.check_operand(node.lhs, lhs, &number_or_string);
                self.check_operand(node.rhs, rhs, &number);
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
                self.check_operand(node.lhs, lhs, &number);
                self.check_operand(node.rhs, rhs, &number);
                number
            }
        }
    }

    fn assign(&mut self, target: ExprId, value: ExprId, lhs: &ExprTy, rhs: &ExprTy) {
        // The variable might be narrowed, which doesn't change where it stores.
        if let Expr::NameRef(x) = target.lookup(self.script_db)
            && let Some(name) = x.decl
        {
            let declared = self.declared_ty(name);
            self.check(value, rhs, &declared, Target::Variable, DeclSource::User);
            self.sink(rhs, TyVar::new(TvRoot::Local(self.file_id, name)));
            self.store(name, rhs);

            return;
        }

        self.sink(rhs, lhs.tv.clone());

        if let Expr::Subscript(x) = target.lookup(self.script_db) {
            let key = self.inferred.get(&x.subscript).map(|x| x.ty.clone()).unwrap_or(Ty::Any);

            if let Some(base) = self.inferred.get(&x.lhs).cloned()
                && !key.is_any()
            {
                self.upper_bound(&base, Ty::arrays(ArrayKinds::for_key(&key), Ty::Any));
            }
        }
    }

    fn expr_unary(&mut self, node: &UnaryExpr, id: ExprId) -> ExprTy {
        let operand = self.expr(node.operand);
        match node.op {
            UnaryOpKind::Dollar => ExprTy::from(Ty::string()),
            UnaryOpKind::NumSign => {
                let target = Ty::number().union(&Ty::string());
                self.upper_bound(&operand, target.clone());
                self.check_operand(node.operand, &operand, &target);
                ExprTy::from(Ty::number())
            }
            UnaryOpKind::Exclamation => ExprTy::from(Ty::bool_()),
            UnaryOpKind::Tilde | UnaryOpKind::Minus | UnaryOpKind::Plus => {
                self.upper_bound(&operand, Ty::number());
                self.check_operand(node.operand, &operand, &Ty::number());
                ExprTy::from(Ty::number())
            }
            UnaryOpKind::Plus2 | UnaryOpKind::Minus2 => self.increment(node.operand, &operand),
            UnaryOpKind::Asterisk => {
                let target = Ty::any_array();
                self.upper_bound(&operand, target.clone());
                self.check_operand(node.operand, &operand, &target);
                element_of(&operand)
            }
            UnaryOpKind::Ampersand => {
                let tv = self.temp(id, 0);
                self.sink(&operand, tv.elem());
                self.new_array(ArrayKinds::ARRAY, Ty::Any, tv)
            }
            UnaryOpKind::Unknown => ExprTy::any(),
        }
    }

    fn expr_postfix(&mut self, node: &PostfixExpr) -> ExprTy {
        let operand = self.expr(node.operand);
        self.increment(node.operand, &operand)
    }

    /// `++` and `--` in either position. They store a number in their operand,
    /// which is no longer the value the flow knew it by.
    fn increment(&mut self, node: ExprId, operand: &ExprTy) -> ExprTy {
        self.upper_bound(operand, Ty::number());
        self.check_operand(node, operand, &Ty::number());

        let expr_ty = ExprTy::from(Ty::number());
        if let Some(name) = self.expr_local(node) {
            self.store(name, &expr_ty);
        }

        expr_ty
    }

    fn expr_ternary(&mut self, node: &TernaryExpr, id: ExprId) -> ExprTy {
        let cond = self.expr(node.cond);
        self.compared_cond(node.cond, "a '?:'");
        let guards = self.guards(node.cond);
        let pre = self.env.clone();
        self.env = self.narrowed(pre.clone(), &guards.on_true);

        // `cond ?: other` evaluates to the condition when it's true.
        let true_ty = match node.true_expr {
            Some(true_expr) => self.expr(true_expr),
            None => cond,
        };
        let after_true = mem::take(&mut self.env);
        self.env = self.narrowed(pre.clone(), &guards.on_false);

        let false_ty = self.expr(node.false_expr);
        self.env = self.join(&after_true, &self.env.clone(), &pre);

        let tv = self.temp(id, 0);
        self.sink(&true_ty, tv.clone());
        self.sink(&false_ty, tv.clone());

        ExprTy::new(true_ty.ty.union(&false_ty.ty), Some(tv))
            .with_source(true_ty.source.least_trusted(false_ty.source))
    }

    fn expr_field(&mut self, node: &FieldExpr) -> ExprTy {
        let lhs = self.expr(node.lhs);
        self.upper_bound(&lhs, Ty::ref_());
        let field = match node.field.lookup(self.script_db) {
            Expr::NameRef(x) => Some(x),
            _ => None,
        };
        // What is no name of a form has one error, and not another one for
        // being no form.
        if !self.member_access(node, field) {
            self.check_operand(node.lhs, &lhs, &Ty::ref_());
        }
        let Some(name) = field else { return ExprTy::any() };

        let base = self.doc.field_base(node.lhs, &lhs);
        let expr_ty = ExprTy::new(Ty::Any, base.and_then(|x| x.field(&name.name)));
        self.inferred.insert(node.field, expr_ty.clone());

        expr_ty
    }

    /// Reports a `.` without a call that NVSE has no variable for, and returns
    /// whether its left side is why.
    ///
    /// The `.` reads a variable of the script of a form, and NVSE takes the
    /// form by its name: a quest, or a persistent reference. A variable that
    /// holds one is no name of it, and neither is any other expression. Nor
    /// does a script have a variable with the name of a command that the
    /// compiler knew, so that the name of one after the `.` is a call without
    /// its parentheses, unless the command is newer than the script.
    fn member_access(&mut self, node: &FieldExpr, field: Option<&NameRef>) -> bool {
        let variable = match node.lhs.lookup(self.script_db) {
            Expr::NameRef(x) if x.decl.is_none() => None,
            Expr::NameRef(x) => Some(Some(&x.name)),
            Expr::Field(_) | Expr::Call(_) | Expr::Paren(_) => Some(None),
            // The parser has an error for a `.` after anything else.
            _ => return false,
        };
        // A plugin might not be loaded, and its commands not be any.
        let db = self.doc.db;
        let command = field.and_then(|x| {
            Some((x, db.commands.get(&fold_name(&x.name)).filter(|x| !x.is_plugin)?))
        });

        if let Some((field, command)) = command {
            let (name, source) = (&field.name, &db[command.source].name);
            let msg = format!(
                "'{name}' is a command from {source}, and a call takes parentheses: '{name}()'"
            );
            self.report_at(field.node.syntax(), msg, DeclSource::User, variable.is_none());
        } else if let Some(variable) = variable {
            let mut msg = "Member access not valid here: the left side of '.' must be the name of \
                           a form or of a persistent reference"
                .to_string();
            if let Some(name) = variable {
                msg += &format!(", and '{name}' is a variable");
            }
            self.report(node.lhs, msg, DeclSource::User);
        }

        variable.is_some()
    }

    fn expr_subscript(&mut self, node: &SubscriptExpr) -> ExprTy {
        let lhs = self.expr(node.lhs);
        let key = self.expr(node.subscript);

        self.check_operand(node.lhs, &lhs, &array_or_string());
        if matches!(node.subscript.lookup(self.script_db), Expr::Bin(x) if x.op == BinOpKind::Colon)
        {
            self.upper_bound(&lhs, array_or_string());
            let ty = lhs.ty.widened().intersect(&array_or_string());
            return ExprTy::from(ty).with_source(lhs.source);
        }
        self.check_operand(node.subscript, &key, &subscript_key(&lhs.ty));

        let kinds = ArrayKinds::for_key(&key.ty);
        let arrays = Ty::arrays(kinds, Ty::Any);

        let target =
            if kinds == ArrayKinds::STRING_MAP { arrays } else { arrays.union(&Ty::string()) };
        self.upper_bound(&lhs, target);

        element_of(&lhs)
    }

    fn expr_call(&mut self, node: &CallExpr, id: ExprId) -> ExprTy {
        let (binding, callee, receiver) = match node.lhs.lookup(self.script_db) {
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
                let target = match &binding {
                    NameBinding::Fn(decl) => decl.receiver.clone().map(|x| (x, decl.source)),
                    _ => None,
                };
                let (target, source) = target.unwrap_or((Ty::ref_(), DeclSource::User));
                self.check(x.lhs, &receiver, &target, Target::Value, source);

                // Only a command is called on a reference, so a script of
                // the name isn't what the call runs.
                let callee = match binding {
                    NameBinding::Script(_) => ExprTy::any(),
                    _ => self.binding_ty(&binding, name),
                };
                self.inferred.insert(x.field, callee.clone());
                self.inferred.insert(node.lhs, callee.clone());

                (binding, callee, Some(receiver))
            }
            Expr::NameRef(name) => {
                let binding = self.binding(name);
                let callee = self.binding_ty(&binding, name);
                self.inferred.insert(node.lhs, callee.clone());

                (binding, callee, None)
            }
            _ => (NameBinding::Unknown, self.expr(node.lhs), None),
        };

        let args = node.args.iter().map(|x| self.expr(*x)).collect_vec();
        match binding {
            NameBinding::Fn(decl) => self.declared_call(&decl, receiver.as_ref(), node, &args, id),
            _ => {
                // A call is what proves that a value is a function.
                self.upper_bound(&callee, any_function());
                if let Some(sig) = callee.ty.as_func() {
                    self.check_function_args(sig, node, &args, 0);
                }
                for (i, arg) in args.iter().enumerate() {
                    self.sink(arg, callee.tv.as_ref().and_then(|x| x.param(i)));
                }
                ExprTy::new(
                    callee.ty.as_func().map(|x| x.ret.clone()).unwrap_or(Ty::Any),
                    callee.tv.and_then(|x| x.ret()),
                )
            }
        }
    }

    fn declared_call(
        &mut self,
        decl: &FnDecl,
        receiver: Option<&ExprTy>,
        node: &CallExpr,
        args: &[ExprTy],
        id: ExprId,
    ) -> ExprTy {
        if let (Some(receiver), Some(ty)) = (receiver, &decl.receiver) {
            self.upper_bound(receiver, ty.clone());
        }

        let fitting = fitting_overloads(decl, args);
        // Inference can't say which of several overloads a call meant.
        let expr_ty = match fitting.as_slice() {
            [overload] => {
                let params = self.match_args(overload, node, args);
                self.check_args(decl, &params, node, args);
                self.instantiate(overload, &params, args, id)
            }
            overloads => {
                self.check_overloads(decl, overloads, node, args);
                overloads
                    .iter()
                    .map(|x| x.ret.erased())
                    .reduce(|acc, x| acc.union(&x))
                    .map(ExprTy::from)
                    .unwrap_or(ExprTy::any())
            }
        }
        .with_source(decl.source);

        let Some(callee) = decl.callee else { return expr_ty };
        let Some(function) = args.get(callee.index) else { return expr_ty };
        // Calling through a command proves a function the same way.
        self.upper_bound(function, any_function());
        if let Some(sig) = function.ty.as_func() {
            self.check_function_args(sig, node, args, callee.first_arg);
        }
        for (i, arg) in args.iter().skip(callee.first_arg).enumerate() {
            self.sink(arg, function.tv.as_ref().and_then(|x| x.param(i)));
        }
        if !callee.returns {
            return expr_ty;
        }
        ExprTy::new(
            function.ty.as_func().map(|x| x.ret.clone()).unwrap_or(Ty::Any),
            function.tv.as_ref().and_then(|x| x.ret()),
        )
        .with_source(function.source)
    }

    /// Whichever overload a call meant, its arguments have to fit it.
    fn check_overloads(
        &mut self,
        decl: &FnDecl,
        overloads: &[&Overload],
        node: &CallExpr,
        args: &[ExprTy],
    ) {
        for (i, arg) in args.iter().enumerate() {
            let params = overloads.iter().filter_map(|x| param_at(x, i));
            let Some(ty) = params.map(|x| x.ty.erased()).reduce(|acc, x| acc.union(&x)) else {
                continue;
            };
            let target = ty.diff(&Ty::void());
            // A string variable passed by ID fits a number without being one.
            if !arg.ty.reaches(&target, Target::Value) && self.is_string_id(node.args[i], &target) {
                continue;
            }
            self.upper_bound(arg, target.clone());
            self.check(node.args[i], arg, &target, Target::Value, decl.source);
        }
    }

    /// The parameter each argument goes to, the way NVSE's compiler matches
    /// them: an argument that doesn't fit an optional parameter moves on to the
    /// next parameter. Arguments past the last parameter go nowhere, and
    /// neither do string variables passed by ID, which fit a number without
    /// being one.
    fn match_args<'b>(
        &self,
        overload: &'b Overload,
        node: &CallExpr,
        args: &[ExprTy],
    ) -> Vec<(usize, &'b decl::Param)> {
        let mut index = 0;
        let mut matched = vec![];
        for (i, arg) in args.iter().enumerate() {
            while let Some(param) = param_at(overload, index) {
                // A variadic parameter takes every argument that's left.
                if !param.variadic {
                    index += 1;
                }
                let target = param.ty.erased().diff(&Ty::void());
                if arg.ty.reaches(&target, Target::Value) {
                    matched.push((i, param));
                    break;
                }
                if self.is_string_id(node.args[i], &target) {
                    break;
                }
                // The parameter has to take the argument, and so reports it.
                if !param.optional || param.variadic {
                    matched.push((i, param));
                    break;
                }
            }
        }
        matched
    }

    /// Reports the arguments that don't fit the parameter they go to.
    fn check_args(
        &mut self,
        decl: &FnDecl,
        params: &[(usize, &decl::Param)],
        node: &CallExpr,
        args: &[ExprTy],
    ) {
        for (i, param) in params {
            let target = param.ty.erased().diff(&Ty::void());
            self.check(node.args[*i], &args[*i], &target, Target::Value, decl.source);
        }
    }

    /// Numeric parameters also accept string variables, as old string commands
    /// took strings by integer ID.
    fn is_string_id(&self, node: ExprId, target: &Ty) -> bool {
        target.overlaps(&Ty::number())
            && self.expr_local(node).is_some_and(|x| self.declared_ty(x) == Ty::string())
    }

    /// Reports arguments to a user function or lambda.
    fn check_function_args(
        &mut self,
        sig: &FunctionSignature,
        node: &CallExpr,
        args: &[ExprTy],
        first_arg: usize,
    ) {
        for (i, param) in sig.params.iter().enumerate() {
            if let Some(arg) = args.get(i + first_arg) {
                self.check_operand(node.args[i + first_arg], arg, param);
            }
        }
    }

    /// Turns a declaration's types into constraints for one call.
    fn instantiate(
        &mut self,
        overload: &Overload,
        params: &[(usize, &decl::Param)],
        args: &[ExprTy],
        id: ExprId,
    ) -> ExprTy {
        let mut generics = Generics { id, types: HashMap::new(), kinds: HashMap::new() };
        for (i, param) in params {
            self.bind_arg(&param.ty, &args[*i], &mut generics);
        }
        self.instantiate_ret(&overload.ret, &generics)
    }

    /// Matches a value going into a declared type.
    fn bind_arg(&mut self, pat: &TyPat, arg: &ExprTy, generics: &mut Generics) {
        match pat {
            TyPat::Ty(ty) => self.upper_bound(arg, ty.diff(&Ty::void())),
            TyPat::Var(var) => {
                let ty = generics.types.entry(*var).or_insert(Ty::never());
                *ty = ty.union(&arg.ty.widened());
                self.sink(arg, Some(self.temp(generics.id, *var)));
            }
            TyPat::Array(_, elem) | TyPat::Keyed(_, elem) => {
                self.upper_bound(arg, pat.erased());
                if let (TyPat::Keyed(var, _), Some(array)) = (pat, arg.ty.as_array()) {
                    let kinds = generics.kinds.entry(*var).or_insert(array.kinds);
                    *kinds = *kinds | array.kinds;
                    self.bind_arg(&TyPat::Var(*var), &ExprTy::from(array.kinds.key()), generics);
                }
                self.bind_arg(elem, &element_of(arg), generics);
                // The function can write the array it's given.
                self.bind_tv(elem, arg.tv.as_ref().and_then(|x| x.elem()), generics);
            }
            TyPat::Pair(key, value) => {
                self.upper_bound(arg, pat.erased());
                let pair = arg.ty.as_pair();
                let key_ty = ExprTy::from(pair.map_or(Ty::Any, |x| x.key.clone()));
                let value_flow_ty = pair.map_or(Ty::Any, |x| x.value.clone());
                let value_ty = ExprTy::new(value_flow_ty, arg.tv.as_ref().and_then(|x| x.elem()));
                self.bind_arg(key, &key_ty, generics);
                self.bind_arg(value, &value_ty, generics);
            }
            TyPat::Fn(params, ret) => {
                self.upper_bound(arg, any_function());
                let tv = arg.tv.as_ref();
                for (i, param) in params.iter().enumerate() {
                    self.bind_tv(param, tv.and_then(|x| x.param(i)), generics);
                }
                let ret_ty = ExprTy::new(Ty::Any, tv.and_then(|x| x.ret()));
                self.bind_arg(ret, &ret_ty, generics);
            }
        }
    }

    /// Matches a declared type going into a type variable.
    fn bind_tv(&mut self, pat: &TyPat, tv: Option<TyVar>, generics: &mut Generics) {
        let Some(tv) = tv else { return };
        match pat {
            TyPat::Ty(ty) => self.lower_bound(ty.clone(), tv),
            TyPat::Var(var) => self.subtype(self.temp(generics.id, *var), tv),
            TyPat::Array(_, elem) | TyPat::Keyed(_, elem) => {
                self.lower_bound(pat.erased().without_elements(), tv.clone());
                self.bind_tv(elem, tv.elem(), generics);
            }
            TyPat::Pair(..) | TyPat::Fn(..) => (),
        }
    }

    fn instantiate_ret(&mut self, pat: &TyPat, generics: &Generics) -> ExprTy {
        match pat {
            TyPat::Ty(ty) => ExprTy::from(ty.clone()),
            TyPat::Var(var) => ExprTy::new(
                generics.types.get(var).cloned().unwrap_or(Ty::Any),
                Some(self.temp(generics.id, *var)),
            ),
            TyPat::Array(kinds, elem) => self.ret_array(*kinds, elem, generics),
            TyPat::Keyed(var, elem) => {
                let kinds = generics.kinds.get(var).copied().unwrap_or(ArrayKinds::ALL);
                self.ret_array(kinds, elem, generics)
            }
            TyPat::Pair(..) | TyPat::Fn(..) => ExprTy::from(pat.erased()),
        }
    }

    fn ret_array(&mut self, kinds: ArrayKinds, elem: &TyPat, generics: &Generics) -> ExprTy {
        let tv = self.temp(generics.id, GENERIC_RET);
        let elem_ty = self.instantiate_ret(elem, generics);
        self.sink(&elem_ty, tv.elem());
        self.new_array(kinds, elem_ty.ty, tv)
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
                expr_ty.ty.widened()
            }
        });

        let params =
            node.params.iter().map(|p| self.declared_ty(p.lookup(self.script_db).name)).collect();

        ExprTy::new(Ty::func(FunctionSignature { ret, params }), Some(tv))
    }

    fn expr_lit_arr(&mut self, node: &LitArr, id: ExprId) -> ExprTy {
        let tv = self.temp(id, 0);

        for expr in &node.exprs {
            let expr_ty = self.expr(*expr);
            // A pair is what a map is made of, and an array has none.
            if !expr_ty.ty.is_never() && expr_ty.ty.is_subset(&Ty::pair(Ty::Any, Ty::Any)) {
                let msg =
                    "A pair can't be an element of an array: a map is in braces, as in '{1::2}'";
                self.report(*expr, msg.into(), expr_ty.source);
            }
            self.sink(&expr_ty, tv.elem());
        }

        self.new_array(ArrayKinds::ARRAY, Ty::Any, tv)
    }

    fn expr_lit_map(&mut self, node: &LitMap, id: ExprId) -> ExprTy {
        let tv = self.temp(id, 0);
        let mut first = None;

        // The key of the first pair says which kind of map it is. One that
        // is still being typed is only missing its pairs so far.
        if node.kv_pairs.is_empty() && node.node.rbrack().is_some() {
            let msg = "A map literal cannot be empty, as the key type cannot be deduced";
            self.report(id, msg.into(), DeclSource::User);
        }

        for (k, v) in &node.kv_pairs {
            let key = self.expr(*k).ty;
            first.get_or_insert(key);
            let expr_ty = self.expr(*v);
            self.sink(&expr_ty, tv.elem());
        }

        let key = first.unwrap_or(Ty::Any);
        self.new_array(ArrayKinds::for_key(&key) - ArrayKinds::ARRAY, Ty::Any, tv)
    }

    fn binding(&mut self, name_ref: &NameRef) -> NameBinding {
        match name_ref.decl {
            Some(name) => NameBinding::Local(name),
            None => self.global_binding(name_ref),
        }
    }

    fn global_binding(&mut self, name_ref: &NameRef) -> NameBinding {
        if let Some(decl) = self.declared_fn(name_ref) {
            return NameBinding::Fn(decl);
        }
        match self.doc.db.globals.get(&fold_name(&name_ref.name)) {
            Some(Symbol::Local(file_id, _)) => NameBinding::Script(*file_id),
            Some(Symbol::Global(gdb_id, name)) => {
                let gdb = &self.doc.db[*gdb_id];
                match gdb.get(name) {
                    Some(_) if gdb.from_plugin => NameBinding::PluginForm,
                    Some(ty) => NameBinding::Declared(ty),
                    None => self.unknown(name_ref),
                }
            }
            None => self.unknown(name_ref),
        }
    }

    fn unknown(&mut self, name_ref: &NameRef) -> NameBinding {
        self.unknowns.insert(name_ref.name.clone());
        NameBinding::Unknown
    }

    fn binding_ty(&mut self, binding: &NameBinding, name_ref: &NameRef) -> ExprTy {
        match binding {
            NameBinding::Local(name) => {
                let entry = self.entry(&self.env, *name);
                // Narrowed values contribute their flow type, so that a guarded
                // use doesn't bound the variable everywhere.
                let tv = TyVar::new(TvRoot::Local(self.file_id, *name));
                ExprTy::new(entry.ty, (!entry.guarded).then_some(tv)).with_source(entry.source)
            }
            NameBinding::Script(file_id) => ExprTy::new(
                self.doc.db.doc(*file_id).script_ty(),
                Some(TyVar::global(&name_ref.name)),
            ),
            NameBinding::Declared(ty) => ExprTy::from(ty.clone()).with_source(DeclSource::Override),
            NameBinding::PluginForm => ExprTy::any(),
            NameBinding::Fn(decl) => ExprTy::from(decl.ty()),
            NameBinding::Unknown => ExprTy::new(Ty::Any, Some(TyVar::global(&name_ref.name))),
        }
    }

    fn name_ref(&mut self, node: &NameRef) -> ExprTy {
        let binding = self.binding(node);
        // Only `0x` makes a hex number of the digits after it. With `0X`
        // they are a name, like any digits with another letter after them.
        let is_hex = |x: &str| !x.is_empty() && x.bytes().all(|x| x.is_ascii_hexdigit());
        if matches!(binding, NameBinding::Unknown)
            && node.name.strip_prefix("0X").is_some_and(is_hex)
        {
            let msg = format!(
                "'{}' is a name, and no number: a hex number starts with '0x', in lower case",
                node.name
            );
            self.warn(node.node.syntax(), msg);
        }

        self.binding_ty(&binding, node)
    }

    fn into_result(self) -> InferResult {
        InferResult {
            inferred_types: self.inferred,
            name_types: self.declared,
            constraints: self.constraints,
            unknowns: self.unknowns,
            diagnostics: self.diagnostics,
        }
    }
}

fn declarations(doc: &Doc<'_>) -> HashMap<NameId, Ty> {
    let script_db = &doc.script_db;
    let mut declared = HashMap::new();

    if let Some(name) = doc.hir.name {
        declared.insert(name, doc.script_ty());
    }

    for node in HirNode::Script(doc.file_id).dfs(doc.db, script_db) {
        match node {
            HirNode::VarDecl(x) => {
                let var_decl = x.lookup(script_db);
                declared.insert(var_decl.name, Ty::from(var_decl.decl_type));
            }
            HirNode::Stmt(x) => {
                if let Stmt::FnDecl(x) = x.lookup(script_db)
                    && let Some(name) = x.name
                {
                    declared.insert(name, fn_decl_ty(x, script_db));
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
    /// The type variable a field hangs off. A narrowed variable still uses
    /// its own, as a guard says nothing about its fields.
    pub fn field_base(&self, lhs: ExprId, expr_ty: &ExprTy) -> Option<TyVar> {
        match lhs.lookup(&self.script_db) {
            Expr::NameRef(x) if expr_ty.tv.is_none() => Some(match x.decl {
                Some(name) => TyVar::new(TvRoot::Local(self.file_id, name)),
                None => TyVar::global(&x.name),
            }),
            _ => expr_ty.tv.clone(),
        }
    }

    pub fn script_decl(&self) -> Option<(String, Ty)> {
        let name = self.hir.name?.lookup(&self.script_db).name.as_str();
        Some((fold_name(name), self.script_ty()))
    }

    pub fn script_ty(&self) -> Ty {
        let script_db = &self.script_db;
        self.hir
            .items
            .iter()
            .find_map(|x| match x.lookup(script_db) {
                Item::FnDecl(x) => Some(fn_decl_ty(x, script_db)),
                _ => None,
            })
            .unwrap_or(Ty::form(FormType::SCPT))
    }
}

/// The parameter an argument goes to.
fn param_at(overload: &Overload, index: usize) -> Option<&decl::Param> {
    overload.params.get(index).or(overload.params.last().filter(|x| x.variadic))
}

/// Overloads by arity and overlapping flow types, falling back to the closest.
fn fitting_overloads<'a>(decl: &'a FnDecl, args: &[ExprTy]) -> Vec<&'a Overload> {
    let arity = |x: &&Overload| {
        let required = x.params.iter().filter(|x| !x.optional).count();
        let variadic = x.params.last().is_some_and(|x| x.variadic);
        required <= args.len() && (variadic || args.len() <= x.params.len())
    };

    let by_arity = decl.overloads.iter().filter(arity).collect::<Vec<_>>();
    let mut rest = args.iter().map(|x| x.ty.clone()).collect::<Vec<_>>();
    let mut by_overlap = vec![];
    for overload in by_arity.iter().copied() {
        let params = (0..rest.len()).filter_map(|i| param_at(overload, i));
        let params = params.map(|x| x.ty.erased()).collect::<Vec<_>>();
        if !rest.iter().zip(&params).all(|(arg, param)| arg.overlaps(param)) {
            continue;
        }
        by_overlap.push(overload);

        // What's left of one argument is only known while the others are all
        // taken, as otherwise the overload doesn't take every combination.
        let partly_taken = |i: &usize| !rest[*i].is_subset(&params[*i]);
        match (0..params.len()).filter(partly_taken).collect::<Vec<_>>().as_slice() {
            [] => break,
            [i] => rest[*i] = rest[*i].diff(&params[*i]),
            _ => (),
        }
    }
    if !by_overlap.is_empty() {
        by_overlap
    } else if !by_arity.is_empty() {
        by_arity
    } else {
        decl.overloads.iter().take(1).collect()
    }
}

fn array_or_string() -> Ty {
    Ty::any_array().union(&Ty::string())
}

fn element_of(expr_ty: &ExprTy) -> ExprTy {
    let ty = match &expr_ty.ty {
        Ty::Any => Ty::Any,
        ty => {
            let elem = ty.as_array().map(|x| x.elem.clone()).unwrap_or(Ty::never());
            let string = ty.widened().intersect(&Ty::string());
            let forms = Ty::forms(ty.form_set());

            let refs = if forms.is_never() { forms } else { Ty::forms(form_sets::REFERENCE) };
            elem.union(&string).union(&refs)
        }
    };

    ExprTy::new(ty, expr_ty.tv.as_ref().and_then(|x| x.elem())).with_source(expr_ty.source)
}

fn key_of(ty: &Ty) -> Ty {
    ty.as_array().map(|x| x.kinds.key()).unwrap_or(Ty::Any)
}

/// What can subscript a value. A key of the wrong type is an error at runtime,
/// and strings only take numbers.
fn subscript_key(ty: &Ty) -> Ty {
    let mut key = ty.as_array().map_or(Ty::never(), |x| x.kinds.key());
    if ty.overlaps(&Ty::string()) {
        key = key.union(&Ty::number());
    }
    if ty.is_any() || key.is_never() { Ty::number().union(&Ty::string()) } else { key }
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

fn numeric() -> Ty {
    Ty::number().union(&Ty::bool_())
}

/// Whether NVSE has an equality rule for the operands.
fn equality_is_valid(lhs: &Ty, rhs: &Ty) -> bool {
    let both = |ty: &Ty| lhs.overlaps(ty) && rhs.overlaps(ty);
    lhs.is_never()
        || rhs.is_never()
        || both(&numeric())
        || both(&Ty::string())
        || both(&Ty::ref_())
        || both(&Ty::any_array())
        || (lhs.overlaps(&Ty::ref_()) && rhs.overlaps(&numeric()))
}

/// Whether NVSE has a comparison rule for the operands.
fn comparison_is_valid(lhs: &Ty, rhs: &Ty) -> bool {
    let both = |ty: &Ty| lhs.overlaps(ty) && rhs.overlaps(ty);
    lhs.is_never() || rhs.is_never() || both(&numeric()) || both(&Ty::string())
}

/// The operands `+` accepts alongside a value of this type.
fn plus_operand(ty: &Ty) -> Ty {
    let number_or_string = Ty::number().union(&Ty::string());
    let ty = ty.widened();
    let ty = if ty.overlaps(&Ty::bool_()) { ty.union(&Ty::number()) } else { ty };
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
    diagnostics: Vec<TypeDiagnostic>,
}

/// A value that can't reach where it's used, or anything else that the
/// compiler has against a script that parses.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TypeDiagnostic {
    pub msg: String,
    pub offset: u32,
    pub len: u32,
    /// The least trusted declaration behind the error.
    pub source: DeclSource,
    /// The script might still compile, or does where the server can't know
    /// it. It is a warning then, whatever it rests on.
    pub is_warning: bool,
}

impl InferResult {
    pub fn apply(self, db: &mut Database, file_id: FileId) {
        let file_data = &mut db[file_id];
        file_data.types = self.inferred_types;
        file_data.name_types = self.name_types;
        file_data.constraints = self.constraints;
        file_data.type_diagnostics = self.diagnostics;
        db.set_file_unknowns(file_id, self.unknowns);
    }
}

#[cfg(test)]
mod test {
    use std::{fs, path::Path};

    use tower_lsp_server::gen_lsp_types::{DiagnosticSeverity, Message, TextDocumentItem, Uri};

    use super::*;
    use crate::hir::{
        constraint::TvProj,
        printer::{Print, Printer},
    };

    fn add_doc(db: &mut Database, name: &str, text: &str) -> FileId {
        db.add_doc(TextDocumentItem {
            uri: Uri::parse(&format!("file://{name}")).unwrap(),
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
    fn block_params_are_forms_where_a_block_takes_one() {
        let is_form = |text: &str| {
            constraints(text).contains(&Constraint::Upper(TyVar::global("foo"), Ty::ref_()))
        };
        assert!(is_form("name a; OnActivate::foo {}"));
        assert!(is_form("name a; onpackagestart::Foo {}"));
        // A name is no number, so it has no place there to say anything of.
        assert!(!is_form("name a; MenuMode::foo {}"));
        assert!(!is_form("name a; GameMode::foo {}"));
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
        probes_db(&mut Database::new(), text)
    }

    fn probes_db(db: &mut Database, text: &str) -> Vec<(Ty, bool)> {
        let file_id = add_doc(db, "test", text);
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
    fn ternaries_without_a_true_branch_evaluate_to_their_condition() {
        let probes =
            probes(&body("ref f = fn () -> 1; string s; probe(f ?: s); probe(f ? s : s);"));
        assert_eq!(probes[0].0, lambda().union(&Ty::string()));
        assert_eq!(probes[1].0, Ty::string());
    }

    #[test]
    fn loops_iterate_until_stable() {
        let probes =
            probes(&body("ref x = fn () -> 1; while (c) { probe(x); x = GetFoo(); } probe(x);"));
        assert_eq!(probes[0].0, Ty::ref_());
        assert_eq!(probes[1].0, Ty::ref_());
    }

    #[test]
    fn loops_in_loops_iterate_until_stable() {
        let probes = probes(&body(
            "ref x = fn () -> 1; while (c) { probe(x); while (c) { probe(x); x = GetFoo(); } } \
             probe(x);",
        ));
        assert_eq!(probes[0].0, Ty::ref_());
        assert_eq!(probes[1].0, Ty::ref_());
        assert_eq!(probes[2].0, Ty::ref_());
    }

    #[test]
    fn loops_iterate_until_stable_however_deep_in_loops() {
        let (open, close) = ("while (c) {".repeat(30), "}".repeat(30));
        let probes = probes(&body(&format!("ref x = fn () -> 1; {open} probe(x); {close}")));
        assert_eq!(probes[0].0, lambda());
    }

    /// Loops in loops that take twice the passes with each one: a counter is
    /// a literal the first time around, so every loop starts the ones inside
    /// it twice with something else.
    fn counters(n: usize) -> (String, String) {
        ("for (int i = 0; i < 3; i++) {".repeat(n), "}".repeat(n))
    }

    #[test]
    fn loops_out_of_budget_start_from_the_declared_types() {
        let nested = |n: usize, stmts: &str| {
            let (open, close) = counters(n);
            body(&format!("ref x = fn () -> 1; string s = \"a\"; {open} {stmts} {close}"))
        };

        assert_eq!(probes(&nested(4, "probe(x);"))[0].0, lambda());
        assert_eq!(probes(&nested(30, "probe(x);"))[0].0, Ty::ref_());

        // The declared types are right as well, and say less.
        for n in [1, 30] {
            assert_eq!(diagnostics(&nested(n, "int j = x(); s = s + \"b\";")), []);
            assert_eq!(diagnostics(&nested(n, "int j = s;")).len(), 1);
        }
    }

    #[test]
    fn loops_out_of_budget_leave_the_loops_before_them_alone() {
        let (open, close) = counters(30);
        let probes = probes(&body(&format!(
            "ref x = fn () -> 1; while (c) {{ probe(x); }} {open} {close} x = fn () -> 1; while \
             (c) {{ probe(x); }} x = fn () -> 1; probe(x);"
        )));
        assert_eq!(probes[0].0, lambda());
        // The budget is the file's, so the loops after them have none.
        assert_eq!(probes[1].0, Ty::ref_());
        assert_eq!(probes[2].0, lambda());
    }

    #[test]
    fn passes_out_of_budget_leave_the_function_around_them_alone() {
        // Nearly all that a pass walks is the returned value, so that is what
        // the budget runs out in, wherever the loops start.
        let (open, close) = counters(15);
        let value = format!("{}s{}", "(".repeat(150), ")".repeat(150));
        let ret = Ty::string().union(&Ty::void());

        for padding in 0..5 {
            let padding = "c; ".repeat(padding);
            let probes = probes(&body(&format!(
                "ref f = fn () {{ string s = \"a\"; {padding} {open} return {value}; {close} }}; \
                 probe(f);"
            )));
            let sig = FunctionSignature { ret: ret.clone(), params: vec![] };
            assert_eq!(probes[0].0, Ty::func(sig));
        }
    }

    #[test]
    fn loops_in_loops_dont_multiply_the_work() {
        // Whatever is between them: these would take 2^30 passes.
        let (open, close) = counters(15);
        for inner in [
            format!("{open} probe(i); {close}"),
            format!("ref f = fn () {{ {open} probe(i); {close} }};"),
            format!("fn g() {{ {open} probe(i); {close} }}"),
        ] {
            assert_eq!(probes(&body(&format!("{open} {inner} {close}")))[0].0, Ty::number());
        }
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
        for stmts in ["while (c) { x = 1; }", "while (c) { for (;;) { while (c) { x = 1; } } }"] {
            let once = constraints(&body(stmts));
            let lowers = once
                .iter()
                .filter(|x| matches!(x, Constraint::Lower(ty, _) if *ty == Ty::number()));
            assert_eq!(lowers.count(), 1, "{stmts}");
        }
    }

    #[test]
    fn bodies_start_from_the_declared_type() {
        let probes =
            probes("name a; ref v; GameMode { v = fn () -> 1; probe(v); } MenuMode { probe(v); }");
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

    fn fn_probes(text: &str) -> Vec<(Ty, bool)> {
        let mut db = Database::new();
        db.load_functions();
        probes_db(&mut db, text)
    }

    #[test]
    fn guards_intersect_and_subtract() {
        let probes =
            fn_probes(&body("ref x; if (x.IsActor()) { probe(x); } else { probe(x); } probe(x);"));
        assert_eq!(probes[0].0, Ty::forms(form_sets::ACTOR));
        assert_eq!(probes[1].0, Ty::ref_().diff(&Ty::forms(form_sets::ACTOR)));
        assert_eq!(probes[2].0, Ty::ref_());
    }

    #[test]
    fn narrowed_values_contribute_their_flow_type_only() {
        let probes = fn_probes(&body("ref x; if (x.IsActor()) { probe(x); } probe(x);"));
        assert!(!probes[0].1);
        assert!(probes[1].1);
    }

    #[test]
    fn fields_of_a_narrowed_variable_stay_its_own() {
        let mut db = Database::new();
        db.load_functions();
        let text = body("ref q; if (IsReference(q)) { q.count = 1; }");
        let file_id = add_doc(&mut db, "test", &text);
        for _ in db.analyze_workspace() {}

        let count = [TvProj::Field("count".into())];
        let fields = db[file_id].constraints.iter().filter_map(|x| match x {
            Constraint::Lower(_, tv) if tv.path == count => Some(&tv.root),
            _ => None,
        });
        assert!(matches!(fields.collect_vec().as_slice(), [TvRoot::Local(..)]));
    }

    #[test]
    fn guards_combine() {
        let probes = fn_probes(&body(
            "ref x; if (!x.IsActor()) { return; } probe(x); ref y; if (IsReference(y) && \
             y.IsActor()) { probe(y); } ref z; z.IsActor() && probe(z);",
        ));
        assert_eq!(probes[0].0, Ty::forms(form_sets::ACTOR));
        assert_eq!(probes[1].0, Ty::forms(form_sets::ACTOR));
        assert_eq!(probes[2].0, Ty::forms(form_sets::ACTOR));
    }

    #[test]
    fn get_type_narrows_to_the_base_and_its_references() {
        let probes = fn_probes(&body(
            "ref x; if (GetType(x) == 40) { probe(x); } else { probe(x); } if (x.GetType() == 42) \
             { probe(x); }",
        ));
        let weapon = Ty::form(FormType::WEAP).union(&Ty::form(FormType::REFR));
        assert_eq!(probes[0].0, weapon);
        assert_eq!(probes[1].0, Ty::ref_().diff(&Ty::form(FormType::WEAP)));
        assert_eq!(probes[2].0, Ty::form(FormType::ACHR));
    }

    #[test]
    fn get_type_inequality_inverts() {
        let probes = fn_probes(&body("ref x; if (GetObjectType(x) != 40) { return; } probe(x);"));
        assert_eq!(probes[0].0, Ty::form(FormType::WEAP).union(&Ty::form(FormType::REFR)));
    }

    #[test]
    fn names_resolve_case_insensitively_and_by_alias() {
        let probes = fn_probes(&body("ref x = call(fn () -> 1); probe(CALL(fn () -> 1));"));
        assert_eq!(probes[0].0, Ty::number());
        assert!(!constraints(&body("gbo();")).is_empty());
        let mut db = Database::new();
        db.load_functions();
        let file_id = add_doc(&mut db, "test", &body("x = gbo(); y = getbaseobject();"));
        for _ in db.analyze_workspace() {}
        assert!(db[file_id].unknowns.iter().all(|x| x == "x" || x == "y"));
    }

    #[test]
    fn call_returns_what_the_callee_returns() {
        let probes = fn_probes(&body(
            "ref f = fn (int n) -> \"\"; probe(Call(f, 5)); ref g; probe(Call(g));",
        ));
        assert_eq!(probes[0].0, Ty::string());
        assert_eq!(probes[1].0, Ty::Any);
    }

    #[test]
    fn default_returns_can_be_numbers_or_refs() {
        let probes = fn_probes(&body("probe(GetActorValue(\"Strength\"));"));
        assert_eq!(probes[0].0, Ty::number().union(&Ty::ref_()));
    }

    #[test]
    fn overrides_replace_bundled_return_types() {
        let probes = fn_probes(&body("probe(GetEquippedWeaponRef());"));
        assert_eq!(probes[0].0, Ty::forms(form_sets::REFERENCE));
    }

    #[test]
    fn overloads_pick_by_arity_and_overlap() {
        let mut db = Database::new();
        let gdb = db.add_globals_db("test");
        db.add_test_fn(gdb, FnDecl {
            name: "Foo".into(),
            overloads: vec![
                overload(vec![Ty::number()], Ty::number()),
                overload(vec![Ty::string()], Ty::string()),
                overload(vec![Ty::Any, Ty::Any], Ty::ref_()),
            ],
            source: decl::DeclSource::Override,
            receiver: None,
            callee: None,
            guard: None,
        });
        let probes = probes_db(
            &mut db,
            &body("probe(Foo(1)); probe(Foo(\"\")); probe(Foo(1, 2)); probe(Foo(y));"),
        );
        assert_eq!(probes[0].0, Ty::number());
        assert_eq!(probes[1].0, Ty::string());
        assert_eq!(probes[2].0, Ty::ref_());
        assert_eq!(probes[3].0, Ty::number().union(&Ty::string()));
    }

    fn overload(params: Vec<Ty>, ret: Ty) -> Overload {
        Overload {
            params: params
                .into_iter()
                .map(|x| decl::Param { ty: TyPat::Ty(x), optional: false, variadic: false })
                .collect(),
            ret: TyPat::Ty(ret),
        }
    }

    fn diagnostics(text: &str) -> Vec<(String, DeclSource)> {
        let mut db = Database::new();
        db.load_functions();
        let file_id = add_doc(&mut db, "test", text);
        for _ in db.analyze_workspace() {}
        db[file_id].type_diagnostics.iter().map(|x| (x.msg.clone(), x.source)).collect()
    }

    fn errors(stmts: &str) -> Vec<(String, DeclSource)> {
        diagnostics(&body(stmts))
    }

    /// What the client is told of the statements of a function, with the
    /// severity of each.
    fn published(db: &mut Database, text: &str) -> Vec<(DiagnosticSeverity, String)> {
        let file_id = add_doc(db, "test", text);
        for _ in db.analyze_workspace() {}
        let doc = db.doc(file_id);
        doc.diagnostics()
            .map(|x| {
                let Message::String(msg) = x.message else { panic!("{:?}", x.message) };
                (x.severity.unwrap(), msg)
            })
            .collect()
    }

    fn warnings(text: &str) -> Vec<String> {
        let mut db = Database::new();
        db.load_functions();
        let is_warning = |x: &(DiagnosticSeverity, String)| {
            assert_eq!(x.0, DiagnosticSeverity::Warning, "{}", x.1);
        };
        published(&mut db, text).into_iter().inspect(is_warning).map(|x| x.1).collect()
    }

    const NO_NUMBER: &str = "A 'for ... in' without brackets takes an 'array', a 'string' or a \
                             'ref' variable, and no number";

    #[test]
    fn a_loop_variable_without_brackets_is_no_number() {
        let errors = errors("for (int v in t) {} for (double v in t) {} for (bool v in t) {}");
        assert_eq!(errors.len(), 3);
        assert!(errors.iter().all(|x| x.0.starts_with(NO_NUMBER) && x.1 == DeclSource::User));
        assert!(
            errors[1]
                .0
                .ends_with("'for ([double v] in ...)' is the loop over the values of an array")
        );
        // Whatever the loop goes over.
        let stmts =
            "array t; string s; for (float v in t) {} for (int v in s) {} for (int v in 5) {}";
        assert_eq!(
            super::test::errors(stmts).iter().filter(|x| x.0.starts_with(NO_NUMBER)).count(),
            3
        );

        assert_eq!(super::test::errors("for ([int v] in t) {} for ([int k, float v] in t) {}"), []);
    }

    #[test]
    fn a_loop_variable_without_brackets_goes_over_its_own_type() {
        let decls = "array t; string s; ref rf;";
        let errors = |stmts: &str| errors(&format!("{decls} {stmts}"));

        let stmts = "for (array i in t) {} for (string c in s) {} for (ref i in rf) {}";
        assert_eq!(errors(stmts), []);
        // An element of an array is whatever is in the array, and so is a
        // name that nothing declares.
        let stmts = "for (array i in t[0]) {} for (string c in t[0]) {} for (ref i in t[0]) {}";
        assert_eq!(errors(stmts), []);
        assert_eq!(errors("for (array i in u) {} for (string c in v) {} for (ref i in w) {}"), []);

        let msg = |from: &str, to: &str| {
            (format!("Cannot convert from {from} to {to}"), DeclSource::User)
        };
        assert_eq!(errors("for (string c in t) {}"), [msg("array", "string")]);
        assert_eq!(errors("for (ref i in t) {}"), [msg("array", "ref")]);
        assert_eq!(errors("for (array i in s) {}"), [msg("string", "array")]);
        assert_eq!(errors("for (ref i in s) {}"), [msg("string", "ref")]);
        assert_eq!(errors("for (array i in rf) {}"), [msg("ref", "array")]);
        assert_eq!(errors("for (string c in rf) {}"), [msg("ref", "string")]);
        // What a command returns is as its declaration has it.
        assert_eq!(errors("for (array i in GetSelf()) {}")[0].1, DeclSource::Bundled);
    }

    #[test]
    fn a_loop_variable_without_brackets_bounds_what_it_goes_over() {
        let constraints = constraints(&body("for (string c in u) {} for (array i in v) {}"));
        assert!(constraints.contains(&Constraint::Upper(TyVar::global("u"), Ty::string())));
        assert!(constraints.contains(&Constraint::Upper(TyVar::global("v"), Ty::any_array())));
    }

    #[test]
    fn an_array_has_no_pairs() {
        let msg = "A pair can't be an element of an array: a map is in braces, as in '{1::2}'";
        // How many of them an array has, with no other error.
        let pairs = |stmts: &str| {
            let errors = errors(stmts);
            assert!(errors.iter().all(|x| x.0 == msg && x.1 == DeclSource::User), "{errors:?}");
            errors.len()
        };
        assert_eq!(pairs("array t = [1::2, 3::4];"), 2);
        assert_eq!(pairs("array t = [1, (\"k\"::2)];"), 1);
        assert_eq!(pairs("array t = [c ? 1::2 : 3::4];"), 1);
        assert_eq!(pairs("array t = [[1::2]];"), 1);

        assert_eq!(pairs("array t = [1, 2]; array m = {1::2, 3::4}; ar_Map(1::2);"), 0);
        // A value that might be something else is no error.
        assert_eq!(pairs("array t = [c ? 1::2 : 3, u];"), 0);
    }

    const NO_MEMBERS: &str = "Member access not valid here: the left side of '.' must be the name \
                              of a form or of a persistent reference";

    #[test]
    fn only_the_name_of_a_form_has_members() {
        let msg = |x: &str| (format!("{NO_MEMBERS}{x}"), DeclSource::User);
        assert_eq!(errors("ref rf; int i = rf.x;"), [msg(", and 'rf' is a variable")]);
        assert_eq!(errors("int i = GetSelf().x;"), [msg("")]);
        assert_eq!(errors("int i = (q).x; q.a.b = 1;"), [msg(""), msg("")]);
        // A variable of the script and a parameter are variables.
        let variable = [msg(", and 'rf' is a variable")];
        assert_eq!(diagnostics("name a; ref rf; GameMode { int i = rf.x; }"), variable);
        assert_eq!(diagnostics("name a; fn (ref rf) { int i = rf.x; }"), variable);
        assert_eq!(errors("ref f = fn (ref rf) -> rf.x;"), variable);
        // And what is no form is not said twice.
        assert_eq!(errors("int n; int i = n.x;"), [msg(", and 'n' is a variable")]);

        // A name that nothing declares is the name of a form.
        assert_eq!(errors("int i = q.x; q.x = 1; \"${q.x}\";"), []);
        // A call is on a reference, whatever holds it.
        assert_eq!(errors("ref rf; rf.Kill(); GetSelf().Kill(); (rf).Kill();"), []);
    }

    #[test]
    fn a_command_after_a_dot_is_called() {
        let msg = |x: &str| {
            format!("'{x}' is a command from Base game, and a call takes parentheses: '{x}()'")
        };
        let said = warnings(&body("int i = q.IsInCombat; q.Kill;"));
        assert_eq!(said, [msg("IsInCombat"), msg("Kill")]);
        // By its alias, too, and in any case.
        assert_eq!(warnings(&body("int i = q.GetAV + q.getav;")), [msg("GetAV"), msg("getav")]);
        // And from wherever every load order has it.
        let xnvse = "'TypeOf' is a command from NVSE, and a call takes parentheses: 'TypeOf()'";
        assert_eq!(warnings(&body("int i = q.TypeOf;")), [xnvse]);

        // A variable has no members, so that it can't be anything else.
        let error = [(msg("IsInCombat"), DeclSource::User)];
        assert_eq!(errors("ref rf; int i = rf.IsInCombat;"), error);
        assert_eq!(errors("int i = GetSelf().IsInCombat;"), error);

        // A script might have a variable with the name of a command of a
        // plugin that its author doesn't have.
        assert_eq!(warnings(&body("int i = q.GetArrayValue; int j = q.NoCommand;")), [""; 0]);
        assert_eq!(
            errors("ref rf; int i = rf.GetArrayValue;")[0].0,
            format!("{NO_MEMBERS}, and 'rf' is a variable")
        );
    }

    #[test]
    fn a_variable_has_no_name_of_a_command() {
        let msg = |x: &str, from: &str| {
            let conflict = "conflicts with a command with the same name";
            (format!("Variable name '{x}' {conflict}, from {from}"), DeclSource::User)
        };
        assert_eq!(errors("int MenuMode = 1;"), [msg("MenuMode", "Base game")]);
        let both = errors("int menumode; ref Floor;");
        assert_eq!(both, [msg("menumode", "Base game"), msg("Floor", "NVSE")]);
        // An override of a command is the command, from where it was.
        assert_eq!(errors("string TypeOf;"), [msg("TypeOf", "NVSE")]);

        let alias = |x: &str, from: &str, of: &str| {
            (format!("{}: it is another name of '{of}'", msg(x, from).0), DeclSource::User)
        };
        let both = errors("ref r; int GetAV;");
        assert_eq!(both, [
            alias("r", "NVSE", "Rand"),
            alias("GetAV", "Base game", "GetActorValue")
        ]);

        assert_eq!(errors("int MenuModes; int GetSelf2; int rf;"), []);
        // A name that a plugin had for a command that does nothing, and has
        // no more.
        assert_eq!(errors("int EmptyCommand;"), []);
    }

    #[test]
    fn whatever_declares_a_variable_declares_its_name() {
        let conflicts = |text: &str| {
            let names = diagnostics(text).into_iter().map(|x| {
                assert!(x.0.contains(" conflicts with a command with the same name"), "{}", x.0);
                x.0.split('\'').nth(1).unwrap().to_string()
            });
            names.collect::<Vec<_>>().join(" ")
        };

        assert_eq!(conflicts("name a; int GetSelf; GameMode { ref Enable; }"), "GetSelf Enable");
        assert_eq!(conflicts("name a; fn (int GetSelf, ref Enable) {}"), "GetSelf Enable");
        assert_eq!(conflicts(&body("ref f = fn (int GetSelf) -> 1;")), "GetSelf");
        assert_eq!(conflicts(&body("for (int GetSelf = 0; c;) {}")), "GetSelf");
        assert_eq!(conflicts(&body("for ([int GetSelf, ref Enable] in t) {}")), "GetSelf Enable");
        assert_eq!(conflicts(&body("for (array GetSelf in t) {}")), "GetSelf");
        // A function that a statement declares is a variable.
        assert_eq!(conflicts(&body("fn GetSelf() {};")), "GetSelf");
        // A loop that is gone over more than once says it once.
        assert_eq!(conflicts(&body("while (c) { while (c) { int GetSelf; } }")), "GetSelf");

        // The matched value of an arm has another name in what NVSE compiles.
        assert_eq!(conflicts(&body("match (x) { GetSelf: GetSelf > 1 -> {} }")), "");
        // A script has the name that it has.
        assert_eq!(conflicts("name GetSelf; fn () {}"), "");
        // And still declares no variable with it.
        assert_eq!(conflicts("name GetSelf; fn () { int GetSelf; }"), "GetSelf");
    }

    #[test]
    fn the_name_of_a_command_of_a_plugin_is_a_warning() {
        let msg = |x: &str, rest: &str| {
            format!(
                "Variable name '{x}' conflicts with a command with the same name, from JIP LN \
                 NVSE: {rest}the script doesn't compile where that plugin is loaded"
            )
        };
        assert_eq!(warnings(&body("int GetArrayValue;")), [msg("GetArrayValue", "")]);
        let alias = "it is another name of 'GetLeftStickX', and ";
        assert_eq!(warnings(&body("int GetLSX;")), [msg("GetLSX", alias)]);
        // The command that JIP has for an opcode without one, which is one
        // that a variable is easily named like.
        assert_eq!(warnings(&body("int none;")), [msg("none", "")]);
        // Where a value has a name of its own, it is no command.
        assert_eq!(warnings(&body("ref rf; rf.SetCriticalStage(None); x = NONE();")), [""; 0]);
    }

    #[test]
    fn in_takes_an_array_or_a_list() {
        let decls = "array t; string s; int i;";
        let errors = |stmts: &str| errors(&format!("{decls} {stmts}"));

        assert_eq!(
            errors("if (i in t) {} if (i not in t) {} if (s in u) {} if (i in ([1])) {}"),
            []
        );
        assert_eq!(errors("if (i in [1, 2] && i not in [3]) {} if ((i in t) && (i in t)) {}"), []);
        assert_eq!(errors("int j = (i in t) ? 1 : 2; if (i in (c ? t : u)) {}"), []);

        let msg = |from: &str| (format!("Cannot convert from {from} to array"), DeclSource::User);
        assert_eq!(errors("if (i in s) {}"), [msg("string")]);
        assert_eq!(errors("if (i in 5) {}"), [msg("5")]);
        assert_eq!(errors("if (i not in GetSelf()) {}")[0].1, DeclSource::Bundled);
    }

    #[test]
    fn in_takes_all_that_follows_it() {
        let rest = ": the right side of an 'in' is all that follows it, unless the 'in' and its \
                    operands are in parentheses";
        let msg =
            |from: &str| (format!("Cannot convert from {from} to array{rest}"), DeclSource::User);
        let errors = |stmts: &str| errors(&format!("array t; int i; {stmts}"));

        assert_eq!(errors("if (i in t && i in t) {}"), [msg("bool")]);
        assert_eq!(errors("if (i not in t || i) {}"), [msg("bool")]);
        // The `t ? 1 : 2` that it takes has an array for a condition, too.
        assert_eq!(errors("int j = i in t ? 1 : 2;")[1..], [msg("1 | 2")]);
    }

    #[test]
    fn the_values_of_an_in_list_compare_with_its_left_side() {
        assert_eq!(errors("int i; string s; if (i in [1, i, u]) {} if (s in [\"a\", s]) {}"), []);

        let msg =
            |a: &str, b: &str| (format!("Invalid operand types {a} and {b}"), DeclSource::User);
        assert_eq!(errors("int i; if (i in [1, \"a\"]) {}"), [msg("number", "\"a\"")]);
        assert_eq!(errors("string s; if (s in [1, 2]) {}"), [
            msg("string", "1"),
            msg("string", "2")
        ]);
        assert_eq!(errors("int i; if (i in [1::2]) {}"), [msg("number", "pair<number, number>")]);

        // A name that nothing declares is what it is compared with.
        let constraints = constraints(&body("if (u in [\"a\"]) {}"));
        assert!(constraints.contains(&Constraint::Upper(TyVar::global("u"), Ty::string())));
    }

    #[test]
    fn in_is_a_condition() {
        let probes = probes(&body("array t; probe(1 in t); probe(1 not in [1, 2]);"));
        assert_eq!(probes[0].0, Ty::bool_());
        assert_eq!(probes[1].0, Ty::bool_());
    }

    #[test]
    fn the_parameter_of_a_block_is_no_variable_and_no_command() {
        let msg = |name: &str, what: &str| {
            format!(
                "'{name}' is {what}, and the parameter of a block is the name of a form: xNVSE's \
                 compiler crashes when no form has the name"
            )
        };
        let variable = warnings("name a; ref myVar; OnActivate::myVar {}");
        assert_eq!(variable, [msg("myVar", "a variable of the script")]);
        let command = warnings("name a; OnActivate::GetSelf {} OnHit::flr {}");
        let commands = [("GetSelf", "Base game"), ("flr", "NVSE")];
        assert_eq!(command, commands.map(|x| msg(x.0, &format!("a command from {}", x.1))));

        // A name that nothing is known of might be the name of a form.
        assert_eq!(warnings("name a; OnActivate::Foo {} OnActivate {}"), [""; 0]);
        // A variable of a block is no variable of the script.
        assert_eq!(warnings("name a; OnActivate::Foo { ref Foo; }"), [""; 0]);
    }

    #[test]
    fn the_parameter_of_a_block_is_a_form_that_has_its_name() {
        let mut db = Database::new();
        db.load_json();
        // A script is a form.
        add_doc(&mut db, "lib", "name lib; fn () {}");

        // Each of the names is one of a form, whatever else has it: the
        // player, a quest, an idle with the name of a command, and a script.
        for name in ["Player", "VNPCFollowers", "StartCannibal", "startcannibal", "lib"] {
            let text = format!("name a; ref {name}; OnActivate::{name} {{}}");
            let said = published(&mut db, &text);
            assert!(!said.iter().any(|x| x.1.contains("the parameter of a block")), "{said:?}");
        }
        let said = published(&mut db, "name a; OnActivate::GetSelf {}");
        assert_eq!(said.len(), 1, "{said:?}");
    }

    #[test]
    fn a_hex_number_has_its_prefix_in_lower_case() {
        let msg = "'0X1F' is a name, and no number: a hex number starts with '0x', in lower case";
        assert_eq!(warnings(&body("int i = 0X1F;")), [msg]);
        assert_eq!(warnings(&body("while (c) { while (c) { i = 0X1F; } }")), [msg]);
        // A number, and a name that is no number in either case.
        assert_eq!(warnings(&body("int i = 0x1F + 0X1G + 0X;")), [""; 0]);
    }

    #[test]
    fn a_script_is_not_called_on_a_reference() {
        let script = |call: &str| format!("name lib; fn (int x) {{ ref rf; {call} }}");
        assert_eq!(diagnostics(&script("lib(\"s\");")).len(), 1);
        // Only a command is, so the parameters of the script say nothing of
        // the call.
        assert_eq!(diagnostics(&script("rf.lib(\"s\");")), []);
    }

    #[test]
    fn inference_never_causes_an_error() {
        assert_eq!(errors("foo = 1; string s = foo; int i = foo; ref rf = foo;"), []);
    }

    #[test]
    fn number_into_a_ref_variable_is_valid() {
        assert_eq!(errors("ref a = 0; ref b = 5; int i; ref c = i; c = 1; ref d = true;"), []);
    }

    #[test]
    fn refs_do_not_coerce_to_number() {
        assert_eq!(errors("ref rf; int i = rf;")[0].0, "Cannot convert from ref to number");
    }

    #[test]
    fn numbers_do_not_fit_form_params() {
        assert_eq!(errors("ref x; IsReference(x); IsFormValid(x);"), []);
        assert_eq!(errors("IsReference(0);").len(), 1);
    }

    #[test]
    fn bools_and_numbers_convert() {
        assert_eq!(errors("int a = true; ref rf; int b = IsReference(rf); Assert(1);"), []);
    }

    #[test]
    fn overlapping_sets_are_not_errors() {
        assert_eq!(errors("ref rf = GetSelf(); rf.IsInCombat(); ref x = GetActorValue(1);"), []);
        assert_eq!(errors("int n = GetActorValue(1); string s = $GetActorValue(1);"), []);
    }

    #[test]
    fn disjoint_forms_are_errors() {
        let errors = errors("ref rf; if (IsBaseForm(rf)) { rf.GetDead(); }");
        assert_eq!(errors[0].1, DeclSource::Bundled);
    }

    #[test]
    fn guards_prevent_errors_on_narrowed_forms() {
        assert_eq!(errors("ref rf; if (rf.IsActor()) { rf.Kill(); }"), []);
        assert_eq!(errors("ref rf; if (GetType(rf) == 42) { rf.Kill(); }"), []);
    }

    #[test]
    fn conditions_and_bool_params_accept_any_value() {
        assert_eq!(
            errors(
                "array a; string s; ref rf; if (a) {} if (s) {} else if (\"x\") {} Assert(a); \
                 Assert(s); Assert(rf); match (rf) { n: s -> {} }"
            ),
            []
        );
    }

    #[test]
    fn a_loop_and_a_ternary_compare_their_condition() {
        let msg = |of: &str, what: &str| {
            let rest = "unlike the one of an 'if', it takes a number or a form";
            (format!("The condition of {of} can't be {what}: {rest}"), DeclSource::User)
        };
        let decls = "array t; string s; ref rf; int i; double d;";
        let errors = |stmts: &str| errors(&format!("{decls} {stmts}"));

        assert_eq!(errors("while (s) {}"), [msg("a 'while'", "a string")]);
        assert_eq!(errors("while (t) {}"), [msg("a 'while'", "an array")]);
        assert_eq!(errors("for (int j = 0; s; j += 1) {}"), [msg("a 'for'", "a string")]);
        assert_eq!(errors("for (; t;) {}"), [msg("a 'for'", "an array")]);
        assert_eq!(errors("i = s ? 1 : 2;"), [msg("a '?:'", "a string")]);
        assert_eq!(errors("t = t ?: t;"), [msg("a '?:'", "an array")]);

        let stmts = "while (i) {} while (d) {} while (rf) {} while (true) {} while (null) {} for \
                     (; rf;) {} for (;;) {} i = rf ? 1 : 2; i = i ?: 2;";
        assert_eq!(errors(stmts), []);
        // What is made of a string or an array is neither.
        let stmts = "while (!s) {} while (s != \"\") {} while (i in t) {} i = t == t ? 1 : 2;";
        assert_eq!(errors(stmts), []);
    }

    #[test]
    fn a_condition_is_what_the_compiler_takes_it_for() {
        let is_string = |stmts: &str| {
            let errors = errors(&format!("array t; string s; int i; {stmts}"));
            let string = errors.iter().filter(|x| x.0.ends_with("a number or a form"));
            string.inspect(|x| assert!(x.0.contains("can't be a string"), "{}", x.0)).count() == 1
        };
        assert!(is_string("while (\"a\") {}"));
        assert!(is_string("while (\"a${i}\") {}"));
        assert!(is_string("while ((s)) {}"));
        assert!(is_string("while ($i) {}"));
        // A `?:` is what its first branch is.
        assert!(is_string("while (i ? s : \"b\") {}"));
        assert!(!is_string("while (i ? 1 : s) {}"));

        let is_array = |stmts: &str| {
            let errors = errors(&format!("array t; int i; {stmts}"));
            errors.iter().filter(|x| x.0.contains("can't be an array")).count() == 1
        };
        assert!(is_array("while ([1]) {}"));
        assert!(is_array("while ({\"a\"::1}) {}"));
        // A slice of an array is an array, and an element of it is anything.
        assert!(is_array("while (t[0:1]) {}"));
        assert!(!is_array("while (t[0]) {}"));
        assert!(!is_array("while (t[0][1:2]) {}"));
        assert!(!is_array("while (*t) {}"));
        // A string has strings for characters.
        assert!(is_string("while (s[0]) {}"));
        assert!(is_string("while (s[0:1]) {}"));

        // What evaluates to a string is none to the compiler: an element, what
        // a function returns, and a name that nothing declares.
        let stmts = "array t = [\"a\"]; ref f = fn () -> \"a\"; while (t[0]) {} while (f()) {} \
                     while (call(f)) {} while (u) {} u = \"a\";";
        assert_eq!(errors(stmts), []);
        // And the matched value of an arm is no variable of its name.
        assert_eq!(errors("string s; match (x) { s: s == \"a\" -> { while (s) {} } }"), []);
        assert_eq!(errors("string s; { int s; while (s) {} }"), []);
    }

    #[test]
    fn in_takes_no_element_of_an_array() {
        let msg = "An 'in' doesn't take an element of an array for its right side, even one that \
                   is an array: put it in an 'array' variable first";
        let element = [(msg.to_string(), DeclSource::User)];
        let errors = |stmts: &str| errors(&format!("array t; array m; int i; {stmts}"));

        assert_eq!(errors("if (i in t[0]) {}"), element);
        assert_eq!(errors("if (i not in m[\"k\"]) {}"), element);
        assert_eq!(errors("if (i in (t[i])) {}"), element);
        assert_eq!(errors("if (i in ([[1], [2]][0])) {}"), element);
        assert_eq!(errors("if (i in (c ? t[0] : t[1])) {}"), element);
        // Whatever is in the array, it is said once.
        assert_eq!(super::test::errors("array t = [1, 2]; if (1 in t[0]) {}"), element);

        // A slice of an array is an array, and so is an element in a variable.
        assert_eq!(errors("if (i in t[0:1]) {} array e = t[0]; if (i in e) {}"), []);
        // What an element of an element is to the compiler is not known here.
        assert_eq!(errors("if (i in t[0][1]) {} if (i in u[0]) {} if (i in GetFoo()[0]) {}"), []);
    }

    #[test]
    fn diagnostics_carry_their_declaration_source() {
        assert_eq!(errors("string s = 1;")[0].1, DeclSource::User);
        assert_eq!(errors("Print(1);")[0].1, DeclSource::Bundled);
        assert_eq!(errors("ar_Append(1, 2);")[0].1, DeclSource::Override);
        assert_eq!(errors("ref rf = GetSelf(); int x = rf;")[0].1, DeclSource::Bundled);
    }

    #[test]
    fn sources_follow_values_through_expressions() {
        assert_eq!(errors("int x = c ? GetSelf() : GetSelf();")[0].1, DeclSource::Bundled);
        assert_eq!(errors("int x = c ? \"\" : GetSelf();")[0].1, DeclSource::Bundled);
        assert_eq!(errors("int x = c ? \"\" : \"\";")[0].1, DeclSource::User);
        assert_eq!(errors("int x = GetTimeStamp()[0:1];")[0].1, DeclSource::Bundled);
    }

    #[test]
    fn user_function_params_are_checked() {
        let stmts = "fn foo(int x) {}; foo(\"\"); ref f = fn (string s) -> s; call(f, 1);";
        assert_eq!(errors(stmts).len(), 2);
    }

    #[test]
    fn operators_follow_nvse_rules() {
        assert_eq!(errors("string s = \"a\" + \"b\"; int i = 1 + 2; string t = \"a\" * 2;"), []);
        assert_eq!(errors("ref rf; if (rf == 0) {} if (rf == rf) {} string s; if (s < s) {}"), []);
        assert_eq!(errors("1 + \"a\";").len(), 1);
        assert_eq!(errors("ref rf; rf - 1;").len(), 1);
        assert_eq!(errors("ref rf; if (rf < 1) {}").len(), 1);
        assert_eq!(errors("if (1 == \"a\") {}").len(), 1);
    }

    #[test]
    fn optional_params_are_skipped_like_the_compiler_does() {
        assert_eq!(errors("GetFirstRef(\"\");"), []);
    }

    #[test]
    fn variadic_params_take_every_argument_left() {
        let mut db = Database::new();
        let gdb = db.add_globals_db("test");
        let numbers = decl::Param { ty: TyPat::Ty(Ty::number()), optional: true, variadic: true };
        db.add_test_fn(gdb, FnDecl {
            name: "Foo".into(),
            overloads: vec![Overload { params: vec![numbers], ret: TyPat::Ty(Ty::number()) }],
            source: decl::DeclSource::Override,
            receiver: None,
            callee: None,
            guard: None,
        });

        let file_id = add_doc(&mut db, "test", &body("Foo(); Foo(1, 2); Foo(1, \"a\", \"b\");"));
        for _ in db.analyze_workspace() {}
        assert_eq!(db[file_id].type_diagnostics.len(), 2);
    }

    #[test]
    fn arguments_are_bounded_by_the_parameter_they_go_to() {
        let mut db = Database::new();
        let gdb = db.add_globals_db("test");
        let param = |ty, optional| decl::Param { ty: TyPat::Ty(ty), optional, variadic: false };
        db.add_test_fn(gdb, FnDecl {
            name: "Foo".into(),
            overloads: vec![Overload {
                params: vec![param(Ty::number(), true), param(Ty::ref_(), false)],
                ret: TyPat::Ty(Ty::number()),
            }],
            source: decl::DeclSource::Override,
            receiver: None,
            callee: None,
            guard: None,
        });

        // The first call skips the optional number, and the second passes a
        // string variable for it by ID.
        let file_id = add_doc(&mut db, "test", &body("ref rf; Foo(rf); string s; Foo(s, rf);"));
        for _ in db.analyze_workspace() {}
        assert_eq!(db[file_id].type_diagnostics, []);

        let is_number =
            |x: &&Constraint| matches!(x, Constraint::Upper(_, ty) if *ty == Ty::number());
        assert_eq!(db[file_id].constraints.iter().filter(is_number).count(), 0);
    }

    #[test]
    fn plugin_forms_prove_nothing() {
        let mut db = Database::new();
        db.load_functions();
        let gdb = db.add_plugin_globals_db("test");
        db[gdb].add_global("MyCell".into(), Ty::form(FormType::CELL));
        db.globals.insert("mycell".into(), Symbol::Global(gdb, "MyCell".into()));
        let file_id = add_doc(&mut db, "test", &body("int a = mycell + 1; mycell.GetDead();"));
        for _ in db.analyze_workspace() {}
        assert_eq!(db[file_id].type_diagnostics, []);
        assert!(db[file_id].unknowns.is_empty());
    }

    #[test]
    fn the_player_is_proven() {
        let mut db = Database::new();
        db.load_json();
        assert_eq!(probes_db(&mut db, &body("probe(PlayerREF);"))[0].0, Ty::form(FormType::ACHR));
    }

    #[test]
    fn precedence_matches_nvse() {
        assert_eq!(errors("int n; string s = n > 0 ? \"a\" : \"b\";"), []);
        assert_eq!(errors("array a; if (*a == 0) {} int n = -1 + 2; string s = $n + \"\";"), []);
    }

    #[test]
    fn flow_types_keep_literals() {
        let probes = probes(&body(
            "probe(\"Map\"); probe(1); probe(true); probe(\"\"); string x; probe(\"a${x}\");",
        ));
        assert_eq!(probes[0].0, Ty::string_lit("map"));
        assert_eq!(probes[1].0, Ty::number_lit(1.0));
        assert_eq!(probes[2].0, Ty::bool_lit(true));
        assert_eq!(probes[3].0, Ty::string_lit(""));
        assert_eq!(probes[4].0, Ty::string());
    }

    #[test]
    fn variables_keep_literals_until_they_change() {
        let probes = probes(&body(
            "string s = \"a\"; probe(s); if (c) { s = \"b\"; } probe(s); s = GetFoo(); probe(s); \
             int i = 0; while (c) { i += 1; } probe(i);",
        ));
        assert_eq!(probes[0].0, Ty::string_lit("a"));
        assert_eq!(probes[1].0, Ty::string_lit("a").union(&Ty::string_lit("b")));
        assert_eq!(probes[2].0, Ty::string());
        assert_eq!(probes[3].0, Ty::number());
    }

    #[test]
    fn increments_leave_a_number() {
        let probes = probes(&body(
            "int i = 4; probe(i); i++; probe(i); int j = 4; --j; probe(j); for (int k = 0; k < 3; \
             k++) { probe(k); } int m = 4; (m)--; probe(m);",
        ));
        assert_eq!(probes[0].0, Ty::number_lit(4.0));
        assert_eq!(probes[1].0, Ty::number());
        assert_eq!(probes[2].0, Ty::number());
        assert_eq!(probes[3].0, Ty::number());
        assert_eq!(probes[4].0, Ty::number());

        // The slot is 5 by the time it's read, which a weapon can be in.
        let slot = fn_probes(&body("ref rf; int i = 4; i++; probe(rf.GetEquippedObject(i));"));
        assert!(Ty::form(FormType::WEAP).is_subset(&slot[0].0));
    }

    #[test]
    fn bounds_never_hold_literals() {
        for constraint in constraints(&body(
            "x = \"a\"; y = 1; z = true; Foo(\"a\"); w = {\"a\"::1}; v = [\"a\"]; a = x == \"b\";",
        )) {
            let ty = match &constraint {
                Constraint::Lower(ty, _) | Constraint::Upper(_, ty) => ty,
                Constraint::Sub(..) => continue,
            };
            assert_eq!(*ty, ty.widened());
        }
    }

    #[test]
    fn derived_values_widen() {
        let probes = probes(&body(
            "probe(\"a\" + \"b\"); probe(1 + 2); probe(\"abc\"[0]); probe(\"abc\"[0:1]); ref f = \
             fn () -> \"a\"; probe(f);",
        ));
        assert_eq!(probes[0].0, Ty::string());
        assert_eq!(probes[1].0, Ty::number());
        assert_eq!(probes[2].0, Ty::string());
        assert_eq!(probes[3].0, Ty::string());
        assert_eq!(probes[4].0.as_func().unwrap().ret, Ty::string());
    }

    #[test]
    fn generics_widen_literals() {
        assert_eq!(fn_probes(&body("probe(ar_List(\"a\", \"b\"));"))[0].0, Ty::array(Ty::string()));
    }

    #[test]
    fn ar_construct_returns_what_its_literal_names() {
        let probes = fn_probes(&body(
            "probe(ar_Construct(\"array\")); probe(ar_Construct(\"map\")); \
             probe(ar_Construct(\"stringmap\"));",
        ));
        assert_eq!(probes[0].0, Ty::array(Ty::Any));
        assert_eq!(probes[1].0, Ty::map(Ty::Any));
        assert_eq!(probes[2].0, Ty::string_map(Ty::Any));
    }

    #[test]
    fn ar_construct_ignores_case() {
        let probes =
            fn_probes(&body("probe(Ar_Construct(\"StringMap\")); probe(AR_CONSTRUCT(\"MAP\"));"));
        assert_eq!(probes[0].0, Ty::string_map(Ty::Any));
        assert_eq!(probes[1].0, Ty::map(Ty::Any));
    }

    #[test]
    fn ar_construct_defaults_to_a_packed_array() {
        let probes =
            fn_probes(&body("probe(ar_Construct(\"\")); probe(ar_Construct(\"string\"));"));
        assert_eq!(probes[0].0, Ty::array(Ty::Any));
        assert_eq!(probes[1].0, Ty::array(Ty::Any));
    }

    #[test]
    fn ar_construct_of_an_unknown_string_can_be_any_array() {
        let probes = fn_probes(&body(
            "string s; probe(ar_Construct(s)); probe(ar_Construct(y)); \
             probe(ar_Construct(\"a${s}\"));",
        ));
        assert_eq!(probes[0].0, Ty::any_array());
        assert_eq!(probes[1].0, Ty::any_array());
        assert_eq!(probes[2].0, Ty::any_array());
    }

    #[test]
    fn ar_construct_reads_literals_through_values() {
        let probes = fn_probes(&body(
            "string s = \"map\"; probe(ar_Construct(s)); probe(ar_Construct(c ? \"map\" : \
             \"stringmap\"));",
        ));
        assert_eq!(probes[0].0, Ty::map(Ty::Any));
        assert_eq!(probes[1].0, Ty::map(Ty::Any).union(&Ty::string_map(Ty::Any)));
    }

    #[test]
    fn stored_arrays_keep_their_kind() {
        let probes = fn_probes(&body("array a = ar_Construct(\"map\"); probe(a);"));
        assert_eq!(probes[0].0, Ty::map(Ty::Any));
    }

    #[test]
    fn packed_only_functions_reject_maps() {
        assert_eq!(errors("array a = ar_Construct(\"array\"); ar_Append(a, 1);"), []);
        assert_eq!(errors("array a; ar_Append(a, 1); ar_Resize(a, 2); ar_Insert(a, 0, 1);"), []);
        assert_eq!(errors("array a = [1]; ar_Append(a, 2); ar_Append(&1, 2);"), []);
        assert_eq!(
            errors("array a = ar_Construct(\"map\"); ar_Append(a, 1);")[0],
            (
                "Cannot convert from map<number, any> to array<any>".to_string(),
                DeclSource::Override
            )
        );
        assert_eq!(errors("array a = ar_Construct(\"stringmap\"); ar_Resize(a, 1);").len(), 1);
        assert_eq!(errors("ar_InsertRange([1], 0, ar_Construct(\"map\"));").len(), 1);
    }

    #[test]
    fn functions_on_any_kind_accept_maps() {
        assert_eq!(
            errors(
                "array a = ar_Construct(\"stringmap\"); ar_Sort(a); ar_Find(1, a); ar_Keys(a); \
                 ar_Copy(a); ar_Size(a); ar_ForEach(a, fn (array x) {}); ar_Any(a, fn (array x) \
                 -> 1); for (array x in a) {}"
            ),
            []
        );
    }

    #[test]
    fn subscripts_match_the_key_type_of_the_kind() {
        assert_eq!(
            errors("array a = ar_Construct(\"stringmap\"); a[\"x\"] = 1; int b = a[\"x\"];"),
            []
        );
        assert_eq!(
            errors("array a = ar_Construct(\"map\"); a[5] = 1; array b = [1]; int c = b[0];"),
            []
        );
        assert_eq!(errors("array a; a[0] = 1; a[\"x\"] = 2;"), []);
        assert_eq!(
            errors("array a = ar_Construct(\"stringmap\"); int b = a[0];")[0].0,
            "Cannot convert from 0 to string"
        );
        assert_eq!(
            errors("array a = ar_Construct(\"map\"); a[\"x\"] = 1;")[0].0,
            "Cannot convert from \"x\" to number"
        );
        assert_eq!(errors("[1][\"x\"];").len(), 1);
        assert_eq!(errors("\"abc\"[\"x\"];").len(), 1);
        assert_eq!(errors("\"abc\"[0];"), []);
    }

    #[test]
    fn functions_keep_or_lose_the_kind_like_nvse() {
        let map = "array m = ar_Construct(\"map\");";
        let probes = fn_probes(&body(&format!(
            "{map} probe(ar_Copy(m)); probe(ar_DeepCopy(m)); probe(ar_Filter(m, fn (array x) -> \
             1)); probe(ar_Sort(m)); probe(ar_Keys(m)); probe(m[0:1]);"
        )));
        assert_eq!(probes[0].0, Ty::map(Ty::Any));
        assert_eq!(probes[1].0, Ty::map(Ty::Any));
        assert_eq!(probes[2].0, Ty::map(Ty::Any));
        assert_eq!(probes[3].0, Ty::array(Ty::Any));
        assert_eq!(probes[4].0, Ty::array(Ty::number()));
        assert_eq!(probes[5].0, Ty::map(Ty::Any));

        let probes = fn_probes(&body("probe(ar_Keys(ar_Construct(\"stringmap\")));"));
        assert_eq!(probes[0].0, Ty::array(Ty::string()));
    }

    #[test]
    fn ar_map_goes_by_its_first_key() {
        let probes = fn_probes(&body(
            "probe(ar_Map(1::\"a\")); probe(ar_Map(\"a\"::1)); probe(ar_Map(true::1)); \
             probe(ar_Map(1::\"a\", \"b\"::\"c\")); probe(ar_Map(x::1));",
        ));
        assert_eq!(probes[0].0, Ty::map(Ty::string()));
        assert_eq!(probes[1].0, Ty::string_map(Ty::number()));
        assert_eq!(probes[2].0, Ty::map(Ty::number()));
        assert_eq!(probes[3].0, Ty::map(Ty::string()));
        assert_eq!(probes[4].0, Ty::map(Ty::Any).union(&Ty::string_map(Ty::Any)));
    }

    #[test]
    fn map_literals_go_by_their_first_key() {
        let probes = probes(&body("probe({1::\"a\"}); probe({\"a\"::1}); probe([1]);"));
        assert_eq!(probes[0].0, Ty::map(Ty::Any));
        assert_eq!(probes[1].0, Ty::string_map(Ty::Any));
        assert_eq!(probes[2].0, Ty::array(Ty::Any));
    }

    #[test]
    fn a_map_literal_has_a_pair() {
        let empty = "A map literal cannot be empty, as the key type cannot be deduced";
        assert_eq!(errors("array a = {};"), [(empty.into(), DeclSource::User)]);
        assert_eq!(errors("array a = {1::2}; array b = [];"), []);
        // One that is still being typed has its error from the parser.
        assert_eq!(diagnostics("name a; fn () { array a = {"), []);
    }

    #[test]
    fn pairs_only_fit_pairs() {
        assert_eq!(errors("ar_Map(1::2, 3::4);"), []);
        assert_eq!(errors("ar_Map(1);").len(), 1);
        assert_eq!(errors("int x = 1::2;").len(), 1);
    }

    #[test]
    fn calls_that_fit_no_overload_are_errors() {
        assert_eq!(
            errors("ar_Construct(1);")[0],
            ("Cannot convert from 1 to string".to_string(), DeclSource::Override)
        );
        assert_eq!(errors("ref rf; ar_Construct(rf);").len(), 1);
        assert_eq!(errors("ref rf; rf.GetEquippedObject(\"a\");").len(), 1);
    }

    #[test]
    fn calls_that_fit_some_overload_are_not_errors() {
        assert_eq!(
            errors("ar_Construct(\"anything\"); string s; ar_Construct(s); ar_Construct(y);"),
            []
        );
        assert_eq!(errors("ref rf; rf.GetEquippedObject(99); int i; rf.GetEquippedObject(i);"), []);
        assert_eq!(errors("ref rf; string s; rf.GetEquippedObject(s);"), []);
    }

    #[test]
    fn type_of_names_the_type_of_its_argument() {
        let probes = fn_probes(&body(
            "probe(TypeOf(1)); probe(TypeOf(true)); probe(TypeOf(\"a\")); ref rf; \
             probe(TypeOf(rf)); probe(TypeOf(ar_Construct(\"stringmap\"))); probe(TypeOf([1]));",
        ));
        let bad = Ty::string_lit("<Bad Array>");
        assert_eq!(probes[0].0, Ty::string_lit("Number"));
        assert_eq!(probes[1].0, Ty::string_lit("Number"));
        assert_eq!(probes[2].0, Ty::string_lit("String"));
        assert_eq!(probes[3].0, Ty::string_lit("Form"));
        assert_eq!(probes[4].0, Ty::string_lit("StringMap").union(&bad));
        assert_eq!(probes[5].0, Ty::string_lit("Array").union(&bad));
    }

    #[test]
    fn type_of_an_unknown_value_can_be_any_name() {
        let ty = fn_probes(&body("probe(TypeOf(y));"))[0].0.clone();
        for name in ["Number", "String", "Form", "Array", "Map", "StringMap", "NULL"] {
            assert!(Ty::string_lit(name).is_subset(&ty), "{name}");
        }
        assert!(ty.is_subset(&Ty::string()));
        assert_eq!(errors("string s = TypeOf(y);"), []);
    }

    #[test]
    fn get_equipped_object_goes_by_its_slot() {
        let armor = Ty::form(FormType::ARMO);
        let weapon_slot = Ty::form(FormType::WEAP).union(&armor);
        let probes = fn_probes(&body(
            "ref rf; probe(rf.GetEquippedObject(5)); probe(rf.GetEquippedObject(2)); \
             probe(rf.GetEquippedObject(19)); int i; probe(rf.GetEquippedObject(i)); \
             probe(rf.GetEquippedObject(20)); probe(rf.GetEqObj(5));",
        ));
        assert_eq!(probes[0].0, weapon_slot);
        assert_eq!(probes[1].0, armor);
        assert_eq!(probes[2].0, armor);
        assert_eq!(probes[3].0, weapon_slot);
        assert_eq!(probes[4].0, weapon_slot);
        assert_eq!(probes[5].0, weapon_slot);
    }

    #[test]
    fn get_equipped_object_still_needs_an_actor() {
        assert_eq!(errors("ref rf; if (IsBaseForm(rf)) { rf.GetEquippedObject(5); }").len(), 1);
    }

    #[test]
    fn overloads_only_see_what_earlier_ones_left() {
        let mut db = Database::new();
        let gdb = db.add_globals_db("test");
        let number_and_string = |x: Ty, ret: Ty| overload(vec![x, Ty::string()], ret);
        db.add_test_fn(gdb, FnDecl {
            name: "Foo".into(),
            overloads: vec![
                number_and_string(Ty::number_lit(1.0), Ty::bool_()),
                number_and_string(Ty::number_lit(2.0), Ty::string()),
                number_and_string(Ty::number(), Ty::ref_()),
            ],
            source: decl::DeclSource::Override,
            receiver: None,
            callee: None,
            guard: None,
        });
        let probes = probes_db(
            &mut db,
            &body(
                "probe(Foo(c ? 1 : 2, \"\")); string s; probe(Foo(c ? 1 : 2, s)); probe(Foo(y, \
                 \"\"));",
            ),
        );
        let (first, second) = (Ty::bool_(), Ty::string());
        assert_eq!(probes[0].0, first.union(&second));
        assert_eq!(probes[1].0, first.union(&second));
        assert_eq!(probes[2].0, first.union(&second).union(&Ty::ref_()));
    }

    #[test]
    fn overloads_stop_at_the_first_that_covers_the_arguments() {
        let mut db = Database::new();
        let gdb = db.add_globals_db("test");
        db.add_test_fn(gdb, FnDecl {
            name: "Foo".into(),
            overloads: vec![
                overload(vec![Ty::string_lit("a")], Ty::number()),
                overload(vec![Ty::string()], Ty::bool_()),
                overload(vec![Ty::string()], Ty::ref_()),
            ],
            source: decl::DeclSource::Override,
            receiver: None,
            callee: None,
            guard: None,
        });
        let probes = probes_db(
            &mut db,
            &body("probe(Foo(\"a\")); probe(Foo(\"b\")); string s; probe(Foo(s)); probe(Foo(y));"),
        );
        assert_eq!(probes[0].0, Ty::number());
        assert_eq!(probes[1].0, Ty::bool_());
        assert_eq!(probes[2].0, Ty::number().union(&Ty::bool_()));
        assert_eq!(probes[3].0, Ty::number().union(&Ty::bool_()).union(&Ty::ref_()));
    }

    /// Fixtures that are syntactically valid but really are badly typed, or
    /// have a name or a member that NVSE doesn't take. They test the parser
    /// and the formatter, so nothing requires them to compile.
    const INVALID_FIXTURES: &[(&str, u32)] = &[
        ("new_compiler/cases/07-expr-unary.gek", 12),
        ("new_compiler/cases/07-expr-unary.gek", 15),
        ("new_compiler/cases/format/comments_in_exprs.gek", 72),
        ("new_compiler/cases/format/complex_script.gek", 14),
        ("new_compiler/cases/format/complex_script.gek", 90),
        ("new_compiler/cases/format/expr_call_field_subscript.gek", 46),
        ("new_compiler/cases/format/expr_call_field_subscript.gek", 49),
        ("new_compiler/cases/format/expr_call_field_subscript.gek", 91),
        ("new_compiler/cases/format/expr_lambda.gek", 31),
        ("new_compiler/cases/format/expr_unary_postfix.gek", 30),
        ("new_compiler/cases/format/patterns.gek", 57),
        ("new_compiler/cases/format/patterns.gek", 58),
        ("new_compiler/cases/format/patterns.gek", 59),
        ("new_compiler/cases/format/patterns.gek", 60),
        ("new_compiler/cases/format/stmt_foreach.gek", 11),
        ("new_compiler/cases/return_break_continue.gek", 61),
    ];

    #[test]
    fn test_data_has_no_unexpected_diagnostics() {
        let mut db = Database::new();
        db.load_json();

        let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("test_data");
        let files = walkdir::WalkDir::new(&root)
            .into_iter()
            .filter_map(|x| x.ok())
            .filter(|x| {
                x.path().extension().is_some_and(|x| x == "gek" || x == "txt") && x.path().is_file()
            })
            .map(|x| {
                let text = fs::read_to_string(x.path()).unwrap();
                let name = x.path().strip_prefix(&root).unwrap().display().to_string();
                (add_doc(&mut db, &name, &text), name)
            })
            .collect::<Vec<_>>();
        assert!(!files.is_empty());
        for _ in db.analyze_workspace() {}

        // Obscript doesn't parse, and a file that doesn't parse can't be
        // judged.
        let mut report = files
            .iter()
            .filter(|(file_id, _)| db[*file_id].meta.diagnostics.is_empty())
            .flat_map(|(file_id, name)| {
                let doc = db.doc(*file_id);
                doc.diagnostics()
                    .map(|x| {
                        let Message::String(msg) = x.message else { panic!("{:?}", x.message) };
                        (name.clone(), x.range.start.line + 1, msg)
                    })
                    .collect::<Vec<_>>()
            })
            .map(|(name, line, msg)| format!("{name}:{line}: {msg}"))
            .collect::<Vec<_>>();
        report.sort();

        let expected = INVALID_FIXTURES.iter().map(|(name, line)| format!("{name}:{line}: "));
        for prefix in expected {
            let i = report.iter().position(|x| x.starts_with(&prefix));
            assert!(i.is_some(), "expected a diagnostic at {prefix}");
            report.remove(i.unwrap());
        }
        assert!(report.is_empty(), "{}", report.join("\n"));
    }

    #[test]
    fn every_name_of_a_declaration_has_its_type() {
        let probes = probes(&body(
            "string a, b; probe(a); probe(b); int c = 5; probe(c); int d, e = 5; probe(d); \
             probe(e);",
        ));
        assert_eq!(probes[0].0, Ty::string());
        assert_eq!(probes[1].0, Ty::string());
        assert_eq!(probes[3].0, Ty::number());
        assert_eq!(probes[4].0, probes[2].0);
        assert_eq!(errors("string a, b; b = 1;").len(), 1);
    }

    #[test]
    fn wildcard_arms_are_checked() {
        assert_eq!(probes(&body("match (x) { 1 -> { probe(1); } _ -> { probe(2); } }")).len(), 2);
        assert_eq!(errors("match (x) { _ -> { string s = 1; } }").len(), 1);
    }

    #[test]
    fn wildcards_keep_the_place_of_keys_and_values() {
        let constraints = constraints(&body("array m = {\"k\"::1}; for ([string k, _] in m) {}"));
        let is_local = |tv: &TyVar| matches!(tv.root, TvRoot::Local(..)) && tv.path.is_empty();
        // A string is the key of the map, where its value is a number.
        assert!(constraints.iter().any(
            |x| matches!(x, Constraint::Lower(ty, tv) if *ty == Ty::string() && is_local(tv))
        ));
    }

    #[test]
    fn a_name_in_another_scope_is_another_variable() {
        assert_eq!(
            errors("for (int i = 0; i < 3; i += 1) {} for (string i in t) { string s = i; }"),
            []
        );
        assert_eq!(
            errors("fn foo(int x) { int y = x + 1; }; fn bar(string x) { string s = x; };"),
            []
        );
        assert_eq!(errors("ref f = fn (int x) -> x + 1; ref g = fn (string x) -> x;"), []);
        assert_eq!(errors("int x = 1; if (c) { x = 2; string x = \"\"; }"), []);
        assert_eq!(errors("{ string x; } { int x; x = \"\"; }").len(), 1);
    }

    #[test]
    fn every_part_of_a_for_header_is_checked() {
        let probes =
            probes(&body("int i; for (i = probe(1); probe(2); probe(3)) {} for (;; probe(4)) {}"));
        assert_eq!(probes.len(), 4);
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
