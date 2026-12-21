use std::{
    borrow::Cow,
    cell::RefCell,
    collections::{HashMap, HashSet},
    mem,
    rc::Rc,
    sync::Arc,
};

use db::{Database, FileId, Global, NamePos, fold_name};
use itertools::Itertools;

use super::{
    constraint::{CallSig, Constraint, ExprTy, Temp, TvRoot, TyVar},
    decl::{self, DeclSource, FnDecl, FnDeclRef, FormTypeGuard, Guard, GuardTarget},
    static_ty::{Operator, StaticTy},
    ty::{ArrayKinds, Target},
    *,
};
use crate::{
    doc::Doc,
    game_data::{FormType, Returns, form_sets},
    syntax_node::{BlockParam, Node, NodeKind, Token, TokenKind},
    tree_builder::Severity,
    validation::is_show_message,
};

pub fn infer(doc: &Doc<'_>) -> InferResult {
    let mut ctx = InferCtx::new(doc);
    ctx.find_uses(HirNode::Script(doc.file_id), None);
    ctx.private_variables();
    ctx.script(&doc.hir);
    ctx.command_names();
    ctx.valueless_calls();
    ctx.returned_values();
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
    /// The global names that the file looks up, by their keys: see
    /// [`Self::global`].
    lookups: RefCell<HashSet<String>>,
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
    /// What the script does with each variable, wherever it does.
    uses: HashMap<NameId, VarUse>,
    /// The variables of the script, which another script can store in.
    script_vars: HashSet<NameId>,
}

/// What a script does with a variable, as far as it says whose the variable
/// is: see [`InferCtx::find_uses`].
#[derive(Default)]
struct VarUse {
    /// The function that declares the variable, by its body. A variable of
    /// the script, or of a block of it, has none.
    declared_in: Option<BlockOrExpr>,
    /// Where the variable is named, by the bodies of the functions. `None` is
    /// the script outside of them.
    named_in: Vec<Option<BlockOrExpr>>,
    /// Whether the variable is declared as a function: by `fn`, or with a
    /// lambda.
    is_function: bool,
    /// Whether something is stored in the variable after its declaration.
    is_assigned: bool,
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
    /// The variable is false, or equal to 0: it holds no form, no array and
    /// no string.
    Nothing(NameId),
}

impl Narrow {
    fn name(&self) -> NameId {
        match self {
            Self::Intersect(name, _) | Self::Subtract(name, _) | Self::Nothing(name) => *name,
        }
    }

    /// What is left of a type where the condition is true.
    fn of(&self, ty: &Ty) -> Ty {
        match self {
            Self::Intersect(_, other) => ty.intersect(other),
            Self::Subtract(_, other) => ty.diff(other),
            Self::Nothing(_) => ty.diff(&held()),
        }
    }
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

/// A generic signature at one call, with what the call has for each of its
/// type parameters.
struct Instance<'a> {
    id: ExprId,
    /// Which of the signatures at the call it is.
    sig: CallSig,
    generics: &'a [TyParam],
    /// What the arguments say of each type parameter.
    bound: Vec<Bound>,
}

/// What the arguments of a call say of a type parameter.
#[derive(Default)]
struct Bound {
    /// The types of the values that are passed for it, if any is.
    ty: Option<Ty>,
    /// The kinds of the arrays that have it for their key type.
    kinds: Option<ArrayKinds>,
    /// The types that the values are matched by, see [`TyArg::matched`].
    matched: Option<Ty>,
}

impl<'a> Instance<'a> {
    fn new(id: ExprId, sig: CallSig, generics: &'a [TyParam]) -> Self {
        Self { id, sig, generics, bound: generics.iter().map(|_| Bound::default()).collect() }
    }

    /// The position of a type parameter of the signature. One of another
    /// signature is a type like any other here.
    fn index_of(&self, param: &TyParam) -> Option<usize> {
        self.generics.iter().position(|x| x == param)
    }

    /// What a type parameter is at the call. One that no argument is passed
    /// for is all that it can be.
    fn arg_of(&self, param: &TyParam) -> Option<TyArg> {
        let bound = &self.bound[self.index_of(param)?];
        let of_bound = || param.bound.erased();
        Some(TyArg {
            ty: bound.ty.clone().unwrap_or_else(of_bound),
            kinds: bound.kinds,
            matched: bound.matched.clone().unwrap_or_else(of_bound),
        })
    }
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
            lookups: RefCell::default(),
            diagnostics: vec![],
            fn_bodies: vec![],
            env: Env::default(),
            loops: vec![],
            quiet: 0,
            spent: 0,
            body: None,
            writers: HashMap::new(),
            uses: HashMap::new(),
            script_vars: script_vars(doc),
        }
    }

    /// Bounds a type variable by a value that flows into it. The solver
    /// knows no type parameter: one is all that it can be there.
    fn lower_bound(&mut self, ty: Ty, tv: TyVar) {
        let ty = ty.erased();
        if self.quiet == 0 && !ty.is_any() && !ty.is_never() {
            self.constraints.push(Constraint::Lower(ty.widened(), tv));
        }
    }

    fn stored_in_ref(&mut self, from: TyVar, to: TyVar) {
        if self.quiet == 0 && from != to {
            self.constraints.push(Constraint::StoredInRef(from, to));
        }
    }

    fn subtype(&mut self, from: TyVar, to: TyVar) {
        if self.quiet == 0 && from != to {
            self.constraints.push(Constraint::Sub(from, to));
        }
    }

    /// Bounds a value by what a use of it takes. That is never nothing: no
    /// use proves that a variable holds something, which is for what flows
    /// into it to say. Nor is it the `void` that a declaration has where a
    /// value need not be there.
    fn upper_bound(&mut self, expr_ty: &ExprTy, ty: Ty) {
        let ty = ty.erased().diff(&Ty::void().union(&Ty::none()));
        if self.quiet == 0
            && let Some(tv) = &expr_ty.tv
            && !ty.is_any()
            && !ty.is_never()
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

    /// Bounds a variable by a value that is stored in it, which is what the
    /// value is there. A number is the ID of a form to a `ref` variable, and
    /// no number, see [`Ty::stored_in_ref`].
    ///
    /// The form is no value of what the number comes from, and what is known
    /// of the variable says nothing of that. Where the flow says of a value
    /// that it is a number, nothing ties the two. Where it doesn't, what
    /// flows into the value might still be one, which is for the solver to
    /// find.
    fn sink_stored(&mut self, name: NameId, expr_ty: &ExprTy) {
        let tv = TyVar::new(TvRoot::Local(self.file_id, name));
        if !takes_form_ids(&self.declared_ty(name)) {
            return self.sink(expr_ty, tv);
        }

        match &expr_ty.tv {
            Some(from) if expr_ty.ty.is_any() || !expr_ty.ty.overlaps(&numeric()) => {
                self.stored_in_ref(from.clone(), tv);
            }
            _ => self.lower_bound(expr_ty.ty.stored_in_ref(), tv),
        }
    }

    fn is_null(&self, node: ExprId) -> bool {
        match node.lookup(self.script_db) {
            Expr::Paren(x) => self.is_null(x.expr),
            Expr::Literal(Literal::Null(_)) => true,
            _ => false,
        }
    }

    /// What a message about a `null` ends with: the type that the message
    /// has for it is `0`, which is not what the script says.
    fn null_note(&self, nodes: &[ExprId]) -> &'static str {
        if nodes.iter().any(|x| self.is_null(*x)) { ": 'null' is the number 0" } else { "" }
    }

    /// A function is a value of its own type variable, which carries it to
    /// wherever the function flows. Its signature isn't part of the bound, as
    /// that comes from its parameters and its body.
    fn function_value(&mut self, tv: TyVar) {
        self.lower_bound(any_function(), tv);
    }

    fn temp(&self, node: ExprId, temp: Temp) -> TyVar {
        TyVar::new(TvRoot::Temp(self.file_id, node, temp))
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
        let expr_ty = self.expr_or_name(param);

        let block_type = node.node.blocktype().map(|x| x.text(&self.doc.text));
        if let Some(BlockParam::Form { .. }) = block_type.and_then(BlockParam::of) {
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
        if let Some(Global::Script(..) | Global::Form(_)) = self.global(name, NamePos::Value) {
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
            let (command, is_plugin) = (&command.decl.name, db[command.source].is_plugin);
            let is_alias = !command.eq_ignore_ascii_case(name);
            let alias = is_alias.then(|| format!("it is another name of '{command}'"));
            let plugin = "the script doesn't compile where that plugin is loaded";
            let plugin = is_plugin.then(|| plugin.to_string());
            let notes = [alias, plugin].into_iter().flatten().join(", and ");
            if !notes.is_empty() {
                msg += &format!(": {notes}");
            }
            self.report_at(node.syntax(), msg, DeclSource::User, is_plugin);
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

    /// Records what the script does with each variable: the functions that
    /// assign it, and the ones that name it.
    fn find_uses(&mut self, node: HirNode, mut body: Option<BlockOrExpr>) {
        let written = match node {
            HirNode::Item(x) => {
                if let Item::FnDecl(x) = x.lookup(self.script_db) {
                    body = Some(BlockOrExpr::Block(x.block));
                }
                None
            }
            HirNode::Stmt(x) => {
                if let Stmt::FnDecl(x) = x.lookup(self.script_db) {
                    if let Some(name) = x.name {
                        self.uses.entry(name).or_default().is_function = true;
                    }
                    body = Some(BlockOrExpr::Block(x.block));
                }
                None
            }
            HirNode::VarDecl(x) => {
                let var_decl = x.lookup(self.script_db);
                let is_function = var_decl.init.is_some_and(|x| self.is_lambda(x));
                let var_use = self.uses.entry(var_decl.name).or_default();
                (var_use.declared_in, var_use.is_function) = (body, is_function);
                None
            }
            HirNode::Expr(x) => match x.lookup(self.script_db) {
                Expr::Lambda(x) => {
                    body = Some(x.block_or_expr);
                    None
                }
                Expr::NameRef(x) => {
                    if let Some(name) = x.decl {
                        let named_in = &mut self.uses.entry(name).or_default().named_in;
                        if !named_in.contains(&body) {
                            named_in.push(body);
                        }
                    }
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

        if let Some(name) = written {
            self.uses.entry(name).or_default().is_assigned = true;
        }
        if let (Some(name), Some(body)) = (written, body) {
            let writers = self.writers.entry(name).or_default();
            if !writers.contains(&body) {
                writers.push(body);
            }
        }

        let (db, script_db) = (self.doc.db, self.script_db);
        for child in node.children(db, script_db) {
            self.find_uses(child, body);
        }
    }

    fn is_lambda(&self, node: ExprId) -> bool {
        match node.lookup(self.script_db) {
            Expr::Paren(x) => self.is_lambda(x.expr),
            Expr::Lambda(_) => true,
            _ => false,
        }
    }

    /// Says of the variables that a call of a function has for itself, see
    /// [`Constraint::Private`]: the ones that a function declares, and that
    /// nothing outside of it names. A function that is declared in it keeps
    /// a variable that it names for as long as the function is around, and
    /// another script can name a variable of the script.
    fn private_variables(&mut self) {
        let is_private = |name: &NameId, var_use: &VarUse| {
            var_use.declared_in.is_some()
                && var_use.named_in.iter().all(|x| *x == var_use.declared_in)
                && !self.script_vars.contains(name)
        };
        let private = self.uses.iter().filter(|(name, x)| is_private(name, x));
        let names = private.map(|x| *x.0).sorted().collect_vec();
        let private =
            names.into_iter().map(|x| Constraint::Private(TvRoot::Local(self.file_id, x)));
        self.constraints.extend(private);
    }

    /// Whether a name is of one function for good: a script, or a variable
    /// that is declared as a function and never assigned.
    ///
    /// Another script can store in a variable of the script, which is one
    /// function for as long as nothing does.
    fn names_function(&self, binding: &NameBinding) -> bool {
        match binding {
            NameBinding::Script(_) => true,
            NameBinding::Local(name) => {
                let is_function =
                    self.uses.get(name).is_some_and(|x| x.is_function && !x.is_assigned);
                is_function && !self.script_vars.contains(name)
            }
            _ => false,
        }
    }

    /// What a name is where it is, which is the expression `id`: an instance
    /// of the function that it names, if it is of one for good. See
    /// [`Constraint::Inst`].
    fn instance(&mut self, binding: &NameBinding, named: ExprTy, id: ExprId) -> ExprTy {
        let Some(tv) = named.tv.as_ref().filter(|_| self.names_function(binding)) else {
            return named;
        };

        let instance = self.temp(id, Temp::Instance);
        if self.quiet == 0 {
            self.constraints.push(Constraint::Inst(tv.clone(), instance.clone()));
        }
        ExprTy { tv: Some(instance), ..named }
    }

    /// Drops what the flow says about the variables that another function
    /// assigns, as a call might have run it.
    ///
    /// A call might run another script as well, which can store in a
    /// variable of this one: what such a variable holds after a call is not
    /// known, whatever the call is of.
    fn forget_shared(&mut self) {
        let (writers, body, script_vars) = (&self.writers, self.body, &self.script_vars);
        let is_shared = |name: &NameId| {
            script_vars.contains(name)
                || writers.get(name).is_some_and(|x| x.iter().any(|x| Some(*x) != body))
        };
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
        let block = node.lookup(self.script_db);
        self.matches_of_block(block);
        for stmt in &block.stmts {
            self.stmt(*stmt);
        }
    }

    /// The compiler keeps the value of a match in a variable that it declares
    /// before the match, under a name that goes by how many matches are
    /// around this one. Two in a block have the same, and the second is a
    /// variable that exists. A block of its own is another scope.
    fn matches_of_block(&mut self, block: &Block) {
        let matches = block.stmts.iter().filter_map(|x| match x.lookup(self.script_db) {
            Stmt::Match(x) if !self.has_syntax_error(x.node.syntax()) => x.node.match_kw(),
            _ => None,
        });
        for match_kw in matches.skip(1).collect_vec() {
            let msg = "xNVSE compiles only one 'match' in a block: this one needs braces around it";
            self.report_span((match_kw.offset, match_kw.len), msg.to_string());
        }
    }

    /// Whether the lexer, the parser or the validator objects to something in
    /// a node, or to what is missing at its end. Then the node doesn't say
    /// what it was meant to be, and what is wrong with it may be what is
    /// still being typed.
    fn has_syntax_error(&self, node: &Node) -> bool {
        let errors = self.doc.meta.diagnostics.iter();
        let mut errors = errors.filter(|x| x.severity == Severity::Error);
        errors.any(|x| (node.offset..=node.end()).contains(&x.offset))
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
            Stmt::Break(x) => self.loop_jump(x.node.syntax(), |x| &mut x.breaks),
            Stmt::Continue(x) => self.loop_jump(x.node.syntax(), |x| &mut x.continues),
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

    fn loop_jump(&mut self, node: &Node, exits: impl Fn(&mut Loop) -> &mut Option<Env>) {
        if self.loops.is_empty() {
            self.no_loop(node);
        }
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

    /// A `break` and a `continue` are for a loop of the function that they
    /// are in: the compiler takes a function in a loop to be in none.
    fn no_loop(&mut self, node: &Node) {
        let is_exit =
            |x: &&Arc<Token>| matches!(x.kind, TokenKind::BREAK_KW | TokenKind::CONTINUE_KW);
        let Some(keyword) = node.children.iter().filter_map(|x| x.token()).find(is_exit) else {
            return;
        };

        // The function that it is in, or the block, or the script when the
        // parser has neither for it.
        let is_body = |x: &Node| {
            matches!(
                x.kind,
                NodeKind::LAMBDA_EXPR | NodeKind::FN_DECL_ITEM | NodeKind::BLOCK_TYPE_ITEM
            )
        };
        let Some(mut body) = node.parent() else { return };
        while !is_body(&body)
            && let Some(parent) = body.parent()
        {
            body = parent;
        }
        // What doesn't parse may be a loop that is still being typed.
        if self.has_syntax_error(&body) {
            return;
        }

        let is_loop = |x: &Node| {
            matches!(x.kind, NodeKind::WHILE_STMT | NodeKind::FOR_STMT | NodeKind::FOR_RANGE_STMT)
        };
        let mut in_outer_loop = false;
        let mut around = body.parent();
        while let Some(parent) = around {
            in_outer_loop |= is_loop(&parent);
            around = parent.parent();
        }
        let name = keyword.text(&self.doc.text);
        let whose = if in_outer_loop { " in its own function" } else { "" };
        let msg = format!("a '{name}' needs a loop around it{whose}");
        self.report_span((keyword.offset, keyword.len), msg);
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

            // A variable that is declared without a value holds nothing
            // until one is stored in it, if it is one that can.
            let var_decl = decl.lookup(self.script_db);
            let holds_nothing = self.declared_ty(var_decl.name).overlaps(&Ty::none());
            if var_decl.init.is_none() && holds_nothing {
                let tv = TyVar::new(TvRoot::Local(self.file_id, var_decl.name));
                self.lower_bound(Ty::none(), tv);
            }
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
        self.check_operand(node.iterable, &iterable, &target.or_nothing());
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

        let stored = self.stored_by_loop(&node.pat);
        self.stable_loop(|ctx| {
            // A loop that runs no time at all stores nothing.
            let exit = ctx.env.clone();
            for name in &stored {
                let ty = ctx.declared_ty(*name).diff(&Ty::none());
                ctx.store(*name, &ExprTy::from(ty));
            }
            let state = ctx.loop_body(node.block);
            ctx.loop_exit(exit, state)
        });
    }

    /// The variables of a `for ... in` that hold something for sure where
    /// the loop runs. One without brackets is the iterator that the loop
    /// makes. One in brackets is stored a value of the array, which might be
    /// no form and no array, and is a string in a `string` variable.
    fn stored_by_loop(&self, pat: &Pat) -> Vec<NameId> {
        let var_decl = |x: &VarDeclId| x.lookup(self.script_db);
        match pat {
            Pat::VarDecl(x) => vec![var_decl(x).name],
            Pat::Arr(pats) => pats
                .iter()
                .filter_map(|x| match x {
                    Pat::VarDecl(x) => Some(var_decl(x)),
                    _ => None,
                })
                .filter(|x| x.decl_type == VarDeclType::String)
                .map(|x| x.name)
                .collect(),
            Pat::Wildcard => vec![],
        }
    }

    /// What a `for ... in` goes over. A variable without brackets is the one
    /// of NVSE's `foreach`, which is an iterator over an array, a character
    /// of a string or an item of a container, and of the type that each of
    /// them is. A number is none of them, whatever the loop goes over.
    fn iterable_of(&mut self, pat: &Pat) -> Ty {
        let any = Ty::ref_().union(&array_or_string());
        let var_decl = match pat {
            Pat::VarDecl(x) => x.lookup(self.script_db),
            // In brackets the variables are for the keys and the values of
            // an array. NVSE compiles the loop with anything else, and has
            // an error for it in place of the loop when it runs.
            Pat::Arr(_) | Pat::Wildcard => return Ty::any_array(),
        };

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
        let (what, source) = match self.static_ty(node) {
            Some((ty, source)) if ty.is_string() => ("a string", source),
            Some((ty, source)) if ty.is_array() => ("an array", source),
            _ => return,
        };
        let msg = format!(
            "The condition of {of} can't be {what}: unlike the one of an 'if', it takes a number \
             or a form"
        );
        self.report(node, msg, source);
    }

    /// What the compiler takes an expression for, where that is all it goes
    /// by: an expression that evaluates to a string is no string to it, and
    /// one that it takes for a string is one whatever it evaluates to. With
    /// it is what that rests on: the script alone, or what a plugin says of a
    /// command that might be another one where the script is compiled.
    ///
    /// `None` is for what isn't known here, like a name that nothing declares,
    /// and for what the editor and the game take for something else. What is
    /// anything to the compiler is known, and is [`StaticTy::Ambiguous`].
    ///
    /// The compiler has an error for an operand that an operator doesn't
    /// take, and then no use for what is said of the operator here.
    fn static_ty(&self, node: ExprId) -> Option<(StaticTy, DeclSource)> {
        use StaticTy::*;
        let user = |x| Some((x, DeclSource::User));

        match node.lookup(self.script_db) {
            Expr::Paren(x) => self.static_ty(x.expr),
            // A `?:` is what its first branch is.
            Expr::Ternary(x) => self.static_ty(x.true_expr?),
            Expr::NameRef(x) => match x.decl {
                Some(name) => user(self.static_var(name)?),
                None => self.static_form(x),
            },
            Expr::Str(_) => user(String),
            Expr::Literal(Literal::Bool(_)) => user(Boolean),
            // `null` is the number 0.
            Expr::Literal(Literal::Number(_) | Literal::Null(_)) => user(Number),
            Expr::LitArr(_) | Expr::LitMap(_) => user(Array),
            Expr::Lambda(_) => user(Lambda),
            // An operator with one operand makes the same of whatever it has.
            Expr::Unary(x) => user(match x.op {
                UnaryOpKind::Dollar => String,
                UnaryOpKind::Ampersand => Array,
                UnaryOpKind::Asterisk => Element,
                UnaryOpKind::Minus | UnaryOpKind::NumSign | UnaryOpKind::Tilde => Number,
                UnaryOpKind::Exclamation => Boolean,
                _ => return None,
            }),
            Expr::Subscript(x) => self.static_subscript(x),
            Expr::Bin(x) => self.static_bin(x),
            Expr::Call(x) => self.static_call(x),
            // A variable of another script is anything.
            Expr::Field(_) => user(Ambiguous),
            Expr::Postfix(_) | Expr::Missing => None,
        }
    }

    /// What the compiler takes a variable of the script for. A function that
    /// a statement declares is in a `ref` variable.
    fn static_var(&self, name: NameId) -> Option<StaticTy> {
        // What a variable is to the compiler is what it holds when it holds
        // something.
        Some(match self.declared.get(&name)?.diff(&Ty::none()) {
            Ty::Any => return None,
            ty if ty == Ty::string() => StaticTy::StringVar,
            ty if ty == Ty::any_array() => StaticTy::ArrayVar,
            ty if ty == Ty::number() => StaticTy::NumericVar,
            ty if ty == Ty::ref_() || ty.as_func().is_some() => StaticTy::RefVar,
            _ => return None,
        })
    }

    /// What the compiler takes a name for that no variable has. It is a form
    /// where every load order has one of the name, and what it is in any
    /// other one is not known here.
    fn static_form(&self, name: &NameRef) -> Option<(StaticTy, DeclSource)> {
        let db = self.doc.db;
        let Global::Form(form) = self.global(&name.name, NamePos::Value)? else { return None };
        (!db[form.source].is_plugin).then_some((StaticTy::Form, DeclSource::Override))
    }

    /// What the compiler takes a subscript for, which goes by what is in the
    /// brackets too: a slice of an array is an array, and an element of it
    /// is anything.
    fn static_subscript(&self, node: &SubscriptExpr) -> Option<(StaticTy, DeclSource)> {
        use StaticTy::*;
        let (lhs, source) = self.static_ty(node.lhs)?;

        match self.static_ty(node.subscript) {
            Some((key, key_source)) => {
                Some((Operator::Subscript.result(lhs, key)?, source.least_trusted(key_source)))
            }
            // A key that is not known is no slice, and an array has an
            // element for any other one. A string that is no variable has
            // strings for characters.
            None => match lhs {
                Array | ArrayVar => Some((Element, source)),
                String => Some((String, source)),
                _ => None,
            },
        }
    }

    fn static_bin(&self, node: &BinExpr) -> Option<(StaticTy, DeclSource)> {
        use StaticTy::*;
        let user = |x| Some((x, DeclSource::User));
        // These are something else for each kind of operand, and so rest on
        // what both of theirs are.
        let by_operands = |operator: Operator| {
            let ((lhs, a), (rhs, b)) = (self.static_ty(node.lhs)?, self.static_ty(node.rhs)?);
            Some((operator.result(lhs, rhs)?, a.least_trusted(b)))
        };

        match node.op {
            BinOpKind::Eq2
            | BinOpKind::ExclamationEq
            | BinOpKind::Lt
            | BinOpKind::LtEq
            | BinOpKind::Gt
            | BinOpKind::GtEq
            | BinOpKind::In
            | BinOpKind::NotIn => user(Boolean),
            // `&&` and `||` are what their right side is, and a boolean when
            // either side is anything to the compiler. An element is that to
            // the compiler of the editor, and not to the one of the game.
            BinOpKind::Ampersand2 | BinOpKind::Vbar2 => by_operands(Operator::Logical),
            // Strings add up to a string, which an element is taken for
            // next to one. A number and anything add up to a number.
            BinOpKind::Plus => by_operands(Operator::Add),
            // A number times anything is anything, as a string times a
            // number is a string.
            BinOpKind::Asterisk => by_operands(Operator::Multiply),
            BinOpKind::Minus
            | BinOpKind::Slash
            | BinOpKind::Percent
            | BinOpKind::Circumflex
            | BinOpKind::Vbar
            | BinOpKind::Ampersand
            | BinOpKind::Lt2
            | BinOpKind::Gt2 => user(Number),
            BinOpKind::Colon2 => user(Pair),
            BinOpKind::Colon => user(Slice),
            // An assignment is a value of the type of its variable.
            op if is_assignment(op) => {
                let Expr::NameRef(name) = node.lhs.lookup(self.script_db) else { return None };
                user(match (self.static_var(name.decl?)?, op) {
                    (NumericVar, _) => Number,
                    (StringVar, BinOpKind::Eq | BinOpKind::PlusEq) => String,
                    (ArrayVar, BinOpKind::Eq) => Array,
                    (RefVar, BinOpKind::Eq) => Form,
                    // Nothing adds to an array or to a form.
                    _ => return None,
                })
            }
            _ => None,
        }
    }

    /// What the compiler takes a call for, which is what is called is
    /// registered to return, or returns first if the script declares it.
    fn static_call(&self, node: &CallExpr) -> Option<(StaticTy, DeclSource)> {
        let db = self.doc.db;
        if let Some((variable, _)) = self.called_variable(node) {
            return self.static_return(variable.decl?, node);
        }

        let (name, pos) = match node.lhs.lookup(self.script_db) {
            Expr::NameRef(x) => (x, NamePos::Callee),
            Expr::Field(x) => match x.field.lookup(self.script_db) {
                Expr::NameRef(name) => (name, NamePos::Method),
                _ => return None,
            },
            _ => return None,
        };
        let command = match self.global(&name.name, pos)? {
            Global::Command(x) => x,
            // A script is called for anything. Where it is not loaded, the
            // name is of a command that has it, if there is one.
            Global::Script(..)
                if pos == NamePos::Callee && !db.commands.contains_key(&fold_name(&name.name)) =>
            {
                return Some((StaticTy::Ambiguous, DeclSource::User));
            }
            _ => return None,
        };
        let ty = match command.returns {
            // A command that calls a function is what the function is, and
            // anything with what is no function of the script.
            _ if command.decl.callee.is_some() => StaticTy::Ambiguous,
            Returns::String => StaticTy::String,
            Returns::Array => StaticTy::Array,
            Returns::Number => StaticTy::Number,
            Returns::Form => StaticTy::Form,
            Returns::Ambiguous => StaticTy::Ambiguous,
        };
        // A plugin is the one that is loaded, which is what says what its
        // commands return.
        let is_plugin = db[command.source].is_plugin;
        Some((ty, if is_plugin { DeclSource::Bundled } else { DeclSource::User }))
    }

    /// The variable of the script that a call runs what is in: the one that
    /// is called, or the one that a command like `Call` is to call, on a
    /// reference or not. With it is where the arguments start that the
    /// compiler checks against the parameters of a function, which it does
    /// for no command but `Call`.
    fn called_variable(&self, node: &CallExpr) -> Option<(&'a NameRef, Option<usize>)> {
        let script_db = self.script_db;
        let (name, pos) = match node.lhs.lookup(script_db) {
            Expr::NameRef(x) if x.decl.is_some() => return Some((x, Some(0))),
            Expr::NameRef(x) => (x, NamePos::Callee),
            Expr::Field(x) => match x.field.lookup(script_db) {
                Expr::NameRef(name) => (name, NamePos::Method),
                _ => return None,
            },
            _ => return None,
        };

        let Global::Command(command) = self.global(&name.name, pos)? else { return None };
        let callee = command.decl.callee?;
        match node.args.get(callee.index)?.lookup(script_db) {
            Expr::NameRef(x) if x.decl.is_some() => {
                Some((x, (callee.index == 0).then_some(callee.first_arg)))
            }
            _ => None,
        }
    }

    /// The name of the variable whose function a call runs, in parentheses
    /// or not.
    fn called_function(&self, node: ExprId) -> Option<&'a str> {
        match node.lookup(self.script_db) {
            Expr::Paren(x) => self.called_function(x.expr),
            Expr::Call(x) => Some(&self.called_variable(x)?.0.name),
            _ => None,
        }
    }

    /// The function that the compiler knows a variable to hold where the
    /// variable is used: the one that the variable is declared with, on its
    /// own. The compiler knows of it once it is through with the function,
    /// so that a call in the function itself is one of anything.
    fn function_at(&self, name: NameId, used: &Node) -> Option<BlockOrExpr> {
        let script_db = self.script_db;
        let lambda = script_db.var_decls.iter().find(|x| x.name == name).and_then(|x| {
            match x.init?.lookup(script_db) {
                Expr::Lambda(x) => Some((x.block_or_expr, x.node.syntax())),
                _ => None,
            }
        });
        let function = || {
            script_db.stmts.iter().find_map(|x| match x {
                Stmt::FnDecl(x) if x.name == Some(name) => {
                    Some((BlockOrExpr::Block(x.block), x.node.syntax()))
                }
                _ => None,
            })
        };
        let (body, function) = lambda.or_else(function)?;

        let is_in_it = (function.offset..function.end()).contains(&used.offset);
        (!is_in_it).then_some(body)
    }

    /// What the compiler takes a call of a variable for. A variable that
    /// holds a function is called for what the first `return` of the function
    /// has that is a value, and any other one for anything. A function with
    /// `->` has no `return`. What is returned is still an element of an
    /// array where the `return` has one, and no value of what is in it.
    ///
    /// That leaves no function to be looked into for what it returns while
    /// it is looked into: a name is of what is declared before it.
    fn static_return(&self, name: NameId, call: &CallExpr) -> Option<(StaticTy, DeclSource)> {
        let Some(body) = self.function_at(name, call.node.syntax()) else {
            return Some((StaticTy::Ambiguous, DeclSource::User));
        };
        let mut returned = vec![];
        if let BlockOrExpr::Block(block) = body {
            self.returned(block, &mut returned);
        }

        let mut values = returned.into_iter().map(|x| self.static_ty(x));
        match values.find(|x| !matches!(x, Some((StaticTy::Nothing, _)))) {
            Some(ty) => ty.map(|(ty, source)| (ty.returned(), source)),
            None => Some((StaticTy::Nothing, DeclSource::User)),
        }
    }

    /// The values that the `return`s of a block have, in the order of the
    /// text. A function in the block has its own.
    fn returned(&self, block: BlockId, values: &mut Vec<ExprId>) {
        for stmt in &block.lookup(self.script_db).stmts {
            self.returned_by(*stmt, values);
        }
    }

    fn returned_by(&self, stmt: StmtId, values: &mut Vec<ExprId>) {
        match stmt.lookup(self.script_db) {
            Stmt::Return(x) => values.extend(x.expr),
            Stmt::Block(x) => self.returned(*x, values),
            Stmt::For(x) => self.returned(x.block, values),
            Stmt::ForRange(x) => self.returned(x.block, values),
            Stmt::While(x) => self.returned(x.block, values),
            Stmt::If(x) => {
                self.returned(x.true_branch, values);
                match x.false_branch {
                    Some(ElseBranch::Block(x)) => self.returned(x, values),
                    Some(ElseBranch::If(x)) => self.returned_by(x, values),
                    None => (),
                }
            }
            Stmt::Match(x) => x.arms.iter().for_each(|x| self.returned(x.block, values)),
            Stmt::FnDecl(_) | Stmt::VarDecl(_) | Stmt::Break(_) | Stmt::Continue(_) => (),
            Stmt::Expr(_) => (),
        }
    }

    /// The function of a call that has no value for the compiler, and
    /// whether it is one with `->`. Parentheses have what is in them, and a
    /// `?:` of two such calls is one more.
    fn valueless(&self, node: ExprId) -> Option<(&'a str, bool)> {
        match node.lookup(self.script_db) {
            Expr::Paren(x) => self.valueless(x.expr),
            Expr::Ternary(x) => {
                self.valueless(x.false_expr)?;
                self.valueless(x.true_expr?)
            }
            Expr::Call(x) => {
                let (variable, _) = self.called_variable(x)?;
                let (StaticTy::Nothing, _) = self.static_return(variable.decl?, x)? else {
                    return None;
                };
                let function = self.function_at(variable.decl?, x.node.syntax())?;
                let is_arrow = matches!(function, BlockOrExpr::Expr(_));
                Some((&variable.name, is_arrow))
            }
            _ => None,
        }
    }

    /// Reports the calls that have no value for the compiler where one is
    /// asked of them: every operand, condition and initializer, and so on.
    /// That is no statement, no value of a `return` and no only element of
    /// an array, and nothing else that is left out here.
    ///
    /// The compiler takes what a function returns from its first `return`
    /// with a value. A function with `->` has none, and returns its value
    /// all the same: that the compiler has no use for it is not what the
    /// script says.
    fn valueless_calls(&mut self) {
        let script_db = self.script_db;
        let mut uses = vec![];

        for expr in &script_db.exprs {
            match expr {
                Expr::Bin(x) => match x.op {
                    BinOpKind::Unknown => (),
                    // What is looked for in an array is anything, and each
                    // value of a list is compared with it.
                    BinOpKind::In | BinOpKind::NotIn => match x.rhs.lookup(script_db) {
                        Expr::LitArr(list) => {
                            uses.push(x.lhs);
                            uses.extend(&list.exprs);
                        }
                        _ => uses.push(x.rhs),
                    },
                    op if is_assignment(op) => uses.push(x.rhs),
                    _ => uses.extend([x.lhs, x.rhs]),
                },
                Expr::Unary(x) if x.op != UnaryOpKind::Unknown => uses.push(x.operand),
                Expr::Ternary(x) => {
                    uses.push(x.cond);
                    // Two branches without a value are fine with each other.
                    let branches = [x.true_expr.unwrap_or(x.cond), x.false_expr];
                    if !branches.iter().all(|x| self.valueless(*x).is_some()) {
                        uses.extend(branches);
                    }
                }
                Expr::Subscript(x) => uses.extend([x.lhs, x.subscript]),
                Expr::Call(x) => {
                    if let Expr::Field(field) = x.lhs.lookup(script_db) {
                        uses.push(field.lhs);
                    }
                    // The parameters of a function of the script have their
                    // types, and the ones of a command might take anything.
                    if let Some((function, Some(first))) = self.called_variable(x)
                        && function
                            .decl
                            .is_some_and(|name| self.function_at(name, x.node.syntax()).is_some())
                    {
                        uses.extend(x.args.iter().skip(first));
                    }
                }
                Expr::Str(x) => {
                    let shards = x.shards.iter().map(|x| x.lookup(script_db));
                    uses.extend(shards.filter_map(|x| match x {
                        StrShard::Expr { expr, .. } => Some(*expr),
                        StrShard::Str { .. } => None,
                    }));
                }
                // The elements of an array are fine with each other when
                // none of them has a value.
                Expr::LitArr(x) if x.exprs.iter().any(|x| self.valueless(*x).is_none()) => {
                    uses.extend(&x.exprs);
                }
                Expr::LitMap(x) => uses.extend(x.kv_pairs.iter().flat_map(|x| [x.0, x.1])),
                _ => (),
            }
        }
        for stmt in &script_db.stmts {
            match stmt {
                Stmt::If(x) => uses.push(x.cond),
                Stmt::While(x) => uses.push(x.cond),
                Stmt::For(x) => uses.extend(x.cond),
                // In brackets the variables are of whatever there is at run
                // time.
                Stmt::ForRange(x) if matches!(x.pat, Pat::VarDecl(_)) => uses.push(x.iterable),
                _ => (),
            }
        }
        uses.extend(script_db.var_decls.iter().filter_map(|x| x.init));

        let mut calls =
            uses.into_iter().filter_map(|x| Some((x, self.valueless(x)?))).collect_vec();
        calls.sort_by_key(|x| x.0.node(script_db).map(|x| x.syntax().offset));
        calls.dedup_by_key(|x| x.0);
        for (call, (name, is_arrow)) in calls {
            let msg = if is_arrow {
                format!(
                    "xNVSE's compiler has no value for a call of '{name}', which is declared with \
                     '->': it takes one from a 'return' in braces alone"
                )
            } else {
                format!("A call of '{name}' has no value: no 'return' of '{name}' has one")
            };
            self.report(call, msg, DeclSource::User);
        }
    }

    /// Reports the `return`s of a function that have something else than
    /// its first one with a value has, which is what the compiler takes the
    /// function to return. Any other `return` has what converts to that, or
    /// the script doesn't compile: a string is no number, and what is
    /// anything to the compiler is nothing else to it, as nothing else is
    /// anything.
    ///
    /// A function is called for anything while it is declared, so that one
    /// that calls itself returns anything where that is all it returns, and
    /// where an operator makes anything of it.
    fn returned_values(&mut self) {
        let script_db = self.script_db;
        let items = script_db.items.iter().filter_map(|x| match x {
            Item::FnDecl(x) => Some(x.block),
            _ => None,
        });
        let stmts = script_db.stmts.iter().filter_map(|x| match x {
            Stmt::FnDecl(x) => Some(x.block),
            _ => None,
        });
        let lambdas = script_db.exprs.iter().filter_map(|x| match x {
            Expr::Lambda(LambdaExpr { block_or_expr: BlockOrExpr::Block(x), .. }) => Some(*x),
            _ => None,
        });

        let mut mismatched = vec![];
        for block in items.chain(stmts).chain(lambdas) {
            let mut values = vec![];
            self.returned(block, &mut values);

            let mut first = None;
            for value in values {
                let Some((ty, source)) = self.static_ty(value) else {
                    // What is not known might be the first value, and then
                    // nothing is known of the ones after it.
                    if first.is_none() {
                        break;
                    }
                    continue;
                };
                match (first, ty.returned()) {
                    // A call without a value is no first value.
                    (None, StaticTy::Nothing) => (),
                    (None, ty) => first = Some((ty, source)),
                    (Some((first, first_source)), ty) if !ty.is_returned_with(first) => {
                        mismatched.push((value, first, ty, source.least_trusted(first_source)));
                    }
                    (Some(_), _) => (),
                }
            }
        }

        mismatched.sort_by_key(|x| x.0.node(script_db).map(|x| x.syntax().offset));
        for (value, first, ty, source) in mismatched {
            use StaticTy::*;
            // A variable has the type that it is declared with, whatever is
            // put in it.
            let hint = match (first, ty) {
                (Ambiguous | Element | AssignableString, _) => {
                    ". Put the value of the first one in a variable, which has a type"
                }
                (_, Ambiguous) | (Ref, Form) => {
                    ". Put the value in a variable first, which has a type"
                }
                _ => "",
            };
            let msg = format!(
                "A 'return' can't have {} where the first one of the function has {}: xNVSE's \
                 compiler takes the first for what the function returns{hint}",
                returned_as(ty),
                returned_as(first),
            );
            self.report(value, msg, source);
        }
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
                    .or_else(|| self.zero_guards(x.lhs, x.rhs))
                    .or_else(|| self.zero_guards(x.rhs, x.lhs))
                    .unwrap_or_default();
                if x.op == BinOpKind::Eq2 { guards } else { guards.invert() }
            }
            Expr::NameRef(x) => match x.decl {
                Some(name) => Guards {
                    on_true: vec![Narrow::Subtract(name, absent())],
                    on_false: vec![Narrow::Nothing(name)],
                },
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
        let pos = if receiver.is_some() { NamePos::Method } else { NamePos::Callee };
        let decl = self.declared_fn(name, pos)?;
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

    /// Guards from comparing a variable with 0, which is what `null` is. No
    /// form is equal to it, and what holds nothing is.
    fn zero_guards(&self, variable: ExprId, zero: ExprId) -> Option<Guards> {
        let name = self.expr_local(variable)?;
        self.is_zero(zero).then(|| Guards {
            on_true: vec![Narrow::Nothing(name)],
            on_false: vec![Narrow::Subtract(name, absent())],
        })
    }

    fn is_zero(&self, node: ExprId) -> bool {
        match node.lookup(self.script_db) {
            Expr::Paren(x) => self.is_zero(x.expr),
            Expr::Literal(Literal::Null(_)) => true,
            Expr::Literal(Literal::Number(x)) => x.value == 0.0,
            _ => false,
        }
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

    /// The command that a call runs, if that is what the name it calls is.
    fn declared_fn(&self, name_ref: &NameRef, pos: NamePos) -> Option<FnDeclRef> {
        match self.global(&name_ref.name, pos)? {
            Global::Command(x) => Some(x.decl.clone()),
            Global::Script(..) | Global::Form(_) | Global::Unknown(_) => None,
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
            let name = narrow.name();
            let before = &self.entry(&env, name).ty;
            let mut ty = narrow.of(before);
            // A condition that is true of no variable that holds nothing is
            // at odds with a flow that says the variable holds nothing. The
            // script has the condition for a reason, which is not known
            // here, and what it guards goes by the condition.
            if before.is_none() && ty.is_never() {
                ty = narrow.of(&self.declared_ty(name));
            }
            // An impossible branch proves nothing worth reporting on. One
            // that only leaves nothing is impossible as well, unless nothing
            // is what its condition is true for: that a variable holds none
            // of some forms says that it holds another one, and what leaves
            // none rests on what the variable was said to hold.
            let is_possible = match narrow {
                Narrow::Nothing(_) => !ty.is_never(),
                Narrow::Intersect(..) | Narrow::Subtract(..) => !ty.is_nothing(),
            };
            if is_possible && ty != self.entry(&env, name).ty {
                // The condition alone proves a variable that holds nothing,
                // wherever its value came from.
                let source = match narrow {
                    Narrow::Nothing(_) if ty.is_nothing() => DeclSource::User,
                    _ => self.entry(&env, name).source,
                };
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
        let mut declared = self.declared_ty(name);
        // A number is the ID of a form to a `ref` variable.
        let mut stored = if takes_form_ids(&declared) {
            expr_ty.ty.stored_in_ref().intersect(&declared)
        } else {
            expr_ty.ty.intersect(&declared)
        };
        // What is stored in a `string` variable is a string, even where it
        // comes from a variable that holds none: that one reads as an empty
        // string.
        if !declared.is_any() && declared.overlaps(&Ty::string()) {
            declared = declared.diff(&Ty::none());
            stored = stored.diff(&Ty::none());
        }

        let ty = if stored.is_never() { declared } else { stored }.without_elements();

        let mut env = mem::take(&mut self.env);
        self.set_entry(&mut env, name, EnvEntry { ty, guarded: false, source: expr_ty.source });
        self.env = env;
    }

    /// A number without a `.` is a whole one, which is 32 bits to the type
    /// checker of the compiler. One with a `.` is as large as a `double`.
    ///
    /// The parser of the compiler alone reads the parameter of a block and
    /// the duration of a `ShowMessage` statement, which are as large as they
    /// get.
    fn whole_number(&mut self, node: &NumberLiteral) {
        let Some(token) = node.node.literal() else { return };
        if token.text(&self.doc.text).contains('.') || node.value <= f64::from(u32::MAX) {
            return;
        }

        let Some(parent) = node.node.syntax().parent() else { return };
        let is_read_by_parser = match parent.kind {
            NodeKind::BLOCK_TYPE_ITEM => true,
            NodeKind::ARG_LIST => {
                let stmt = parent.parent().and_then(|call| call.parent());
                stmt.is_some_and(|x| is_show_message(&x, &self.doc.text))
            }
            _ => false,
        };
        if !is_read_by_parser {
            let msg = format!("a number without a '.' can't be more than {}", u32::MAX);
            self.report_span((token.offset, token.len), msg);
        }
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

    /// Reports what the compiler has against a part of the script that is no
    /// node, and that rests on nothing but the script.
    fn report_span(&mut self, (offset, len): (u32, u32), msg: String) {
        if self.quiet == 0 {
            let (source, is_warning) = (DeclSource::User, false);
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
    ) -> bool {
        let ty = self.checked_ty(node, &expr_ty.ty);
        let fits = ty.reaches(target, kind);
        if !fits {
            // A compound assignment is checked for what it makes, at its
            // right side, which is no `null` then whatever the node is.
            let is_zero = *ty == Ty::number_lit(0.0);
            let note = if is_zero { self.null_note(&[node]) } else { "" };
            let (from, to) = (ty.kind(), target.kind());
            let msg = format!("Cannot convert from {from} to {to}{note}");
            self.report(node, msg, source.least_trusted(expr_ty.source));
        }
        fits
    }

    /// The type that a value is checked as for its kind. A variable that
    /// holds nothing where it is read is still of the kind that it is
    /// declared as, which is all that NVSE compiles it by: nothing alone has
    /// no kind to check.
    fn checked_ty<'b>(&self, node: ExprId, ty: &'b Ty) -> Cow<'b, Ty> {
        match self.expr_local(node) {
            Some(name) if ty.is_none() => Cow::Owned(self.declared_ty(name)),
            _ => Cow::Borrowed(ty),
        }
    }

    fn checked(&self, node: ExprId, expr_ty: &ExprTy) -> ExprTy {
        ExprTy { ty: self.checked_ty(node, &expr_ty.ty).into_owned(), ..expr_ty.clone() }
    }

    /// An operand of an operator, which goes by its kind.
    fn operand(&mut self, node: ExprId) -> ExprTy {
        let expr_ty = self.expr(node);
        self.checked(node, &expr_ty)
    }

    /// Checks a value that NVSE needs to be something: a form that a command
    /// is called on, or an array or a string that an element is taken of.
    /// What is of another kind is said to be that, and nothing more.
    fn check_held(
        &mut self,
        node: ExprId,
        expr_ty: &ExprTy,
        target: &Ty,
        source: DeclSource,
        of: &str,
    ) {
        let has_kind = !self.checked_ty(node, &expr_ty.ty).is_none();
        if has_kind && !self.check(node, expr_ty, target, Target::Value, source) {
            return;
        }
        self.check_something(node, expr_ty, of);
    }

    /// Reports a value that is nothing where NVSE has no use for nothing.
    /// NVSE has an error for a command that is called on no form, and for an
    /// element of no array or of a `string` variable that holds no string:
    /// the error is all that the script does there.
    ///
    /// Only what is nothing for sure is reported, which the script alone
    /// proves: a `null` that it stores, or a condition that is true for
    /// nothing else.
    fn check_something(&mut self, node: ExprId, expr_ty: &ExprTy, of: &str) {
        if expr_ty.ty.is_none() {
            let what = match self.expr_local(node) {
                Some(name) => format!("'{}' holds nothing", name.lookup(self.script_db).name),
                None => "This is nothing".to_string(),
            };
            let msg = format!("{what} here: NVSE has an error in place of {of}");
            self.report(node, msg, expr_ty.source);
        }
    }

    fn check_operand(&mut self, node: ExprId, expr_ty: &ExprTy, target: &Ty) {
        self.check(node, expr_ty, target, Target::Value, DeclSource::User);
    }

    /// Reports the operands that an operator has no rule for, at `node`:
    /// the operator, or the value of a list that an `in` compares.
    fn check_operator(
        &mut self,
        node: ExprId,
        operands: [ExprId; 2],
        valid: bool,
        lhs: &ExprTy,
        rhs: &ExprTy,
    ) {
        if !valid {
            let (a, b) = (lhs.ty.kind(), rhs.ty.kind());
            let note = self.null_note(&operands);
            let msg = format!("Invalid operand types {a} and {b}{note}");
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
                self.sink_stored(var_decl.name, &expr_ty);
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
                // That the compiler has no value for a call says more than
                // that the call returns nothing, and is said for it.
                let is_nothing = expr_ty.ty == Ty::void() && self.valueless(node).is_some();
                if is_nothing { ExprTy::any() } else { expr_ty }
            }
            Expr::Paren(x) => self.expr(x.expr),
            Expr::Lambda(x) => self.expr_lambda(x, node),
            // A name is kept as what it is of, and not as what this place
            // has of it.
            Expr::NameRef(x) => return self.name_ref(x, node),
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
                Literal::Number(x) => {
                    self.whole_number(x);
                    Ty::number_lit(x.value)
                }
                Literal::Bool(x) => Ty::bool_lit(x.value),
                // The number 0 to the compiler, wherever it is written: a
                // `ref` variable takes it as it takes any number.
                Literal::Null(_) => Ty::number_lit(0.0),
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
        if is_assignment(node.op) && self.assigned_script(node.lhs) {
            // What the name is then is not what it is here, and the value
            // has what else is wrong with it.
            self.expr(node.rhs);
            self.expr(node.lhs);
            return ExprTy::from(Ty::never());
        }

        match node.op {
            BinOpKind::Eq => {
                let rhs = self.expr(node.rhs);
                let lhs = self.expr(node.lhs);
                self.assign(node, &lhs, &rhs);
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
                let rhs = self.operand(node.rhs);
                let lhs = self.expr(node.lhs);
                let operand = self.checked(node.lhs, &lhs);
                let expr_ty =
                    ExprTy::from(self.arithmetic(compound_op(node.op), id, node, &operand, &rhs));
                self.assign(node, &lhs, &expr_ty);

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
                let lhs = self.operand(node.lhs);
                let rhs = self.operand(node.rhs);
                ExprTy::from(self.arithmetic(node.op, id, node, &lhs, &rhs))
            }
            BinOpKind::Eq2 | BinOpKind::ExclamationEq => {
                let lhs = self.operand(node.lhs);
                let rhs = self.operand(node.rhs);
                self.equality(id, [node.lhs, node.rhs], &lhs, &rhs);
                ExprTy::from(Ty::bool_())
            }
            BinOpKind::In | BinOpKind::NotIn => {
                let lhs = self.operand(node.lhs);
                match node.rhs.lookup(self.script_db) {
                    // The values of a list in brackets are compared with the
                    // left side one by one, and no array is made of them.
                    Expr::LitArr(list) => {
                        for value in &list.exprs {
                            let rhs = self.operand(*value);
                            self.equality(*value, [node.lhs, *value], &lhs, &rhs);
                        }
                    }
                    _ => self.searched_array(node.rhs),
                }
                ExprTy::from(Ty::bool_())
            }
            BinOpKind::Lt | BinOpKind::LtEq | BinOpKind::Gt | BinOpKind::GtEq => {
                let lhs = self.operand(node.lhs);
                let rhs = self.operand(node.rhs);
                self.upper_bound(&lhs, comparison_operand(&rhs.ty));
                self.upper_bound(&rhs, comparison_operand(&lhs.ty));
                let valid = comparison_is_valid(&lhs.ty, &rhs.ty);
                self.check_operator(id, [node.lhs, node.rhs], valid, &lhs, &rhs);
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
                let tv = self.temp(id, Temp::Value);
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
    fn equality(&mut self, id: ExprId, operands: [ExprId; 2], lhs: &ExprTy, rhs: &ExprTy) {
        self.upper_bound(lhs, equality_operand(&rhs.ty));
        self.upper_bound(rhs, equality_operand(&lhs.ty));
        self.check_operator(id, operands, equality_is_valid(&lhs.ty, &rhs.ty), lhs, rhs);
    }

    /// The right side of an `in` without a list, which is an array. It is all
    /// that follows the `in`, whatever binds looser than it: the `b && c` of
    /// `a in b && c`, which is no array.
    fn searched_array(&mut self, node: ExprId) {
        let expr_ty = self.operand(node);
        let target = Ty::any_array();
        self.upper_bound(&expr_ty, target.clone());
        // An element is anything to the compiler, and so no array for it to
        // search, even when it holds one. A call is one where its function
        // returns one.
        if let Some((StaticTy::Element, source)) = self.static_ty(node) {
            let what = match self.called_function(node) {
                Some(name) => format!(
                    "a call of '{name}' for its right side, as '{name}' returns an element of an \
                     array"
                ),
                None => "an element of an array for its right side".into(),
            };
            let msg = format!(
                "An 'in' doesn't take {what}, even one that is an array: put it in an 'array' \
                 variable first"
            );
            return self.report(node, msg, source);
        }
        // What an `in` finds in no array is not known here.
        if expr_ty.ty.reaches(&target.or_nothing(), Target::Value) {
            return;
        }

        let mut msg = format!("Cannot convert from {} to {target}", expr_ty.ty.kind());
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
                let valid = !ty.is_never() || lhs.ty.is_nothing() || rhs.ty.is_nothing();
                self.check_operator(id, [node.lhs, node.rhs], valid, lhs, rhs);
                if ty.is_never() { number_or_string } else { ty }
            }
            BinOpKind::Asterisk => {
                // A string times a number is the string that many times,
                // with the number on either side. Two strings are nothing,
                // and an operand that is nothing is no string either.
                let is_string =
                    |x: &ExprTy| !x.ty.is_nothing() && x.ty.is_subset(&Ty::string().or_nothing());
                let rhs_target = if is_string(lhs) { &number } else { &number_or_string };
                let lhs_target =
                    if is_string(rhs) && !is_string(lhs) { &number } else { &number_or_string };
                self.upper_bound(lhs, lhs_target.clone());
                self.upper_bound(rhs, rhs_target.clone());
                self.check_operand(node.lhs, lhs, lhs_target);
                self.check_operand(node.rhs, rhs, rhs_target);
                if is_string(lhs) || is_string(rhs) {
                    Ty::string()
                } else if lhs.ty.overlaps(&Ty::string()) || rhs.ty.overlaps(&Ty::string()) {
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

    /// Stores what an assignment has for its left side, which is the value of
    /// its right side for `=`, and what the operator makes of both sides for
    /// any other one.
    fn assign(&mut self, node: &BinExpr, lhs: &ExprTy, rhs: &ExprTy) {
        let (target, value) = (node.lhs, node.rhs);
        // The variable might be narrowed, which doesn't change where it stores.
        if let Expr::NameRef(x) = target.lookup(self.script_db)
            && let Some(name) = x.decl
        {
            let declared = self.declared_ty(name);
            let is_function = node.op == BinOpKind::Eq && self.assigned_function(x, name, value);
            if !is_function {
                self.check(value, rhs, &declared, Target::Variable, DeclSource::User);
            }
            self.sink_stored(name, rhs);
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

    /// Warns of the name of a script that something is assigned to, and
    /// returns whether the target of an assignment is one. The compiler looks
    /// a name that no variable has up among the forms, and nothing is assigned
    /// to a form but a global variable. With the script in the load order the
    /// assignment doesn't compile, whatever is assigned.
    ///
    /// It does compile where the script has no form yet and a global variable
    /// has the name, which is not known here: a script has no form when it is
    /// compiled for the first time, or is none of the load order. So this is
    /// a warning, and none at all where a form is known to have the name.
    fn assigned_script(&mut self, target: ExprId) -> bool {
        let Expr::NameRef(name_ref) = target.lookup(self.script_db) else { return false };
        let db = self.doc.db;
        let file_id = match self.global(&name_ref.name, NamePos::Value) {
            Some(Global::Script(file_id, _)) if name_ref.decl.is_none() => file_id,
            _ => return false,
        };
        if db.forms.contains_key(&fold_name(&name_ref.name)) {
            return false;
        }

        let whose = if file_id == self.file_id { "this script" } else { "a script" };
        let msg = format!(
            "'{}' is the name of {whose}, and nothing is assigned to a script: this compiles only \
             where a global variable has the name",
            name_ref.name
        );
        self.warn(name_ref.node.syntax(), msg);

        true
    }

    /// Reports an `=` that has a function for either side, and returns
    /// whether it is one. The compiler makes no variable of one that is
    /// declared with a function: it keeps the function under the name, and
    /// looks it up wherever the name is used. So the name has nothing to
    /// assign to, and no other variable takes a function that is written
    /// where a value is assigned.
    ///
    /// A function is declared with a variable when it is all that the
    /// variable is declared with, and a function that a statement declares
    /// is. Written for a value, it is one in parentheses too, and as the
    /// first branch of a `?:`. The function of another variable is a value
    /// like any other.
    fn assigned_function(&mut self, variable: &NameRef, name: NameId, value: ExprId) -> bool {
        let syntax = variable.node.syntax();
        let name_text = &variable.name;

        let msg = if self.function_at(name, syntax).is_some() {
            format!(
                "'{name_text}' holds the function that it is declared with, and can't be assigned \
                 to"
            )
        } else if let Some((StaticTy::Lambda, _)) = self.static_ty(value)
            // Any other variable has the error of a value that it doesn't
            // take.
            && self.static_var(name) == Some(StaticTy::RefVar)
        {
            format!(
                "A variable takes a function where it is declared, and nowhere else: declare \
                 another one with the function, and assign that to '{name_text}'"
            )
        } else {
            return false;
        };
        self.report_at(syntax, msg, DeclSource::User, false);

        true
    }

    fn expr_unary(&mut self, node: &UnaryExpr, id: ExprId) -> ExprTy {
        let operand = self.expr(node.operand);
        match node.op {
            UnaryOpKind::Dollar => ExprTy::from(Ty::string()),
            UnaryOpKind::NumSign => {
                let target = Ty::number().union(&Ty::string());
                self.upper_bound(&operand, target.clone());
                self.check_operand(node.operand, &operand, &target.or_nothing());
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
                self.check_held(
                    node.operand,
                    &operand,
                    &target,
                    DeclSource::User,
                    "an element of it",
                );
                element_of(&operand)
            }
            UnaryOpKind::Ampersand => {
                let tv = self.temp(id, Temp::Value);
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
    /// which is no longer the value the flow knew it by. The compiler takes
    /// a `ref` for the operand as well, which stays one.
    fn increment(&mut self, node: ExprId, operand: &ExprTy) -> ExprTy {
        if self.assigned_script(node) {
            return ExprTy::from(Ty::never());
        }

        let target = Ty::number().union(&Ty::ref_()).or_nothing();
        self.upper_bound(operand, target.clone());
        self.check_operand(node, operand, &target);

        let ty = self.checked_ty(node, &operand.ty);
        let is_ref = !ty.is_nothing() && ty.is_subset(&Ty::ref_().or_nothing());
        let expr_ty = ExprTy::from(if is_ref { Ty::ref_() } else { Ty::number() });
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

        let tv = self.temp(id, Temp::Value);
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
            let command = db.commands.get(&fold_name(&x.name));
            Some((x, command.filter(|x| !db[x.source].is_plugin)?))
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

        self.check_held(node.lhs, &lhs, &array_or_string(), DeclSource::User, "an element of it");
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

                let binding = self.global_binding(name, NamePos::Method);
                let target = match &binding {
                    NameBinding::Fn(decl) => decl.receiver.clone().map(|x| (x, decl.source)),
                    _ => None,
                };
                let (target, source) = target.unwrap_or((Ty::ref_(), DeclSource::User));
                let of = "a command that is called on it";
                self.check_held(x.lhs, &receiver, &target, source, of);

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
                let binding = self.binding(name, NamePos::Callee);
                let callee = self.binding_ty(&binding, name);
                self.inferred.insert(node.lhs, callee.clone());

                (binding, callee, None)
            }
            _ => (NameBinding::Unknown, self.expr(node.lhs), None),
        };

        // A variable and a script are called with values. Any other name
        // might be the one of a command, which a plugin that isn't known
        // here might have, and only a command is called on a reference.
        let is_command = match node.lhs.lookup(self.script_db) {
            Expr::Field(_) => true,
            Expr::NameRef(_) => !matches!(binding, NameBinding::Local(_) | NameBinding::Script(_)),
            _ => false,
        };
        let arg = if is_command { Self::expr_or_name } else { Self::expr };
        let args = node.args.iter().map(|x| arg(self, *x)).collect_vec();
        match &binding {
            NameBinding::Fn(decl) => self.declared_call(decl, receiver.as_ref(), node, &args, id),
            _ => {
                let callee = self.instance(&binding, callee, node.lhs);
                self.call_value(&callee, node, &args, 0, id)
            }
        }
    }

    /// An expression where a name might be no name of a value: an argument
    /// of a command, which takes a value of some of its parameters by a name
    /// that the game has for it, like an actor value or an axis, and the
    /// parameter of a block, which is a form by its name. So the name of a
    /// command is not said to be [one that isn't called](Self::name_ref)
    /// there.
    fn expr_or_name(&mut self, node: ExprId) -> ExprTy {
        let Expr::NameRef(name) = node.lookup(self.script_db) else { return self.expr(node) };
        if self.spend() {
            return ExprTy::any();
        }

        let binding = self.binding(name, NamePos::Value);
        self.named(&binding, name, node)
    }

    /// A call of a value with the arguments from `first_arg` on, which is
    /// what proves that the value is a function.
    fn call_value(
        &mut self,
        function: &ExprTy,
        node: &CallExpr,
        args: &[ExprTy],
        first_arg: usize,
        id: ExprId,
    ) -> ExprTy {
        self.upper_bound(function, any_function());
        let sig = function.ty.as_func();
        if let Some(sig) = sig {
            self.check_function_args(sig, node, args, first_arg);
        }
        let args = &args[first_arg.min(args.len())..];
        for (i, arg) in args.iter().enumerate() {
            self.sink(arg, function.tv.as_ref().and_then(|x| x.param(i)));
        }

        match sig {
            Some(sig) if !sig.generics.is_empty() => {
                let mut inst = Instance::new(id, CallSig::Function, &sig.generics);
                for (i, arg) in args.iter().enumerate() {
                    if let Some(param) = sig.at(i) {
                        self.bind_arg(param, arg, &arg.ty, &mut inst);
                    }
                }
                self.instantiate_ret(&sig.ret, &inst)
            }
            _ => ExprTy::new(
                sig.map(|x| x.ret.clone()).unwrap_or(Ty::Any),
                function.tv.as_ref().and_then(|x| x.ret()),
            ),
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

        // An argument is matched with a parameter by its kind, and is what
        // it is where it flows into one.
        let checked =
            node.args.iter().zip(args).map(|(x, arg)| self.checked(*x, arg)).collect_vec();
        let params = self.match_args(&decl.sig, node, &checked);
        self.check_args(decl, &params, node, args);

        let mut inst = Instance::new(id, CallSig::Command, &decl.sig.generics);
        for (i, param) in &params {
            self.bind_arg(param, &args[*i], &checked[*i].ty, &mut inst);
        }
        let expr_ty = self.instantiate_ret(&decl.sig.ret, &inst);
        let expr_ty = ExprTy { ty: decl::returned(expr_ty.ty), ..expr_ty }.with_source(decl.source);

        let Some(callee) = decl.callee else { return expr_ty };
        let Some(function) = args.get(callee.index) else { return expr_ty };
        // Calling through a command proves a function the same way.
        let returned = self.call_value(function, node, args, callee.first_arg, id);
        if callee.returns { returned.with_source(function.source) } else { expr_ty }
    }

    /// The parameter each argument goes to, the way NVSE's compiler matches
    /// them: an argument that doesn't fit an optional parameter moves on to the
    /// next parameter. Arguments past the last parameter go nowhere, and
    /// neither do string variables passed by ID, which fit a number without
    /// being one.
    fn match_args<'b>(
        &self,
        sig: &'b FunctionSignature,
        node: &CallExpr,
        args: &[ExprTy],
    ) -> Vec<(usize, &'b Ty)> {
        let mut params = sig.params.iter();
        let mut matched = vec![];
        for (i, arg) in args.iter().enumerate() {
            loop {
                // What takes the rest takes every argument that's left.
                let (param, is_optional) = match (params.next(), &sig.rest) {
                    (Some(param), _) => (&param.ty, param.optional),
                    (None, Some(rest)) => (rest, false),
                    (None, None) => break,
                };
                let target = param_target(&param.erased());
                if arg.ty.reaches(&target, Target::Value) {
                    matched.push((i, param));
                    break;
                }
                if self.is_string_id(node.args[i], &target) {
                    break;
                }
                // The parameter has to take the argument, and so reports it.
                if !is_optional {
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
        params: &[(usize, &Ty)],
        node: &CallExpr,
        args: &[ExprTy],
    ) {
        for (i, param) in params {
            let target = param_target(&param.erased());
            self.check(node.args[*i], &args[*i], &target, Target::Value, decl.source);
        }
    }

    /// Numeric parameters also accept string variables, as old string commands
    /// took strings by integer ID.
    fn is_string_id(&self, node: ExprId, target: &Ty) -> bool {
        target.overlaps(&Ty::number())
            && self
                .expr_local(node)
                .is_some_and(|x| self.static_var(x) == Some(StaticTy::StringVar))
    }

    /// Reports arguments to a function that is called as a value, each at
    /// the parameter of its position: the ones after the last go to what
    /// takes the rest, if the function has that.
    fn check_function_args(
        &mut self,
        sig: &FunctionSignature,
        node: &CallExpr,
        args: &[ExprTy],
        first_arg: usize,
    ) {
        for (i, arg) in args.iter().enumerate().skip(first_arg) {
            if let Some(param) = sig.at(i - first_arg) {
                // No call says what a type parameter is before its arguments
                // are matched.
                self.check_operand(node.args[i], arg, &param.erased());
            }
        }
    }

    /// The type variable of a type parameter at a call that instantiates
    /// its signature.
    fn generic_tv(&self, inst: &Instance<'_>, param: &TyParam) -> Option<TyVar> {
        let index = u8::try_from(inst.index_of(param)?).ok()?;
        Some(self.temp(inst.id, Temp::Generic(inst.sig, index)))
    }

    /// Matches a value going into a declared type. `kind` is the type that
    /// the value is matched by, see [`Self::checked_ty`].
    fn bind_arg(&mut self, pat: &Ty, arg: &ExprTy, kind: &Ty, inst: &mut Instance<'_>) {
        self.upper_bound(arg, taken_by(pat));
        for param in pat.params() {
            self.bind_param(param, arg, kind, inst);
        }

        if let Some(array) = pat.as_array()
            && (array.key.is_some() || array.elem.has_params())
        {
            if let (Some(key), Some(arg_array)) = (&array.key, arg.ty.as_array())
                && let Some(index) = inst.index_of(key)
            {
                let kinds = &mut inst.bound[index].kinds;
                *kinds = Some(kinds.map_or(arg_array.kinds, |x| x | arg_array.kinds));
                let key_ty = arg_array.kinds.key();
                self.bind_param(key, &ExprTy::from(key_ty.clone()), &key_ty, inst);
            }
            let elem = element_of(arg);
            self.bind_arg(&array.elem, &elem, &elem.ty, inst);
            // The function can write the array it's given.
            self.bind_tv(&array.elem, arg.tv.as_ref().and_then(|x| x.elem()), inst);
        }

        if let Some(pair) = pat.as_pair()
            && (pair.key.has_params() || pair.value.has_params())
        {
            let arg_pair = arg.ty.as_pair();
            let key = ExprTy::from(arg_pair.map_or(Ty::Any, |x| x.key.clone()));
            let value = arg_pair.map_or(Ty::Any, |x| x.value.clone());
            let value = ExprTy::new(value, arg.tv.as_ref().and_then(|x| x.elem()));
            self.bind_arg(&pair.key, &key, &key.ty, inst);
            self.bind_arg(&pair.value, &value, &value.ty, inst);
        }

        if let Some(sig) = pat.as_func() {
            let tv = arg.tv.as_ref();
            // The function that is passed is called with what is declared.
            for (i, param) in sig.params.iter().enumerate() {
                self.bind_tv(&param.ty, tv.and_then(|x| x.param(i)), inst);
            }
            let ret = ExprTy::new(Ty::Any, tv.and_then(|x| x.ret()));
            self.bind_arg(&sig.ret, &ret, &ret.ty, inst);
        }
    }

    /// Passes a value for a type parameter of the signature.
    fn bind_param(&mut self, param: &TyParam, arg: &ExprTy, kind: &Ty, inst: &mut Instance<'_>) {
        let Some(index) = inst.index_of(param) else { return };
        let bound = &mut inst.bound[index];
        bound.ty = Some(bound.ty.take().unwrap_or(Ty::never()).union(&arg.ty.widened()));
        bound.matched = Some(bound.matched.take().unwrap_or(Ty::never()).union(kind));
        self.sink(arg, self.generic_tv(inst, param));
    }

    /// Matches a declared type going into a type variable.
    fn bind_tv(&mut self, pat: &Ty, tv: Option<TyVar>, inst: &Instance<'_>) {
        let Some(tv) = tv else { return };
        if !pat.has_params() {
            return self.lower_bound(pat.clone(), tv);
        }
        // What goes by a type parameter is what it is at the call.
        let pat = &pat.matched(&|x| inst.arg_of(x));

        for param in pat.params() {
            if let Some(from) = self.generic_tv(inst, param) {
                self.subtype(from, tv.clone());
            }
        }
        // What the type is besides its parameters and its array, whose
        // elements go into the type variable of their own.
        self.lower_bound(pat.without_params().diff(&Ty::any_array()), tv.clone());

        if let Some(array) = pat.as_array() {
            let bound = array.key.as_ref().and_then(|x| inst.arg_of(x));
            let kinds = bound.and_then(|x| x.kinds).unwrap_or(array.kinds);
            self.lower_bound(Ty::arrays(kinds, Ty::Any), tv.clone());
            self.bind_tv(&array.elem, tv.elem(), inst);
        }
        // The value of a pair is where an element of an array is.
        if let Some(pair) = pat.as_pair()
            && pair.value.has_params()
        {
            self.bind_tv(&pair.value, tv.elem(), inst);
        }
        if let Some(sig) = pat.as_func()
            && sig.ret.has_params()
        {
            self.bind_tv(&sig.ret, tv.ret(), inst);
        }
    }

    /// What a call returns by a signature, with its type parameters as what
    /// the arguments are of them.
    fn instantiate_ret(&mut self, ret: &Ty, inst: &Instance<'_>) -> ExprTy {
        let ty = ret.subst(&|x| inst.arg_of(x));
        // What goes by a type parameter is what it is at the call.
        let ret = &ret.matched(&|x| inst.arg_of(x));
        // A type parameter that is returned is what is passed for it.
        if let Some(tv) = ret.as_param().and_then(|x| self.generic_tv(inst, x)) {
            return ExprTy::new(ty, Some(tv));
        }
        // An array that the signature says nothing of has no type variable:
        // there is nothing to go into one.
        let says = |x: &ArrayTy| x.kinds != ArrayKinds::ALL || !x.elem.is_any();
        if !ret.has_params() && !ret.as_array().is_some_and(says) {
            return ExprTy::from(ty);
        }

        let tv = self.temp(inst.id, Temp::Ret(inst.sig));
        self.bind_tv(ret, Some(tv.clone()), inst);
        ExprTy::new(ty, Some(tv))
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

        let params = node.params.iter().map(|p| param_ty(p.lookup(self.script_db))).collect();

        ExprTy::new(Ty::func(FunctionSignature::new(params, ret)), Some(tv))
    }

    fn expr_lit_arr(&mut self, node: &LitArr, id: ExprId) -> ExprTy {
        let tv = self.temp(id, Temp::Value);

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
        let tv = self.temp(id, Temp::Value);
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

    /// What a name is bound to where it is: a variable in scope, or what
    /// the name is of all scripts in that position.
    fn binding(&mut self, name_ref: &NameRef, pos: NamePos) -> NameBinding {
        match name_ref.decl {
            Some(name) => NameBinding::Local(name),
            None => self.global_binding(name_ref, pos),
        }
    }

    fn global_binding(&mut self, name_ref: &NameRef, pos: NamePos) -> NameBinding {
        let db = self.doc.db;
        match self.global(&name_ref.name, pos) {
            Some(Global::Command(x)) => NameBinding::Fn(x.decl.clone()),
            Some(Global::Script(file_id, _)) => NameBinding::Script(file_id),
            Some(Global::Form(x)) if db[x.source].is_plugin => NameBinding::PluginForm,
            Some(Global::Form(x)) => NameBinding::Declared(x.ty.clone()),
            Some(Global::Unknown(_)) | None => self.unknown(name_ref),
        }
    }

    /// What a global name is where the file has it. All that the file knows
    /// of another one comes from here, and the names say what the file is
    /// analyzed again for: a script that takes one of them, gives it up, or
    /// is declared as something else.
    fn global(&self, name: &str, pos: NamePos) -> Option<Global<'a>> {
        let key = fold_name(name);
        let global = self.doc.db.global_of(&key, pos);
        self.lookups.borrow_mut().insert(key);

        global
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

    /// A name on its own, which is the name of a value. It is the expression
    /// `id`.
    ///
    /// A command is none: NVSE's compiler has a name on its own for a
    /// variable or a form, and can't resolve the name of a command that no
    /// form has too. That is a warning, as a plugin that isn't known here
    /// might have such a form, and all that is said of the name: what it is
    /// then is not known.
    fn name_ref(&mut self, node: &NameRef, id: ExprId) -> ExprTy {
        let binding = self.binding(node, NamePos::Value);
        let db = self.doc.db;
        if let NameBinding::Fn(_) = binding
            && let Some(command) = db.commands.get(&fold_name(&node.name))
        {
            let (name, source) = (&node.name, &db[command.source].name);
            let msg = format!(
                "'{name}' is a command from {source}, and no value on its own: a call takes \
                 parentheses, '{name}()'"
            );
            self.warn(node.node.syntax(), msg);
            self.inferred.insert(id, ExprTy::any());

            return ExprTy::any();
        }

        self.named(&binding, node, id)
    }

    /// What a name on its own is, by what it is bound to. A function is the
    /// [instance](Self::instance) that the name has of it there.
    fn named(&mut self, binding: &NameBinding, node: &NameRef, id: ExprId) -> ExprTy {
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

        let expr_ty = self.binding_ty(binding, node);
        self.inferred.insert(id, expr_ty.clone());
        self.instance(binding, expr_ty, id)
    }

    fn into_result(self) -> InferResult {
        InferResult {
            inferred_types: self.inferred,
            name_types: self.declared,
            constraints: self.constraints,
            unknowns: self.unknowns,
            lookups: self.lookups.into_inner(),
            diagnostics: self.diagnostics,
        }
    }
}

/// The variables that the script declares outside of its blocks and
/// functions.
fn script_vars(doc: &Doc<'_>) -> HashSet<NameId> {
    let script_db = &doc.script_db;
    let var_decls = doc.hir.items.iter().filter_map(|x| match x.lookup(script_db) {
        Item::VarDecl(x) => Some(&x.decls),
        _ => None,
    });
    var_decls.flatten().map(|x| x.lookup(script_db).name).collect()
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
                declared.insert(var_decl.name, var_decl_ty(var_decl));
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

/// What a variable is declared to hold. A `string` variable holds a string
/// from where it is declared with a value: a string is all that is ever
/// stored in one, whatever the value is.
fn var_decl_ty(var_decl: &VarDecl) -> Ty {
    let ty = Ty::from(var_decl.decl_type);
    let is_string = var_decl.decl_type == VarDeclType::String;
    if is_string && var_decl.init.is_some() { ty.diff(&Ty::none()) } else { ty }
}

/// A function with nothing known of its signature. Unlike a script form, it
/// says that the value is one.
fn any_function() -> Ty {
    Ty::func(FunctionSignature::new(vec![], Ty::Any))
}

fn fn_decl_ty(node: &FnDeclItem, script_db: &ScriptDatabase) -> Ty {
    let params = node.params.iter().map(|p| param_ty(p.lookup(script_db))).collect_vec();
    Ty::func(FunctionSignature::new(params, Ty::Any))
}

/// What a signature says of a parameter, which is its kind. That it can be
/// nothing is so for every parameter that a variable of its type can be
/// nothing for (see `param_target`), and is not said of each.
fn param_ty(param: &VarDecl) -> Ty {
    Ty::from(param.decl_type).diff(&Ty::none())
}

impl Doc<'_> {
    /// The type variable a field hangs off. A name has its own, whatever
    /// the name is where it is: a guard says nothing about the fields of a
    /// variable that it narrows.
    pub fn field_base(&self, lhs: ExprId, expr_ty: &ExprTy) -> Option<TyVar> {
        match lhs.lookup(&self.script_db) {
            Expr::NameRef(x) => Some(match x.decl {
                Some(name) => TyVar::new(TvRoot::Local(self.file_id, name)),
                None => TyVar::global(&x.name),
            }),
            _ => expr_ty.tv.clone(),
        }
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

/// What a value is to be that goes into a declared type. A type parameter
/// takes all that it can be, and a function is one whatever its signature is.
fn taken_by(declared: &Ty) -> Ty {
    let ty = declared.erased();
    if ty.as_func().is_some() {
        ty.diff(&Ty::form(FormType::SCPT)).union(&any_function())
    } else {
        ty
    }
}

fn array_or_string() -> Ty {
    Ty::any_array().union(&Ty::string())
}

/// What a variable is true for holding, a number aside: NVSE takes a variable
/// for true when what it stores isn't 0, which is where a form, an array or
/// a string has its ID.
fn held() -> Ty {
    Ty::ref_().union(&array_or_string())
}

/// What is 0 where the script runs for there being nothing else: the `none`
/// of a variable that holds nothing, and the `void` of a function that
/// returns no value.
fn absent() -> Ty {
    Ty::void().union(&Ty::none())
}

/// Whether a variable of a declared type takes a number for the ID of a
/// form, which a `ref` variable does.
fn takes_form_ids(declared: &Ty) -> bool {
    !declared.is_any() && declared.overlaps(&Ty::ref_()) && !declared.overlaps(&numeric())
}

/// What a parameter takes of an argument. That is nothing as well where a
/// variable of its type can hold nothing: what a command does with no form,
/// no array or no string is not known here.
fn param_target(ty: &Ty) -> Ty {
    ty.diff(&Ty::void()).or_nothing()
}

fn element_of(expr_ty: &ExprTy) -> ExprTy {
    let ty = match &expr_ty.ty {
        Ty::Any => Ty::Any,
        // A type parameter might be an array of anything.
        ty if ty.is_open() => Ty::Any,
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
    // Nor is it known what kind of array a type parameter might be.
    let is_unknown = ty.is_any() || ty.is_open() || key.is_never();
    if is_unknown { Ty::number().union(&Ty::string()) } else { key }
}

/// What a `return` has, for a message.
fn returned_as(ty: StaticTy) -> &'static str {
    match ty {
        StaticTy::Number | StaticTy::NumericVar => "a number",
        StaticTy::Boolean => "a boolean",
        StaticTy::String | StaticTy::StringVar => "a string",
        StaticTy::Form => "a form",
        StaticTy::Ref | StaticTy::RefVar => "a 'ref' variable",
        StaticTy::Array | StaticTy::ArrayVar => "an array",
        StaticTy::Element => "an element of an array",
        StaticTy::Slice => "a slice",
        StaticTy::Ambiguous => "what is anything to the compiler",
        StaticTy::Pair => "a pair",
        StaticTy::AssignableString => "a part of a string variable",
        StaticTy::Lambda => "a function",
        StaticTy::Nothing => "a call without a value",
    }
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

/// The operator that an assignment goes by for its operands. Only `+=` takes
/// what is no number, which is a string: a string times a number is one, and
/// `*=` still has no rule for it.
fn compound_op(op: BinOpKind) -> BinOpKind {
    match op {
        BinOpKind::PlusEq => BinOpKind::Plus,
        _ => BinOpKind::Minus,
    }
}

fn numeric() -> Ty {
    Ty::number().union(&Ty::bool_())
}

/// Whether NVSE has an equality rule for the operands.
fn equality_is_valid(lhs: &Ty, rhs: &Ty) -> bool {
    let both = |ty: &Ty| lhs.overlaps(ty) && rhs.overlaps(ty);
    // Nothing has no kind to have a rule for.
    lhs.is_nothing()
        || rhs.is_nothing()
        || both(&numeric())
        || both(&Ty::string())
        || both(&Ty::ref_())
        || both(&Ty::any_array())
        || (lhs.overlaps(&Ty::ref_()) && rhs.overlaps(&numeric()))
}

/// Whether NVSE has a comparison rule for the operands.
fn comparison_is_valid(lhs: &Ty, rhs: &Ty) -> bool {
    let both = |ty: &Ty| lhs.overlaps(ty) && rhs.overlaps(ty);
    lhs.is_nothing() || rhs.is_nothing() || both(&numeric()) || both(&Ty::string())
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
    lookups: HashSet<String>,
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
        file_data.lookups = self.lookups;
        file_data.type_diagnostics = self.diagnostics;
        db.set_file_unknowns(file_id, self.unknowns);
    }
}

#[cfg(test)]
mod tests;
