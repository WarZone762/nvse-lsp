use std::collections::{HashMap, HashSet, hash_map::Entry};

use super::{
    constraint::{Constraint, TvProj, TyVar},
    ty::{Caseless, FunctionSignature, Ty},
};
use crate::game_data::FormType;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ResolvedTy {
    pub ty: Ty,
    pub inferred: bool,
    pub conflict: bool,
}

#[derive(Debug, Default)]
pub struct Solution {
    ids: HashMap<TyVar, usize>,
    nodes: Vec<SolvedTy>,
}

#[derive(Debug)]
struct SolvedTy {
    /// All that flows in.
    lower: Option<Ty>,
    /// What the uses have in common, as far as they have anything.
    upper: Ty,
    /// Whether what flows in might be none: the type variable is of a
    /// variable that might hold nothing, or such a variable flows in.
    nullable: bool,
    children: Vec<(TvProj, usize)>,
}

pub fn solve<'a>(constraints: impl Iterator<Item = &'a Constraint>) -> Solution {
    let mut graph = Graph::default();
    for constraint in constraints {
        graph.add(constraint);
    }

    graph.solve()
}

#[derive(Default)]
struct Graph {
    ids: HashMap<TyVar, usize>,
    tvs: Vec<TyVar>,
    children: Vec<Vec<(TvProj, usize)>>,
    succs: Vec<Vec<usize>>,
    preds: Vec<Vec<usize>>,
    edges: HashMap<(usize, usize), Edge>,
    new_edges: Vec<(usize, usize)>,
    new_children: Vec<(usize, TvProj)>,
    lowers: Vec<(usize, Ty)>,
    uppers: HashMap<(usize, Ty), u32>,
}

/// How what flows into a type variable gets from one to the next.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Edge {
    /// As it is.
    Sub,
    /// As what a `ref` variable holds of it, see [`Constraint::StoredInRef`].
    StoredInRef,
}

impl Graph {
    fn add(&mut self, constraint: &Constraint) {
        match constraint {
            Constraint::Lower(ty, tv) => {
                let id = self.intern(tv);
                self.add_lower(id, ty);
            }
            Constraint::Sub(from, to) => {
                let (from, to) = (self.intern(from), self.intern(to));
                self.add_edge(from, to, Edge::Sub);
            }
            Constraint::Upper(tv, ty) => {
                let id = self.intern(tv);
                self.add_upper(id, ty);
            }
            Constraint::StoredInRef(from, to) => {
                let (from, to) = (self.intern(from), self.intern(to));
                self.add_edge(from, to, Edge::StoredInRef);
            }
        }
    }

    fn intern(&mut self, tv: &TyVar) -> usize {
        if let Some(id) = self.ids.get(tv) {
            return *id;
        }

        let id = self.tvs.len();
        self.ids.insert(tv.clone(), id);
        self.tvs.push(tv.clone());
        self.children.push(vec![]);
        self.succs.push(vec![]);
        self.preds.push(vec![]);

        if let Some(proj) = tv.path.last() {
            let parent = TyVar { root: tv.root.clone(), path: tv.path[..tv.path.len() - 1].into() };
            let parent = self.intern(&parent);
            self.children[parent].push((proj.clone(), id));
            self.new_children.push((parent, proj.clone()));
        }

        id
    }

    fn child(&mut self, id: usize, proj: TvProj) -> Option<usize> {
        let tv = self.tvs[id].project(proj)?;
        Some(self.intern(&tv))
    }

    fn add_edge(&mut self, from: usize, to: usize, edge: Edge) {
        if from == to {
            return;
        }

        match self.edges.entry((from, to)) {
            Entry::Vacant(x) => {
                x.insert(edge);
                self.succs[from].push(to);
                self.preds[to].push(from);
                self.new_edges.push((from, to));
            }
            // What is of the type of the variable besides being stored in it
            // is no ID of a form.
            Entry::Occupied(mut x) => {
                if edge == Edge::Sub {
                    x.insert(edge);
                }
            }
        }
    }

    fn add_lower(&mut self, id: usize, ty: &Ty) {
        self.lowers.push((id, ty.clone()));

        if let Some(array) = ty.as_array()
            && !array.elem.is_any()
            && let Some(elem) = self.child(id, TvProj::Elem)
        {
            self.add_lower(elem, &array.elem);
        }

        if let Some(sig) = ty.as_func() {
            self.add_sig(id, sig, Self::add_lower);
        }
    }

    fn add_upper(&mut self, id: usize, ty: &Ty) {
        *self.uppers.entry((id, ty.clone())).or_default() += 1;

        if let Some(array) = ty.as_array()
            && !array.elem.is_any()
            && let Some(elem) = self.child(id, TvProj::Elem)
        {
            self.add_upper(elem, &array.elem);
        }
    }

    fn add_sig(&mut self, id: usize, sig: &FunctionSignature, add: fn(&mut Self, usize, &Ty)) {
        if !sig.ret.is_any()
            && let Some(ret) = self.child(id, TvProj::Ret)
        {
            add(self, ret, &sig.ret);
        }

        for (i, param) in sig.params.iter().enumerate() {
            if !param.is_any()
                && let Ok(i) = u8::try_from(i)
                && let Some(param_tv) = self.child(id, TvProj::Param(i))
            {
                add(self, param_tv, param);
            }
        }
    }

    fn link(&mut self, from: usize, to: usize, proj: TvProj) {
        let (Some(a), Some(b)) = (self.child(from, proj.clone()), self.child(to, proj.clone()))
        else {
            return;
        };

        match proj {
            // The parts of a value are stored as they are, whatever the
            // value is stored in.
            TvProj::Elem | TvProj::Field(_) => {
                self.add_edge(a, b, Edge::Sub);
                self.add_edge(b, a, Edge::Sub);
            }
            TvProj::Ret => self.add_edge(a, b, Edge::Sub),
            TvProj::Param(_) => self.add_edge(b, a, Edge::Sub),
        }
    }

    fn link_all(&mut self) {
        loop {
            if let Some((from, to)) = self.new_edges.pop() {
                let projs = self.children[from]
                    .iter()
                    .chain(&self.children[to])
                    .map(|x| x.0.clone())
                    .collect::<Vec<_>>();
                for proj in projs {
                    self.link(from, to, proj);
                }
            } else if let Some((parent, proj)) = self.new_children.pop() {
                for to in self.succs[parent].clone() {
                    self.link(parent, to, proj.clone());
                }
                for from in self.preds[parent].clone() {
                    self.link(from, parent, proj.clone());
                }
            } else {
                break;
            }
        }
    }

    fn solve(mut self) -> Solution {
        self.link_all();

        let mut lower = vec![HashSet::<Ty>::new(); self.tvs.len()];
        let mut work = std::mem::take(&mut self.lowers);

        while let Some((id, ty)) = work.pop() {
            if lower[id].contains(&ty) {
                continue;
            }
            lower[id].insert(ty.clone());
            for to in &self.succs[id] {
                let ty = match self.edges[&(id, *to)] {
                    Edge::Sub => ty.clone(),
                    Edge::StoredInRef => ty.stored_in_ref(),
                };
                work.push((*to, ty));
            }
        }

        // A use of a `ref` variable is one of the form that it holds. Where
        // the form is there for a number that was stored, it is no use of
        // what the number comes from.
        let numeric = Ty::number().union(&Ty::bool_());
        let holds_number =
            lower.iter().map(|x| x.iter().any(|x| x.overlaps(&numeric))).collect::<Vec<_>>();
        let is_id = |from: usize, to: usize| {
            self.edges[&(from, to)] == Edge::StoredInRef && holds_number[from]
        };

        let mut upper = vec![HashMap::<Ty, u32>::new(); self.tvs.len()];

        for ((id, ty), count) in &self.uppers {
            let mut seen = HashSet::from([*id]);
            let mut work = vec![*id];
            while let Some(id) = work.pop() {
                *upper[id].entry(ty.clone()).or_default() += count;
                let preds = self.preds[id].iter().copied().filter(|x| !is_id(*x, id));
                work.extend(preds.filter(|x| seen.insert(*x)));
            }
        }

        let none = Ty::none();
        let nodes = self
            .children
            .into_iter()
            .zip(lower.iter().zip(&upper))
            .map(|(children, (lower, upper))| {
                let (lower, upper) = bounds(lower, upper);
                // None is of no kind, and says nothing of the one that the
                // rest of what flows in is of.
                let nullable = lower.as_ref().is_some_and(|x| x.overlaps(&none));
                let lower = lower.map(|x| x.diff(&none)).filter(|x| !x.is_never());
                SolvedTy { lower, upper, nullable, children }
            })
            .collect();

        Solution { ids: self.ids, nodes }
    }
}

/// The lower bounds of a type variable as one type, and its upper bounds as
/// one: the bounds that most uses have, without the ones that are at odds
/// with them.
fn bounds(lower: &HashSet<Ty>, upper: &HashMap<Ty, u32>) -> (Option<Ty>, Ty) {
    let mut lowers = lower.iter().collect::<Vec<_>>();
    lowers.sort();
    let lower = lowers.into_iter().cloned().reduce(|acc, x| acc.union(&x));

    let mut uppers = upper.iter().collect::<Vec<_>>();
    uppers.sort_by(|a, b| b.1.cmp(a.1).then_with(|| a.0.cmp(b.0)));
    let upper = uppers.into_iter().fold(Ty::Any, |acc, (ty, _)| {
        let next = acc.intersect(ty);
        if next.is_never() { acc } else { next }
    });

    (lower, upper)
}

/// What the bounds of a type variable leave of it.
struct Bound {
    ty: Ty,
    /// Whether the type is of what flows in, which is all that says if a
    /// variable ever holds nothing.
    stored: bool,
    conflict: bool,
}

impl Solution {
    pub fn resolve(&self, flow_ty: &Ty, tv: Option<&TyVar>) -> ResolvedTy {
        match tv.and_then(|x| self.ids.get(x)) {
            Some(id) => self.resolve_node(flow_ty, *id),
            None => ResolvedTy { ty: flow_ty.clone(), inferred: false, conflict: false },
        }
    }

    fn resolve_node(&self, flow_ty: &Ty, id: usize) -> ResolvedTy {
        let node = &self.nodes[id];
        let (mut ty, conflict) = match node.bound() {
            None => (flow_ty.clone(), false),
            Some(bound) if flow_ty.is_any() => (bound.ty, bound.conflict),
            Some(bound) => {
                let both = flow_ty.intersect(&bound.ty);
                // A variable that holds nothing where it is read is at odds
                // with no use of it, and nothing that flows in is at odds
                // with no kind. One kind is with another, and has no more
                // than nothing in common with it.
                if both.is_never() || both.is_nothing() {
                    (flow_ty.clone(), !flow_ty.is_nothing() && !bound.ty.is_nothing())
                } else if bound.stored {
                    (both, bound.conflict)
                } else {
                    // Uses leave a variable to hold nothing where it can.
                    (both.union(&flow_ty.intersect(&Ty::none())), bound.conflict)
                }
            }
        };

        // Every type variable connected to an array has a type variable for
        // elements, so they only count where the type has an array.
        if let Some(array) = ty.as_array().cloned()
            && let Some(child) = node.child(&TvProj::Elem)
        {
            let elem = self.resolve_node(&array.elem, child).ty;
            if !elem.is_any() {
                ty = ty.diff(&Ty::any_array()).union(&Ty::arrays(array.kinds, elem));
            }
        }

        // The same goes for the type variables of a signature. They only count
        // where something proves a function: one that flows in, or a call. A
        // script form alone doesn't.
        if ty.as_func().is_some() {
            let sig = self.resolve_sig(&ty, node);
            ty = ty.diff(&Ty::form(FormType::SCPT)).union(&Ty::func(sig));
        }

        // That a variable never holds nothing shows in its type, and is no
        // more of what it holds than its declaration says.
        let none = Ty::none();
        ResolvedTy { inferred: ty.diff(&none) != flow_ty.diff(&none), conflict, ty }
    }

    fn resolve_sig(&self, ty: &Ty, node: &SolvedTy) -> FunctionSignature {
        let declared = ty.as_func();
        let mut params = declared.map(|x| x.params.clone()).unwrap_or_default();
        // A signature says `any` of a return that nothing is known about.
        let mut ret = declared.map(|x| x.ret.clone()).filter(|x| !x.is_any());

        for (proj, child) in &node.children {
            match proj {
                TvProj::Ret => {
                    let flow_ty = ret.clone().unwrap_or(Ty::Any);
                    ret = Some(self.resolve_node(&flow_ty, *child).ty);
                }
                TvProj::Param(i) => {
                    let i = *i as usize;
                    if params.len() <= i {
                        params.resize(i + 1, Ty::Any);
                    }
                    params[i] = self.resolve_node(&params[i], *child).ty;
                }
                _ => (),
            }
        }

        FunctionSignature { ret: ret.unwrap_or(Ty::void()), params }
    }

    /// The fields of a type variable, each as its first use spells it.
    pub fn fields(&self, tv: Option<&TyVar>) -> Vec<(String, ResolvedTy)> {
        let Some(node) = tv.and_then(|x| self.ids.get(x)).map(|x| &self.nodes[*x]) else {
            return vec![];
        };
        let mut fields = node
            .children
            .iter()
            .filter_map(|(proj, child)| match proj {
                TvProj::Field(name) => Some((name, *child)),
                _ => None,
            })
            .collect::<Vec<_>>();
        fields.sort();

        let resolved =
            |(name, child): (&Caseless, _)| (name.to_string(), self.resolve_node(&Ty::Any, child));
        fields.into_iter().map(resolved).collect()
    }
}

impl SolvedTy {
    /// What the bounds leave.
    ///
    /// Whether a variable holds nothing is for what flows into it to say. A
    /// use says what kind it is of, and proves no more: an upper bound
    /// neither adds nothing nor takes it out.
    fn bound(&self) -> Option<Bound> {
        let Some(lower) = &self.lower else {
            let ty = self.upper.clone();
            return (!ty.is_any()).then_some(Bound { ty, stored: false, conflict: false });
        };
        let lower = if self.nullable { lower.or_nothing() } else { lower.clone() };

        let both = lower.intersect(&self.upper.or_nothing());
        // Two kinds that can both be nothing have that in common, which is
        // no kind for them to agree on.
        let conflict = both.is_never() || both.is_nothing() && !lower.is_nothing();
        let ty = if conflict { lower } else { both };

        Some(Bound { ty, stored: true, conflict })
    }

    fn child(&self, proj: &TvProj) -> Option<usize> {
        self.children.iter().find(|x| x.0 == *proj).map(|x| x.1)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        game_data::form_sets,
        hir::constraint::{MAX_TV_DEPTH, TvRoot},
    };

    fn tv(name: &str) -> TyVar {
        TyVar::new(TvRoot::Global(name.into()))
    }

    fn resolve(constraints: &[Constraint], tv: &TyVar) -> ResolvedTy {
        solve(constraints.iter()).resolve(&Ty::Any, Some(tv))
    }

    fn lower_bound(ty: Ty, to: &TyVar) -> Constraint {
        Constraint::Lower(ty, to.clone())
    }

    fn subtype(from: &TyVar, to: &TyVar) -> Constraint {
        Constraint::Sub(from.clone(), to.clone())
    }

    fn upper_bound(on: &TyVar, ty: Ty) -> Constraint {
        Constraint::Upper(on.clone(), ty)
    }

    #[test]
    fn lower_bounds_travel_forward_and_upper_bounds_backward() {
        let (a, b, c) = (tv("a"), tv("b"), tv("c"));
        let constraints = [
            lower_bound(Ty::number(), &a),
            subtype(&a, &b),
            subtype(&b, &c),
            upper_bound(&c, Ty::number().union(&Ty::string())),
            lower_bound(Ty::string(), &c),
        ];
        assert_eq!(resolve(&constraints, &c).ty, Ty::number().union(&Ty::string()));
        // The string lower bound on `c` stays out of `a`.
        assert_eq!(resolve(&constraints, &a).ty, Ty::number());

        let constraints = [subtype(&a, &b), upper_bound(&b, Ty::string())];
        assert_eq!(resolve(&constraints, &a).ty, Ty::string());
    }

    #[test]
    fn a_variable_that_might_hold_nothing_takes_that_where_it_flows() {
        let (a, b) = (tv("a"), tv("b"));
        let nullable = |tv: &TyVar| lower_bound(Ty::none(), tv);
        let resolve_as = |constraints: &[Constraint], flow_ty: &Ty, tv: &TyVar| {
            solve(constraints.iter()).resolve(flow_ty, Some(tv)).ty
        };
        let string = Ty::string();
        let maybe = string.or_nothing();

        let constraints = [nullable(&a), lower_bound(string.clone(), &a), subtype(&a, &b)];
        assert_eq!(resolve(&constraints, &a).ty, maybe);
        assert_eq!(resolve(&constraints, &b).ty, maybe);
        // What only flows out of it leaves what flows in something.
        let constraints = [nullable(&b), lower_bound(string.clone(), &a), subtype(&a, &b)];
        assert_eq!(resolve_as(&constraints, &maybe, &a), string);

        // Alone it has no kind, and is all that a declaration says.
        assert_eq!(resolve(&[nullable(&a)], &a).ty, Ty::Any);
        assert_eq!(resolve_as(&[nullable(&a)], &maybe, &a), maybe);
        // A number is never nothing.
        let constraints = [nullable(&a), lower_bound(Ty::number(), &a)];
        assert_eq!(resolve(&constraints, &a).ty, Ty::number());
    }

    #[test]
    fn a_use_neither_adds_nothing_nor_takes_it_out() {
        let a = tv("a");
        let (string, maybe) = (Ty::string(), Ty::string().or_nothing());
        let resolve_as = |constraints: &[Constraint], flow_ty: &Ty| {
            solve(constraints.iter()).resolve(flow_ty, Some(&a))
        };

        let used = [upper_bound(&a, string.clone())];
        assert_eq!(resolve_as(&used, &Ty::Any).ty, string);
        assert_eq!(resolve_as(&used, &maybe).ty, maybe);
        assert_eq!(resolve_as(&used, &string).ty, string);
        // What flows in says it, with a use or without one.
        let stored = [lower_bound(string.clone(), &a), upper_bound(&a, string.clone())];
        assert_eq!(resolve_as(&stored, &maybe).ty, string);
        let stored = [lower_bound(maybe.clone(), &a), upper_bound(&a, string.clone())];
        assert_eq!(resolve_as(&stored, &maybe).ty, maybe);

        // A variable that holds nothing where it is read is at odds with no
        // use, and so is no value that flows into one.
        assert_eq!(resolve_as(&used, &Ty::none()), ResolvedTy {
            ty: Ty::none(),
            inferred: false,
            conflict: false
        });
        let nothing = [lower_bound(Ty::none(), &a)];
        assert_eq!(resolve_as(&nothing, &maybe), ResolvedTy {
            ty: maybe.clone(),
            inferred: false,
            conflict: false
        });
        // What a function returns that returns no value is no none: it is
        // all that flows in, and is at odds with a kind.
        let no_value = [lower_bound(Ty::void(), &a)];
        assert_eq!(resolve_as(&no_value, &Ty::Any).ty, Ty::void());
        assert!(resolve_as(&no_value, &maybe).conflict);
        // Two kinds are at odds that only have nothing in common.
        let other = [lower_bound(Ty::ref_().or_nothing(), &a)];
        assert!(resolve_as(&other, &maybe).conflict);
        let other = [lower_bound(Ty::ref_().or_nothing(), &a), upper_bound(&a, string.clone())];
        assert!(resolve_as(&other, &Ty::Any).conflict);
    }

    #[test]
    fn a_number_that_is_stored_in_a_ref_variable_is_the_id_of_a_form() {
        let (a, b, r) = (tv("a"), tv("b"), tv("r"));
        let stored = |from: &TyVar, to: &TyVar| Constraint::StoredInRef(from.clone(), to.clone());
        let any_form = Ty::ref_().or_nothing();
        let actor = Ty::forms(form_sets::ACTOR);

        // The variable holds the form that has the ID, or none, and what the
        // number comes from holds a number: a use of the form is none of it.
        let constraints = [
            lower_bound(Ty::number(), &a),
            subtype(&a, &b),
            stored(&b, &r),
            upper_bound(&r, actor.clone()),
        ];
        assert_eq!(resolve(&constraints, &r), ResolvedTy {
            ty: actor.or_nothing(),
            inferred: true,
            conflict: false
        });
        for tv in [&a, &b] {
            assert_eq!(resolve(&constraints, tv), ResolvedTy {
                ty: Ty::number(),
                inferred: true,
                conflict: false
            });
        }
        let constraints = [lower_bound(Ty::number(), &a), stored(&a, &r)];
        assert_eq!(resolve(&constraints, &r).ty, any_form);

        // What holds no number is stored as it is, and a use of the variable
        // is one of it.
        let constraints = [stored(&a, &r), upper_bound(&r, actor.clone())];
        assert_eq!(resolve(&constraints, &a).ty, actor);
        let constraints = [lower_bound(actor.clone(), &a), stored(&a, &r)];
        assert_eq!(resolve(&constraints, &r).ty, actor);

        // So are the parts of what is stored: a number that a function
        // returns is one, whatever the function is stored in.
        let ret = |tv: &TyVar| tv.project(TvProj::Ret).expect("a type variable has a return");
        let constraints = [lower_bound(Ty::number(), &ret(&a)), stored(&a, &r)];
        assert_eq!(resolve(&constraints, &ret(&r)).ty, Ty::number());

        // A value that is of the type of the variable besides is no ID.
        let constraints = [lower_bound(Ty::number(), &a), stored(&a, &r), subtype(&a, &r)];
        assert_eq!(resolve(&constraints, &r).ty, Ty::number());
    }

    #[test]
    fn upper_bound_prefers_frequent_bounds_and_skips_emptying_ones() {
        let a = tv("a");
        let constraints = [
            upper_bound(&a, Ty::string()),
            upper_bound(&a, Ty::number()),
            upper_bound(&a, Ty::number()),
        ];
        assert_eq!(resolve(&constraints, &a).ty, Ty::number());
    }

    #[test]
    fn the_upper_bound_that_most_uses_have_wins_whichever_it_is() {
        let a = tv("a");
        let (number, string) = (Ty::number(), Ty::string());
        for (most, one) in [(&number, &string), (&string, &number)] {
            let constraints = [
                upper_bound(&a, one.clone()),
                upper_bound(&a, most.clone()),
                upper_bound(&a, most.clone()),
            ];
            assert_eq!(resolve(&constraints, &a).ty, *most);
        }
        // The uses of what flows into it count as its own.
        let b = tv("b");
        for (most, one) in [(&number, &string), (&string, &number)] {
            let constraints = [
                subtype(&b, &a),
                upper_bound(&b, one.clone()),
                upper_bound(&a, most.clone()),
                upper_bound(&a, most.clone()),
            ];
            assert_eq!(resolve(&constraints, &b).ty, *most);
        }
    }

    #[test]
    fn an_array_upper_bound_is_one_of_its_elements() {
        let (a, e) = (tv("a"), tv("e"));
        let constraints =
            [upper_bound(&a, Ty::array(Ty::number())), subtype(&e, &a.elem().unwrap())];
        assert_eq!(resolve(&constraints, &e).ty, Ty::number());
        // An array of anything says nothing of them.
        let constraints = [upper_bound(&a, Ty::array(Ty::Any)), subtype(&e, &a.elem().unwrap())];
        assert_eq!(resolve(&constraints, &e).ty, Ty::Any);
    }

    #[test]
    fn a_function_lower_bound_is_one_of_its_signature() {
        let (f, r, p, q) = (tv("f"), tv("r"), tv("p"), tv("q"));
        let sig = FunctionSignature { ret: Ty::number(), params: vec![Ty::Any, Ty::string()] };
        let constraints = [
            lower_bound(Ty::func(sig), &f),
            subtype(&f.ret().unwrap(), &r),
            subtype(&f.param(0).unwrap(), &p),
            subtype(&f.param(1).unwrap(), &q),
        ];
        assert_eq!(resolve(&constraints, &r).ty, Ty::number());
        assert_eq!(resolve(&constraints, &q).ty, Ty::string());
        // A parameter of anything says nothing.
        assert_eq!(resolve(&constraints, &p).ty, Ty::Any);
    }

    #[test]
    fn nothing_known_is_no_conflict() {
        let (a, b) = (tv("a"), tv("b"));
        let solution = solve([subtype(&a, &b)].iter());
        for flow_ty in [Ty::never(), Ty::number(), Ty::Any] {
            let resolved = solution.resolve(&flow_ty, Some(&a));
            assert_eq!(
                (resolved.ty, resolved.conflict, resolved.inferred),
                (flow_ty, false, false)
            );
        }
    }

    #[test]
    fn upper_bound_tie_break_does_not_depend_on_constraint_order() {
        let a = tv("a");
        let mut constraints = vec![upper_bound(&a, Ty::string()), upper_bound(&a, Ty::number())];
        let first = resolve(&constraints, &a);
        constraints.reverse();
        assert_eq!(resolve(&constraints, &a), first);
    }

    #[test]
    fn conflicts_keep_the_lower_bound() {
        let a = tv("a");
        let constraints = [lower_bound(Ty::number(), &a), upper_bound(&a, Ty::string())];
        let resolved = resolve(&constraints, &a);
        assert_eq!(resolved.ty, Ty::number());
        assert!(resolved.conflict);
    }

    #[test]
    fn inference_never_contradicts_the_flow_type() {
        let a = tv("a");
        let constraints = [lower_bound(Ty::number(), &a)];
        let solution = solve(constraints.iter());
        let resolved = solution.resolve(&Ty::string(), Some(&a));
        assert_eq!(resolved.ty, Ty::string());
        assert!(resolved.conflict);
    }

    #[test]
    fn aliased_arrays_share_elements_both_ways() {
        let (a, b) = (tv("a"), tv("b"));
        let constraints = [
            lower_bound(Ty::array(Ty::Any), &a),
            subtype(&a, &b),
            lower_bound(Ty::string(), &b.elem().unwrap()),
            lower_bound(Ty::number(), &a.elem().unwrap()),
        ];
        let expected = Ty::array(Ty::number().union(&Ty::string()));
        let elem = |ty: ResolvedTy| ty.ty.as_array().unwrap().elem.clone();
        assert_eq!(elem(resolve(&constraints, &a)), expected.as_array().unwrap().elem);
        assert_eq!(elem(resolve(&constraints, &b)), expected.as_array().unwrap().elem);
    }

    #[test]
    fn elements_need_an_array_to_belong_to() {
        let (a, b) = (tv("a"), tv("b"));
        let constraints = [subtype(&a, &b), lower_bound(Ty::number(), &b.elem().unwrap())];
        // `a` got a type variable for elements from `b`.
        assert_eq!(resolve(&constraints, &a).ty, Ty::Any);
    }

    #[test]
    fn self_containing_arrays_terminate() {
        let a = tv("a");
        let constraints =
            [subtype(&a, &a.elem().unwrap()), lower_bound(Ty::number(), &a.elem().unwrap())];
        solve(constraints.iter());
        assert!(a.elem().unwrap().path.len() <= MAX_TV_DEPTH);
    }

    #[test]
    fn function_values_connect_calls_to_bodies() {
        let (f, g) = (tv("f"), tv("g"));
        let function = Ty::func(FunctionSignature { ret: Ty::Any, params: vec![] });
        let constraints = [
            lower_bound(function, &f),
            subtype(&f, &g),
            lower_bound(Ty::number(), &f.ret().unwrap()),
            lower_bound(Ty::string(), &g.param(0).unwrap()),
        ];
        let sig = resolve(&constraints, &f).ty;
        let sig = sig.as_func().unwrap();
        assert_eq!(sig.ret, Ty::number());
        assert_eq!(sig.params, [Ty::string()]);
    }

    #[test]
    fn signatures_need_a_function_to_belong_to() {
        let (f, g) = (tv("f"), tv("g"));
        let constraints = [subtype(&f, &g), lower_bound(Ty::number(), &g.ret().unwrap())];
        let solution = solve(constraints.iter());
        // `f` got a type variable for what it returns from `g`.
        assert_eq!(solution.resolve(&Ty::ref_(), Some(&f)).ty, Ty::ref_());
        assert_eq!(solution.resolve(&Ty::Any, Some(&f)).ty, Ty::Any);

        // Nor does being a script form make it a function.
        let script = Ty::form(FormType::SCPT);
        assert_eq!(solution.resolve(&script, Some(&f)).ty, script);

        let function = Ty::func(FunctionSignature { ret: Ty::Any, params: vec![] });
        let called = [upper_bound(&g, function)];
        let solution = solve(constraints.iter().chain(&called));
        assert!(solution.resolve(&Ty::Any, Some(&f)).ty.as_func().is_some());
        assert!(solution.resolve(&script, Some(&f)).ty.as_func().is_some());
    }

    #[test]
    fn array_lower_bounds_fill_their_elements() {
        let (a, b) = (tv("a"), tv("b"));
        let constraints = [subtype(&a, &b), lower_bound(Ty::array(Ty::string()), &a)];
        assert_eq!(resolve(&constraints, &b).ty, Ty::array(Ty::string()));
    }

    #[test]
    fn inference_narrows_a_declared_form() {
        let a = tv("a");
        let constraints =
            [upper_bound(&a, Ty::ref_()), lower_bound(Ty::forms(form_sets::ACTOR), &a)];
        let resolved = solve(constraints.iter()).resolve(&Ty::ref_(), Some(&a));
        assert_eq!(resolved.ty, Ty::forms(form_sets::ACTOR));
        assert!(resolved.inferred);
    }

    #[test]
    fn fields_go_by_name_without_case_and_keep_their_first_spelling() {
        let q = tv("q");
        let constraints = [
            lower_bound(Ty::number(), &q.field("Beta").unwrap()),
            lower_bound(Ty::number(), &q.field("alpha").unwrap()),
            lower_bound(Ty::string(), &q.field("BETA").unwrap()),
        ];
        let solution = solve(constraints.iter());

        let fields = solution.fields(Some(&q));
        assert_eq!(fields.iter().map(|x| x.0.as_str()).collect::<Vec<_>>(), ["alpha", "Beta"]);
        assert_eq!(fields[1].1.ty, Ty::number().union(&Ty::string()));
        assert_eq!(resolve(&constraints, &q.field("beta").unwrap()).ty, fields[1].1.ty);
    }
}
