use std::collections::{HashMap, HashSet, hash_map::Entry};

mod groups;

pub use groups::Solution;

use super::{
    constraint::{Constraint, TvProj, TvRoot, TyVar},
    ty::{Caseless, FunctionSignature, Param, Ty},
};
use crate::game_data::FormType;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ResolvedTy {
    pub ty: Ty,
    pub inferred: bool,
    pub conflict: bool,
}

/// What a set of constraints leaves of the type variables that it names.
#[derive(Debug, Default)]
struct Solved {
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

fn solve<'a>(constraints: impl Iterator<Item = &'a Constraint>) -> Solved {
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
    /// The variables that each call of a function has one of, see
    /// [`Constraint::Private`].
    private: HashSet<TvRoot>,
}

/// How what flows into a type variable gets from one to the next.
///
/// A function has one type variable for each of its parts, whichever call
/// they are of. What keeps the calls apart is the way that a bound takes
/// through them: it gets into a function at a call ([`Edge::Enter`]), and out
/// of it at the same one ([`Edge::Exit`]). The calls are told by the type
/// variables of their instances, see [`Constraint::Inst`]. An instance that
/// is passed on is one call here, however often it is called from there.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Edge {
    /// As it is.
    Sub,
    /// As what a `ref` variable holds of it, see [`Constraint::StoredInRef`].
    StoredInRef,
    /// As it is, from a function to its instance at a place that names it.
    /// The parts of the two are the ones of that place.
    Inst,
    /// From a call into the function that it is of.
    Enter(usize),
    /// Out of a function, to a call of it.
    Exit(usize),
}

/// Where a bound is on its way, which says what calls it can go on through.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Phase {
    /// In a function that it got into at a call. It gets out at that call,
    /// which is a way that [`Graph::summarize`] finds, and at no other.
    Called,
    /// Where it started, or out of there: it is of every call of the
    /// functions that it is in.
    Free,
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
            Constraint::Inst(function, instance) => {
                let (from, to) = (self.intern(function), self.intern(instance));
                self.add_edge(from, to, Edge::Inst);
            }
            Constraint::Private(root) => {
                self.private.insert(root.clone());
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
            // Two ways from one to the next are both open, which is all that
            // goes one way as it is. What is of the type of a variable
            // besides being stored in it is no ID of a form, and what gets
            // into a function besides at a call is of every call.
            Entry::Occupied(mut x) => {
                if *x.get() != edge && *x.get() != Edge::Sub {
                    x.insert(Edge::Sub);
                    self.new_edges.push((from, to));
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
            if !param.ty.is_any()
                && let Ok(i) = u8::try_from(i)
                && let Some(param_tv) = self.child(id, TvProj::Param(i))
            {
                add(self, param_tv, &param.ty);
            }
        }
    }

    fn link(&mut self, from: usize, to: usize, proj: TvProj) {
        let (Some(a), Some(b)) = (self.child(from, proj.clone()), self.child(to, proj.clone()))
        else {
            return;
        };

        // The parts of what a call passes are passed at that call, whichever
        // way they go: forth like the value, or back from where it went.
        let (forth, back) = match self.edges[&(from, to)] {
            Edge::Sub | Edge::StoredInRef => (Edge::Sub, Edge::Sub),
            Edge::Inst => (Edge::Exit(to), Edge::Enter(to)),
            Edge::Enter(call) => (Edge::Enter(call), Edge::Exit(call)),
            Edge::Exit(call) => (Edge::Exit(call), Edge::Enter(call)),
        };

        match proj {
            // The parts of a value are stored as they are, whatever the
            // value is stored in.
            TvProj::Elem | TvProj::Field(_) => {
                self.add_edge(a, b, forth);
                self.add_edge(b, a, back);
            }
            TvProj::Ret => self.add_edge(a, b, forth),
            TvProj::Param(_) => self.add_edge(b, a, back),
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

    /// Whether a type variable is of what every call has the same one of: a
    /// variable that outlives a call of its function, or a part of what such
    /// a variable holds. A bound that gets there is of every call from then
    /// on.
    ///
    /// The parts of a signature are never that: what is passed and returned
    /// is of the call that passes it.
    fn is_shared(&self, tv: &TyVar) -> bool {
        let is_stored = tv.path.iter().all(|x| matches!(x, TvProj::Elem | TvProj::Field(_)));
        is_stored
            && match &tv.root {
                TvRoot::Global(_) => true,
                TvRoot::Local(..) => !self.private.contains(&tv.root),
                TvRoot::Lambda(..) | TvRoot::Temp(..) => false,
            }
    }

    /// Adds the ways through the functions: from what a call passes to what
    /// it gets back of that, by a way that gets into the function at the
    /// call and out of it at the same one. Such a way goes through the calls
    /// that the function makes by the ways through them, so each one that is
    /// found is followed from wherever it starts.
    ///
    /// A way through a shared type variable is none to add. What gets there
    /// is of every call, and gets out by itself.
    fn summarize(&mut self, shared: &[bool]) {
        // The parts of what is stored go both ways, so that a function with
        // an array has many type variables that get to the same ones. They
        // are found once for all of them.
        let mut groups = Groups::new(self.tvs.len());
        let is_plain = |x: Option<&Edge>| matches!(x, Some(Edge::Sub | Edge::Inst));
        for ((from, to), edge) in &self.edges {
            let both_ways = is_plain(Some(edge)) && is_plain(self.edges.get(&(*to, *from)));
            if from < to && both_ways && !shared[*from] && !shared[*to] {
                groups.join(*from, *to);
            }
        }
        let group = (0..self.tvs.len()).map(|x| groups.of(x)).collect::<Vec<_>>();

        // Where a bound gets from each group without a call, and whether as
        // what a `ref` variable holds of it.
        let mut succs = vec![Vec::<(usize, bool)>::new(); self.tvs.len()];
        // The calls that a bound gets out to from each group, and the ones
        // that it gets in from.
        let mut exits = vec![Vec::<(usize, usize)>::new(); self.tvs.len()];
        let mut enters = HashMap::<(usize, usize), Vec<usize>>::new();
        // A group that a bound gets to from where it got into a function,
        // and how.
        let mut work = vec![];

        for ((from, to), edge) in &self.edges {
            let (from, to) = (*from, *to);
            match *edge {
                Edge::Sub | Edge::Inst | Edge::StoredInRef => {
                    if !shared[from] && !shared[to] && group[from] != group[to] {
                        succs[group[from]].push((group[to], *edge == Edge::StoredInRef));
                    }
                }
                Edge::Enter(call) if !shared[to] => {
                    enters.entry((call, group[to])).or_default().push(from);
                    work.push((group[to], group[to], false));
                }
                Edge::Exit(call) if !shared[from] => exits[group[from]].push((call, to)),
                Edge::Enter(_) | Edge::Exit(_) => (),
            }
        }
        for succs in &mut succs {
            succs.sort_unstable();
            succs.dedup();
        }

        let mut reached = HashMap::<(usize, usize), bool>::new();
        let mut reached_from = HashMap::<usize, Vec<usize>>::new();
        while let Some((entry, id, stored)) = work.pop() {
            match reached.insert((entry, id), stored) {
                // It got there as it is, which is all that there is to it.
                Some(false) => {
                    reached.insert((entry, id), false);
                    continue;
                }
                Some(true) if stored => continue,
                Some(true) => (),
                None => reached_from.entry(id).or_default().push(entry),
            }

            for (call, to) in &exits[id] {
                for from in enters.get(&(*call, entry)).into_iter().flatten() {
                    let edge = if stored { Edge::StoredInRef } else { Edge::Sub };
                    if !self.add_summary(*from, *to, edge) || shared[*to] {
                        continue;
                    }
                    // The way goes on from wherever a bound got to its start.
                    let (from, to) = (group[*from], group[*to]);
                    if from == to {
                        continue;
                    }
                    succs[from].push((to, stored));
                    for entry in reached_from.get(&from).into_iter().flatten() {
                        work.push((*entry, to, stored || reached[&(*entry, from)]));
                    }
                }
            }
            work.extend(succs[id].iter().map(|(to, next)| (entry, *to, stored || *next)));
        }
    }

    /// Adds a way through a function, which has no parts to link: the parts
    /// have ways of their own. Returns whether the way is new.
    fn add_summary(&mut self, from: usize, to: usize, edge: Edge) -> bool {
        if from == to {
            return false;
        }

        match self.edges.entry((from, to)) {
            Entry::Vacant(x) => {
                x.insert(edge);
                self.succs[from].push(to);
                self.preds[to].push(from);
                true
            }
            Entry::Occupied(mut x) => {
                let is_new = *x.get() != edge && *x.get() != Edge::Sub;
                if is_new {
                    x.insert(Edge::Sub);
                }
                is_new
            }
        }
    }

    fn solve(mut self) -> Solved {
        self.link_all();
        let shared = self.tvs.iter().map(|x| self.is_shared(x)).collect::<Vec<_>>();
        self.summarize(&shared);

        // What flows in, with how far each type got: one that is of every
        // call goes on where one that is of a single call stops.
        let mut lower = vec![HashMap::<Ty, Phase>::new(); self.tvs.len()];
        let mut work =
            self.lowers.drain(..).map(|(id, ty)| (id, ty, Phase::Free)).collect::<Vec<_>>();

        while let Some((id, ty, phase)) = work.pop() {
            let phase = if shared[id] { Phase::Free } else { phase };
            if lower[id].get(&ty).is_some_and(|x| *x >= phase) {
                continue;
            }
            lower[id].insert(ty.clone(), phase);
            for to in &self.succs[id] {
                let (ty, phase) = match self.edges[&(id, *to)] {
                    Edge::Sub | Edge::Inst => (ty.clone(), phase),
                    Edge::StoredInRef => (ty.stored_in_ref(), phase),
                    Edge::Enter(_) => (ty.clone(), Phase::Called),
                    Edge::Exit(_) if phase == Phase::Free => (ty.clone(), phase),
                    Edge::Exit(_) => continue,
                };
                work.push((*to, ty, phase));
            }
        }

        // A use of a `ref` variable is one of the form that it holds. Where
        // the form is there for a number that was stored, it is no use of
        // what the number comes from.
        let numeric = Ty::number().union(&Ty::bool_());
        let holds_number =
            lower.iter().map(|x| x.keys().any(|x| x.overlaps(&numeric))).collect::<Vec<_>>();

        let uses = self.uses(&shared, &holds_number);
        #[cfg(test)]
        for (id, each) in self.uses_of_each(&shared, &holds_number).iter().enumerate() {
            let tally = uses.of[id].map(|x| &uses.tallies[x]);
            assert_eq!(tally.filter(|x| !x.is_empty()), Some(each).filter(|x| !x.is_empty()));
        }
        let uppers = uses.tallies.iter().map(upper_bound).collect::<Vec<_>>();

        let none = Ty::none();
        let nodes = self
            .children
            .into_iter()
            .zip(lower.iter().zip(&uses.of))
            .map(|(children, (lower, uses))| {
                let lower = lower_bound(lower);
                let upper = uses.map_or(Ty::Any, |x| uppers[x].clone());
                // None is of no kind, and says nothing of the one that the
                // rest of what flows in is of.
                let nullable = lower.as_ref().is_some_and(|x| x.overlaps(&none));
                let lower = lower.map(|x| x.diff(&none)).filter(|x| !x.is_never());
                SolvedTy { lower, upper, nullable, children }
            })
            .collect();

        Solved { ids: self.ids, nodes }
    }

    /// Finds the uses that reach each type variable. A use bounds what flows
    /// into it, which is the other way: it gets into a function where the
    /// function returns, and out of it where a call passes something.
    ///
    /// A use is counted once at each type variable that it reaches, so the
    /// uses can't be passed on from one to the next like what flows in: two
    /// ways to one type variable would count a use twice. They are walked
    /// from where they start instead. What keeps that from taking a walk over
    /// everything for every use is that type variables which flow into each
    /// other are reached by the same uses: the parts of what is stored go
    /// both ways, and so do the variables that scripts hand a value back and
    /// forth with. Such a [cycle](cycles) is one stop of a walk, and the uses
    /// of a type that start in one cycle are one walk.
    fn uses(&self, shared: &[bool], holds_number: &[bool]) -> Uses {
        let len = self.tvs.len();
        let mut uses = Uses { of: vec![None; len], tallies: vec![] };
        if self.uppers.is_empty() {
            return uses;
        }

        // Where a use is on its way: at a type variable, in a phase. What
        // is shared has the one phase.
        let at = |id: usize, phase: Phase| 2 * id + usize::from(phase == Phase::Free || shared[id]);

        let mut ways = vec![vec![]; 2 * len];
        for (id, preds) in self.preds.iter().enumerate() {
            for from in preds.iter().copied() {
                let edge = self.edges[&(from, id)];
                // A use of a `ref` variable is one of the form that it
                // holds. Where the form is there for a number that was
                // stored, it is no use of what the number comes from.
                if edge == Edge::StoredInRef && holds_number[from] {
                    continue;
                }
                for phase in [Phase::Called, Phase::Free] {
                    let next = match edge {
                        _ if phase == Phase::Called && shared[id] => continue,
                        Edge::Sub | Edge::Inst | Edge::StoredInRef => phase,
                        Edge::Exit(_) => Phase::Called,
                        Edge::Enter(_) if phase == Phase::Free => phase,
                        Edge::Enter(_) => continue,
                    };
                    ways[at(id, phase)].push(at(from, next));
                }
            }
            // A use of every call gets wherever one of a single call does,
            // so this adds no type variable to the ones that it reaches. It
            // makes the single call the phase that every use that reaches
            // a type variable is at it in.
            if !shared[id] {
                ways[at(id, Phase::Free)].push(at(id, Phase::Called));
            }
        }

        let starts = self.uppers.keys().map(|x| at(x.0, Phase::Free));
        let (cycle, count) = cycles(&ways, starts);

        let mut next = vec![vec![]; count];
        for (from, ways) in ways.iter().enumerate() {
            let Some(from) = cycle[from] else { continue };
            next[from].extend(ways.iter().filter_map(|x| cycle[*x]).filter(|x| *x != from));
        }
        for next in &mut next {
            next.sort_unstable();
            next.dedup();
        }

        // The uses of a type that start in a cycle reach the same type
        // variables, and are counted at them together.
        let mut kinds = self.uppers.keys().map(|x| &x.1).collect::<Vec<_>>();
        kinds.sort_unstable();
        kinds.dedup();
        let mut walks = HashMap::<(usize, usize), u32>::new();
        for ((id, ty), count) in &self.uppers {
            let kind = kinds.binary_search(&ty).expect("a use is of one of the types of the uses");
            let start = cycle[at(*id, Phase::Free)].expect("a use reaches where it starts");
            *walks.entry((kind, start)).or_default() += count;
        }
        let mut walks = walks.into_iter().collect::<Vec<_>>();
        // By their types, so that a cycle has the uses of a type together.
        walks.sort_unstable();

        let mut tallies = vec![Vec::<(usize, u32)>::new(); count];
        // The walk that got to each cycle last, by its number.
        let mut seen = vec![0; count];
        for (n, ((kind, start), count)) in walks.into_iter().enumerate() {
            let mut work = vec![start];
            while let Some(cycle) = work.pop() {
                if std::mem::replace(&mut seen[cycle], n + 1) == n + 1 {
                    continue;
                }
                match tallies[cycle].last_mut() {
                    Some(last) if last.0 == kind => last.1 += count,
                    _ => tallies[cycle].push((kind, count)),
                }
                work.extend(&next[cycle]);
            }
        }

        let mut tally_of = vec![None; count];
        for id in 0..len {
            let Some(cycle) = cycle[at(id, Phase::Called)] else { continue };
            let tally = *tally_of[cycle].get_or_insert_with(|| {
                let tally =
                    tallies[cycle].iter().map(|(kind, count)| (kinds[*kind].clone(), *count));
                uses.tallies.push(tally.collect());
                uses.tallies.len() - 1
            });
            uses.of[id] = Some(tally);
        }

        uses
    }

    /// What [`Self::uses`] finds, with a walk from every use to each type
    /// variable that it reaches. It is what the uses are by, and what the
    /// tests check the other one against.
    #[cfg(test)]
    fn uses_of_each(&self, shared: &[bool], holds_number: &[bool]) -> Vec<HashMap<Ty, u32>> {
        let is_id = |from: usize, to: usize| {
            self.edges[&(from, to)] == Edge::StoredInRef && holds_number[from]
        };

        let mut upper = vec![HashMap::<Ty, u32>::new(); self.tvs.len()];
        // How far each use got to a type variable, by the number of the use.
        let mut seen = vec![(0, Phase::Called); self.tvs.len()];
        for (n, ((id, ty), count)) in self.uppers.iter().enumerate() {
            let mut work = vec![(*id, Phase::Free)];
            while let Some((id, phase)) = work.pop() {
                let phase = if shared[id] { Phase::Free } else { phase };
                match seen[id] {
                    (use_, earlier) if use_ == n + 1 && earlier >= phase => continue,
                    (use_, _) if use_ == n + 1 => (),
                    _ => *upper[id].entry(ty.clone()).or_default() += count,
                }
                seen[id] = (n + 1, phase);
                for from in self.preds[id].iter().copied().filter(|x| !is_id(*x, id)) {
                    let phase = match self.edges[&(from, id)] {
                        Edge::Sub | Edge::Inst | Edge::StoredInRef => phase,
                        Edge::Exit(_) => Phase::Called,
                        Edge::Enter(_) if phase == Phase::Free => phase,
                        Edge::Enter(_) => continue,
                    };
                    work.push((from, phase));
                }
            }
        }

        upper
    }
}

/// The uses that reach the type variables: the types that they take, and how
/// many uses take each. Type variables that the same uses reach have one
/// tally.
struct Uses {
    /// The tally of each type variable that a use reaches.
    of: Vec<Option<usize>>,
    tallies: Vec<HashMap<Ty, u32>>,
}

/// The cycles of a graph: its nodes in groups of the ones that get to each
/// other, which is each node alone where none gets back to it. They are the
/// ones of the nodes that the starts get to, by their numbers, with how many
/// there are. A cycle has a higher number than any other that it gets to.
fn cycles(
    ways: &[Vec<usize>],
    starts: impl IntoIterator<Item = usize>,
) -> (Vec<Option<usize>>, usize) {
    // Tarjan's algorithm, with the nodes on the way kept here rather than
    // in calls, which a long chain has too many of.
    let mut cycle = vec![None; ways.len()];
    let mut count = 0;
    // When each node was found, and the earliest node found that it gets
    // back to.
    let mut found = vec![None; ways.len()];
    let mut earliest = vec![0; ways.len()];
    let mut order = 0;
    // The nodes that are found and in no cycle yet.
    let mut open = vec![];
    // The nodes on the way from the start, each with how many of its ways
    // are taken.
    let mut path = vec![];

    for start in starts {
        if found[start].is_some() {
            continue;
        }
        path.push((start, 0));
        while let Some((node, taken)) = path.last_mut() {
            let node = *node;
            if *taken == 0 {
                found[node] = Some(order);
                earliest[node] = order;
                order += 1;
                open.push(node);
            }

            if let Some(next) = ways[node].get(*taken).copied() {
                *taken += 1;
                match found[next] {
                    None => path.push((next, 0)),
                    Some(at) if cycle[next].is_none() => earliest[node] = earliest[node].min(at),
                    Some(_) => (),
                }
                continue;
            }

            path.pop();
            if let Some((from, _)) = path.last() {
                earliest[*from] = earliest[*from].min(earliest[node]);
            }
            // The node gets back to none before it, so that the ones found
            // since are the ones that get back to it.
            if found[node] == Some(earliest[node]) {
                while let Some(member) = open.pop() {
                    cycle[member] = Some(count);
                    if member == node {
                        break;
                    }
                }
                count += 1;
            }
        }
    }

    (cycle, count)
}

/// The groups that things fall into as they are joined, by their numbers: the
/// type variables that get to each other as they are, and the roots that
/// constraints are between.
struct Groups {
    parents: Vec<usize>,
}

impl Groups {
    fn new(len: usize) -> Self {
        Self { parents: (0..len).collect() }
    }

    /// The group of a member, by one of its members.
    fn of(&mut self, mut id: usize) -> usize {
        while self.parents[id] != id {
            self.parents[id] = self.parents[self.parents[id]];
            id = self.parents[id];
        }
        id
    }

    fn join(&mut self, a: usize, b: usize) {
        let (a, b) = (self.of(a), self.of(b));
        self.parents[a.max(b)] = a.min(b);
    }
}

/// The lower bounds of a type variable as one type.
fn lower_bound(lower: &HashMap<Ty, Phase>) -> Option<Ty> {
    let mut lowers = lower.keys().collect::<Vec<_>>();
    lowers.sort();
    lowers.into_iter().cloned().reduce(|acc, x| acc.union(&x))
}

/// The upper bounds of a type variable as one type: the bounds that most
/// uses have, without the ones that are at odds with them.
fn upper_bound(upper: &HashMap<Ty, u32>) -> Ty {
    let mut uppers = upper.iter().collect::<Vec<_>>();
    uppers.sort_by(|a, b| b.1.cmp(a.1).then_with(|| a.0.cmp(b.0)));
    uppers.into_iter().fold(Ty::Any, |acc, (ty, _)| {
        let next = acc.intersect(ty);
        if next.is_never() { acc } else { next }
    })
}

/// What the bounds of a type variable leave of it.
struct Bound {
    ty: Ty,
    /// Whether the type is of what flows in, which is all that says if a
    /// variable ever holds nothing.
    stored: bool,
    conflict: bool,
}

impl Solved {
    fn resolve(&self, flow_ty: &Ty, tv: Option<&TyVar>) -> ResolvedTy {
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
                    // What takes the rest says what the arguments after
                    // the parameters are, which are no parameters then.
                    if params.len() <= i && declared.is_some_and(|x| x.rest.is_some()) {
                        continue;
                    }
                    if params.len() <= i {
                        params.resize(i + 1, Param::required(Ty::Any));
                    }
                    params[i].ty = self.resolve_node(&params[i].ty, *child).ty;
                }
                _ => (),
            }
        }

        let generics = declared.map(|x| x.generics.clone()).unwrap_or_default();
        let rest = declared.and_then(|x| x.rest.clone());
        FunctionSignature { generics, params, rest, ret: ret.unwrap_or(Ty::void()) }
    }

    /// The fields of a type variable, each as its first use spells it.
    fn fields(&self, tv: Option<&TyVar>) -> Vec<(String, ResolvedTy)> {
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
        db::Database,
        game_data::form_sets,
        hir::constraint::{MAX_TV_DEPTH, TvRoot},
        test_support::add_doc,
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
        let sig = FunctionSignature::new(vec![Ty::Any, Ty::string()], Ty::number());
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
        let function = Ty::func(FunctionSignature::new(vec![], Ty::Any));
        let constraints = [
            lower_bound(function, &f),
            subtype(&f, &g),
            lower_bound(Ty::number(), &f.ret().unwrap()),
            lower_bound(Ty::string(), &g.param(0).unwrap()),
        ];
        let sig = resolve(&constraints, &f).ty;
        let sig = sig.as_func().unwrap();
        assert_eq!(sig.ret, Ty::number());
        assert_eq!(sig.params, [Param::required(Ty::string())]);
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

        let function = Ty::func(FunctionSignature::new(vec![], Ty::Any));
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

    /// A function with two calls of it, which pass the types. The parts of
    /// its signature are all there is to it: no variable holds them.
    fn two_calls(body: &[Constraint], passed: [Ty; 2]) -> (Vec<Constraint>, [TyVar; 3]) {
        let (f, c1, c2) = (tv("f"), tv("c1"), tv("c2"));
        let [first, second] = passed;
        let mut constraints = vec![
            Constraint::Inst(f.clone(), c1.clone()),
            Constraint::Inst(f.clone(), c2.clone()),
            lower_bound(first, &c1.param(0).unwrap()),
            lower_bound(second, &c2.param(0).unwrap()),
        ];
        constraints.extend_from_slice(body);
        (constraints, [f, c1, c2])
    }

    fn returns_its_parameter() -> Constraint {
        subtype(&tv("f").param(0).unwrap(), &tv("f").ret().unwrap())
    }

    #[test]
    fn a_call_gets_back_what_it_passes_and_no_more() {
        let both = Ty::number().union(&Ty::string());
        let (constraints, [f, c1, c2]) =
            two_calls(&[returns_its_parameter()], [Ty::number(), Ty::string()]);
        assert_eq!(resolve(&constraints, &c1.ret().unwrap()).ty, Ty::number());
        assert_eq!(resolve(&constraints, &c2.ret().unwrap()).ty, Ty::string());
        // The function is passed what every call passes.
        assert_eq!(resolve(&constraints, &f.param(0).unwrap()).ty, both);
        assert_eq!(resolve(&constraints, &f.ret().unwrap()).ty, both);

        // What the function returns by itself is returned at every call.
        let body = [returns_its_parameter(), lower_bound(Ty::bool_(), &f.ret().unwrap())];
        let (constraints, [_, c1, _]) = two_calls(&body, [Ty::number(), Ty::string()]);
        let returned = resolve(&constraints, &c1.ret().unwrap()).ty;
        assert_eq!(returned, Ty::number().union(&Ty::bool_()));

        // A call that is no instance is one of every call.
        let (mut constraints, [f, c1, _]) =
            two_calls(&[returns_its_parameter()], [Ty::number(), Ty::string()]);
        constraints.push(lower_bound(Ty::bool_(), &f.param(0).unwrap()));
        let returned = resolve(&constraints, &c1.ret().unwrap()).ty;
        assert_eq!(returned, Ty::number().union(&Ty::bool_()));
    }

    #[test]
    fn a_use_of_what_a_call_returns_is_one_of_what_that_call_passes() {
        let (mut constraints, [f, c1, c2]) =
            two_calls(&[returns_its_parameter()], [Ty::Any, Ty::Any]);
        constraints.push(upper_bound(&c1.ret().unwrap(), Ty::number()));
        assert_eq!(resolve(&constraints, &c1.param(0).unwrap()).ty, Ty::number());
        assert_eq!(resolve(&constraints, &c2.param(0).unwrap()).ty, Ty::Any);

        // A use in the function is one of what every call passes.
        constraints.push(upper_bound(&f.param(0).unwrap(), Ty::number()));
        assert_eq!(resolve(&constraints, &c2.param(0).unwrap()).ty, Ty::number());
    }

    #[test]
    fn what_outlives_a_call_is_of_every_call() {
        // The function stores its parameter in `g`, and returns what `g`
        // holds.
        let (f, g) = (tv("f"), tv("g"));
        let body = [subtype(&f.param(0).unwrap(), &g), subtype(&g, &f.ret().unwrap())];
        let (constraints, [_, c1, c2]) = two_calls(&body, [Ty::number(), Ty::string()]);
        let both = Ty::number().union(&Ty::string());
        assert_eq!(resolve(&constraints, &c1.ret().unwrap()).ty, both);
        assert_eq!(resolve(&constraints, &c2.ret().unwrap()).ty, both);

        // A use of what a call returns is one of what `g` holds, whichever
        // call stored it.
        let (mut constraints, [_, c1, c2]) = two_calls(&body, [Ty::Any, Ty::Any]);
        constraints.push(upper_bound(&c1.ret().unwrap(), Ty::number()));
        assert_eq!(resolve(&constraints, &c2.param(0).unwrap()).ty, Ty::number());
    }

    #[test]
    fn a_call_in_a_function_is_of_each_call_of_that_function() {
        // `h` returns what `f` does of its parameter, and so does a function
        // that calls `h`.
        let names = ["f", "h", "i", "j", "k"];
        let mut constraints = vec![returns_its_parameter()];
        for (n, pair) in names.windows(2).enumerate() {
            let (callee, caller, call) = (tv(pair[0]), tv(pair[1]), tv(&format!("in{n}")));
            constraints.extend([
                Constraint::Inst(callee, call.clone()),
                subtype(&caller.param(0).unwrap(), &call.param(0).unwrap()),
                subtype(&call.ret().unwrap(), &caller.ret().unwrap()),
            ]);
        }
        let (k, c1, c2) = (tv("k"), tv("c1"), tv("c2"));
        constraints.extend([
            Constraint::Inst(k.clone(), c1.clone()),
            Constraint::Inst(k, c2.clone()),
            lower_bound(Ty::number(), &c1.param(0).unwrap()),
            lower_bound(Ty::string(), &c2.param(0).unwrap()),
        ]);
        assert_eq!(resolve(&constraints, &c1.ret().unwrap()).ty, Ty::number());
        assert_eq!(resolve(&constraints, &c2.ret().unwrap()).ty, Ty::string());

        // A function that calls itself gets to no end of calls.
        let (f, again) = (tv("f"), tv("again"));
        let body = [
            returns_its_parameter(),
            Constraint::Inst(f.clone(), again.clone()),
            subtype(&f.param(0).unwrap(), &again.param(0).unwrap()),
            subtype(&again.ret().unwrap(), &f.ret().unwrap()),
        ];
        let (constraints, [_, c1, c2]) = two_calls(&body, [Ty::number(), Ty::string()]);
        assert_eq!(resolve(&constraints, &c1.ret().unwrap()).ty, Ty::number());
        assert_eq!(resolve(&constraints, &c2.ret().unwrap()).ty, Ty::string());
    }

    #[test]
    fn the_parts_of_what_a_call_passes_are_of_that_call() {
        // The function returns the array that it is passed, with a bool that
        // it stores in it.
        let f = tv("f");
        let elem = |x: &TyVar| x.elem().unwrap();
        let body = [returns_its_parameter(), lower_bound(Ty::bool_(), &elem(&f.param(0).unwrap()))];
        let array = Ty::array(Ty::Any);
        let (mut constraints, [_, c1, c2]) = two_calls(&body, [array.clone(), array]);
        constraints.extend([
            lower_bound(Ty::number(), &elem(&c1.param(0).unwrap())),
            lower_bound(Ty::string(), &elem(&c2.param(0).unwrap())),
        ]);

        let with_bool = |ty: Ty| Ty::array(ty.union(&Ty::bool_()));
        assert_eq!(resolve(&constraints, &c1.ret().unwrap()).ty, with_bool(Ty::number()));
        assert_eq!(resolve(&constraints, &c2.ret().unwrap()).ty, with_bool(Ty::string()));
        // The array that a call passes is the one with the bool.
        assert_eq!(resolve(&constraints, &c1.param(0).unwrap()).ty, with_bool(Ty::number()));

        // What a call stores in the array that it got back is in the one
        // that it passed, and in no other.
        constraints.push(lower_bound(Ty::ref_(), &elem(&c1.ret().unwrap())));
        let passed = resolve(&constraints, &c1.param(0).unwrap()).ty;
        assert_eq!(passed, with_bool(Ty::number().union(&Ty::ref_())));
        assert_eq!(resolve(&constraints, &c2.param(0).unwrap()).ty, with_bool(Ty::string()));
    }

    #[test]
    fn a_function_that_is_passed_is_called_at_the_call_that_passes_it() {
        // `f` calls its first parameter with the second, and returns what
        // that does. The calls pass functions that return their parameters.
        let f = tv("f");
        let (callback, passed) = (f.param(0).unwrap(), f.param(1).unwrap());
        let mut constraints = vec![
            subtype(&passed, &callback.param(0).unwrap()),
            subtype(&callback.ret().unwrap(), &f.ret().unwrap()),
        ];
        let call = |n: usize, ty: Ty, constraints: &mut Vec<Constraint>| {
            let (call, lambda) = (tv(&format!("c{n}")), tv(&format!("l{n}")));
            constraints.extend([
                Constraint::Inst(tv("f"), call.clone()),
                subtype(&lambda.param(0).unwrap(), &lambda.ret().unwrap()),
                subtype(&lambda, &call.param(0).unwrap()),
                lower_bound(ty, &call.param(1).unwrap()),
            ]);
            (call, lambda)
        };
        let (c1, l1) = call(1, Ty::number(), &mut constraints);
        let (c2, l2) = call(2, Ty::string(), &mut constraints);

        assert_eq!(resolve(&constraints, &c1.ret().unwrap()).ty, Ty::number());
        assert_eq!(resolve(&constraints, &c2.ret().unwrap()).ty, Ty::string());
        assert_eq!(resolve(&constraints, &l1.param(0).unwrap()).ty, Ty::number());
        assert_eq!(resolve(&constraints, &l2.param(0).unwrap()).ty, Ty::string());
    }

    #[test]
    fn a_number_that_a_function_stores_in_a_ref_variable_is_the_id_of_a_form() {
        let f = tv("f");
        let body = [Constraint::StoredInRef(f.param(0).unwrap(), f.ret().unwrap())];
        let (constraints, [_, c1, c2]) = two_calls(&body, [Ty::number(), Ty::string()]);
        let returned = resolve(&constraints, &c1.ret().unwrap()).ty;
        assert_eq!(returned, Ty::number().stored_in_ref());
        assert_eq!(resolve(&constraints, &c2.ret().unwrap()).ty, Ty::string());

        // As it is where the function returns it that way as well.
        let body = [body[0].clone(), returns_its_parameter()];
        let (constraints, [_, c1, _]) = two_calls(&body, [Ty::number(), Ty::string()]);
        assert_eq!(resolve(&constraints, &c1.ret().unwrap()).ty, Ty::number());
    }

    #[test]
    fn cycles_are_the_nodes_that_get_to_each_other() {
        // 0 gets to 1 and 2, which get to each other and to 3. Nothing that
        // is walked gets to 4 and 5.
        let ways = [vec![1], vec![2], vec![1, 3], vec![], vec![0], vec![]];
        let (cycle, count) = cycles(&ways, [0, 2]);
        assert_eq!(count, 3);
        assert_eq!(cycle[1], cycle[2]);
        assert!(cycle[0] > cycle[1] && cycle[1] > cycle[3]);
        assert_eq!(cycle[4..], [None, None]);

        // A way that is long is walked like any other.
        let len = 200_000;
        let chain = (0..len).map(|x| vec![(x + 1) % len]).collect::<Vec<_>>();
        assert_eq!(cycles(&chain, [0]), (vec![Some(0); len], 1));
        let chain = (0..len).map(|x| if x + 1 < len { vec![x + 1] } else { vec![] });
        assert_eq!(cycles(&chain.collect::<Vec<_>>(), [0]).1, len);
    }

    /// What a type variable is in a workspace of scripts. Solving them
    /// checks the uses that are found against a walk from each one.
    fn solved(scripts: impl IntoIterator<Item = String>, tv: &TyVar) -> String {
        let mut db = Database::new();
        for (i, script) in scripts.into_iter().enumerate() {
            add_doc(&mut db, &i.to_string(), &script);
        }
        for _ in db.analyze_workspace() {}
        assert!(db.files.iter().all(|x| x.meta.diagnostics.is_empty()));
        assert!(db.files.iter().all(|x| x.type_diagnostics.is_empty()));

        db.solution.resolve(&Ty::Any, Some(tv)).ty.to_string()
    }

    #[test]
    fn uses_reach_all_that_scripts_hand_back_and_forth() {
        // The variables of a quest, which every script reads one of and
        // stores in another: all of them flow into each other.
        let quest = (0..40).map(|i| {
            let (from, to) = (i % 10, (i * 7 + 3) % 10);
            format!("name s{i}; fn () {{ int a = Quest.v{from}; Quest.v{to} = a; }}")
        });
        assert_eq!(solved(quest, &tv("quest").field("v3").unwrap()), "number");

        // An array of arrays that one script takes from the one before it,
        // and gives to a function.
        let passed = (0..40).map(|i| {
            let from = if i == 0 { "Table".to_string() } else { format!("Pass{}", i - 1) };
            format!(
                "name s{i}; fn () {{ array data = {from}; array row = data[0]; int n = row[1]; \
                 Pass{i} = data; Helper(data); }}"
            )
        });
        let helper = "name Helper; fn (array a) { array row = a[0]; a[1] = row; }".to_string();
        assert_eq!(solved(passed.chain([helper]), &tv("table")), "array<array<number>>");

        // A quest that nothing declares, stored in a variable by each script.
        let stored = (0..40).map(|i| {
            let (from, to) = (i % 10, (i * 7 + 3) % 10);
            format!("name s{i}; fn () {{ ref q = Mine; int a = Mine.v{from}; Mine.v{to} = a; }}")
        });
        assert_eq!(solved(stored, &tv("mine").field("v3").unwrap()), "number");
    }
}
