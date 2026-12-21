use std::collections::{HashMap, HashSet};

use itertools::Itertools;

use super::{Groups, ResolvedTy, Solved, solve};
use crate::{
    db::FileId,
    hir::{
        constraint::{Constraint, TvRoot, TyVar},
        ty::Ty,
    },
};

/// What the constraints of a workspace leave of its type variables.
///
/// A constraint is between the roots of the type variables that it names,
/// see [`Constraint::roots`]. So the roots fall into groups that no
/// constraint is between, and what one group is says nothing of another.
/// Each is solved on its own, which leaves what solving all of them at once
/// does. It is solved again when a file that has a constraint in it is
/// analyzed again, and stays as it is for any other file.
#[derive(Debug, Default)]
pub struct Solution {
    /// The groups, by the numbers that they are known by here.
    groups: HashMap<usize, Group>,
    /// The number of the next group.
    next: usize,
    /// The group of each root.
    roots: HashMap<TvRoot, usize>,
    /// The groups that each file has constraints in.
    files: HashMap<FileId, Vec<usize>>,
}

#[derive(Debug)]
struct Group {
    /// The constraints, each by its file and its place among the ones of
    /// the file, in that order. A place is one of the constraints that the
    /// file had when the group was solved.
    constraints: Vec<(FileId, u32)>,
    roots: Vec<TvRoot>,
    solved: Solved,
}

impl Solution {
    /// Follows the files that were analyzed again, by the constraints that
    /// each file has now. The groups that they had constraints in are solved
    /// again, with the ones that their constraints are between now. A group
    /// that is two without a constraint that is gone is two from then on,
    /// and two that a new one is between are one.
    pub fn update<'a>(
        &mut self,
        analyzed: &[FileId],
        constraints: impl Fn(FileId) -> &'a [Constraint],
    ) {
        let analyzed = analyzed.iter().copied().collect::<HashSet<_>>();

        let mut stale = HashSet::new();
        for file in &analyzed {
            stale.extend(self.files.remove(file).into_iter().flatten());
            let roots = constraints(*file).iter().flat_map(Constraint::roots);
            stale.extend(roots.filter_map(|x| self.roots.get(x)));
        }

        // What the groups are made of anew: the constraints that other files
        // have in them, and all that the analyzed files have now.
        let mut members = vec![];
        for id in &stale {
            let group = self.groups.remove(id).expect("a group that is known has a number");
            for root in &group.roots {
                self.roots.remove(root);
            }
            members.extend(group.constraints.into_iter().filter(|x| !analyzed.contains(&x.0)));
        }
        for file in members.iter().map(|x| x.0).unique() {
            self.files.entry(file).or_default().retain(|x| !stale.contains(x));
        }
        for file in &analyzed {
            members.extend((0..constraints(*file).len()).map(|x| (*file, x as u32)));
        }
        // In the order of the files and of their constraints, whatever the
        // groups were: a field is spelled as its first use spells it.
        members.sort_unstable_by_key(|x| (x.0.0, x.1));

        self.solve(members, constraints);
    }

    /// Solves constraints that are in no group, as the groups that they
    /// fall into.
    fn solve<'a>(
        &mut self,
        members: Vec<(FileId, u32)>,
        constraints: impl Fn(FileId) -> &'a [Constraint],
    ) {
        let constraint = |(file, place): (FileId, u32)| &constraints(file)[place as usize];
        let roots_of = |x: &(FileId, u32)| constraint(*x).roots();

        // The roots are numbered as they come, and a group is known by the
        // first of its roots.
        let mut numbers = HashMap::new();
        for root in members.iter().flat_map(roots_of) {
            let next = numbers.len();
            numbers.entry(root).or_insert(next);
        }
        let mut groups = Groups::new(numbers.len());
        for member in &members {
            let mut roots = roots_of(member).map(|x| numbers[x]);
            let first = roots.next().expect("a constraint names a type variable");
            roots.for_each(|x| groups.join(first, x));
        }

        let mut roots = HashMap::<_, Vec<_>>::new();
        for (root, number) in numbers.iter().sorted_by_key(|x| x.1) {
            roots.entry(groups.of(*number)).or_default().push((*root).clone());
        }
        let mut group_of = |x: &(FileId, u32)| {
            let first = roots_of(x).next().expect("a constraint names a type variable");
            groups.of(numbers[first])
        };
        let members = members.into_iter().map(|x| (group_of(&x), x));
        // The sort keeps the constraints of a group in their order.
        let members = members.sorted_by_key(|x| x.0).chunk_by(|x| x.0);

        for (group, members) in &members {
            let constraints = members.map(|x| x.1).collect_vec();
            let roots = roots.remove(&group).expect("a group has the roots of its constraints");
            let solved = solve(constraints.iter().map(|x| constraint(*x)));

            let id = self.next;
            self.next += 1;
            for root in &roots {
                self.roots.insert(root.clone(), id);
            }
            for file in constraints.iter().map(|x| x.0).dedup() {
                self.files.entry(file).or_default().push(id);
            }
            self.groups.insert(id, Group { constraints, roots, solved });
        }
    }

    /// What the group of a type variable leaves of the ones in it.
    fn solved(&self, tv: Option<&TyVar>) -> Option<&Solved> {
        let group = self.roots.get(&tv?.root)?;
        Some(&self.groups[group].solved)
    }

    pub fn resolve(&self, flow_ty: &Ty, tv: Option<&TyVar>) -> ResolvedTy {
        match self.solved(tv) {
            Some(solved) => solved.resolve(flow_ty, tv),
            // What no constraint names is all that the flow says of it.
            None => ResolvedTy { ty: flow_ty.clone(), inferred: false, conflict: false },
        }
    }

    /// The fields of a type variable, each as its first use spells it.
    pub fn fields(&self, tv: Option<&TyVar>) -> Vec<(String, ResolvedTy)> {
        self.solved(tv).map(|x| x.fields(tv)).unwrap_or_default()
    }
}

#[cfg(test)]
mod tests;
