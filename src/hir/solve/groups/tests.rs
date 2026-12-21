use super::*;
use crate::{
    db::Database,
    test_support::{Fixture, add_doc, fixtures},
};

/// Analyzes what is modified, and checks the groups against the constraints.
fn analyze(db: &mut Database) {
    for _ in db.analyze_workspace() {}
    assert_whole(db);
}

/// Checks that the groups say what the constraints of all files say when
/// they are solved at once, and that they are made of those constraints.
fn assert_whole(db: &Database) {
    let whole = solve(db.files.iter().flat_map(|x| &x.constraints));
    let solution = &db.solution;

    // What is left of a type variable is its bounds and its parts, which
    // are type variables of their own.
    let left = |solved: &Solved, tv: &TyVar| {
        let node = &solved.nodes[solved.ids[tv]];
        let parts = node.children.iter().map(|x| x.0.clone()).collect::<HashSet<_>>();
        (node.lower.clone(), node.upper.clone(), node.nullable, parts)
    };
    for tv in whole.ids.keys() {
        let solved = solution.solved(Some(tv)).unwrap_or_else(|| panic!("no group has {tv:?}"));
        assert_eq!(left(solved, tv), left(&whole, tv), "{tv:?}");
    }
    // The groups know no other type variable.
    let known = solution.groups.values().map(|x| x.solved.ids.len()).sum::<usize>();
    assert_eq!(known, whole.ids.len());

    // Every constraint is in one group, which has its roots and no other.
    let places = |file: FileId| (0..db[file].constraints.len()).map(move |x| (file.0, x as u32));
    let all = db.files.ids().flat_map(places).collect_vec();
    let in_groups = solution.groups.values().flat_map(|x| &x.constraints).map(|x| (x.0.0, x.1));
    assert_eq!(in_groups.sorted().collect_vec(), all);

    let mut roots = 0;
    for (id, group) in &solution.groups {
        let mut named = group
            .constraints
            .iter()
            .flat_map(|x| db[x.0].constraints[x.1 as usize].roots().map(|x| solution.roots[x]));
        assert!(named.all(|x| x == *id));
        assert!(group.roots.iter().all(|x| solution.roots[x] == *id));
        roots += group.roots.len();

        // And every file knows the groups that it has constraints in.
        for (file, _) in &group.constraints {
            assert!(solution.files[file].contains(id), "{file:?} in {id}");
        }
    }
    assert_eq!(roots, solution.roots.len());
    for (file, groups) in &solution.files {
        let has = |id: &usize| solution.groups[id].constraints.iter().any(|x| x.0 == *file);
        assert!(groups.iter().all(has) && groups.iter().all_unique(), "{file:?}");
    }
}

/// The number of the group that a global name is in.
fn group_of(db: &Database, name: &str) -> Option<usize> {
    db.solution.roots.get(&TyVar::global(name).root).copied()
}

fn resolve(db: &Database, name: &str) -> Ty {
    db.solution.resolve(&Ty::Any, Some(&TyVar::global(name))).ty
}

#[test]
fn a_group_is_solved_again_for_its_own_files_alone() {
    let mut db = Database::new();
    let a = add_doc(&mut db, "a", "name a; fn () { Shared = 1; }");
    add_doc(&mut db, "b", "name b; fn () { int x = Shared; x = Count; }");
    add_doc(&mut db, "c", "name c; fn () { Other = \"\"; }");
    analyze(&mut db);
    assert_eq!(resolve(&db, "Shared"), Ty::number());
    assert_eq!(resolve(&db, "Other"), Ty::string());
    // What flows into one variable is one group, whatever files it is in.
    assert_eq!(group_of(&db, "Shared"), group_of(&db, "Count"));
    assert_ne!(group_of(&db, "Shared"), group_of(&db, "Other"));

    let (shared, other) = (group_of(&db, "Shared"), group_of(&db, "Other"));
    db.update_doc_text(a, "name a; fn () { Shared = \"\"; }".into());
    analyze(&mut db);
    assert_eq!(resolve(&db, "Shared"), Ty::string());
    assert_ne!(group_of(&db, "Shared"), shared);
    assert_eq!(group_of(&db, "Other"), other);

    // A file that names a variable no more leaves it to the other ones,
    // which is one that stores it in a number here.
    db.update_doc_text(a, "name a; fn () {}".into());
    analyze(&mut db);
    assert_eq!(resolve(&db, "Shared"), Ty::number());
    assert_eq!(group_of(&db, "Other"), other);
}

#[test]
fn groups_are_one_with_a_constraint_between_them_and_two_without_it() {
    let mut db = Database::new();
    add_doc(&mut db, "a", "name a; fn () { One = 1; }");
    add_doc(&mut db, "b", "name b; fn () { Two = \"\"; }");
    let c = add_doc(&mut db, "c", "name c; fn () {}");
    analyze(&mut db);
    assert_ne!(group_of(&db, "One"), group_of(&db, "Two"));

    db.update_doc_text(c, "name c; fn () { Two = One; }".into());
    analyze(&mut db);
    assert_eq!(group_of(&db, "One"), group_of(&db, "Two"));
    assert_eq!(resolve(&db, "Two"), Ty::number().union(&Ty::string()));

    db.update_doc_text(c, "name c; fn () {}".into());
    analyze(&mut db);
    assert_ne!(group_of(&db, "One"), group_of(&db, "Two"));
    assert_eq!(resolve(&db, "Two"), Ty::string());
}

#[test]
fn a_file_with_fewer_constraints_leaves_none_behind() {
    let mut db = Database::new();
    let a = add_doc(&mut db, "a", "name a; fn () { P = 1; P = Q; Q = R; R = \"\"; S = P; }");
    let b = add_doc(&mut db, "b", "name b; fn () { int x = P; string y = R; S = x; }");
    analyze(&mut db);

    db.update_doc_text(a, "name a; fn () { P = 1; }".into());
    analyze(&mut db);
    db.update_doc_text(b, "name b;".into());
    analyze(&mut db);
    assert_eq!(resolve(&db, "P"), Ty::number());
    db.update_doc_text(a, "".into());
    analyze(&mut db);
    assert!(db.solution.groups.is_empty() && db.solution.roots.is_empty());
}

#[test]
fn an_analysis_dropped_early_leaves_the_groups_to_the_next() {
    let mut db = Database::new();
    let a = add_doc(&mut db, "a", "name a; fn () { P = 1; Q = P; }");
    let b = add_doc(&mut db, "b", "name b; fn () { int x = Q; }");
    analyze(&mut db);

    // The first file has other constraints by now than the ones that the
    // groups are made of.
    db.update_doc_text(a, "name a; fn () { Q = \"\"; }".into());
    db.update_doc_text(b, "name b; fn () { string x = Q; P = x; }".into());
    db.analyze_workspace().next();
    analyze(&mut db);
    assert_eq!(resolve(&db, "P"), Ty::string());
}

#[test]
fn a_removed_file_leaves_its_groups_to_the_other_files() {
    let mut db = Database::new();
    let a = add_doc(&mut db, "a", "name a; fn () { Shared = 1; Own = 2; }");
    add_doc(&mut db, "b", "name b; fn () { Shared = \"\"; }");
    analyze(&mut db);
    assert_eq!(resolve(&db, "Shared"), Ty::number().union(&Ty::string()));

    db.remove_doc(a);
    analyze(&mut db);
    assert_eq!(resolve(&db, "Shared"), Ty::string());
    assert_eq!(group_of(&db, "Own"), None);

    // A file that is removed between its analysis and the groups of it has
    // constraints that no group is made of.
    let c = add_doc(&mut db, "c", "name c; fn () { Shared = 1; }");
    db.analyze_workspace().next();
    db.remove_doc(c);
    analyze(&mut db);
    assert_eq!(resolve(&db, "Shared"), Ty::string());

    // And one that is removed after the groups, with an analysis that is
    // dropped before the next ones.
    let d = add_doc(&mut db, "d", "name d; fn () { Shared = 1; }");
    let e = add_doc(&mut db, "e", "name e; fn () { Shared = 2; }");
    analyze(&mut db);
    db.remove_doc(d);
    db.update_doc_text(e, "name e; fn () { Other = Shared; }".into());
    db.analyze_workspace().next();
    analyze(&mut db);
    assert_eq!(resolve(&db, "Other"), Ty::string());
}

/// A workspace of scripts that knows the commands, with the files in the
/// order of the scripts.
fn workspace(scripts: &[Fixture]) -> (Database, Vec<FileId>) {
    let mut db = Database::new();
    db.load_functions();
    let files = scripts.iter().map(|x| add_doc(&mut db, &x.name, &x.text)).collect();

    (db, files)
}

#[test]
fn the_groups_of_the_fixtures_say_what_their_constraints_say_at_once() {
    let (mut db, files) = workspace(&fixtures("gek"));
    analyze(&mut db);
    assert!(db.solution.groups.len() > files.len());
}

#[test]
fn the_groups_follow_the_edits_of_the_fixtures() {
    // Without the scripts of the errors, which name the same few variables
    // as everything at once: their group takes long to solve again and again.
    let is_error = |x: &Fixture| x.name.starts_with("errors/");
    let scripts = fixtures("gek").into_iter().filter(|x| !is_error(x)).collect_vec();
    let (mut db, files) = workspace(&scripts);
    analyze(&mut db);

    // Every few files take the text of another one, which is a script of
    // another name with other variables, and then nothing.
    for (i, file) in files.iter().enumerate().step_by(3) {
        let other = &scripts[(i + 11) % scripts.len()];
        db.update_doc_text(*file, other.text.clone());
        analyze(&mut db);
        db.update_doc_text(*file, "".into());
        analyze(&mut db);
    }
    for (file, script) in files.iter().zip(&scripts) {
        db.update_doc_text(*file, script.text.clone());
    }
    analyze(&mut db);
}

#[test]
fn the_groups_follow_the_removal_of_the_fixtures() {
    let is_error = |x: &Fixture| x.name.starts_with("errors/");
    let scripts = fixtures("gek").into_iter().filter(|x| !is_error(x)).collect_vec();
    let (mut db, files) = workspace(&scripts);
    analyze(&mut db);

    // Every few files are gone, one after another and then some at once.
    for file in files.iter().step_by(3) {
        db.remove_doc(*file);
        analyze(&mut db);
    }
    for file in files.iter().skip(1).step_by(3) {
        db.remove_doc(*file);
    }
    analyze(&mut db);
}
