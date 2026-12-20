//! What a script says of the names that nothing declares: the bounds of their
//! type variables.

use super::*;
use crate::hir::constraint::TvProj;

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
        Constraint::Lower(ty, tv) => *ty == any_function() && matches!(tv.root, TvRoot::Lambda(..)),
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
    assert!(!constraints.iter().any(|x| matches!(x, Constraint::Lower(ty, _) if ty.is_never())));
}

#[test]
fn any_is_never_a_bound() {
    let constraints = constraints("name a; fn () { x = y; }");
    assert!(!constraints.iter().any(|x| matches!(x, Constraint::Lower(Ty::Any, _))));
    assert!(!constraints.iter().any(|x| matches!(x, Constraint::Upper(_, Ty::Any))));
}
