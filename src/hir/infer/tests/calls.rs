//! What a call is a call of, what it takes and what it returns.

use super::*;

#[test]
fn names_resolve_case_insensitively_and_by_alias() {
    let probes = fn_probes(&in_fn("ref x = call(fn () -> 1); probe(CALL(fn () -> 1));"));
    assert_eq!(probes[0].0, Ty::number());
    assert!(!constraints(&in_fn("gbo();")).is_empty());
    let mut db = Database::new();
    db.load_functions();
    let file_id = add_doc(&mut db, "test", &in_fn("x = gbo(); y = getbaseobject();"));
    for _ in db.analyze_workspace() {}
    assert!(db[file_id].unknowns.iter().all(|x| x == "x" || x == "y"));
}

#[test]
fn call_returns_what_the_callee_returns() {
    let probes =
        fn_probes(&in_fn("ref f = fn (int n) -> \"\"; probe(Call(f, 5)); ref g; probe(Call(g));"));
    assert_eq!(probes[0].0, Ty::string());
    assert_eq!(probes[1].0, Ty::Any);
}

#[test]
fn default_returns_can_be_numbers_or_refs() {
    let probes = fn_probes(&in_fn("probe(GetActorValue(\"Strength\"));"));
    assert_eq!(probes[0].0, Ty::number().union(&Ty::ref_()));
}

#[test]
fn overrides_replace_bundled_return_types() {
    let probes = fn_probes(&in_fn("probe(GetEquippedWeaponRef());"));
    assert_eq!(probes[0].0, Ty::forms(form_sets::REFERENCE).or_nothing());
}

#[test]
fn overloads_pick_by_arity_and_overlap() {
    let mut db = Database::new();
    let gdb = db.add_source("test", false);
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
        &in_fn("probe(Foo(1)); probe(Foo(\"\")); probe(Foo(1, 2)); probe(Foo(y));"),
    );
    assert_eq!(probes[0].0, Ty::number());
    assert_eq!(probes[1].0, Ty::string());
    assert_eq!(probes[2].0, Ty::ref_().or_nothing());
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

#[test]
fn user_function_params_are_checked() {
    let stmts = "fn foo(int x) {}; foo(\"\"); ref f = fn (string s) -> s; call(f, 1);";
    assert_eq!(errors(stmts).len(), 2);
}

#[test]
fn optional_params_are_skipped_like_the_compiler_does() {
    assert_eq!(errors("GetFirstRef(\"\");"), []);
}

#[test]
fn variadic_params_take_every_argument_left() {
    let mut db = Database::new();
    let gdb = db.add_source("test", false);
    let numbers = decl::Param { ty: TyPat::Ty(Ty::number()), optional: true, variadic: true };
    db.add_test_fn(gdb, FnDecl {
        name: "Foo".into(),
        overloads: vec![Overload { params: vec![numbers], ret: TyPat::Ty(Ty::number()) }],
        source: decl::DeclSource::Override,
        receiver: None,
        callee: None,
        guard: None,
    });

    let file_id = add_doc(&mut db, "test", &in_fn("Foo(); Foo(1, 2); Foo(1, \"a\", \"b\");"));
    for _ in db.analyze_workspace() {}
    assert_eq!(db[file_id].type_diagnostics.len(), 2);
}

#[test]
fn arguments_are_bounded_by_the_parameter_they_go_to() {
    let mut db = Database::new();
    let gdb = db.add_source("test", false);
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
    let file_id = add_doc(&mut db, "test", &in_fn("ref rf; Foo(rf); string s; Foo(s, rf);"));
    for _ in db.analyze_workspace() {}
    assert_eq!(db[file_id].type_diagnostics, []);

    let is_number = |x: &&Constraint| matches!(x, Constraint::Upper(_, ty) if *ty == Ty::number());
    assert_eq!(db[file_id].constraints.iter().filter(is_number).count(), 0);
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
    let probes = fn_probes(&in_fn(
        "probe(TypeOf(1)); probe(TypeOf(true)); probe(TypeOf(\"a\")); ref rf; probe(TypeOf(rf)); \
         probe(TypeOf(ar_Construct(\"stringmap\"))); probe(TypeOf([1]));",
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
    let ty = fn_probes(&in_fn("probe(TypeOf(y));"))[0].0.clone();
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
    let probes = fn_probes(&in_fn(
        "ref rf; probe(rf.GetEquippedObject(5)); probe(rf.GetEquippedObject(2)); \
         probe(rf.GetEquippedObject(19)); int i; probe(rf.GetEquippedObject(i)); \
         probe(rf.GetEquippedObject(20)); probe(rf.GetEqObj(5));",
    ));
    assert_eq!(probes[0].0, weapon_slot.or_nothing());
    assert_eq!(probes[1].0, armor.or_nothing());
    assert_eq!(probes[2].0, armor.or_nothing());
    assert_eq!(probes[3].0, weapon_slot.or_nothing());
    assert_eq!(probes[4].0, weapon_slot.or_nothing());
    assert_eq!(probes[5].0, weapon_slot.or_nothing());
}

#[test]
fn get_equipped_object_still_needs_an_actor() {
    assert_eq!(errors("ref rf; if (IsBaseForm(rf)) { rf.GetEquippedObject(5); }").len(), 1);
}

#[test]
fn overloads_only_see_what_earlier_ones_left() {
    let mut db = Database::new();
    let gdb = db.add_source("test", false);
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
        &in_fn(
            "probe(Foo(c ? 1 : 2, \"\")); string s; probe(Foo(c ? 1 : 2, s)); probe(Foo(y, \"\"));",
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
    let gdb = db.add_source("test", false);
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
        &in_fn("probe(Foo(\"a\")); probe(Foo(\"b\")); string s; probe(Foo(s)); probe(Foo(y));"),
    );
    assert_eq!(probes[0].0, Ty::number());
    assert_eq!(probes[1].0, Ty::bool_());
    assert_eq!(probes[2].0, Ty::number().union(&Ty::bool_()));
    assert_eq!(probes[3].0, Ty::number().union(&Ty::bool_()).union(&Ty::ref_()));
}

#[test]
fn an_argument_of_a_function_is_checked_against_its_own_parameter() {
    let msg =
        |from: &str, to: &str| (format!("Cannot convert from {from} to {to}"), DeclSource::User);
    let decl = "ref f = fn (string s, int n) {};";
    assert_eq!(errors(&format!("{decl} f(\"a\", 1); Call(f, \"a\", 1);")), []);
    assert_eq!(errors(&format!("{decl} f(\"a\", \"b\");")), [msg("\"b\"", "number")]);
    assert_eq!(errors(&format!("{decl} f(1, 2);")), [msg("1", "string")]);
    // A command that calls has the function before them.
    assert_eq!(errors(&format!("{decl} Call(f, \"a\", \"b\");")), [msg("\"b\"", "number")]);
    assert_eq!(errors(&format!("{decl} Call(f, 1, 2);")), [msg("1", "string")]);
}
