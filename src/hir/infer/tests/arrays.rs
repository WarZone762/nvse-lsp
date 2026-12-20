//! The kinds of arrays, their keys and their pairs.

use super::*;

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

#[test]
fn ar_construct_returns_what_its_literal_names() {
    let probes = fn_probes(&in_fn(
        "probe(ar_Construct(\"array\")); probe(ar_Construct(\"map\")); \
         probe(ar_Construct(\"stringmap\"));",
    ));
    assert_eq!(probes[0].0, Ty::array(Ty::Any).or_nothing());
    assert_eq!(probes[1].0, Ty::map(Ty::Any).or_nothing());
    assert_eq!(probes[2].0, Ty::string_map(Ty::Any).or_nothing());
}

#[test]
fn ar_construct_ignores_case() {
    let probes =
        fn_probes(&in_fn("probe(Ar_Construct(\"StringMap\")); probe(AR_CONSTRUCT(\"MAP\"));"));
    assert_eq!(probes[0].0, Ty::string_map(Ty::Any).or_nothing());
    assert_eq!(probes[1].0, Ty::map(Ty::Any).or_nothing());
}

#[test]
fn ar_construct_defaults_to_a_packed_array() {
    let probes = fn_probes(&in_fn("probe(ar_Construct(\"\")); probe(ar_Construct(\"string\"));"));
    assert_eq!(probes[0].0, Ty::array(Ty::Any).or_nothing());
    assert_eq!(probes[1].0, Ty::array(Ty::Any).or_nothing());
}

#[test]
fn ar_construct_of_an_unknown_string_can_be_any_array() {
    let probes = fn_probes(&in_fn(
        "string s; probe(ar_Construct(s)); probe(ar_Construct(y)); probe(ar_Construct(\"a${s}\"));",
    ));
    assert_eq!(probes[0].0, Ty::any_array().or_nothing());
    assert_eq!(probes[1].0, Ty::any_array().or_nothing());
    assert_eq!(probes[2].0, Ty::any_array().or_nothing());
}

#[test]
fn ar_construct_reads_literals_through_values() {
    let probes = fn_probes(&in_fn(
        "string s = \"map\"; probe(ar_Construct(s)); probe(ar_Construct(c ? \"map\" : \
         \"stringmap\"));",
    ));
    assert_eq!(probes[0].0, Ty::map(Ty::Any).or_nothing());
    assert_eq!(probes[1].0, Ty::map(Ty::Any).union(&Ty::string_map(Ty::Any)).or_nothing());
}

#[test]
fn stored_arrays_keep_their_kind() {
    let probes = fn_probes(&in_fn("array a = ar_Construct(\"map\"); probe(a);"));
    assert_eq!(probes[0].0, Ty::map(Ty::Any).or_nothing());
}

#[test]
fn packed_only_functions_reject_maps() {
    assert_eq!(errors("array a = ar_Construct(\"array\"); ar_Append(a, 1);"), []);
    assert_eq!(errors("array a; ar_Append(a, 1); ar_Resize(a, 2); ar_Insert(a, 0, 1);"), []);
    assert_eq!(errors("array a = [1]; ar_Append(a, 2); ar_Append(&1, 2);"), []);
    assert_eq!(
        errors("array a = ar_Construct(\"map\"); ar_Append(a, 1);")[0],
        ("Cannot convert from map<number, any> to array<any>".to_string(), DeclSource::Override)
    );
    assert_eq!(errors("array a = ar_Construct(\"stringmap\"); ar_Resize(a, 1);").len(), 1);
    assert_eq!(errors("ar_InsertRange([1], 0, ar_Construct(\"map\"));").len(), 1);
}

#[test]
fn functions_on_any_kind_accept_maps() {
    assert_eq!(
        errors(
            "array a = ar_Construct(\"stringmap\"); ar_Sort(a); ar_Find(1, a); ar_Keys(a); \
             ar_Copy(a); ar_Size(a); ar_ForEach(a, fn (array x) {}); ar_Any(a, fn (array x) -> \
             1); for (array x in a) {}"
        ),
        []
    );
}

#[test]
fn subscripts_match_the_key_type_of_the_kind() {
    assert_eq!(errors("array a = ar_Construct(\"stringmap\"); a[\"x\"] = 1; int b = a[\"x\"];"), [
    ]);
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
    let probes = fn_probes(&in_fn(&format!(
        "{map} probe(ar_Copy(m)); probe(ar_DeepCopy(m)); probe(ar_Filter(m, fn (array x) -> 1)); \
         probe(ar_Sort(m)); probe(ar_Keys(m)); probe(m[0:1]);"
    )));
    assert_eq!(probes[0].0, Ty::map(Ty::Any).or_nothing());
    assert_eq!(probes[1].0, Ty::map(Ty::Any).or_nothing());
    assert_eq!(probes[2].0, Ty::map(Ty::Any).or_nothing());
    assert_eq!(probes[3].0, Ty::array(Ty::Any).or_nothing());
    assert_eq!(probes[4].0, Ty::array(Ty::number()).or_nothing());
    assert_eq!(probes[5].0, Ty::map(Ty::Any));

    let probes = fn_probes(&in_fn("probe(ar_Keys(ar_Construct(\"stringmap\")));"));
    assert_eq!(probes[0].0, Ty::array(Ty::string()).or_nothing());
}

#[test]
fn ar_map_goes_by_its_first_key() {
    let probes = fn_probes(&in_fn(
        "probe(ar_Map(1::\"a\")); probe(ar_Map(\"a\"::1)); probe(ar_Map(true::1)); \
         probe(ar_Map(1::\"a\", \"b\"::\"c\")); probe(ar_Map(x::1));",
    ));
    assert_eq!(probes[0].0, Ty::map(Ty::string()).or_nothing());
    assert_eq!(probes[1].0, Ty::string_map(Ty::number()).or_nothing());
    assert_eq!(probes[2].0, Ty::map(Ty::number()).or_nothing());
    assert_eq!(probes[3].0, Ty::map(Ty::string()).or_nothing());
    // A key of no known type is one of either kind of map, which has the
    // value in both.
    let either = Ty::map(Ty::number()).union(&Ty::string_map(Ty::number()));
    assert_eq!(probes[4].0, either.or_nothing());
}

#[test]
fn map_literals_go_by_their_first_key() {
    let probes = probes(&in_fn("probe({1::\"a\"}); probe({\"a\"::1}); probe([1]);"));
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
fn a_key_says_what_is_subscripted() {
    let constraints = constraints(&in_fn("u[\"k\"]; v[0]; w[x];"));
    let upper = |name: &str| {
        let upper = constraints.iter().find_map(|x| match x {
            Constraint::Upper(tv, ty) if *tv == TyVar::global(name) => Some(ty.clone()),
            _ => None,
        });
        upper.unwrap_or_else(|| panic!("no upper bound of '{name}' in {constraints:?}"))
    };
    // A string has no character for a string, and an array of numbers no
    // element for one.
    assert_eq!(upper("u"), Ty::arrays(ArrayKinds::STRING_MAP, Ty::Any));
    let numbered = Ty::arrays(ArrayKinds::ARRAY | ArrayKinds::MAP, Ty::Any);
    assert_eq!(upper("v"), numbered.union(&Ty::string()));
    assert_eq!(upper("w"), Ty::any_array().union(&Ty::string()));
}
