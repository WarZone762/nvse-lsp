//! The scripts of `test_data`.

use super::*;
use crate::test_support::{Fixture, fixtures};

/// Fixtures that are syntactically valid but really are badly typed, or
/// have a name or a member that NVSE doesn't take. They test the parser
/// and the formatter, so nothing requires them to compile.
const INVALID_FIXTURES: &[(&str, u32)] = &[
    ("new_compiler/expr_unary.gek", 12),
    ("new_compiler/expr_unary.gek", 15),
    ("new_compiler/format/comments_in_exprs.gek", 72),
    ("new_compiler/format/complex_script.gek", 14),
    ("new_compiler/format/complex_script.gek", 28),
    ("new_compiler/format/complex_script.gek", 90),
    ("new_compiler/format/expr_call_field_subscript.gek", 46),
    ("new_compiler/format/expr_call_field_subscript.gek", 49),
    ("new_compiler/format/expr_call_field_subscript.gek", 91),
    ("new_compiler/format/expr_lambda.gek", 31),
    ("new_compiler/format/expr_unary_postfix.gek", 30),
    ("new_compiler/format/patterns.gek", 57),
    ("new_compiler/format/patterns.gek", 58),
    ("new_compiler/format/patterns.gek", 59),
    ("new_compiler/format/patterns.gek", 60),
    ("new_compiler/format/stmt_foreach.gek", 11),
    ("new_compiler/lambda_forms.gek", 34),
    ("new_compiler/return_break_continue.gek", 61),
];

#[test]
fn the_fixtures_have_no_other_diagnostics() {
    let mut db = Database::new();
    db.load_json();

    let files = fixtures("gek")
        .into_iter()
        .map(|x| (add_doc(&mut db, &x.name, &x.text), x.name))
        .collect::<Vec<_>>();
    for _ in db.analyze_workspace() {}

    // A file that doesn't parse can't be judged.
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
fn constraints_are_a_pure_function_of_the_file() {
    for Fixture { name, text } in fixtures("gek") {
        assert_eq!(constraints(&text), constraints(&text), "{name}");
    }
}
