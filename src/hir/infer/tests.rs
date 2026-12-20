//! The tests of the type checker, in a file for each thing that it checks.
//! What more than one of them sets a script up with is here.

use super::*;
use crate::{
    test_support::{add_doc, in_fn},
    tree_builder::Severity,
};

mod arrays;
mod bounds;
mod calls;
mod conditions;
mod conversions;
mod fixtures;
mod flow;
mod for_in;
mod functions;
mod generics;
mod in_operator;
mod literals;
mod loops;
mod names;
mod narrowing;
mod nothing;
mod operators;
mod returns;
mod statements;

/// The constraints of a script that knows no command.
fn constraints(text: &str) -> Vec<Constraint> {
    let mut db = Database::new();
    let file_id = add_doc(&mut db, "test", text);
    for _ in db.analyze_workspace() {}
    db[file_id].constraints.clone()
}

/// The flow types passed to `probe` calls, in source order, and whether
/// each value still has a type variable.
fn probes(text: &str) -> Vec<(Ty, bool)> {
    probes_db(&mut Database::new(), text)
}

/// [`probes`] of a script in a database that has what the script knows.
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
        .filter(|x| matches!(x.lhs.lookup(&file.script_db), Expr::NameRef(x) if x.name == "probe"))
        .map(|x| {
            let expr_ty = &file.types[&x.args[0]];
            (expr_ty.ty.clone(), expr_ty.tv.is_some())
        })
        .collect()
}

/// What `fn () -> 1` is.
fn lambda() -> Ty {
    Ty::func(FunctionSignature::new(vec![], Ty::number()))
}

/// [`probes`] of a script that knows the commands.
fn fn_probes(text: &str) -> Vec<(Ty, bool)> {
    let mut db = Database::new();
    db.load_functions();
    probes_db(&mut db, text)
}

/// What the checker says of a script that knows the commands, each with what
/// it rests on.
fn diagnostics(text: &str) -> Vec<(String, DeclSource)> {
    let mut db = Database::new();
    db.load_functions();
    let file_id = add_doc(&mut db, "test", text);
    for _ in db.analyze_workspace() {}
    db[file_id].type_diagnostics.iter().map(|x| (x.msg.clone(), x.source)).collect()
}

/// What is said of a command that is named where a value is.
fn no_value(name: &str, from: &str) -> String {
    format!(
        "'{name}' is a command from {from}, and no value on its own: a call takes parentheses, \
         '{name}()'"
    )
}

/// [`diagnostics`] of the statements of a function.
fn errors(stmts: &str) -> Vec<(String, DeclSource)> {
    diagnostics(&in_fn(stmts))
}

/// What the client is told of the statements of a function, with the
/// severity of each.
fn published(db: &mut Database, text: &str) -> Vec<(Severity, String)> {
    let file_id = add_doc(db, "test", text);
    for _ in db.analyze_workspace() {}
    let doc = db.doc(file_id);
    doc.diagnostics().map(|x| (x.severity, x.msg.to_string())).collect()
}

/// What the client is told of a script that knows the commands, which is
/// warnings and nothing else.
fn warnings(text: &str) -> Vec<String> {
    let mut db = Database::new();
    db.load_functions();
    let is_warning = |x: &(Severity, String)| {
        assert_eq!(x.0, Severity::Warning, "{}", x.1);
    };
    published(&mut db, text).into_iter().inspect(is_warning).map(|x| x.1).collect()
}

/// The text that each diagnostic of the checker is at, and what it says, for
/// a script that knows no command.
fn located(text: &str) -> Vec<(String, String)> {
    let mut db = Database::new();
    let file_id = add_doc(&mut db, "test", text);
    for _ in db.analyze_workspace() {}
    let at = |x: &TypeDiagnostic| text[x.offset as usize..(x.offset + x.len) as usize].to_string();
    db[file_id].type_diagnostics.iter().map(|x| (at(x), x.msg.clone())).collect()
}

/// What the checker says of the items of a script that knows no command.
fn said_of(items: &str) -> Vec<String> {
    located(&format!("name a; {items}")).into_iter().map(|x| x.1).collect()
}

/// [`said_of`] the statements of a function.
fn said(stmts: &str) -> Vec<String> {
    said_of(&format!("fn () {{ {stmts} }}"))
}

/// The text that each diagnostic for the statements of a function is at.
fn covered(stmts: &str) -> Vec<String> {
    located(&in_fn(stmts)).into_iter().map(|x| x.0).collect()
}
