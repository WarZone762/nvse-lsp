use tower_lsp_server::gen_lsp_types::*;

use crate::{
    ast::AstNode,
    db::{Lookup, fold_name},
    doc::Doc,
    hir::{
        Expr, HirNode,
        constraint::{ExprTy, TvRoot, TyVar},
        decl::FnDecl,
        solve::ResolvedTy,
        ty::Symbol,
    },
};

impl Doc<'_> {
    pub fn hover(&self, pos: Position) -> Option<Hover> {
        let token = self.hir.node.syntax().token_at_offset(self.offset_at(pos))?;
        let node = self.syntax_to_hir(token.parent()?)?;

        let string = match self.hovered_command(node) {
            Some((name, decl)) => decl.signature(name),
            None => self.hovered_value(node)?,
        };

        Some(Hover {
            contents: Contents::MarkupContent(MarkupContent {
                kind: MarkupKind::Markdown,
                value: code_block(&string),
            }),
            range: Some(Range::new(
                self.pos_at(token.offset),
                self.pos_at(token.offset + token.len),
            )),
        })
    }

    /// The command that a name is of, with the name as it is spelled there.
    /// A command is declared, and shows as its declaration.
    fn hovered_command(&self, node: HirNode) -> Option<(&str, &FnDecl)> {
        let HirNode::Expr(expr) = node else { return None };
        let Expr::NameRef(name) = expr.lookup(&self.script_db) else { return None };
        let Some(Symbol::Command(command)) = self.resolve(node) else { return None };

        Some((&name.name, &self.db.commands.get(&fold_name(&command))?.decl))
    }

    /// What is inferred of a name, and of its fields.
    fn hovered_value(&self, node: HirNode) -> Option<String> {
        let (name, expr_ty) = self.hover_target(node)?;

        let resolved = self.db.solution.resolve(&expr_ty.ty, expr_ty.tv.as_ref());
        let mut string = resolved.ty.to_string_with_name(&name);

        string.push_str(label(&resolved));
        for (field, resolved) in self.db.solution.fields(expr_ty.tv.as_ref()) {
            string.push_str(&format!(
                "\n.{}{}",
                resolved.ty.to_string_with_name(&field),
                label(&resolved)
            ));
        }

        Some(string)
    }

    fn hover_target(&self, node: HirNode) -> Option<(String, ExprTy)> {
        match node {
            HirNode::Expr(x) => {
                let Expr::NameRef(name) = x.lookup(&self.script_db) else { return None };
                let expr_ty = self.types.get(&x)?;
                // A form from a plugin proves nothing, but still has a type to
                // show.
                let form = match self.resolve(node) {
                    Some(Symbol::Form(name)) if expr_ty.ty.is_any() => {
                        let form = self.db.forms.get(&fold_name(&name));
                        form.map(|x| ExprTy::new(x.ty.clone(), None))
                    }
                    _ => None,
                };
                Some((name.name.clone(), form.unwrap_or_else(|| expr_ty.clone())))
            }
            HirNode::Name(x) => {
                let name = x.lookup(&self.script_db).name.clone();

                let tv = if self.hir.name == Some(x) {
                    TyVar::global(&name)
                } else {
                    TyVar::new(TvRoot::Local(self.file_id, x))
                };

                Some((name, ExprTy::new(x.type_(self), Some(tv))))
            }
            _ => None,
        }
    }
}

/// The language of a script as the editors know it, which is what they
/// color a block of code by.
const LANGUAGE: &str = "nvsescript";

/// A text as a block of code in markdown, which a client shows as it is
/// written. On its own, the `<number>` of `array<number>` reads as a tag,
/// which VS Code leaves out, and the lines of a text run into one.
fn code_block(text: &str) -> String {
    // The fence is longer than every run of backticks in what it holds.
    let backticks = text.split(|x| x != '`').map(str::len).max().unwrap_or(0);
    let fence = "`".repeat(backticks.max(2) + 1);

    format!("{fence}{LANGUAGE}\n{text}\n{fence}")
}

/// What there is to say of a type besides what it is, as a comment of the
/// script's language: a client colors the text as a script, where a word
/// before a parenthesis would be a function that is called.
fn label(resolved: &ResolvedTy) -> &'static str {
    match (resolved.inferred, resolved.conflict) {
        (_, true) => " // inferred, conflicting uses",
        (true, false) => " // inferred",
        (false, false) => "",
    }
}

#[cfg(test)]
mod tests;
