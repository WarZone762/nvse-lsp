use super::*;
use crate::syntax_node::{NodeKind, TokenKind};

pub fn script(p: &mut Parser) {
    let m = p.start();

    p.expect(TokenKind::NAME_KW);
    name(p);
    p.expect(TokenKind::SEMICOLON);

    while p.more() {
        match p.cur() {
            TokenKind::BLOCK_TYPE => begin(p),
            TokenKind::FN_KW => fn_decl(p),
            TokenKind::NUM_SIGN => version(p),
            x if x.is_type() => stmt_var_decl(p, Decl::Script),
            _ => {
                // One error for all that is here instead of an item.
                let m = p.start();
                p.unexpected(
                    "expected a variable declaration, a block type (GameMode, MenuMode, ...) or \
                     'fn'",
                );
                // A block that belongs to nothing goes with it, and what
                // looks like an item in the block does too.
                let mut depth = 0u32;
                while p.more() && (depth > 0 || !starts_item(p.cur())) {
                    match p.cur() {
                        TokenKind::LBRACK | TokenKind::DOLLAR_LBRACK => depth += 1,
                        TokenKind::RBRACK => depth = depth.saturating_sub(1),
                        _ => (),
                    }
                    p.next_any();
                }
                m.complete(p, NodeKind::ERROR);
            }
        }
    }

    m.complete(p, NodeKind::SCRIPT);
}

fn starts_item(kind: TokenKind) -> bool {
    matches!(kind, TokenKind::BLOCK_TYPE | TokenKind::FN_KW | TokenKind::NUM_SIGN) || kind.is_type()
}

/// `#version("plugin", 1, 2, 3)`: the version of NVSE or of one of its
/// plugins that the script needs. It doesn't end with a `;`.
pub fn version(p: &mut Parser) {
    fn number(p: &mut Parser) {
        if p.at(TokenKind::NUMBER) {
            literal(p);
        } else {
            p.err("expected a version number");
        }
    }

    let m = p.start();

    p.next(TokenKind::NUM_SIGN);
    if !p.opt(TokenKind::VERSION_KW) {
        if p.at_name() {
            p.err_and_next("expected 'version'");
        } else {
            p.err("expected 'version'");
        }
    }
    p.expect(TokenKind::LPAREN);
    if p.at(TokenKind::QUOTE_DOUBLE) {
        expr_str(p);
    } else {
        p.err("expected the name of a plugin, in quotes");
    }
    // NVSE has a major, a minor and a beta version, and a plugin has one
    // number.
    p.expect(TokenKind::COMMA);
    number(p);
    for _ in 0..2 {
        if !p.opt(TokenKind::COMMA) {
            break;
        }
        number(p);
    }
    p.expect(TokenKind::RPAREN);

    m.complete(p, NodeKind::VERSION_DIRECTIVE);
}

pub fn begin(p: &mut Parser) {
    let m = p.start();

    p.next(TokenKind::BLOCK_TYPE);
    if p.at(TokenKind::COLON) {
        p.err_and_next("expected '::' before the parameter of a block");
        block_param(p);
    } else if p.opt(TokenKind::COLON_2) {
        block_param(p);
    }
    stmt_block(p);

    m.complete(p, NodeKind::BLOCK_TYPE_ITEM);
}

/// What a block is for, like the menu of `MenuMode::1012`: a number or the
/// name of a form, and no other expression.
fn block_param(p: &mut Parser) {
    if matches!(p.cur(), TokenKind::NUMBER | TokenKind::NULL) {
        literal(p);
    } else if p.at_name() {
        name_ref(p);
    } else {
        p.err_recover("expected a number or a name");
    }
}

/// The function that a script is, which has no name.
pub fn fn_decl(p: &mut Parser) {
    let m = p.start();

    p.next(TokenKind::FN_KW);
    if p.at_name() {
        p.err_and_next("a function outside of a block can't have a name");
    }
    param_list(p);
    stmt_block(p);

    m.complete(p, NodeKind::FN_DECL_ITEM);
}

/// A function that a statement declares, which is a variable that holds a
/// lambda.
pub fn stmt_fn_decl(p: &mut Parser) {
    let m = p.start();

    p.next(TokenKind::FN_KW);
    if p.at_name() {
        name(p);
    } else {
        p.err("expected the name of the function");
    }
    param_list(p);
    stmt_block(p);
    p.expect(TokenKind::SEMICOLON);

    m.complete(p, NodeKind::FN_DECL_ITEM);
}

pub fn arg_list(p: &mut Parser) {
    let m = p.start();

    p.next(TokenKind::LPAREN);
    items(p, TokenKind::RPAREN, true, |p| {
        expr(p);
    });
    p.expect(TokenKind::RPAREN);

    m.complete(p, NodeKind::ARG_LIST);
}

pub fn param_list(p: &mut Parser) {
    let m = p.start();

    if p.expect(TokenKind::LPAREN) {
        items(p, TokenKind::RPAREN, true, |p| var_decl(p, Decl::Param));
        p.expect(TokenKind::RPAREN);
    }

    m.complete(p, NodeKind::PARAM_LIST);
}

/// The variables of a `for ... in` over pairs, `[int key, string value]`:
/// one or two, each of which `_` leaves out.
pub fn pat_arr(p: &mut Parser) {
    let m = p.start();

    p.next(TokenKind::LSQ_BRACK);
    let mut len = 0;
    loop {
        if len == 2 {
            p.unexpected("a pattern has a key and a value at most");
        }
        if p.at(TokenKind::LSQ_BRACK) {
            p.unexpected("a pattern can't hold another one");
            if !p.can_nest() {
                break;
            }
            pat_arr(p);
        } else if !p.opt(TokenKind::UNDERSCORE) {
            var_decl(p, Decl::Iter);
        }
        len += 1;

        if !p.opt(TokenKind::COMMA) {
            break;
        }
    }
    p.expect(TokenKind::RSQ_BRACK);

    m.complete(p, NodeKind::ARR_PAT);
}

/// Where a declaration is, which is what it can declare.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Decl {
    /// A statement, which declares any number of variables.
    Stmt,
    /// A variable of the script, which has no initializer.
    Script,
    /// The variable of a `for (int i = 0; ...)`.
    ForInit,
    /// A parameter, which has no default value.
    Param,
    /// A variable of a `for ... in`, which the loop assigns.
    Iter,
}

pub fn var_decl(p: &mut Parser, decl: Decl) {
    let m = p.start();

    if p.cur().is_type() {
        p.next_any();
    } else if p.at_name() {
        // The type is missing, and the name is what it would be.
        p.unexpected("expected a type");
    } else {
        p.err_recover("expected a type");
        m.complete(p, NodeKind::VAR_DECL);
        return;
    }

    loop {
        name(p);
        if p.at(TokenKind::EQ) {
            match decl {
                Decl::Stmt | Decl::ForInit => (),
                Decl::Script => p.unexpected("a variable of the script can't have an initializer"),
                Decl::Param => p.unexpected("a parameter can't have a default value"),
                Decl::Iter => {
                    p.unexpected("a variable of a 'for ... in' can't have an initializer")
                }
            }
            p.next_any();
            expr(p);
        }

        if !p.at(TokenKind::COMMA) {
            break;
        }
        match decl {
            Decl::Stmt | Decl::Script => (),
            Decl::ForInit => p.unexpected("a 'for' declares one variable"),
            // The comma is of the list that the declaration is in.
            Decl::Param | Decl::Iter => break,
        }
        p.next_any();
    }

    m.complete(p, NodeKind::VAR_DECL);
}

pub fn name(p: &mut Parser) {
    if !p.at_name() {
        p.err_recover("expected an identifier");
        return;
    }

    let m = p.start();
    p.next_name();
    m.complete(p, NodeKind::NAME);
}

pub fn name_ref(p: &mut Parser) -> CompletedMarker {
    if !p.at_name() {
        return p.err_recover("expected an identifier");
    }

    let m = p.start();
    p.next_name();
    m.complete(p, NodeKind::NAME_REF)
}
