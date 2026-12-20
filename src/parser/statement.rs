use super::*;
use crate::syntax_node::{NodeKind, TokenKind};

pub fn stmt(p: &mut Parser) {
    // Every way a statement contains another one goes through here.
    if !p.can_nest() {
        return;
    }

    match p.cur() {
        TokenKind::FOR_KW => stmt_for(p),
        TokenKind::IF_KW => stmt_if(p),
        TokenKind::MATCH_KW => stmt_match(p),
        TokenKind::RETURN_KW => stmt_return(p),
        TokenKind::BREAK_KW => {
            let m = p.start();
            p.next_any();
            p.expect(TokenKind::SEMICOLON);
            m.complete(p, NodeKind::BREAK_STMT);
        }
        TokenKind::CONTINUE_KW => {
            let m = p.start();
            p.next_any();
            p.expect(TokenKind::SEMICOLON);
            m.complete(p, NodeKind::CONTINUE_STMT);
        }
        TokenKind::WHILE_KW => stmt_while(p),
        TokenKind::LBRACK => stmt_block(p),
        TokenKind::SEMICOLON => {
            let m = p.start();
            p.next_any();
            m.complete(p, NodeKind::EMPTY_EXPR);
        }
        TokenKind::FN_KW => stmt_fn_decl(p),
        x if x.is_type() => stmt_var_decl(p, Decl::Stmt),
        _ => stmt_expr(p),
    }
}

/// NVSE compiles two loops: `for (int i = 0; i < n; i += 1)`, which has to
/// declare its variable and to have a condition, and `for (... in ...)`.
pub fn stmt_for(p: &mut Parser) {
    let m = p.start();

    p.next(TokenKind::FOR_KW);
    p.expect(TokenKind::LPAREN);

    let is_pat = p.at(TokenKind::LSQ_BRACK);
    // A variable without its type is still the variable of a `for ... in`.
    let is_var = (p.cur().is_type() && p.nth_at(2, TokenKind::IN_KW))
        || (p.at_name() && p.nth_at(1, TokenKind::IN_KW));
    if is_pat || is_var {
        if is_pat {
            pat_arr(p);
        } else {
            var_decl(p, Decl::Iter);
        }
        p.expect(TokenKind::IN_KW);
        expr(p);
        p.expect(TokenKind::RPAREN);
        stmt_block(p);

        m.complete(p, NodeKind::FOR_RANGE_STMT);
        return;
    }

    if p.cur().is_type() {
        var_decl(p, Decl::ForInit);
    } else if p.at(TokenKind::SEMICOLON) {
        p.err("a 'for' has to declare its variable");
    } else if !p.at(TokenKind::RPAREN) {
        p.unexpected("a 'for' has to declare its variable");
        expr(p);
    }
    p.expect(TokenKind::SEMICOLON);

    if p.at(TokenKind::SEMICOLON) {
        p.err("a 'for' needs a condition");
    } else if !p.at(TokenKind::RPAREN) {
        expr(p);
    }
    p.expect(TokenKind::SEMICOLON);

    if !p.at(TokenKind::RPAREN) {
        expr(p);
    }
    p.expect(TokenKind::RPAREN);
    stmt_block(p);

    m.complete(p, NodeKind::FOR_STMT);
}

pub fn stmt_if(p: &mut Parser) {
    let m = p.start();

    p.next(TokenKind::IF_KW);
    p.expect(TokenKind::LPAREN);
    expr(p);
    p.expect(TokenKind::RPAREN);
    stmt_block(p);
    if p.opt(TokenKind::ELSE_KW) {
        if p.at(TokenKind::IF_KW) {
            stmt(p);
        } else {
            stmt_block(p);
        }
    }

    m.complete(p, NodeKind::IF_STMT);
}

pub fn stmt_match(p: &mut Parser) {
    let m = p.start();

    p.next(TokenKind::MATCH_KW);
    p.expect(TokenKind::LPAREN);
    expr(p);
    p.expect(TokenKind::RPAREN);
    // Without its `{`, what follows is no arm: more likely the arms are
    // still to be typed, and the statements after them are there already.
    if p.expect(TokenKind::LBRACK) {
        if p.at(TokenKind::RBRACK) {
            p.err("expected a match arm");
        }
        let mut has_default = false;
        while p.more() && !p.at(TokenKind::RBRACK) {
            let (pos, events) = (p.pos, p.events.len());
            match_arm(p, &mut has_default);
            if p.pos == pos {
                skip(p, events);
            }
        }
        p.expect(TokenKind::RBRACK);
    }

    m.complete(p, NodeKind::MATCH_STMT);
}

/// An arm is the block for a value that the matched one is equal to, for a
/// condition on the matched one under a name, as in `n: n > 3 -> {}`, or for
/// `_`, which is everything else.
fn match_arm(p: &mut Parser, has_default: &mut bool) {
    let m = p.start();
    // Whether the arm has an error for its `->` already.
    let mut no_arrow = false;

    if p.at(TokenKind::UNDERSCORE) {
        if std::mem::replace(has_default, true) {
            p.unexpected("a match has one default arm");
        }
        p.next_any();
    } else if p.at_name() && p.nth_at(1, TokenKind::COLON) {
        name(p);
        p.next(TokenKind::COLON);
        expr(p);
    } else if p.at_name() {
        // NVSE reads a name as all of the value, to tell it from a binding.
        let value = name_ref(p);
        if continues_expr(p.cur()) {
            p.unexpected("expected '->': a value that starts with a name goes in parentheses");
            no_arrow = true;
            let value = expr_postfix(p, value);
            expr_rest(p, value, 1);
        }
    } else {
        let pos = p.pos;
        expr(p);
        // What starts no value is no arm, and has its error.
        if p.pos == pos {
            m.complete(p, NodeKind::MATCH_ARM);
            return;
        }
    }
    let has_arrow = p.opt(TokenKind::RARROW);
    if !has_arrow && !no_arrow {
        p.err("expected '->'");
    }
    // Without its `->`, what follows is more likely the next arm than the
    // block of this one, unless it starts like a block.
    if has_arrow || p.at(TokenKind::LBRACK) {
        stmt_block(p);
    }

    m.complete(p, NodeKind::MATCH_ARM);
}

pub fn stmt_return(p: &mut Parser) {
    let m = p.start();

    p.next(TokenKind::RETURN_KW);
    if !p.at(TokenKind::SEMICOLON) {
        expr(p);
    }
    p.expect(TokenKind::SEMICOLON);

    m.complete(p, NodeKind::RETURN_STMT);
}

pub fn stmt_while(p: &mut Parser) {
    let m = p.start();

    p.next(TokenKind::WHILE_KW);
    p.expect(TokenKind::LPAREN);
    expr(p);
    p.expect(TokenKind::RPAREN);
    stmt_block(p);

    m.complete(p, NodeKind::WHILE_STMT);
}

pub fn stmt_expr(p: &mut Parser) {
    let m = p.start();

    // What isn't an expression has its error, and is no statement with an
    // end to miss.
    if expr(p).is_some_and(|x| x.kind != NodeKind::ERROR) {
        p.expect(TokenKind::SEMICOLON);
    }

    m.complete(p, NodeKind::EXPR_STMT);
}

pub fn stmt_var_decl(p: &mut Parser, decl: Decl) {
    let m = p.start();

    var_decl(p, decl);
    p.expect(TokenKind::SEMICOLON);

    m.complete(p, NodeKind::VAR_DECL_STMT);
}

pub fn stmt_block(p: &mut Parser) {
    let m = p.start();

    // Without its `{`, what follows is not in the block: more likely the
    // block is still to be typed.
    if p.expect(TokenKind::LBRACK) {
        while p.more() && !p.at(TokenKind::RBRACK) {
            let (pos, events) = (p.pos, p.events.len());
            stmt(p);
            if p.pos == pos {
                skip(p, events);
            }
        }
        p.expect(TokenKind::RBRACK);
    }

    m.complete(p, NodeKind::BLOCK_STMT);
}

/// Skips the token that a rule left where it was, so that the loop around it
/// gets on. The rule has reported what is missing before the token, for the
/// rule that would take it. None did, so the errors that the rule has since
/// `events` are for the token.
fn skip(p: &mut Parser, events: usize) {
    if !p.more() {
        return;
    }
    p.blame_token(events);
    let m = p.start();
    p.next_any();
    m.complete(p, NodeKind::ERROR);
}
