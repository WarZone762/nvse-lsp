use super::*;

pub fn expr(p: &mut Parser) -> Option<CompletedMarker> {
    expr_bp(p, 1)
}

pub fn expr_bp(p: &mut Parser, min_bp: u8) -> Option<CompletedMarker> {
    let mut lhs = expr_lhs(p)?;
    // How tight the next operator can bind. The right side of an operator
    // takes everything tighter than it, apart from `in`, which ends where its
    // operand does.
    let mut max_bp = u8::MAX;

    loop {
        if p.at(TokenKind::QUESTION_MARK) {
            let bp = bin_op_bp(TokenKind::QUESTION_MARK);

            if bp < min_bp || bp > max_bp {
                break;
            }
            let Some(m) = lhs.precede(p) else { break };
            p.next_any();
            // Neither branch takes another ternary without parentheses, and
            // `cond ?: other` leaves the true one out.
            if !p.at(TokenKind::COLON) {
                expr_bp(p, bp + 1);
            }
            p.expect(TokenKind::COLON);
            expr_bp(p, bp + 1);
            lhs = m.complete(p, NodeKind::TERNARY_EXPR);
            max_bp = bp;

            continue;
        }

        let bp = bin_op_bp(p.cur()) * 2;
        if bp < min_bp || bp > max_bp {
            break;
        }
        let Some(m) = lhs.precede(p) else { break };
        let is_in = matches!(p.cur(), TokenKind::IN_KW | TokenKind::NOT_KW);
        // Assignments group to the right, and every other operator to the left.
        let rhs_bp = if bin_op_bp(p.cur()) == bin_op_bp(TokenKind::EQ) { bp } else { bp + 1 };

        if let TokenKind::NOT_KW = p.cur() {
            let next = p.nth(1);
            if next == TokenKind::IN_KW {
                p.next_any();
                p.next_any();
            } else {
                p.err_and_next(&format!("expected 'in', got {next}"));
            }
        } else {
            p.next_any();
        }

        // `in` ends at a bracketed list, and otherwise takes the rest of the
        // expression, whatever binds looser than it.
        if !is_in {
            expr_bp(p, rhs_bp);
        } else if p.at(TokenKind::LSQ_BRACK) {
            lit_arr(p);
        } else {
            expr(p);
        }

        lhs = m.complete(p, NodeKind::BIN_EXPR);
        // An `in` expression isn't an operand of another `in`.
        max_bp = if is_in { bp - 1 } else { bp };
    }

    Some(lhs)
}

pub fn expr_lhs(p: &mut Parser) -> Option<CompletedMarker> {
    // Every way an expression contains another one goes through here.
    if !p.can_nest() {
        return None;
    }

    Some(if p.cur().is_unary_op() {
        let m = p.start();
        p.next_any();
        expr_lhs(p);
        m.complete(p, NodeKind::UNARY_EXPR)
    } else {
        let lhs = expr_primary(p)?;
        expr_postfix(p, lhs)
    })
}

pub fn expr_postfix(p: &mut Parser, mut lhs: CompletedMarker) -> CompletedMarker {
    loop {
        lhs = match p.cur() {
            TokenKind::LPAREN => {
                let Some(m) = lhs.precede(p) else { break };
                arg_list(p);
                m.complete(p, NodeKind::CALL_EXPR)
            }
            TokenKind::LSQ_BRACK => {
                let Some(m) = lhs.precede(p) else { break };
                p.next_any();
                expr(p);
                p.expect(TokenKind::RSQ_BRACK);
                m.complete(p, NodeKind::SUBSCRIPT_EXPR)
            }
            TokenKind::PLUS_2 | TokenKind::MINUS_2 => {
                let Some(m) = lhs.precede(p) else { break };
                p.next_any();
                m.complete(p, NodeKind::POSTFIX_EXPR)
            }
            TokenKind::DOT => {
                let Some(m) = lhs.precede(p) else { break };
                p.next_any();
                name_ref(p);
                m.complete(p, NodeKind::FIELD_EXPR)
            }
            _ => break,
        };
    }
    lhs
}

pub fn expr_primary(p: &mut Parser) -> Option<CompletedMarker> {
    Some(match p.cur() {
        x if x.is_literal() => literal(p),
        TokenKind::LSQ_BRACK => lit_arr(p),
        TokenKind::LBRACK => lit_map(p),
        TokenKind::QUOTE_DOUBLE => expr_str(p),
        TokenKind::IDENT => name_ref(p),
        TokenKind::LPAREN => {
            let m = p.start();
            p.next_any();
            expr(p);
            p.expect(TokenKind::RPAREN);
            m.complete(p, NodeKind::PAREN_EXPR)
        }
        TokenKind::FN_KW => expr_lambda(p),
        _ => {
            let m = p.start();
            p.unexpected("expected expression");
            // if p.at(TokenKind::RBRACK) {
            //     m.abandon(p);
            //     return None;
            // }
            p.next_any();
            m.complete(p, NodeKind::ERROR)
        }
    })
}

pub fn expr_lambda(p: &mut Parser) -> CompletedMarker {
    let m = p.start();
    p.next(TokenKind::FN_KW);
    param_list(p);

    if p.at(TokenKind::LBRACK) {
        stmt_block(p);
    } else {
        p.expect(TokenKind::RARROW);
        expr(p);
    }
    m.complete(p, NodeKind::LAMBDA_EXPR)
}

pub fn expr_str(p: &mut Parser) -> CompletedMarker {
    let m = p.start();
    p.next(TokenKind::QUOTE_DOUBLE);
    while p.more() && !p.at(TokenKind::QUOTE_DOUBLE) {
        match p.cur() {
            TokenKind::DOLLAR_LBRACK => {
                let shard_m = p.start();
                p.next_any();
                expr(p);
                let closed = p.expect(TokenKind::RBRACK) || interpolation_rest(p);
                shard_m.complete(p, NodeKind::STR_SHARD_EXPR);
                if !closed {
                    break;
                }
            }
            TokenKind::STR_SHARD => {
                let shard_m = p.start();
                p.next_any();
                shard_m.complete(p, NodeKind::STR_SHARD_LITERAL);
            }
            _ => {
                // The lexer isn't in the string anymore, and what follows
                // says more as what it is.
                let error_m = p.start();
                p.err_and_next("expected a string or '}'");
                error_m.complete(p, NodeKind::ERROR);
                break;
            }
        }
    }
    p.expect(TokenKind::QUOTE_DOUBLE);
    m.complete(p, NodeKind::STR_EXPR)
}

/// Skips what an interpolation has between its expression and its `}`, and
/// the `}`. Returns whether the string goes on after it.
///
/// The lexer ends an interpolation at the next `}` without a `{`. For one that
/// is still being typed that is the end of a block, and the statements up to
/// it would be skipped. So when a `;` comes first, the interpolation is taken
/// to have no `}`, and nothing is skipped.
fn interpolation_rest(p: &mut Parser) -> bool {
    // Only a string has these, so the expression took the `}` with it.
    if matches!(p.cur(), TokenKind::STR_SHARD | TokenKind::DOLLAR_LBRACK) {
        return true;
    }

    let mut len = 0;
    let mut depth = 0;
    loop {
        match p.nth(len) {
            TokenKind::LBRACK | TokenKind::DOLLAR_LBRACK => depth += 1,
            TokenKind::RBRACK if depth == 0 => break,
            TokenKind::RBRACK => depth -= 1,
            TokenKind::SEMICOLON if depth == 0 => return false,
            TokenKind::EOF => return false,
            _ => (),
        }
        len += 1;
    }

    let m = p.start();
    for _ in 0..len {
        p.next_any();
    }
    m.complete(p, NodeKind::ERROR);
    p.next(TokenKind::RBRACK);
    true
}

pub fn literal(p: &mut Parser) -> CompletedMarker {
    let m = p.start();
    p.next_any();
    m.complete(p, NodeKind::LITERAL)
}

pub fn lit_arr(p: &mut Parser) -> CompletedMarker {
    let m = p.start();
    p.next(TokenKind::LSQ_BRACK);

    while p.more() && !p.at(TokenKind::RSQ_BRACK) {
        expr(p);
        p.opt(TokenKind::COMMA);
    }

    p.expect(TokenKind::RSQ_BRACK);

    m.complete(p, NodeKind::LIT_ARR)
}

pub fn lit_map(p: &mut Parser) -> CompletedMarker {
    let m = p.start();
    p.next(TokenKind::LBRACK);

    while p.more() && !p.at(TokenKind::RBRACK) {
        kv_pair(p);
        p.opt(TokenKind::COMMA);
    }

    p.expect(TokenKind::RBRACK);

    m.complete(p, NodeKind::LIT_MAP)
}

pub fn kv_pair(p: &mut Parser) {
    let m = p.start();

    // The operands of `::`, which binds tighter than every other operator.
    expr_lhs(p);
    p.expect(TokenKind::COLON_2);
    expr_lhs(p);

    m.complete(p, NodeKind::KV_PAIR);
}

pub fn bin_op_bp(token: TokenKind) -> u8 {
    match token {
        TokenKind::COLON_2 => 16,
        TokenKind::ASTERISK | TokenKind::SLASH | TokenKind::PERCENT | TokenKind::CIRCUMFLEX => 15,
        TokenKind::PLUS | TokenKind::MINUS => 14,
        TokenKind::LT_2 | TokenKind::GT_2 => 13,
        TokenKind::AMPERSAND => 12,
        TokenKind::VBAR => 11,
        TokenKind::IN_KW | TokenKind::NOT_KW => 10,
        TokenKind::LT | TokenKind::LT_EQ | TokenKind::GT | TokenKind::GT_EQ => 9,
        TokenKind::EQ_2 | TokenKind::EXCLAMATION_EQ => 8,
        TokenKind::AMPERSAND_2 => 7,
        TokenKind::VBAR_2 => 6,
        TokenKind::QUESTION_MARK => 5,
        TokenKind::COLON => 2,
        TokenKind::EQ
        | TokenKind::PLUS_EQ
        | TokenKind::MINUS_EQ
        | TokenKind::ASTERISK_EQ
        | TokenKind::SLASH_EQ
        | TokenKind::PERCENT_EQ
        | TokenKind::CIRCUMFLEX_EQ
        | TokenKind::VBAR_EQ
        | TokenKind::AMPERSAND_EQ => 1,
        x if x.is_bin_op() => {
            panic!("encountered binary operator with no binding power assigned: '{x}'")
        }
        _ => 0,
    }
}
