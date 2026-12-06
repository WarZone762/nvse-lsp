use super::*;

pub fn expr(p: &mut Parser) -> Option<CompletedMarker> {
    expr_bp(p, 1)
}

pub fn expr_bp(p: &mut Parser, min_bp: u8) -> Option<CompletedMarker> {
    let lhs = expr_lhs(p)?;
    Some(expr_rest(p, lhs, min_bp))
}

/// The operators after an operand, and their other operands.
pub fn expr_rest(p: &mut Parser, mut lhs: CompletedMarker, min_bp: u8) -> CompletedMarker {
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
        let is_assign = p.cur().is_assign_op();
        // Assignments group to the right, and every other operator to the left.
        let rhs_bp = if is_assign { bp } else { bp + 1 };

        // What isn't an expression has an error of its own.
        let is_place = matches!(
            lhs.kind,
            NodeKind::NAME_REF | NodeKind::FIELD_EXPR | NodeKind::SUBSCRIPT_EXPR | NodeKind::ERROR
        );
        if is_assign && !is_place {
            p.unexpected("invalid assignment target");
        }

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

    lhs
}

/// Whether a token goes on with the expression that the operand before it
/// starts.
pub fn continues_expr(kind: TokenKind) -> bool {
    use TokenKind::*;

    matches!(kind, LPAREN | LSQ_BRACK | DOT | PLUS_2 | MINUS_2 | QUESTION_MARK)
        || bin_op_bp(kind) > 0
}

/// Whether a token is the first one of an expression.
fn starts_expr(kind: TokenKind) -> bool {
    use TokenKind::*;

    matches!(kind, IDENT | LSQ_BRACK | LBRACK | QUOTE_DOUBLE | LPAREN | FN_KW)
        || kind.is_literal()
        || kind.is_unary_op()
        || kind.is_contextual()
}

pub fn expr_lhs(p: &mut Parser) -> Option<CompletedMarker> {
    // Every way an expression contains another one goes through here.
    if !p.can_nest() {
        return None;
    }

    Some(if p.cur().is_unary_op() {
        let m = p.start();
        // NVSE has these after an operand only. They are still operators
        // here, of the expression that they were meant to be.
        match p.cur() {
            TokenKind::PLUS => p.unexpected("there is no unary '+'"),
            TokenKind::PLUS_2 | TokenKind::MINUS_2 => {
                p.unexpected(&format!("'{}' goes after its operand", p.cur()))
            }
            _ => (),
        }
        p.next_any();
        expr_lhs(p);
        m.complete(p, NodeKind::UNARY_EXPR)
    } else {
        let lhs = expr_primary(p)?;
        expr_postfix(p, lhs)
    })
}

/// What follows an operand, as far as NVSE lets it: a call is of a name, a
/// `.` follows a name, a call or parentheses, and `++` and `--` are for a
/// variable and end the operand.
pub fn expr_postfix(p: &mut Parser, mut lhs: CompletedMarker) -> CompletedMarker {
    use NodeKind as N;

    loop {
        lhs = match p.cur() {
            TokenKind::LPAREN => {
                let Some(m) = lhs.precede(p) else { break };
                if !matches!(lhs.kind, N::NAME_REF | N::FIELD_EXPR | N::ERROR) {
                    p.unexpected("only a name can be called");
                }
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
                if !matches!(lhs.kind, N::NAME_REF | N::FIELD_EXPR | N::ERROR) {
                    p.unexpected(&format!("'{}' needs a variable before it", p.cur()));
                }
                p.next_any();
                lhs = m.complete(p, NodeKind::POSTFIX_EXPR);
                break;
            }
            TokenKind::DOT => {
                let Some(m) = lhs.precede(p) else { break };
                let has_members = matches!(
                    lhs.kind,
                    N::NAME_REF | N::FIELD_EXPR | N::CALL_EXPR | N::PAREN_EXPR | N::ERROR
                );
                if !has_members {
                    p.unexpected("a '.' follows a name, a call or parentheses");
                }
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
        TokenKind::LPAREN => {
            let m = p.start();
            p.next_any();
            expr(p);
            p.expect(TokenKind::RPAREN);
            m.complete(p, NodeKind::PAREN_EXPR)
        }
        TokenKind::FN_KW => expr_lambda(p),
        _ if p.at_name() => name_ref(p),
        _ => p.err_recover("expected expression"),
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
    let is_outermost = p.start_string();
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
            // The lexer isn't in the string anymore: the line ended before
            // the string did, and what follows is code.
            _ => break,
        }
    }
    p.expect(TokenKind::QUOTE_DOUBLE);
    if is_outermost {
        p.end_string();
    }
    m.complete(p, NodeKind::STR_EXPR)
}

/// Skips what an interpolation has between its expression and its `}`, and
/// the `}`. Returns whether the string goes on after it.
///
/// The lexer ends an interpolation at the next `}` without a `{` on its line.
/// For one that is still being typed before a statement, that is the end of
/// a block, and the statements up to it would be skipped. So when a `;` comes
/// first, the interpolation is taken to have no `}`, and nothing is skipped.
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
    items(p, TokenKind::RSQ_BRACK, false, |p| {
        expr(p);
    });
    p.expect(TokenKind::RSQ_BRACK);

    m.complete(p, NodeKind::LIT_ARR)
}

pub fn lit_map(p: &mut Parser) -> CompletedMarker {
    let m = p.start();

    p.next(TokenKind::LBRACK);
    items(p, TokenKind::RBRACK, false, kv_pair);
    p.expect(TokenKind::RBRACK);

    m.complete(p, NodeKind::LIT_MAP)
}

/// The items of a list, up to the token that closes it. NVSE wants a comma
/// between two of them. It takes one after the last argument or parameter,
/// and none after the last item of a literal.
pub fn items(
    p: &mut Parser,
    close: TokenKind,
    trailing_comma: bool,
    mut item: impl FnMut(&mut Parser),
) {
    while p.more() && !p.at(close) {
        let pos = p.pos;
        item(p);

        if p.at(close) {
            break;
        }
        if p.opt(TokenKind::COMMA) {
            if p.at(close) && !trailing_comma {
                p.err("expected an item after ','");
            }
        } else if p.pos != pos && (starts_expr(p.cur()) || p.cur().is_type()) {
            // The item after a comma that is missing, which is an error and
            // no reason to give up on the list.
            p.err("expected ','");
        } else {
            break;
        }
    }
}

pub fn kv_pair(p: &mut Parser) {
    let m = p.start();

    // The operands of `::`, which binds tighter than every other operator.
    expr_lhs(p);
    if p.expect(TokenKind::COLON_2) {
        expr_lhs(p);
    }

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
