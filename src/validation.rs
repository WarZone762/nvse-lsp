//! What the compiler makes of a script that parses, where the parser can't
//! say it: a rule that goes by the text of a token or by what is between two
//! of them, which the parser doesn't have, or no rule at all, where the
//! compiler crashes on what it parses.

use std::sync::Arc;

use itertools::Itertools;
use tower_lsp_server::gen_lsp_types::DiagnosticSeverity;

use crate::{
    ast::{self, AstNode},
    hir::lower::{NumberError, number_value},
    lexer::BYTE_ORDER_MARK,
    syntax_node::{BlockParam, Node, NodeKind, Token, TokenKind},
    tree_builder::Diagnostic,
};

/// What the compiler objects to in a script, on top of the `errors` that the
/// lexer and the parser have for it.
pub fn validate(script: &ast::Script, text: &str, errors: &[Diagnostic]) -> Vec<Diagnostic> {
    let errors = errors.iter().map(|x| x.offset).collect();
    let mut validator = Validator { text, errors, diagnostics: vec![] };

    let mut nodes = vec![script.syntax()];
    while let Some(node) = nodes.pop() {
        validator.node(node);
        nodes.extend(node.children.iter().rev().filter_map(|x| x.node()));
    }

    validator.diagnostics
}

/// The characters that a diagnostic is about.
type Span = (u32, u32);

fn node_span(node: &Node) -> Span {
    (node.offset, node.end() - node.offset)
}

fn token_span(token: &Token) -> Span {
    (token.offset, token.len)
}

/// Whether a statement starts with `ShowMessage`, which makes it one of its
/// own.
pub fn is_show_message(stmt: &Node, text: &str) -> bool {
    let is_name = |x: &Arc<Token>| {
        x.kind == TokenKind::IDENT && x.text(text).eq_ignore_ascii_case("ShowMessage")
    };
    stmt.kind == NodeKind::EXPR_STMT && stmt.first_token().is_some_and(is_name)
}

struct Validator<'a> {
    text: &'a str,
    /// Where the lexer and the parser object to the script.
    errors: Vec<u32>,
    diagnostics: Vec<Diagnostic>,
}

impl Validator<'_> {
    fn node(&mut self, node: &Arc<Node>) {
        match node.kind {
            NodeKind::SCRIPT => self.check(node, Self::script_start),
            NodeKind::BLOCK_TYPE_ITEM => {
                self.check(node, Self::block_param);
                self.check(node, Self::block_returns);
            }
            NodeKind::VERSION_DIRECTIVE => self.plugin_version(node),
            NodeKind::FOR_STMT => self.check(node, Self::stmt_for),
            NodeKind::MATCH_STMT => self.check(node, Self::stmt_match),
            NodeKind::EXPR_STMT => self.check(node, Self::show_message),
            NodeKind::BIN_EXPR => self.check(node, Self::in_list),
            NodeKind::LITERAL => self.check(node, Self::number),
            _ => (),
        }
    }

    fn check<T: AstNode>(&mut self, node: &Arc<Node>, check: fn(&mut Self, T)) {
        if let Some(node) = T::cast(node.clone()) {
            check(self, node);
        }
    }

    fn error(&mut self, (offset, len): Span, msg: &str) {
        self.diagnostics.push(Diagnostic {
            msg: format!("parsing error: {msg}"),
            severity: DiagnosticSeverity::Error,
            offset,
            len,
        });
    }

    /// A warning for what the compiler parses and then crashes on. That is a
    /// bug of the compiler and no rule of the language, so it is no error: a
    /// later xNVSE may compile it.
    fn crash(&mut self, (offset, len): Span, what: &str) {
        self.diagnostics.push(Diagnostic {
            msg: format!("xNVSE's compiler crashes on {what}"),
            severity: DiagnosticSeverity::Warning,
            offset,
            len,
        });
    }

    /// A warning for what the compiler takes, as something else than it
    /// reads as.
    fn warning(&mut self, (offset, len): Span, msg: String) {
        self.diagnostics.push(Diagnostic {
            msg,
            severity: DiagnosticSeverity::Warning,
            offset,
            len,
        });
    }

    /// xNVSE gives a script to this compiler when its text starts with
    /// `name`, and to the one of the old syntax when anything is before it,
    /// which has no use for the script. The error is on the `name`, as a
    /// space or a byte order mark has nothing to show it on.
    fn script_start(&mut self, script: ast::Script) {
        // The parser takes nothing but trivia before it.
        let Some(name_kw) = script.name_kw().filter(|x| x.offset > 0) else { return };

        let mut before = script.syntax().leaves().take_while(|x| x.offset < name_kw.offset);
        let what = if self.text.starts_with(BYTE_ORDER_MARK) {
            "a byte order mark"
        } else if before.any(|x| x.kind == TokenKind::COMMENT) {
            "a comment"
        } else {
            "whitespace"
        };
        let msg = format!(
            "'name' has to be the first thing in a script, and {what} is before it: xNVSE takes a \
             text that starts with anything else for a script in the old syntax"
        );
        self.error(token_span(&name_kw), &msg);
    }

    /// Each block type has a parameter of its own.
    fn block_param(&mut self, block: ast::BlockTypeItem) {
        let Some(block_type) = block.blocktype() else { return };
        let name = block_type.text(self.text);
        let Some(expected) = BlockParam::of(name) else { return };

        let param = block.param();
        let msg = match (expected, &param) {
            (BlockParam::None, Some(_)) => format!("'{name}' takes no parameter"),
            (BlockParam::Int, Some(ast::Expr::Literal(x))) if self.is_whole(x) => return,
            (BlockParam::Int, Some(ast::Expr::Literal(_))) => "expected a whole number".into(),
            (BlockParam::Int, Some(_)) => "expected a number".into(),
            (BlockParam::Form { .. }, Some(ast::Expr::Literal(_))) => "expected a name".into(),
            (BlockParam::Form { required: true }, None) => format!("'{name}' needs a parameter"),
            _ => return,
        };

        let span = param.map_or(token_span(&block_type), |x| node_span(x.syntax()));
        self.error(span, &msg);
    }

    /// The compiler keeps what a function returns with the function, and
    /// looks for the one around a `return` that has a value. A block has
    /// none around it, and the compiler nothing to look into. A function in
    /// the block is one, and a `return` without a value leaves the block.
    fn block_returns(&mut self, block: ast::BlockTypeItem) {
        let Some(name) = block.blocktype().map(|x| x.text(self.text)) else { return };
        let what = format!(
            "a 'return' with a value outside of a function: '{name}' has none to return, and \
             'return;' leaves it"
        );

        let mut nodes = vec![block.syntax()];
        while let Some(node) = nodes.pop() {
            match node.kind {
                NodeKind::LAMBDA_EXPR | NodeKind::FN_DECL_ITEM => continue,
                NodeKind::RETURN_STMT => {
                    let value = ast::ReturnStmt::cast(node.clone()).and_then(|x| x.expr());
                    if let Some(value) = value
                        && !self.has_error(node)
                    {
                        self.crash(node_span(value.syntax()), &what);
                    }
                }
                _ => (),
            }
            nodes.extend(node.children.iter().rev().filter_map(|x| x.node()));
        }
    }

    /// Whether the lexer or the parser objects to something in a node, or to
    /// what is missing at its end. Then the node doesn't say what it was
    /// meant to be, and the compiler doesn't get to what is checked here.
    fn has_error(&self, node: &Node) -> bool {
        self.errors.iter().any(|x| (node.offset..=node.end()).contains(x))
    }

    fn is_whole(&self, number: &ast::Literal) -> bool {
        number.literal().is_some_and(|x| !x.text(self.text).contains('.'))
    }

    /// NVSE has a major, a minor and a beta version, and any other plugin has
    /// one number. The name of the plugin is a string without an
    /// interpolation, and no plugin has an empty one.
    fn plugin_version(&mut self, directive: &Node) {
        let nodes = || directive.children.iter().filter_map(|x| x.node());
        let Some(plugin) = nodes().find_map(|x| ast::StrExpr::cast(x.clone())) else { return };
        if plugin.rquote().is_none() {
            return;
        }

        let name = match plugin.shards().collect_vec().as_slice() {
            [] => "",
            [ast::StrShard::Literal(x)] => match x.token() {
                Some(token) => token.text(self.text),
                None => return,
            },
            _ => {
                let msg = "the name of a plugin can't have an interpolation";
                return self.error(node_span(plugin.syntax()), msg);
            }
        };
        if name.is_empty() {
            return self.error(node_span(plugin.syntax()), "expected the name of a plugin");
        }
        if name.eq_ignore_ascii_case("nvse") {
            return;
        }

        if let Some(number) = nodes().filter(|x| x.kind == NodeKind::LITERAL).nth(1) {
            self.error(node_span(number), "the version of a plugin is one number");
        }
    }

    /// The passes of the compiler take a `for` to have all of its header, and
    /// the parser lets it be without the last part.
    fn stmt_for(&mut self, node: ast::ForStmt) {
        // The compiler rejects any other header before it gets that far.
        let is_valid = matches!(node.init(), Some(ast::ForInit::VarDecl(_)))
            && node.cond().is_some()
            && node.rparen().is_some()
            && !self.has_error(node.syntax());
        if let Some(for_kw) = node.for_kw()
            && is_valid
            && node.loop_expr().is_none()
        {
            let what = "a 'for' without the last part of its header, which a 'while' does without";
            self.crash(token_span(&for_kw), what);
        }
    }

    /// The compiler makes a chain of `if` of the arms of a match, and takes
    /// there to be a first one that the default arm is the `else` of.
    fn stmt_match(&mut self, node: ast::MatchStmt) {
        let is_whole = node.rbrack().is_some() && !self.has_error(node.syntax());
        let mut arms = node.arms();
        if let (Some(match_kw), Some(arm), None) = (node.match_kw(), arms.next(), arms.next())
            && is_whole
            && arm.underscore().is_some()
        {
            self.crash(token_span(&match_kw), "a 'match' with no arm but its default one");
        }
    }

    /// The compiler tells the list of an `in [...]` from any other right side
    /// by the values that it has, and goes on to an expression that isn't
    /// there when it has none.
    fn in_list(&mut self, node: ast::BinExpr) {
        let is_in =
            node.op().is_some_and(|x| matches!(x.kind, TokenKind::IN_KW | TokenKind::NOT_KW));
        if let Some(ast::Expr::LitArr(list)) = node.rhs()
            && is_in
            && list.rsq_brack().is_some()
            && list.exprs().next().is_none()
            && !self.has_error(node.syntax())
        {
            self.crash(node_span(list.syntax()), "an 'in' with an empty list");
        }
    }

    /// The compiler reads a number as far as it is one in its base, and
    /// leaves out what follows without a word: `2ab` is 2, and `1e-5` is `1e`
    /// less 5, which is -4. Only `0b` and `0x` make a number of another base
    /// of the digits after them, so that `0B101` is 0. With no digit to read
    /// after one of them, the compiler crashes, and so it does with more
    /// than it has room for.
    fn number(&mut self, node: ast::Literal) {
        let Some(token) = node.literal().filter(|x| x.kind == TokenKind::NUMBER) else { return };
        let text = token.text(self.text);
        let span = token_span(&token);
        let base = match text.as_bytes().get(1) {
            Some(b'b') => Some("binary"),
            Some(b'x') if text.starts_with('0') => Some("hex"),
            _ => None,
        };

        let (value, is_whole) = match (number_value(text), base) {
            (Ok(x), _) => x,
            (Err(NumberError::NoDigit), Some(base)) => {
                let what = format!("a number without a {base} digit after '{}'", &text[..2]);
                return self.crash(span, &what);
            }
            (Err(NumberError::TooLarge), Some(base)) => {
                return self.crash(span, &format!("a {base} number of 64 bits or more"));
            }
            (Err(NumberError::TooLarge), None) => {
                return self.crash(span, "a number that is more than a 'double' holds");
            }
            // No token is such a number.
            (Err(NumberError::NoDigit), None) => return,
        };
        // A decimal number is one with an `f` after it, too.
        let is_float = |x: &str| base.is_none() && x.parse::<f32>().is_ok();
        if is_whole || text.strip_suffix(['f', 'F']).is_some_and(is_float) {
            return;
        }

        let is_binary =
            |digits: &str| !digits.is_empty() && digits.bytes().all(|x| matches!(x, b'0' | b'1'));
        let why = if text.strip_prefix("0B").is_some_and(is_binary) {
            "a binary number starts with '0b', in lower case"
        } else {
            "the compiler reads no more of it"
        };
        self.warning(span, format!("'{text}' is the number {value}: {why}"));
    }

    /// A statement that starts with `ShowMessage` is not a call to NVSE but
    /// `ShowMessage(message, variable..., duration);`, with the last two left
    /// out or not. It is a call like any other anywhere else, in parentheses
    /// too.
    fn show_message(&mut self, node: ast::ExprStmt) {
        let Some(first) = node.syntax().first_token() else { return };
        if !is_show_message(node.syntax(), self.text) || self.has_error(node.syntax()) {
            return;
        }

        let call = match node.expr() {
            Some(ast::Expr::Call(call)) if matches!(call.lhs(), Some(ast::Expr::NameRef(_))) => {
                call
            }
            _ => {
                let msg =
                    "a statement that starts with 'ShowMessage' is a call of it, and nothing else";
                return self.error(token_span(first), msg);
            }
        };
        let Some(arg_list) = call.args() else { return };
        let args = arg_list.args().collect_vec();

        match args.first() {
            Some(ast::Expr::NameRef(_)) => (),
            Some(arg) => {
                return self.error(node_span(arg.syntax()), "expected the name of a message");
            }
            None => return self.error(token_span(first), "expected the name of a message"),
        }

        for (i, arg) in args.iter().enumerate().skip(1) {
            let span = node_span(arg.syntax());
            match arg {
                // The parser reads the name out of a token that has none.
                ast::Expr::NameRef(_) => {
                    let what = "a variable of a 'ShowMessage' statement, which a call in \
                                parentheses does without: '(ShowMessage(...));'";
                    return self.crash(span, what);
                }
                ast::Expr::Literal(x) if is_number(x) => {
                    if !self.is_whole(x) {
                        return self.error(span, "the duration of a message is a whole number");
                    }
                    if let Some(next) = args.get(i + 1) {
                        let msg = "the duration of a message is its last argument";
                        return self.error(node_span(next.syntax()), msg);
                    }
                }
                _ => return self.error(span, "expected a name or a whole number"),
            }
        }

        // A call takes a comma after its last argument, and this doesn't.
        let is_trivia = |x: &Token| matches!(x.kind, TokenKind::WHITESPACE | TokenKind::COMMENT);
        let children = arg_list.syntax().children.iter();
        let mut children = children.filter(|x| !x.token().is_some_and(|x| is_trivia(x))).rev();
        if let Some(comma) = children.nth(1).and_then(|x| x.token())
            && comma.kind == TokenKind::COMMA
        {
            self.error(token_span(comma), "expected an argument after ','");
        }
    }
}

fn is_number(literal: &ast::Literal) -> bool {
    literal.literal().is_some_and(|x| matches!(x.kind, TokenKind::NUMBER | TokenKind::NULL))
}
