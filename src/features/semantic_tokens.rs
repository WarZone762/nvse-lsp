use tower_lsp_server::gen_lsp_types::*;

use crate::{
    Doc,
    ast::{self, AstNode},
    db::Lookup,
    hir::ty::Symbol,
    syntax_node::{NodeKind, TokenKind},
};

pub fn capabilities() -> SemanticTokensProvider {
    let token_types = LEGEND.iter().map(|x| x.as_str().into()).collect();
    SemanticTokensProvider::SemanticTokensOptions(SemanticTokensOptions {
        legend: SemanticTokensLegend { token_types, token_modifiers: vec![] },
        full: Some(Full::Bool(true)),
        ..Default::default()
    })
}

impl Doc<'_> {
    pub fn semantic_tokens(&self) -> Vec<SemanticToken> {
        let mut builder = SemanticTokenBuilder::new();

        for t in self.hir.node.syntax().leaves() {
            let kind = if t
                .parent()
                .and_then(|x| {
                    Some(x.kind == NodeKind::NAME_REF && x.parent()?.kind == NodeKind::CALL_EXPR)
                })
                .is_some_and(|x| x)
            {
                SemanticTokenTypes::Function
            } else if let Some(field) =
                t.parent().and_then(ast::NameRef::cast).and_then(|x| x.field_of())
            {
                if field.is_callee() {
                    SemanticTokenTypes::Method
                } else {
                    SemanticTokenTypes::Property
                }
            } else if t
                .parent()
                .and_then(|x| match self.resolve(self.syntax_to_hir(x)?)? {
                    Symbol::Local(file_id, x) => {
                        let doc = self.db.doc(file_id);
                        Some(
                            x.lookup(&doc.script_db).node.syntax().parent()?.kind
                                == NodeKind::PARAM_LIST,
                        )
                    }
                    _ => None,
                })
                .is_some_and(|x| x)
            {
                SemanticTokenTypes::Parameter
            } else if t.kind == TokenKind::RBRACK
                && t.parent().is_some_and(|x| x.kind == NodeKind::STR_SHARD_EXPR)
            {
                SemanticTokenTypeCustom::ESCAPE_SEQUENCE
            } else {
                let Some(kind) = t.kind.to_semantic() else { continue };
                kind
            };
            let Position { mut line, character: mut pos } = self.pos_at(t.offset);

            for line_text in t.text(&self.text).split('\n') {
                // The escapes of a string and what is between them, each a
                // token. The columns count UTF-16 code units, and so do the
                // lengths.
                let mut start = 0;
                let mut len = 0;
                let mut chars = line_text.chars();
                while let Some(c) = chars.next() {
                    if c == '\\' && t.kind == TokenKind::STR_SHARD {
                        // The character it escapes is on the next line when
                        // the backslash ends this one.
                        let escape = 1 + chars.next().map_or(0, |x| x.len_utf16() as u32);
                        builder.push(&kind, None, line, pos + start, len - start);
                        builder.push(
                            &SemanticTokenTypeCustom::ESCAPE_SEQUENCE,
                            None,
                            line,
                            pos + len,
                            escape,
                        );
                        len += escape;
                        start = len;
                    } else {
                        len += c.len_utf16() as u32;
                    }
                }
                builder.push(&kind, None, line, pos + start, len - start);
                line += 1;
                pos = 0;
            }
        }

        builder.finish()
    }
}

static LEGEND: &[SemanticTokenTypes] = &[
    SemanticTokenTypes::Comment,
    SemanticTokenTypes::Function,
    SemanticTokenTypes::Keyword,
    SemanticTokenTypes::Method,
    SemanticTokenTypes::Number,
    SemanticTokenTypes::Operator,
    SemanticTokenTypes::Parameter,
    SemanticTokenTypes::Property,
    SemanticTokenTypes::String,
    SemanticTokenTypes::Type,
    SemanticTokenTypes::Variable,
    SemanticTokenTypeCustom::BOOLEAN,
    SemanticTokenTypeCustom::ESCAPE_SEQUENCE,
    SemanticTokenTypeCustom::NULL,
    SemanticTokenTypeCustom::PUNCTUATION,
];

/// The token types that LSP has no name for. A client knows them by what its
/// extension says of them: `vscode/package.json` and `nvse-lsp.nvim`.
pub struct SemanticTokenTypeCustom;

impl SemanticTokenTypeCustom {
    pub const BOOLEAN: SemanticTokenTypes = SemanticTokenTypes::new("boolean");
    pub const ESCAPE_SEQUENCE: SemanticTokenTypes = SemanticTokenTypes::new("escapeSequence");
    pub const NULL: SemanticTokenTypes = SemanticTokenTypes::new("null");
    pub const PUNCTUATION: SemanticTokenTypes = SemanticTokenTypes::new("punctuation");
}

pub fn semantic_token_type_index(value: &SemanticTokenTypes) -> u32 {
    LEGEND.iter().position(|x| x == value).expect("semantic token type not in legend") as _
}

struct SemanticTokenBuilder {
    last_line: u32,
    last_pos: u32,
    semantic_tokens: Vec<SemanticToken>,
}

impl SemanticTokenBuilder {
    pub fn new() -> Self {
        Self { last_line: 0, last_pos: 0, semantic_tokens: vec![] }
    }

    /// Adds a token, which is after the last one. An empty one is left out.
    pub fn push(
        &mut self,
        token_type: &SemanticTokenTypes,
        _token_modifiers_bitset: Option<SemanticTokenModifiers>,
        line: u32,
        pos: u32,
        len: u32,
    ) {
        if len == 0 {
            return;
        }
        let token_type = semantic_token_type_index(token_type);

        let delta_line = line - self.last_line;
        let delta_start = if delta_line == 0 { pos - self.last_pos } else { pos };

        self.last_line = line;
        self.last_pos = pos;

        self.semantic_tokens.push(SemanticToken {
            delta_line,
            delta_start,
            length: len,
            token_type,
            token_modifiers_bitset: 0,
        });
    }

    pub fn finish(self) -> Vec<SemanticToken> {
        self.semantic_tokens
    }
}

#[cfg(test)]
mod test {
    use tower_lsp_server::gen_lsp_types::{TextDocumentItem, Uri};

    use super::LEGEND;
    use crate::db::Database;

    /// The tokens on a line of a script, each as its column, length and type.
    fn tokens(text: &str, line: u32) -> Vec<(u32, u32, &'static str)> {
        let mut db = Database::new();
        let file_id = db.add_doc(TextDocumentItem {
            uri: Uri::parse("file:///a").unwrap(),
            language_id: "NVSEScript".into(),
            version: 0,
            text: text.into(),
        });
        for _ in db.analyze_workspace() {}

        let (mut token_line, mut column) = (0, 0);
        let mut tokens = vec![];
        for token in db.doc(file_id).semantic_tokens() {
            token_line += token.delta_line;
            column =
                if token.delta_line == 0 { column + token.delta_start } else { token.delta_start };
            if token_line == line {
                tokens.push((column, token.length, LEGEND[token.token_type as usize].as_str()));
            }
        }
        tokens
    }

    #[test]
    fn a_string_ends_with_a_line_that_a_backslash_ends() {
        let line = [(0, 1, "variable"), (2, 1, "operator"), (4, 1, "string"), (5, 3, "string")];
        let escape = (8, 1, "escapeSequence");

        let text = "name a; fn () {\nx = \"abc\\\ndef\";\n}";
        assert_eq!(tokens(text, 1), [&line[..], &[escape]].concat());
        // The next line is code, and its quote starts another string.
        assert_eq!(tokens(text, 2), [(0, 3, "variable"), (3, 1, "string"), (4, 1, "string")]);

        // The same line while it is being typed.
        assert_eq!(tokens("name a; fn () {\nx = \"abc\\", 1), [&line[..], &[escape]].concat());
    }

    #[test]
    fn every_escape_is_marked() {
        let text = "name a; fn () {\nx = \"\\n a\\\\\\tb\";\n}";
        assert_eq!(tokens(text, 1)[2..], [
            (4, 1, "string"),
            (5, 2, "escapeSequence"),
            (7, 2, "string"),
            (9, 2, "escapeSequence"),
            (11, 2, "escapeSequence"),
            (13, 1, "string"),
            (14, 1, "string"),
            (15, 1, "punctuation"),
        ]);
    }

    #[test]
    fn null_is_no_boolean() {
        let text = "name a; fn () {\nx = true; r = NULL;\n}";
        assert_eq!(tokens(text, 1), [
            (0, 1, "variable"),
            (2, 1, "operator"),
            (4, 4, "boolean"),
            (8, 1, "punctuation"),
            (10, 1, "variable"),
            (12, 1, "operator"),
            (14, 4, "null"),
            (18, 1, "punctuation"),
        ]);
    }

    #[test]
    fn lengths_count_utf16_code_units() {
        let text = "name a; fn () {\nMessage(\"Привет\" + /* мир */ other);\n}";
        assert_eq!(tokens(text, 1), [
            (0, 7, "function"),
            (7, 1, "punctuation"),
            (8, 1, "string"),
            (9, 6, "string"),
            (15, 1, "string"),
            (17, 1, "operator"),
            (19, 9, "comment"),
            (29, 5, "variable"),
            (34, 1, "punctuation"),
            (35, 1, "punctuation"),
        ]);

        // Each face is two code units, also the one that is escaped.
        let text = "name a; fn () {\nx = \"😀😀\\😀\" + /* 😀 */ y;\n}";
        assert_eq!(tokens(text, 1), [
            (0, 1, "variable"),
            (2, 1, "operator"),
            (4, 1, "string"),
            (5, 4, "string"),
            (9, 3, "escapeSequence"),
            (12, 1, "string"),
            (14, 1, "operator"),
            (16, 8, "comment"),
            (25, 1, "variable"),
            (26, 1, "punctuation"),
        ]);
    }
}
