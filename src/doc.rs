use std::{ops::Deref, sync::Arc};

use tower_lsp_server::gen_lsp_types::*;

use crate::{
    ast::{self, AstNode},
    db::{
        BlockId, Database, ExprId, FileData, FileId, Global, ItemId, Lookup, NameId, NamePos,
        StmtId, StrShardId, VarDeclId,
    },
    hir::{self, Expr, HirNode, decl::DeclSource, ty::Symbol},
    lexer::ends_line,
    syntax_node::Node,
    tree_builder,
};

#[derive(Debug)]
pub struct Doc<'a> {
    pub file_id: FileId,
    pub db: &'a Database,
}

impl Deref for Doc<'_> {
    type Target = FileData;

    fn deref(&self) -> &Self::Target {
        &self.db[self.file_id]
    }
}

impl Doc<'_> {
    pub fn diagnostics<'a>(&'a self) -> impl Iterator<Item = Diagnostic> + 'a {
        let range = |offset, len| Range::new(self.pos_at(offset), self.pos_at(offset + len));

        let syntax = self.meta.diagnostics.iter().map(move |d| Diagnostic {
            range: range(d.offset, d.len),
            severity: Some(d.severity),
            message: d.msg.clone().into(),
            source: Some("nvse-lsp".into()),
            ..Default::default()
        });
        let redeclarations = self.script_db.redeclarations.iter().map(move |name| {
            let node = name.lookup(&self.script_db).node.syntax();
            Diagnostic {
                range: range(node.offset, node.end() - node.offset),
                severity: Some(DiagnosticSeverity::Error),
                message: "Variable with this name already exists in this scope".into(),
                source: Some("nvse-lsp".into()),
                ..Default::default()
            }
        });
        let items = self.script_db.item_errors.iter().map(move |d| Diagnostic {
            range: range(d.offset, d.len),
            severity: Some(DiagnosticSeverity::Error),
            message: d.msg.into(),
            source: Some("nvse-lsp".into()),
            ..Default::default()
        });
        let types = self.type_diagnostics.iter().map(move |d| Diagnostic {
            range: range(d.offset, d.len),
            severity: Some(match d.source {
                _ if d.is_warning => DiagnosticSeverity::Warning,
                DeclSource::User | DeclSource::Override => DiagnosticSeverity::Error,
                // The bundled declarations have known mistakes.
                DeclSource::Bundled => DiagnosticSeverity::Warning,
            }),
            message: d.msg.clone().into(),
            source: Some(
                match d.source {
                    DeclSource::User => "nvse-lsp",
                    DeclSource::Bundled => "nvse-lsp (bundled declaration)",
                    DeclSource::Override => "nvse-lsp (override)",
                }
                .into(),
            ),
            ..Default::default()
        });

        syntax.chain(redeclarations).chain(items).chain(types)
    }

    pub fn resolve(&self, node: HirNode) -> Option<Symbol> {
        let script_db = &self.script_db;

        match node {
            HirNode::Expr(x) => match x.lookup(script_db) {
                Expr::NameRef(x) => self.resolve_name_ref(x),
                _ => None,
            },
            HirNode::Name(x) => Some(Symbol::Local(self.file_id, x)),
            _ => None,
        }
    }

    pub fn resolve_name_ref(&self, name_ref: &hir::NameRef) -> Option<Symbol> {
        if let Some(name) = name_ref.decl {
            return Some(Symbol::Local(self.file_id, name));
        }
        let global = |pos| self.db.global(&name_ref.name, pos);

        match name_ref.node.field_of() {
            // The name after a `.` is a variable of the script on the left,
            // which has nothing to do with a global of the same name. Unless
            // it is called: only a command is called on a reference, and a
            // name that nothing declares might be one.
            Some(field) if field.is_callee() => match global(NamePos::Method)? {
                x @ (Global::Command(_) | Global::Unknown(_)) => Some(x.symbol()),
                Global::Script(..) | Global::Form(_) => None,
            },
            Some(_) => None,
            None if name_ref.node.is_callee() => Some(global(NamePos::Callee)?.symbol()),
            None => Some(global(NamePos::Value)?.symbol()),
        }
    }

    /// The symbol that the name at a position is bound to, and the range of
    /// the name. A cursor that is right after a name is at it, as that is
    /// where typing the name leaves it.
    pub fn symbol_at(&self, pos: Position) -> Option<(Symbol, Range)> {
        let offset = self.offset_at(pos);

        [Some(offset), offset.checked_sub(1)].into_iter().flatten().find_map(|offset| {
            let node = self.hir.node.syntax().token_at_offset(offset)?.parent()?;
            let symbol = self.resolve(self.syntax_to_hir(node.clone())?)?;

            Some((symbol, self.range_of(&node)))
        })
    }

    pub fn range_of(&self, node: &Node) -> Range {
        Range::new(self.pos_at(node.offset), self.pos_at(node.end()))
    }

    #[expect(dead_code)]
    pub fn script_to_hir(&self, node: &ast::Script) -> Option<FileId> {
        match self.syntax_to_hir(node.syntax().clone())? {
            HirNode::Script(x) => Some(x),
            _ => None,
        }
    }

    #[expect(dead_code)]
    pub fn item_to_hir(&self, node: &ast::Item) -> Option<ItemId> {
        match self.syntax_to_hir(node.syntax().clone())? {
            HirNode::Item(x) => Some(x),
            _ => None,
        }
    }

    #[expect(dead_code)]
    pub fn stmt_to_hir(&self, node: &ast::Stmt) -> Option<StmtId> {
        match self.syntax_to_hir(node.syntax().clone())? {
            HirNode::Stmt(x) => Some(x),
            _ => None,
        }
    }

    pub fn expr_to_hir(&self, node: &ast::Expr) -> Option<ExprId> {
        match self.syntax_to_hir(node.syntax().clone())? {
            HirNode::Expr(x) => Some(x),
            _ => None,
        }
    }

    #[expect(dead_code)]
    pub fn var_decl_to_hir(&self, node: ast::VarDecl) -> Option<VarDeclId> {
        match self.syntax_to_hir(node.syntax().clone())? {
            HirNode::VarDecl(x) => Some(x),
            _ => None,
        }
    }

    #[expect(dead_code)]
    pub fn block_to_hir(&self, node: ast::BlockStmt) -> Option<BlockId> {
        match self.syntax_to_hir(node.syntax().clone())? {
            HirNode::Block(x) => Some(x),
            _ => None,
        }
    }

    #[expect(dead_code)]
    pub fn name_to_hir(&self, node: ast::Name) -> Option<NameId> {
        match self.syntax_to_hir(node.syntax().clone())? {
            HirNode::Name(x) => Some(x),
            _ => None,
        }
    }

    #[expect(dead_code)]
    pub fn str_shard_to_hir(&self, node: ast::StrShard) -> Option<StrShardId> {
        match self.syntax_to_hir(node.syntax().clone())? {
            HirNode::StrShard(x) => Some(x),
            _ => None,
        }
    }

    pub fn syntax_to_hir(&self, node: Arc<Node>) -> Option<HirNode> {
        if node.parent.is_none() {
            return Some(HirNode::Script(self.file_id));
        }

        self.script_db.syntax_to_hir(&node)
    }

    pub fn offset_at(&self, pos: Position) -> u32 {
        self.lines.offset_at(pos)
    }

    pub fn pos_at(&self, offset: u32) -> Position {
        self.lines.pos_at(offset)
    }
}

/// Where the lines of a text start, which is what turns an offset into a
/// position and back. A line ends as it does for the lexer and for a client:
/// with a `\n`, a `\r\n` or a `\r` alone. An offset counts characters. The
/// column of a position counts UTF-16 code units, as a client does unless it
/// agrees to something else, and the server doesn't ask it to.
#[derive(Debug)]
pub struct LineIndex {
    starts: Vec<u32>,
    /// The offsets of the characters that are two code units long, in order.
    wide: Vec<u32>,
    len: u32,
}

impl LineIndex {
    pub fn new(text: &str) -> Self {
        let mut starts = vec![0];
        let mut wide = vec![];
        let mut len = 0;
        let mut chars = text.chars().peekable();
        while let Some(c) = chars.next() {
            if c.len_utf16() == 2 {
                wide.push(len);
            }
            len += 1;
            if ends_line(c, chars.peek().copied()) {
                starts.push(len);
            }
        }
        Self { starts, wide, len }
    }

    /// The offset of a position. A line past the last one starts where the
    /// text ends, a column past the end of its line is the end of the line,
    /// and a column inside a character is the character.
    pub fn offset_at(&self, pos: Position) -> u32 {
        let line = pos.line as usize;
        let Some(&start) = self.starts.get(line) else { return self.len };
        // Before the character that ends the line, which the last line
        // doesn't have.
        let end = self.starts.get(line + 1).map_or(self.len, |x| x - 1);

        // Every wide character of the line that is before the column takes
        // one unit more than it adds to the offset.
        let mut offset = start.saturating_add(pos.character);
        for wide in &self.wide[self.wide_before(start)..] {
            if *wide >= offset.min(end) {
                break;
            }
            offset -= 1;
        }

        offset.min(end)
    }

    /// The position of an offset, or of the end of the text for an offset
    /// past it.
    pub fn pos_at(&self, offset: u32) -> Position {
        let offset = offset.min(self.len);
        let line = self.starts.partition_point(|x| *x <= offset) - 1;
        let start = self.starts[line];
        let wide = self.wide_before(offset) - self.wide_before(start);

        Position { line: line as u32, character: offset - start + wide as u32 }
    }

    /// The position of the end of the text.
    pub fn end(&self) -> Position {
        self.pos_at(self.len)
    }

    fn wide_before(&self, offset: u32) -> usize {
        self.wide.partition_point(|x| *x < offset)
    }
}

#[derive(Debug)]
pub struct DocMeta {
    /// The URI as whoever has the file spells it: the client once it opens
    /// the file, and the server until then.
    pub uri: Uri,
    /// What the file is found by, whatever its URI is spelled like.
    pub key: FileKey,
    #[expect(dead_code)]
    pub language_id: LanguageKind,
    pub version: i32,
    pub diagnostics: Vec<tree_builder::Diagnostic>,
    pub modified: bool,
}

impl DocMeta {
    pub fn new(uri: Uri, language_id: LanguageKind) -> Self {
        let key = FileKey::new(&uri);
        Self { uri, key, language_id, version: 0, diagnostics: vec![], modified: true }
    }
}

/// The file that a URI names. One file has more than one URI: VS Code
/// escapes more of a path than the server does, as in `ws%20%28x86%29` for
/// `ws%20(x86)`, and writes the drive `C:` as `c%3A`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FileKey(Uri);

impl FileKey {
    pub fn new(uri: &Uri) -> Self {
        // A path has one spelling as a URI, which is the server's. Nothing
        // else than a file has a path.
        let path = if uri.scheme() == "file" { uri.to_file_path().ok() } else { None };
        #[cfg(windows)]
        let path = path.map(|x| match x.into_os_string().into_string() {
            Ok(path) => fold_drive(path).into(),
            Err(path) => std::path::PathBuf::from(path),
        });

        Self(path.and_then(|x| Uri::from_file_path(x).ok()).unwrap_or_else(|| uri.clone()))
    }
}

/// A Windows path with the letter of its drive in upper case. A client is
/// free to write it in either.
#[cfg(any(windows, test))]
fn fold_drive(mut path: String) -> String {
    if path.as_bytes().get(1) == Some(&b':') {
        path[..1].make_ascii_uppercase();
    }
    path
}

#[cfg(test)]
mod tests {
    use tower_lsp_server::gen_lsp_types::{
        Diagnostic, DiagnosticSeverity, Message, Position, Range,
    };

    use super::{LineIndex, fold_drive};
    use crate::{
        db::Database,
        game_data::FormType,
        hir::ty::{Symbol, Ty},
        test_support::add_doc,
    };

    #[test]
    fn redeclarations_are_errors_at_the_new_name() {
        let mut db = Database::new();
        let file_id = add_doc(&mut db, "a", "name a;\nfn () { int x; string x; }");
        for _ in db.analyze_workspace() {}

        let diagnostics = db.doc(file_id).diagnostics().collect::<Vec<_>>();
        assert_eq!(diagnostics.len(), 1, "{diagnostics:?}");
        let diagnostic = &diagnostics[0];
        let message = "Variable with this name already exists in this scope";
        assert_eq!(diagnostic.message, message.into());
        assert_eq!(diagnostic.severity, Some(DiagnosticSeverity::Error));
        assert_eq!(diagnostic.range, Range::new(Position::new(1, 22), Position::new(1, 23)));

        // The file still parses, which is what it takes to format it.
        assert!(db[file_id].meta.diagnostics.is_empty());
    }

    /// What the client is told of a script: where, how bad, what, and what
    /// says so.
    fn published(
        db: &mut Database,
        text: &str,
    ) -> Vec<(Range, DiagnosticSeverity, String, Option<String>)> {
        let file_id = add_doc(db, "a", text);
        for _ in db.analyze_workspace() {}
        let doc = db.doc(file_id);
        let parts = |x: Diagnostic| {
            let Message::String(message) = x.message else { panic!("{:?}", x.message) };
            (x.range, x.severity.expect("no severity"), message, x.source)
        };
        doc.diagnostics().map(parts).collect()
    }

    #[test]
    fn a_name_that_is_called_is_a_command_before_it_is_a_form() {
        let mut db = Database::new();
        db.load_functions();
        let source = db.add_source("test", true);
        db.add_form(source, "GetSelf".into(), Ty::form(FormType::IDLE));
        let text = "name a;\nfn () { ref x = GetSelf(); x = GetSelf; }";
        let file_id = add_doc(&mut db, "a", text);
        for _ in db.analyze_workspace() {}

        let doc = db.doc(file_id);
        let symbol = |column| doc.symbol_at(Position::new(1, column)).map(|x| x.0);
        assert_eq!(symbol(16), Some(Symbol::Command("GetSelf".into())));
        assert_eq!(symbol(31), Some(Symbol::Form("GetSelf".into())));
    }

    #[test]
    fn a_diagnostic_is_published_with_where_it_is_and_what_says_it() {
        let at = |line, from, to| Range::new(Position::new(line, from), Position::new(line, to));
        let (error, warning) = (DiagnosticSeverity::Error, DiagnosticSeverity::Warning);
        let server = |of: &str| Some(format!("nvse-lsp{of}"));

        // What the parser has, as bad as it says.
        let text = "name a;\nfn () {\n  int x = 0b1a; ShowMessage(msg, 5.5);\n}";
        let said = published(&mut Database::new(), text);
        assert_eq!(said.len(), 2, "{said:?}");
        let msg = "'0b1a' is the number 1: the compiler reads no more of it".to_string();
        assert_eq!(said[0], (at(2, 10, 14), warning, msg, server("")));
        let msg = "parsing error: the duration of a message is a whole number".to_string();
        assert_eq!(said[1], (at(2, 33, 36), error, msg, server("")));

        // A name that is declared again, and what a script can't have.
        let said = published(&mut Database::new(), "name a;\nfn () { int count; string count; }");
        let msg = "Variable with this name already exists in this scope".to_string();
        assert_eq!(said, [(at(1, 26, 31), error, msg, server(""))]);
        let said = published(&mut Database::new(), "name a;\nfn () {}\n  GameMode {}");
        let msg = "Cannot have a function block and an event block in the same script";
        assert_eq!(said, [(at(2, 2, 10), error, msg.to_string(), server(""))]);

        // What the checker has, as far as what it rests on is to be trusted.
        let mut db = Database::new();
        db.load_functions();
        let text = "name a;\nfn () {\n  string s = 12;\n  Print(34);\n  ar_Append(56, 2);\n}";
        let said = published(&mut db, text);
        assert_eq!(said.len(), 3, "{said:?}");
        assert_eq!((said[0].0, said[0].1, &said[0].3), (at(2, 13, 15), error, &server("")));
        let bundled = server(" (bundled declaration)");
        assert_eq!((said[1].0, said[1].1, &said[1].3), (at(3, 8, 10), warning, &bundled));
        let overridden = server(" (override)");
        assert_eq!((said[2].0, said[2].1, &said[2].3), (at(4, 12, 14), error, &overridden));
        assert_eq!(said[0].2, "Cannot convert from 12 to string");
    }

    /// What the server says of a script that parses, and the line of each.
    fn item_errors(text: &str) -> Vec<(u32, String)> {
        let mut db = Database::new();
        let file_id = add_doc(&mut db, "a", text);
        for _ in db.analyze_workspace() {}
        assert!(db[file_id].meta.diagnostics.is_empty());

        let line = |x: Diagnostic| {
            assert_eq!(x.severity, Some(DiagnosticSeverity::Error));
            let Message::String(message) = x.message else { panic!("{:?}", x.message) };
            (x.range.start.line, message)
        };
        let doc = db.doc(file_id);
        doc.diagnostics().map(line).collect()
    }

    #[test]
    fn a_script_is_a_function_or_blocks() {
        let both = "Cannot have a function block and an event block in the same script";
        assert_eq!(item_errors("name a;\nfn () {}\nGameMode {}\nOnLoad {}"), [
            (2, both.into()),
            (3, both.into())
        ]);
        assert_eq!(item_errors("name a;\nGameMode {}\nfn () {}"), [(2, both.into())]);
        assert_eq!(item_errors("name a;\nFunction {}\nfn () {}"), [(2, both.into())]);

        assert_eq!(item_errors("name a;\nint x;\nfn () {}"), []);
        assert_eq!(item_errors("name a;\nFunction {}\nGameMode {}\nMenuMode {}"), []);
    }

    #[test]
    fn a_script_has_each_block_once() {
        let twice = "Duplicate block declaration";
        assert_eq!(item_errors("name a;\nfn () {}\nfn () {}"), [(2, twice.into())]);
        let blocks = "name a;\nGameMode {}\nOnLoad {}\nGameMode {}";
        assert_eq!(item_errors(blocks), [(3, twice.into())]);
        assert_eq!(item_errors("name a;\nMenuMode::1 {}\nMenuMode::1 {}"), [(2, twice.into())]);

        // A block is another one with another parameter, and NVSE goes by
        // how both are spelled.
        assert_eq!(item_errors("name a;\nMenuMode {}\nMenuMode::1 {}\nMenuMode::2 {}"), []);
        assert_eq!(item_errors("name a;\nGameMode {}\ngamemode {}"), []);
        assert_eq!(item_errors("name a;\nMenuMode::1 {}\nMenuMode::01 {}"), []);
        assert_eq!(item_errors("name a;\nOnHit::player {}\nOnHit::Player {}"), []);
    }

    #[test]
    fn positions_and_offsets_turn_into_each_other() {
        let text = "ab\n\nпривет\n";
        let lines = LineIndex::new(text);

        assert_eq!(lines.pos_at(2), Position::new(0, 2));
        assert_eq!(lines.pos_at(3), Position::new(1, 0));
        assert_eq!(lines.pos_at(10), Position::new(2, 6));
        assert_eq!(lines.pos_at(11), Position::new(3, 0));
        for offset in 0..=text.chars().count() as u32 {
            assert_eq!(lines.offset_at(lines.pos_at(offset)), offset);
        }

        // Past the end of the text.
        assert_eq!(lines.pos_at(100), Position::new(3, 0));
        assert_eq!(lines.offset_at(Position::new(9, 0)), 11);
        assert_eq!(lines.end(), Position::new(3, 0));
    }

    #[test]
    fn the_letter_of_a_drive_is_in_one_case() {
        assert_eq!(fold_drive(r"c:\ws\a.gek".into()), r"C:\ws\a.gek");
        assert_eq!(fold_drive(r"C:\ws\a.gek".into()), r"C:\ws\a.gek");
        // A share has no letter, and neither has a path of another system.
        assert_eq!(fold_drive(r"\\server\share\a.gek".into()), r"\\server\share\a.gek");
        assert_eq!(fold_drive("/ws/a.gek".into()), "/ws/a.gek");
        assert_eq!(fold_drive("ы:".into()), "ы:");
    }

    #[test]
    fn columns_count_utf16_code_units() {
        // Each face is one character and two code units.
        let text = "a😀b😀\n😀c\r\nd";
        let lines = LineIndex::new(text);

        let columns = |line: &str| {
            let mut column = 0;
            let columns = line.chars().map(move |c| {
                column += c.len_utf16() as u32;
                column - c.len_utf16() as u32
            });
            columns.collect::<Vec<_>>()
        };
        let mut offset = 0;
        for (line, line_text) in text.split('\n').enumerate() {
            for column in columns(line_text) {
                let pos = Position::new(line as u32, column);
                assert_eq!(lines.pos_at(offset), pos);
                assert_eq!(lines.offset_at(pos), offset);
                offset += 1;
            }
            // The end of the line, which its `\n` is at.
            let end = Position::new(line as u32, line_text.encode_utf16().count() as u32);
            assert_eq!(lines.pos_at(offset), end);
            assert_eq!(lines.offset_at(end), offset);
            offset += 1;
        }
        assert_eq!(lines.end(), Position::new(2, 1));

        // The second half of a face is the face.
        assert_eq!(lines.offset_at(Position::new(0, 2)), 1);
        assert_eq!(lines.offset_at(Position::new(0, 5)), 3);
        assert_eq!(lines.offset_at(Position::new(1, 1)), 5);
    }

    #[test]
    fn a_line_ends_as_it_does_for_a_client() {
        // With a `\n`, a `\r\n` or a `\r` alone, each of which is one end.
        let text = "a\rb\r\nc\n\rd\r";
        let lines = LineIndex::new(text);

        let starts = [0, 2, 5, 7, 8, 10];
        for (line, start) in starts.into_iter().enumerate() {
            assert_eq!(lines.pos_at(start), Position::new(line as u32, 0), "{start}");
            assert_eq!(lines.offset_at(Position::new(line as u32, 0)), start, "{line}");
        }
        // The `\r` of a `\r\n` is on the line that it ends.
        assert_eq!(lines.pos_at(3), Position::new(1, 1));
        assert_eq!(lines.pos_at(4), Position::new(1, 2));
        assert_eq!(lines.end(), Position::new(5, 0));
        for offset in 0..=text.chars().count() as u32 {
            assert_eq!(lines.offset_at(lines.pos_at(offset)), offset);
        }

        // A column past a line that a `\r` ends is the `\r`.
        assert_eq!(lines.offset_at(Position::new(0, 9)), 1);
        assert_eq!(lines.offset_at(Position::new(4, 9)), 9);
    }

    #[test]
    fn a_column_past_its_line_is_the_end_of_the_line() {
        let lines = LineIndex::new("ab\n😀\ncd");

        assert_eq!(lines.offset_at(Position::new(0, 3)), 2);
        assert_eq!(lines.offset_at(Position::new(0, u32::MAX)), 2);
        assert_eq!(lines.offset_at(Position::new(1, 9)), 4);
        assert_eq!(lines.offset_at(Position::new(2, 9)), 7);
    }
}
