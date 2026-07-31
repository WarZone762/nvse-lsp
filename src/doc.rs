use std::ops::Deref;

use tower_lsp::lsp_types::*;

use crate::{
    db::{Database, FileId, Lookup},
    hir::{Expr, HirNode, ty::Symbol},
    tree_builder,
};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Doc(pub FileId);

impl Deref for Doc {
    type Target = FileId;

    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

impl Doc {
    pub fn diagnostics<'a>(&'a self, db: &'a Database) -> impl Iterator<Item = Diagnostic> + 'a {
        db[self.0].meta.diagnostics.iter().map(|d| {
            let start = self.pos_at(db, d.offset);
            let end = self.pos_at(db, d.offset + d.len);
            Diagnostic {
                range: Range::new(start, end),
                severity: Some(d.severity),
                message: d.msg.clone(),
                ..Default::default()
            }
        })
    }

    pub fn resolve(&self, db: &Database, node: HirNode) -> Option<Symbol> {
        let script_db = &db[self.0].script_db;

        match node {
            HirNode::Expr(x) => match x.lookup(script_db) {
                Expr::NameRef(x) => db.resolve(**self, x).cloned(),
                _ => None,
            },
            HirNode::Name(x) => Some(Symbol::Local(**self, x)),
            _ => None,
        }
    }

    pub fn references(&self, db: &Database, sym: Symbol) -> impl Iterator<Item = HirNode> {
        let script_db = &db[self.0].script_db;

        HirNode::Script(**self)
            .dfs(db, script_db)
            .filter(move |x| self.resolve(db, *x).as_ref() == Some(&sym))
    }

    pub fn offset_at(&self, db: &Database, mut pos: Position) -> u32 {
        let mut offset = 0;
        let mut chars = db[self.0].text.chars();
        while let Some(c) = chars.next()
            && pos.line != 0
        {
            offset += 1;
            if c == '\n' {
                pos.line -= 1;
            }
        }

        offset + pos.character
    }

    pub fn pos_at(&self, db: &Database, offset: u32) -> Position {
        let (mut line, mut character) = (0, 0);

        for (_, c) in db[self.0].text.chars().enumerate().take_while(|(i, _)| (*i as u32) < offset)
        {
            if c == '\n' {
                character = 0;
                line += 1;
            } else {
                character += 1;
            }
        }

        Position { line, character }
    }
}

#[derive(Debug)]
pub struct DocMeta {
    pub uri: Url,
    pub language_id: String,
    pub version: i32,
    pub diagnostics: Vec<tree_builder::Diagnostic>,
    pub modified: bool,
}

impl DocMeta {
    pub fn new(uri: Url, language_id: String) -> Self {
        Self { uri, language_id, version: 0, diagnostics: vec![], modified: true }
    }
}
