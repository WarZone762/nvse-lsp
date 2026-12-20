//! How the command line prints what the server has against a script, and
//! what a command has to say of itself.

use std::{
    io::{self, Write},
    path::Path,
};

use annotate_snippets::{AnnotationKind, Group, Level, Renderer, Snippet};
use clap::ValueEnum;
use serde::Serialize;

use crate::{
    doc::{Diagnostic, Doc},
    hir::decl::DeclSource,
    tree_builder::Severity,
};

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, ValueEnum)]
pub enum MessageFormat {
    /// The code that a diagnostic is of, under what it says
    #[default]
    Human,
    /// A line for each diagnostic: `path:line:column: severity: message`
    Short,
    /// A JSON object for each diagnostic, on a line of its own
    Json,
}

/// Prints diagnostics in a format.
#[derive(Debug)]
pub struct Reporter {
    format: MessageFormat,
    renderer: Renderer,
}

impl Reporter {
    pub fn new(format: MessageFormat) -> Self {
        let renderer = Renderer::styled().short_message(format == MessageFormat::Short);
        Self { format, renderer }
    }

    pub fn diagnostic(
        &self,
        out: &mut dyn Write,
        path: &Path,
        doc: &Doc<'_>,
        diagnostic: &Diagnostic<'_>,
    ) -> io::Result<()> {
        let path = path.to_string_lossy();
        let Diagnostic { offset, len, severity, msg, source } = *diagnostic;

        if self.format == MessageFormat::Json {
            // A line and a column count from one, as an editor shows them,
            // and a column counts characters.
            let (line, column) = doc.lines.line_col_at(offset);
            let (end_line, end_column) = doc.lines.line_col_at(offset + len);
            let json = JsonDiagnostic {
                file: &path,
                line: line + 1,
                column: column + 1,
                end_line: end_line + 1,
                end_column: end_column + 1,
                severity: level(severity).1,
                message: msg,
                rests_on: match source {
                    DeclSource::User => "script",
                    DeclSource::Bundled => "bundled declaration",
                    DeclSource::Override => "override declaration",
                },
            };
            serde_json::to_writer(&mut *out, &json)?;
            return writeln!(out);
        }

        // The lines that the diagnostic is on, as the server breaks a text
        // into lines: the renderer has other rules, and numbers the lines
        // of what it is given.
        let (first_line, column) = doc.lines.line_col_at(offset);
        // The line of its last character: a diagnostic of what ends a line
        // has nothing of the next one.
        let (last_line, _) = doc.lines.line_col_at(offset + len.saturating_sub(1));
        let start = offset - column;
        let after = &doc.text[byte_at(&doc.text, start)..];
        let lines = &after[..byte_at(after, doc.lines.line_start(last_line + 1) - start)];
        // Without what ends the last of them.
        let ends = lines.strip_suffix("\r\n").or_else(|| lines.strip_suffix(['\r', '\n']));
        let lines = ends.unwrap_or(lines);
        // What is past the end of the lines is at their end.
        let span = [column, column + len].map(|x| byte_at(lines, x));

        let snippet = Snippet::source(lines)
            .line_start(first_line as usize + 1)
            .path(&*path)
            .annotation(AnnotationKind::Primary.span(span[0]..span[1]));
        let mut group = level(severity).0.primary_title(msg).element(snippet);
        // What a client is told as the source of the diagnostic.
        let note = match source {
            DeclSource::User => None,
            DeclSource::Bundled => Some("this rests on a bundled declaration, which can be wrong"),
            DeclSource::Override => Some("this rests on an override of a bundled declaration"),
        };
        if let Some(note) = note {
            group = group.element(Level::NOTE.message(note));
        }

        writeln!(out, "{}", self.renderer.render(&[group]))?;
        // A line between a diagnostic and the next one.
        if self.format == MessageFormat::Human { writeln!(out) } else { Ok(()) }
    }
}

#[derive(Debug, Serialize)]
struct JsonDiagnostic<'a> {
    file: &'a str,
    line: u32,
    column: u32,
    end_line: u32,
    end_column: u32,
    severity: &'static str,
    message: &'a str,
    rests_on: &'static str,
}

/// What a severity is printed as: before a message, and in JSON.
fn level(severity: Severity) -> (Level<'static>, &'static str) {
    match severity {
        Severity::Error => (Level::ERROR, "error"),
        Severity::Warning => (Level::WARNING, "warning"),
    }
}

/// The byte that a character of a text starts at: the server counts
/// characters, and a snippet is cut out of bytes.
fn byte_at(text: &str, offset: u32) -> usize {
    text.char_indices().nth(offset as usize).map_or(text.len(), |x| x.0)
}

/// Says that a command didn't get to something, or that scripts have errors.
pub fn error(err: &mut dyn Write, msg: &str) -> io::Result<()> {
    message(err, Level::ERROR, msg)
}

pub fn warning(err: &mut dyn Write, msg: &str) -> io::Result<()> {
    message(err, Level::WARNING, msg)
}

fn message(err: &mut dyn Write, level: Level<'_>, msg: &str) -> io::Result<()> {
    let group = Group::with_title(level.primary_title(msg));
    writeln!(err, "{}", Renderer::styled().render(&[group]))
}

/// A number of things, named as one thing or as more.
pub fn count(n: usize, what: &str) -> String {
    format!("{n} {what}{}", if n == 1 { "" } else { "s" })
}
