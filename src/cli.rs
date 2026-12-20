//! The command line: what the server has against scripts, and its formatter,
//! for whoever has no client. That is a person at a terminal as much as a
//! program, so each command says how it went with its exit code, and prints
//! what it was asked for apart from what it has to say of itself.

use std::{
    fs,
    io::{self, Write},
    path::{Path, PathBuf},
    process::ExitCode,
};

use anstyle::{AnsiColor, Style};
use clap::Args;
use itertools::Itertools;
use similar::{ChangeTag, TextDiff};

use crate::{
    db::{Database, FileId},
    features::format::{FormatError, Indent},
    tree_builder::Severity,
    workspace,
};

mod report;
#[cfg(test)]
mod tests;

use report::{MessageFormat, Reporter, count, error, warning};

#[derive(Debug, Args)]
pub struct CheckArgs {
    /// Scripts to check, and folders to check the scripts of [default: .]
    paths: Vec<PathBuf>,
    /// How a diagnostic is printed
    #[arg(long, value_enum, value_name = "FORMAT", default_value_t)]
    message_format: MessageFormat,
}

#[derive(Debug, Args)]
pub struct FmtArgs {
    /// Scripts to format, and folders to format the scripts of [default: .]
    paths: Vec<PathBuf>,
    /// Write nothing: print what would change as a diff, and fail if anything
    /// would
    #[arg(long)]
    check: bool,
    /// How many spaces a block is indented with
    #[arg(long, value_name = "N", default_value_t = 4)]
    indent_width: u32,
    /// Indent a block with a tab
    #[arg(long, conflicts_with = "indent_width")]
    tabs: bool,
}

/// Where a command prints: what it was asked for, and what it has to say of
/// itself. Both take the escape codes of a terminal, which whoever has the
/// streams leaves out where nothing reads them.
pub struct Output<'a> {
    pub out: &'a mut dyn Write,
    pub err: &'a mut dyn Write,
}

/// How a command went, from the best to the worst, which is the one that its
/// exit code is of.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Exit {
    /// Nothing is wrong with the scripts.
    Clean,
    /// A script has an error, or isn't formatted.
    Problems,
    /// The command didn't get to all of what it was asked for.
    Failed,
}

impl From<Exit> for ExitCode {
    fn from(exit: Exit) -> Self {
        Self::from(exit as u8)
    }
}

/// Runs a command on the output of the process, each stream of which has
/// colors if it is a terminal that shows them.
pub fn run(command: impl FnOnce(&mut Output<'_>) -> io::Result<Exit>) -> ExitCode {
    let (mut out, mut err) = (anstream::stdout().lock(), anstream::stderr().lock());
    let res = command(&mut Output { out: &mut out, err: &mut err });

    match res.and_then(|exit| out.flush().map(|()| exit)) {
        Ok(exit) => exit.into(),
        // Whoever read the output has all that it wanted of it.
        Err(err) if err.kind() == io::ErrorKind::BrokenPipe => ExitCode::SUCCESS,
        Err(io_err) => {
            let _ = error(&mut err, &io_err.to_string());
            Exit::Failed.into()
        }
    }
}

/// Prints what the server has against the scripts, which are one workspace:
/// what a script says of a name is known to the others.
pub fn check(args: &CheckArgs, output: &mut Output<'_>) -> io::Result<Exit> {
    let mut db = Database::new();
    db.load_json();
    check_in(db, args, output)
}

/// [`check`] in a database that knows what the game has.
fn check_in(mut db: Database, args: &CheckArgs, output: &mut Output<'_>) -> io::Result<Exit> {
    let reporter = Reporter::new(args.message_format);
    let Loaded { scripts, unread } = load(&mut db, &args.paths, output.err)?;
    for _ in db.analyze_workspace() {}

    let (mut errors, mut warnings) = (0, 0);
    for script in &scripts {
        let doc = db.doc(script.file_id);
        // In the order that they are in the script, whatever found them.
        for diagnostic in doc.diagnostics().sorted_by_key(|x| (x.offset, x.len)) {
            match diagnostic.severity {
                Severity::Error => errors += 1,
                Severity::Warning => warnings += 1,
            }
            reporter.diagnostic(output.out, &script.path, &doc, &diagnostic)?;
        }
    }

    // The last line says how it went, with all that the exit code is of.
    let checked = format!("checked {}", count(scripts.len(), "script"));
    let found = [
        (errors, count(errors, "error")),
        (warnings, count(warnings, "warning")),
        (unread, format!("{unread} not read")),
    ];
    let found = found.iter().filter(|x| x.0 > 0).map(|x| &x.1).join(", ");
    if errors > 0 || unread > 0 {
        error(output.err, &format!("{checked}: {found}"))?;
    } else if warnings > 0 {
        warning(output.err, &format!("{checked}: {found}"))?;
    } else if !scripts.is_empty() {
        writeln!(output.err, "{checked}: no problems")?;
    }

    Ok(match (errors, unread) {
        (_, 1..) => Exit::Failed,
        (1.., 0) => Exit::Problems,
        (0, 0) => Exit::Clean,
    })
}

/// Formats the scripts, or with `--check` prints what formatting them would
/// change. A script that doesn't parse stays as it is, and is a problem.
pub fn fmt(args: &FmtArgs, output: &mut Output<'_>) -> io::Result<Exit> {
    let indent = if args.tabs { Indent::Tab } else { Indent::Spaces(args.indent_width) };
    let reporter = Reporter::new(MessageFormat::Human);
    // Where a token goes takes nothing but the script to know.
    let mut db = Database::new();
    let Loaded { scripts, unread } = load(&mut db, &args.paths, output.err)?;
    let mut exit = if unread > 0 { Exit::Failed } else { Exit::Clean };

    let (mut changed, mut unchanged, mut unparsed, mut failed) = (0, 0, 0, 0);
    for script in &scripts {
        let doc = db.doc(script.file_id);
        match doc.format(indent) {
            Ok(None) => unchanged += 1,
            Ok(Some(formatted)) if args.check => {
                changed += 1;
                exit = exit.max(Exit::Problems);
                write_diff(output.out, &script.path, &doc.text, &formatted)?;
            }
            Ok(Some(formatted)) => match fs::write(&script.path, formatted) {
                Ok(()) => changed += 1,
                Err(err) => {
                    failed += 1;
                    exit = Exit::Failed;
                    let path = script.path.display();
                    error(output.err, &format!("failed to write `{path}`: {err}"))?;
                }
            },
            Err(FormatError::SyntaxErrors) => {
                unparsed += 1;
                exit = exit.max(Exit::Problems);
                // Not with what was asked for, which with `--check` is a diff.
                let errors = doc.syntax_diagnostics();
                for diagnostic in errors.filter(|x| x.severity == Severity::Error) {
                    reporter.diagnostic(output.err, &script.path, &doc, &diagnostic)?;
                }
            }
            Err(err @ FormatError::TokensChanged) => {
                failed += 1;
                exit = Exit::Failed;
                let path = script.path.display();
                let msg = format!("`{path}` is not formatted: {err}, which is a bug of nvse-lsp");
                error(output.err, &msg)?;
            }
        }
    }

    let done = if args.check { "would be formatted" } else { "formatted" };
    let outcomes = [
        (changed, done),
        (unchanged, "already formatted"),
        (unparsed, "with syntax errors"),
        (failed, "failed"),
        (unread, "not read"),
    ];
    let outcomes = outcomes.iter().filter(|x| x.0 > 0).map(|(n, what)| format!("{n} {what}"));
    let summary = format!("{}: {}", count(scripts.len(), "script"), outcomes.format(", "));
    if exit != Exit::Clean {
        error(output.err, &summary)?;
    } else if !scripts.is_empty() {
        writeln!(output.err, "{summary}")?;
    }

    Ok(exit)
}

/// A script that a command was pointed at.
#[derive(Debug)]
struct Script {
    file_id: FileId,
    /// The path as the command line has it, which is how it is printed.
    path: PathBuf,
}

/// What a command was pointed at.
#[derive(Debug)]
struct Loaded {
    scripts: Vec<Script>,
    /// How many scripts more there are that couldn't be read, which the
    /// command says of each and then fails for.
    unread: usize,
}

/// Opens the scripts that the paths name, or the ones of the folder that the
/// command runs in when no path is given. A folder is searched as the server
/// searches a workspace. A file is a script because the command line says
/// so, as a file that a client opens is one.
fn load(db: &mut Database, paths: &[PathBuf], err: &mut dyn Write) -> io::Result<Loaded> {
    let here = [PathBuf::from(".")];
    let paths = if paths.is_empty() { &here } else { paths };

    let mut scripts: Vec<Script> = vec![];
    let mut unread = 0;
    for path in paths {
        let is_searched = path.is_dir();
        let found = if is_searched {
            workspace::script_files(std::slice::from_ref(path))
        } else {
            vec![path.clone()]
        };

        for file in found {
            // What a search finds in `.` is in `./`, which says nothing.
            let file = file.strip_prefix(".").map(Path::to_owned).unwrap_or(file);
            let (absolute, text) = match read(&file, is_searched) {
                Ok(Some(read)) => read,
                Ok(None) => continue,
                Err(io_err) => {
                    unread += 1;
                    error(err, &format!("failed to read `{}`: {io_err}", file.display()))?;
                    continue;
                }
            };

            // A file that two paths name is one script.
            let file_id = db.add_doc(workspace::text_document(&absolute, text));
            if scripts.iter().all(|x| x.file_id != file_id) {
                scripts.push(Script { file_id, path: file });
            }
        }
    }

    if scripts.is_empty() && unread == 0 {
        let paths = paths.iter().map(|x| format!("`{}`", x.display())).join(", ");
        warning(err, &format!("no scripts found in {paths}"))?;
    }

    Ok(Loaded { scripts, unread })
}

/// The text of a file and where the file is, whatever path names it, which
/// is what the server knows a file by. Or nothing, for a file that a search
/// found and that is no script: the files that scripts are kept in are kept
/// for more.
fn read(path: &Path, is_searched: bool) -> io::Result<Option<(PathBuf, String)>> {
    let is_script = |text: &str| !is_searched || workspace::is_script(path, text);

    let text = match String::from_utf8(fs::read(path)?) {
        Ok(text) if is_script(&text) => text,
        Ok(_) => return Ok(None),
        // Which is a script that the server can't read only if it starts
        // as one.
        Err(err) if is_script(&String::from_utf8_lossy(err.as_bytes())) => {
            let msg = "the file is not valid UTF-8";
            return Err(io::Error::new(io::ErrorKind::InvalidData, msg));
        }
        Err(_) => return Ok(None),
    };

    Ok(Some((fs::canonicalize(path)?, text)))
}

/// Prints what formatting changes in a script as a unified diff, which reads
/// as one and applies as one.
fn write_diff(out: &mut dyn Write, path: &Path, old: &str, new: &str) -> io::Result<()> {
    const HEADER: Style = Style::new().bold();
    const HUNK: Style = AnsiColor::Cyan.on_default();
    const DELETED: Style = AnsiColor::Red.on_default();
    const INSERTED: Style = AnsiColor::Green.on_default();

    let path = path.display();
    writeln!(out, "{HEADER}--- {path}{HEADER:#}")?;
    writeln!(out, "{HEADER}+++ {path}{HEADER:#}")?;

    let diff = TextDiff::from_lines(old, new);
    for hunk in diff.unified_diff().iter_hunks() {
        writeln!(out, "{HUNK}{}{HUNK:#}", hunk.header())?;
        for change in hunk.iter_changes() {
            let (sign, style) = match change.tag() {
                ChangeTag::Delete => ('-', DELETED),
                ChangeTag::Insert => ('+', INSERTED),
                ChangeTag::Equal => (' ', Style::new()),
            };
            let line = change.value();
            writeln!(out, "{style}{sign}{}{style:#}", line.strip_suffix('\n').unwrap_or(line))?;
            if change.missing_newline() {
                writeln!(out, "\\ No newline at end of file")?;
            }
        }
    }

    Ok(())
}
