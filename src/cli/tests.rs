use std::{
    env, fs,
    path::{MAIN_SEPARATOR, PathBuf},
    process,
};

use anstream::StripStream;
use clap::{CommandFactory, Parser};
use serde_json::{Value, json};

use super::*;

/// A folder of files to point a command at, which is gone when the test that
/// made it is done.
struct Folder(PathBuf);

/// What a command printed, without the folder that the scripts are in and
/// without the colors, and how it went.
#[derive(Debug)]
struct Ran {
    out: String,
    err: String,
    exit: Exit,
}

impl Folder {
    /// Makes a folder of a name that no other test has, and the files of it.
    fn new(name: &str, files: &[(&str, &str)]) -> Self {
        let folder = Self(env::temp_dir().join(format!("nvse-lsp-{}-{name}", process::id())));
        for (file, text) in files {
            folder.write(file, text.as_bytes());
        }
        folder
    }

    fn write(&self, file: &str, text: &[u8]) {
        let path = self.0.join(file);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, text).unwrap();
    }

    fn read(&self, file: &str) -> String {
        fs::read_to_string(self.0.join(file)).unwrap()
    }

    /// The paths of the folder that a command is given, which for no path at
    /// all is the folder.
    fn paths(&self, paths: &[&str]) -> Vec<PathBuf> {
        if paths.is_empty() {
            vec![self.0.clone()]
        } else {
            paths.iter().map(|x| self.0.join(x)).collect()
        }
    }

    fn run(&self, command: impl FnOnce(&mut Output<'_>) -> io::Result<Exit>) -> Ran {
        let (mut out, mut err) = (StripStream::new(vec![]), StripStream::new(vec![]));
        let exit = command(&mut Output { out: &mut out, err: &mut err }).unwrap();

        let folder = format!("{}{MAIN_SEPARATOR}", self.0.display());
        let text = |x: StripStream<Vec<u8>>| String::from_utf8(x.into_inner()).unwrap();
        Ran { out: text(out).replace(&folder, ""), err: text(err).replace(&folder, ""), exit }
    }

    fn check(&self, message_format: MessageFormat, paths: &[&str]) -> Ran {
        let args = CheckArgs { paths: self.paths(paths), message_format };
        // The commands are all of the game that a test has a use for, and
        // its forms are what takes long to load.
        let mut db = Database::new();
        db.load_functions();
        self.run(|output| check_in(db, &args, output))
    }

    fn fmt(&self, check: bool, indent: Indent, paths: &[&str]) -> Ran {
        let (indent_width, tabs) = match indent {
            Indent::Spaces(width) => (width, false),
            Indent::Tab => (4, true),
        };
        let args = FmtArgs { paths: self.paths(paths), check, indent_width, tabs };
        self.run(|output| fmt(&args, output))
    }
}

impl Drop for Folder {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

/// The lines of what a command printed for a program to read: where each
/// diagnostic is.
fn places(short: &str) -> Vec<&str> {
    short.lines().map(|x| x.split(": ").next().unwrap()).collect()
}

/// A script with something of every severity, and of everything that an
/// error rests on.
const TYPES: &str = "name a;\nfn () {\n  string s = 12;\n  Print(34);\n  ar_Append(56, 2);\n}\n";

#[test]
fn a_diagnostic_is_printed_with_the_code_that_it_is_of() {
    let folder = Folder::new("human", &[("a.gek", TYPES)]);
    let ran = folder.check(MessageFormat::Human, &["a.gek"]);

    similar_asserts::assert_eq!(
        ran.out,
        "\
error: Cannot convert from 12 to string
 --> a.gek:3:14
  |
3 |   string s = 12;
  |              ^^

warning: Cannot convert from 34 to string
 --> a.gek:4:9
  |
4 |   Print(34);
  |         ^^
  |
  = note: this rests on a bundled declaration, which can be wrong

error: Cannot convert from 56 to array<any>
 --> a.gek:5:13
  |
5 |   ar_Append(56, 2);
  |             ^^
  |
  = note: this rests on an override of a bundled declaration

"
    );
    // What the command says of itself isn't in what it was asked for.
    assert_eq!(ran.err, "error: checked 1 script: 2 errors, 1 warning\n");
    assert_eq!(ran.exit, Exit::Problems);
}

#[test]
fn a_diagnostic_is_a_line_or_an_object_for_a_program() {
    let folder = Folder::new("formats", &[("a.gek", TYPES)]);

    let ran = folder.check(MessageFormat::Short, &["a.gek"]);
    assert_eq!(ran.out.lines().collect_vec(), [
        "a.gek:3:14: error: Cannot convert from 12 to string",
        "a.gek:4:9: warning: Cannot convert from 34 to string",
        "a.gek:5:13: error: Cannot convert from 56 to array<any>",
    ]);
    assert_eq!(ran.err, "error: checked 1 script: 2 errors, 1 warning\n");

    let ran = folder.check(MessageFormat::Json, &["a.gek"]);
    let objects = ran.out.lines().map(|x| serde_json::from_str::<Value>(x).unwrap());
    let object = |line: u32, columns: [u32; 2], severity: &str, message: &str, rests_on: &str| {
        json!({
            "file": "a.gek",
            "line": line,
            "column": columns[0],
            "end_line": line,
            "end_column": columns[1],
            "severity": severity,
            "message": message,
            "rests_on": rests_on,
        })
    };
    assert_eq!(objects.collect_vec(), [
        object(3, [14, 16], "error", "Cannot convert from 12 to string", "script"),
        object(4, [9, 11], "warning", "Cannot convert from 34 to string", "bundled declaration"),
        object(
            5,
            [13, 15],
            "error",
            "Cannot convert from 56 to array<any>",
            "override declaration"
        ),
    ]);
    assert_eq!(ran.exit, Exit::Problems);
}

#[test]
fn a_diagnostic_is_where_the_server_has_it() {
    let folder = Folder::new("places", &[
        // A column counts characters, whatever a character takes to write
        // and to show.
        ("wide.gek", "name a;\nfn () {\n\tstring мир = \"🙂\"; string s = 12;\n}\n"),
        // A line ends as it does for the server.
        ("crlf.gek", "name a;\r\nfn () {\r\n  string s = 12;\r\n}\r\n"),
        ("cr.gek", "name a;\rfn () {\r  string s = 12;\r}\r"),
        // What a script lacks is at its end.
        ("end.gek", "name a;\nfn () {\n  int x = 1"),
    ]);
    let json_places = |file: &str| {
        let ran = folder.check(MessageFormat::Json, &[file]);
        let objects = ran.out.lines().map(|x| serde_json::from_str::<Value>(x).unwrap());
        objects
            .map(|x| format!("{}:{}:{}", x["file"].as_str().unwrap(), x["line"], x["column"]))
            .collect_vec()
    };

    let files = [
        ("wide.gek", vec!["wide.gek:3:31"]),
        ("crlf.gek", vec!["crlf.gek:3:14"]),
        ("cr.gek", vec!["cr.gek:3:14"]),
        ("end.gek", vec!["end.gek:3:12", "end.gek:3:12"]),
    ];
    for (file, expected) in files {
        let short = folder.check(MessageFormat::Short, &[file]);
        assert_eq!(places(&short.out), expected);
        assert_eq!(json_places(file), expected);
        let human = folder.check(MessageFormat::Human, &[file]);
        let arrows = human.out.lines().filter_map(|x| x.trim_start().strip_prefix("--> "));
        assert_eq!(arrows.collect_vec(), expected);
    }

    // The code is the line of the script, and no more of it.
    let human = folder.check(MessageFormat::Human, &["cr.gek"]);
    let code = "\
error: Cannot convert from 12 to string
 --> cr.gek:3:14
  |
3 |   string s = 12;
  |              ^^

";
    similar_asserts::assert_eq!(human.out, code);
    let human = folder.check(MessageFormat::Human, &["crlf.gek"]);
    similar_asserts::assert_eq!(human.out, code.replace("cr.gek", "crlf.gek"));
    let human = folder.check(MessageFormat::Human, &["end.gek"]);
    assert!(human.out.contains("3 |   int x = 1\n  |            ^\n"), "{}", human.out);

    // What ends a line is at the end of the line, and what is on more lines
    // than one has all of them.
    for eol in ["\n", "\r\n", "\r"] {
        let text = "name a;|fn () {|  string s = \"abc|  int x = 1 +|    \"s\";|}|";
        folder.write("lines.gek", text.replace('|', eol).as_bytes());
        let human = folder.check(MessageFormat::Human, &["lines.gek"]);
        let unclosed = "\
 --> lines.gek:3:18
  |
3 |   string s = \"abc
  |                  ^
";
        assert!(human.out.contains(unclosed), "{eol:?}:\n{}", human.out);
        let sum = "\
 --> lines.gek:4:11
  |
4 |     int x = 1 +
  |  ___________^
5 | |     \"s\";
  | |_______^
";
        // The renderer breaks no line at a `\r` alone, and shows it.
        let sum = if eol == "\r" { " --> lines.gek:4:11\n" } else { sum };
        assert!(human.out.contains(sum), "{eol:?}:\n{}", human.out);
    }
}

#[test]
fn the_exit_code_of_a_check_is_of_the_worst_that_it_found() {
    let warning = "name a;\nfn () {\n  int x = 0b1a;\n}\n";
    let folder = Folder::new("exit", &[
        ("clean.gek", "name clean;\nfn () {}\n"),
        ("warning.gek", warning),
        ("error.gek", "name b;\nfn () { int x; string x; }\n"),
    ]);

    let ran = folder.check(MessageFormat::Short, &["clean.gek"]);
    assert_eq!((ran.out.as_str(), ran.err.as_str()), ("", "checked 1 script: no problems\n"));
    assert_eq!(ran.exit, Exit::Clean);

    // A warning is of what might be meant.
    let ran = folder.check(MessageFormat::Short, &["clean.gek", "warning.gek"]);
    assert_eq!(places(&ran.out), ["warning.gek:3:11"]);
    assert_eq!(ran.err, "warning: checked 2 scripts: 1 warning\n");
    assert_eq!(ran.exit, Exit::Clean);

    let ran = folder.check(MessageFormat::Short, &[]);
    assert_eq!(places(&ran.out), ["error.gek:2:23", "warning.gek:3:11"]);
    assert_eq!(ran.err, "error: checked 3 scripts: 1 error, 1 warning\n");
    assert_eq!(ran.exit, Exit::Problems);

    // A script that can't be read is worse than one that has errors, and
    // the others are checked all the same.
    let ran = folder.check(MessageFormat::Short, &["gone.gek", "error.gek"]);
    assert_eq!(places(&ran.out), ["error.gek:2:23"]);
    let (failed, summary) = ran.err.split_once('\n').unwrap();
    assert!(failed.starts_with("error: failed to read `gone.gek`: "), "{failed}");
    assert_eq!(summary, "error: checked 1 script: 1 error, 1 not read\n");
    assert_eq!(ran.exit, Exit::Failed);
}

#[test]
fn a_folder_is_searched_for_scripts_and_a_file_is_one() {
    let old = "scn old\nbegin GameMode\nend\n";
    let folder = Folder::new("search", &[
        ("b.gek", "name b;\nfn () { int x; string x; }\n"),
        ("a/deep/a.GECK", "name a;\nfn () { int y; string y; }\n"),
        ("a/c.txt", "name c;\nfn () { int z; string z; }\n"),
        // The files that scripts are kept in are kept for more.
        ("old.gek", old),
        ("readme.txt", "Name: My Mod\n"),
        ("notes.md", "name d;\nfn () { int x; string x; }\n"),
    ]);

    // In the order of the names, whatever order the folder has them in.
    let ran = folder.check(MessageFormat::Short, &[]);
    assert_eq!(places(&ran.out), ["a/c.txt:2:23", "a/deep/a.GECK:2:23", "b.gek:2:23"]);
    assert_eq!(ran.err, "error: checked 3 scripts: 3 errors\n");

    // A file is a script because the command line says so.
    let ran = folder.check(MessageFormat::Short, &["old.gek", "notes.md"]);
    assert_eq!(ran.out.lines().next(), Some("old.gek:1:1: error: parsing error: expected 'name'"));
    assert_eq!(places(&ran.out).last(), Some(&"notes.md:2:23"));
    assert_eq!(ran.exit, Exit::Problems);

    // A file that a folder and a path name is one script.
    let ran = folder.check(MessageFormat::Short, &["b.gek", "", "a/../b.gek"]);
    assert_eq!(places(&ran.out), ["b.gek:2:23", "a/c.txt:2:23", "a/deep/a.GECK:2:23"]);

    // A folder without scripts is likely not the one that was meant.
    fs::create_dir(folder.0.join("empty")).unwrap();
    let ran = folder.check(MessageFormat::Short, &["empty"]);
    assert_eq!(
        (ran.out.as_str(), ran.err.as_str()),
        ("", "warning: no scripts found in `empty`\n")
    );
    assert_eq!(ran.exit, Exit::Clean);
}

#[test]
fn a_path_is_printed_as_it_is_given() {
    // A path that isn't absolute, which the tests of a folder have none of.
    // What a search finds in `.` has the `./` of no path.
    for path in ["test_data/errors", "./test_data/errors", "test_data/errors/names.gek"] {
        let args = CheckArgs { paths: vec![path.into()], message_format: MessageFormat::Short };
        let ran = Folder::new("relative", &[]).run(|output| check(&args, output));

        assert!(!ran.out.is_empty());
        for line in ran.out.lines() {
            assert!(line.starts_with("test_data/errors/"), "{line}");
        }
        assert_eq!(ran.exit, Exit::Problems);
    }
}

#[test]
fn the_scripts_of_a_check_are_one_workspace() {
    let folder = Folder::new("workspace", &[
        ("a.gek", "name a;\nfn () {\n  b = 1;\n}\n"),
        ("b.gek", "name b;\nfn () {}\n"),
    ]);

    // A name that nothing declares might be anything.
    let ran = folder.check(MessageFormat::Short, &["a.gek"]);
    assert_eq!((ran.out.as_str(), ran.exit), ("", Exit::Clean));
    // Unless another script has it.
    for paths in [&[][..], &["a.gek", "b.gek"], &["b.gek", "a.gek"]] {
        let ran = folder.check(MessageFormat::Short, paths);
        assert_eq!(places(&ran.out), ["a.gek:3:3"], "{paths:?}");
    }
}

#[test]
fn a_file_that_is_not_utf8_is_a_failure_if_it_is_a_script() {
    let folder = Folder::new("utf8", &[("a.gek", "name a;\nfn () {}\n")]);
    folder.write("readme.txt", b"Name: \xff\n");

    let ran = folder.check(MessageFormat::Short, &[]);
    assert_eq!(ran.err, "checked 1 script: no problems\n");
    assert_eq!(ran.exit, Exit::Clean);

    folder.write("b.gek", b"name \xff;\nfn () {}\n");
    let ran = folder.check(MessageFormat::Short, &[]);
    let failed = "error: failed to read `b.gek`: the file is not valid UTF-8\n";
    // The last line says so of a check that found nothing else.
    assert_eq!(ran.err, format!("{failed}error: checked 1 script: 1 not read\n"));
    assert_eq!(ran.exit, Exit::Failed);
    // A file that the command line names is a script.
    let ran = folder.check(MessageFormat::Short, &["readme.txt"]);
    let failed = failed.replace("b.gek", "readme.txt");
    assert_eq!(ran.err, format!("{failed}error: checked 0 scripts: 1 not read\n"));
    assert_eq!(ran.exit, Exit::Failed);
}

const UNFORMATTED: &str = "name a;\nfn(){\nint   x ;\n}";
const FORMATTED: &str = "name a;\nfn () {\n    int x;\n}\n";

#[test]
fn scripts_are_formatted_where_they_are() {
    let folder = Folder::new("fmt", &[
        ("a.gek", UNFORMATTED),
        ("sub/b.gek", FORMATTED),
        ("old.gek", "scn old\nbegin GameMode\nend\n"),
    ]);

    let ran = folder.fmt(false, Indent::Spaces(4), &[]);
    assert_eq!(
        (ran.out.as_str(), ran.err.as_str()),
        ("", "2 scripts: 1 formatted, 1 already formatted\n")
    );
    assert_eq!(ran.exit, Exit::Clean);
    assert_eq!(folder.read("a.gek"), FORMATTED);
    assert_eq!(folder.read("sub/b.gek"), FORMATTED);

    let ran = folder.fmt(false, Indent::Spaces(4), &[]);
    assert_eq!(ran.err, "2 scripts: 2 already formatted\n");

    // A block is indented with what the command line says.
    let ran = folder.fmt(false, Indent::Tab, &["a.gek"]);
    assert_eq!(ran.err, "1 script: 1 formatted\n");
    assert_eq!(folder.read("a.gek"), FORMATTED.replace("    ", "\t"));
    folder.fmt(false, Indent::Spaces(2), &["a.gek"]);
    assert_eq!(folder.read("a.gek"), FORMATTED.replace("    ", "  "));
}

#[test]
fn a_script_that_is_not_read_fails_the_format_of_the_others() {
    let folder = Folder::new("fmt-unread", &[("a.gek", UNFORMATTED), ("b.gek", FORMATTED)]);

    // Nothing is a summary of nothing but what failed.
    let ran = folder.fmt(false, Indent::Spaces(4), &["gone.gek"]);
    let (failed, summary) = ran.err.split_once('\n').unwrap();
    assert!(failed.starts_with("error: failed to read `gone.gek`: "), "{failed}");
    assert_eq!(summary, "error: 0 scripts: 1 not read\n");
    assert_eq!(ran.exit, Exit::Failed);

    for check in [true, false] {
        let ran = folder.fmt(check, Indent::Spaces(4), &["gone.gek", ""]);
        let done = if check { "would be formatted" } else { "formatted" };
        let summary = format!("error: 2 scripts: 1 {done}, 1 already formatted, 1 not read\n");
        assert_eq!(ran.err.split_once('\n').unwrap().1, summary);
        assert_eq!(ran.exit, Exit::Failed);
    }
    assert_eq!(folder.read("a.gek"), FORMATTED);
}

#[test]
fn a_check_of_the_format_writes_nothing_and_prints_a_diff() {
    let folder = Folder::new("fmt-check", &[("a.gek", UNFORMATTED), ("b.gek", FORMATTED)]);

    let ran = folder.fmt(true, Indent::Spaces(4), &[]);
    similar_asserts::assert_eq!(
        ran.out,
        "\
--- a.gek
+++ a.gek
@@ -1,4 +1,4 @@
 name a;
-fn(){
-int   x ;
-}
\\ No newline at end of file
+fn () {
+    int x;
+}
"
    );
    assert_eq!(ran.err, "error: 2 scripts: 1 would be formatted, 1 already formatted\n");
    assert_eq!(ran.exit, Exit::Problems);
    assert_eq!(folder.read("a.gek"), UNFORMATTED);

    let ran = folder.fmt(true, Indent::Spaces(4), &["b.gek"]);
    assert_eq!((ran.out.as_str(), ran.err.as_str()), ("", "1 script: 1 already formatted\n"));
    assert_eq!(ran.exit, Exit::Clean);
}

#[test]
fn a_script_with_syntax_errors_is_not_formatted() {
    let broken = "name a;\nfn(){\nint   x = ;\n}\n";
    let folder = Folder::new("fmt-errors", &[("a.gek", broken), ("b.gek", UNFORMATTED)]);

    for check in [true, false] {
        let ran = folder.fmt(check, Indent::Spaces(4), &[]);
        // Why it isn't is not in the diff, which is what was asked for.
        assert!(!ran.out.contains("a.gek"), "{}", ran.out);
        let errors = "\
error: parsing error: expected expression
 --> a.gek:3:10
  |
3 | int   x = ;
  |          ^

";
        let done = if check { "would be formatted" } else { "formatted" };
        let summary = format!("error: 2 scripts: 1 {done}, 1 with syntax errors\n");
        similar_asserts::assert_eq!(ran.err, format!("{errors}{summary}"));
        assert_eq!(ran.exit, Exit::Problems);
        assert_eq!(folder.read("a.gek"), broken);
    }
    assert_eq!(folder.read("b.gek"), FORMATTED);
}

#[test]
fn the_command_line_takes_what_the_commands_take() {
    crate::Args::command().debug_assert();

    let parse = |args: &[&str]| crate::Args::try_parse_from([&["nvse-lsp"][..], args].concat());
    // No command is the server.
    assert!(parse(&[]).is_ok_and(|x| x.command.is_none()));
    for args in [
        &["check"][..],
        &["check", "a.gek", "scripts", "--message-format", "json"],
        &["check", "--message-format=short"],
        &["fmt"],
        &["fmt", "--check", "--indent-width", "2", "a.gek"],
        &["fmt", "--tabs", "."],
    ] {
        assert!(parse(args).is_ok(), "{args:?}");
    }
    for args in [
        &["check", "--message-format", "xml"][..],
        &["fmt", "--tabs", "--indent-width", "2"],
        &["fmt", "--indent-width", "-1"],
        &["fmt", "--message-format", "json"],
    ] {
        assert!(parse(args).is_err(), "{args:?}");
    }
}
