//! Which files are scripts, for the server that a folder is opened in and for
//! the command line that is pointed at one.

use std::{
    fs,
    path::{Path, PathBuf},
};

use itertools::Itertools;
use tower_lsp_server::gen_lsp_types::{TextDocumentItem, Uri};
use walkdir::WalkDir;

/// The language that a document of a script is in, as the server names it
/// for a document that it makes itself.
pub const LANGUAGE_ID: &str = "NVSEScript";

/// The extensions of the files that scripts are kept in.
const SCRIPT_EXTENSIONS: [&str; 3] = ["gek", "geck", "txt"];

/// The files under the folders that scripts are kept in: each one once, and
/// those of a folder in the order of their names.
pub fn script_files(folders: &[PathBuf]) -> Vec<PathBuf> {
    // A folder can be inside another one, and its files are in both.
    folders
        .iter()
        .flat_map(|x| WalkDir::new(x).sort_by_file_name())
        .filter_map(|x| x.ok())
        .filter(|x| x.path().is_file() && has_extension(x.path(), &SCRIPT_EXTENSIONS))
        .map(|x| x.into_path())
        .unique()
        .collect()
}

/// The document that a file of a script is to the server until a client
/// opens it. The path is absolute, which is what it takes to have a URI.
pub fn text_document(path: &Path, text: String) -> TextDocumentItem {
    TextDocumentItem {
        uri: Uri::from_file_path(path).expect("a path that isn't absolute has no URI"),
        language_id: LANGUAGE_ID.into(),
        version: 0,
        text,
    }
}

/// The text of a file that is a script of the folders: one that
/// [`script_files`] finds in them and that [`is_script`]. Any other file has
/// none, and so has one that can't be read.
pub fn script_text(folders: &[PathBuf], path: &Path) -> Option<String> {
    let is_found = folders.iter().any(|x| path.starts_with(x))
        && path.is_file()
        && has_extension(path, &SCRIPT_EXTENSIONS);
    if !is_found {
        return None;
    }

    let text = fs::read_to_string(path).ok()?;
    is_script(path, &text).then_some(text)
}

/// Whether a file is one that is kept for more than scripts, so that only
/// its text says whether it has one.
pub fn is_text_file(path: &Path) -> bool {
    has_extension(path, &["txt"])
}

/// Whether a file that a client opens has a script. A client opens what it
/// takes for a script, and a script that is still being typed has no `name`
/// yet, so every file has one but a `.txt` file: a client may open all of
/// those, and such a file has a script when [`is_script`].
pub fn is_open_script(path: &Path, text: &str) -> bool {
    !is_text_file(path) || is_script(path, text)
}

fn has_extension(path: &Path, extensions: &[&str]) -> bool {
    let extension = path.extension().and_then(|x| x.to_str());
    extension.is_some_and(|x| extensions.iter().any(|y| x.eq_ignore_ascii_case(y)))
}

/// Whether a file that scripts are kept in has a script in the new syntax.
/// xNVSE gives a script to the new compiler when its text starts with `name`,
/// in any case and with nothing before it, which no script in the old syntax
/// does. A `.txt` file can be anything, like a readme that starts with
/// `Name: My Mod`, so it also has to go on as a script does: with a word and
/// a `;`.
pub fn is_script(path: &Path, text: &str) -> bool {
    let Some((name, after_name)) = text.split_at_checked(4) else { return false };
    if !name.eq_ignore_ascii_case("name") {
        return false;
    }
    if !is_text_file(path) {
        return true;
    }

    let word = after_name.trim_start();
    let after_word = word.trim_start_matches(|x: char| x.is_alphanumeric() || x == '_');
    word.len() < after_name.len()
        && after_word.len() < word.len()
        && after_word.trim_start().starts_with(';')
}

#[cfg(test)]
mod tests {
    use std::path::Path;

    use super::{SCRIPT_EXTENSIONS, is_open_script, is_script, script_text};
    use crate::test_support::{Fixture, Folder, fixtures};

    #[test]
    fn a_script_starts_with_name() {
        for text in ["name a;\nfn () {}", "Name a;", "NAME a", "name"] {
            assert!(is_script(Path::new("a.gek"), text), "{text:?}");
            assert!(is_script(Path::new("a.GECK"), text), "{text:?}");
        }

        // The game gives every one of these to the old compiler.
        let old = "scn a\nbegin GameMode\nend";
        for text in ["", "nam", old, "ScriptName a", "// A header.\nname a;", "\nname a;"] {
            assert!(!is_script(Path::new("a.gek"), text), "{text:?}");
            assert!(!is_script(Path::new("a.txt"), text), "{text:?}");
        }
        assert!(!is_script(Path::new("a.gek"), "\u{feff}name a;"));
    }

    #[test]
    fn a_script_in_the_old_syntax_is_no_script() {
        // Whatever the file is that it is kept in.
        for Fixture { name, text } in fixtures("txt") {
            for extension in SCRIPT_EXTENSIONS {
                let path = Path::new(&name).with_extension(extension);
                assert!(!is_script(&path, &text), "{}", path.display());
            }
        }
    }

    #[test]
    fn a_text_file_goes_on_as_a_script_does() {
        // A block type is as good a name as any to the game.
        for text in ["name a;\nfn () {}", "Name a ;", "name\na;", "name OnSell;", "name счёт_2;"]
        {
            assert!(is_script(Path::new("a.txt"), text), "{text:?}");
            assert!(is_script(Path::new("a.TXT"), text), "{text:?}");
        }

        let readmes = ["Name: My Mod", "name of the game: notes", "Names\n", "name—a;"];
        for text in readmes.into_iter().chain(["names a;", "name a", "name;", "name ;", "name"]) {
            assert!(!is_script(Path::new("a.txt"), text), "{text:?}");
        }
    }

    #[test]
    fn a_file_that_a_client_opens_is_a_script_unless_it_is_other_text() {
        // A script that is still being typed, and one in the old syntax.
        for text in ["", "nam", "name a;", "scn a\nbegin GameMode\nend", "Name: My Mod"] {
            for file in ["a.gek", "a.GECK", "a", "a.esp"] {
                assert!(is_open_script(Path::new(file), text), "{file}: {text:?}");
            }
        }

        for file in ["a.txt", "a.TXT"] {
            assert!(is_open_script(Path::new(file), "name a;\nfn () {}"));
            for text in ["", "nam", "name a", "Name: My Mod", "\nname a;"] {
                assert!(!is_open_script(Path::new(file), text), "{file}: {text:?}");
            }
        }
    }

    #[test]
    fn the_text_of_a_script_is_of_a_file_that_a_search_finds() {
        let script = "name a;\nfn () {}";
        let folder = Folder::new("script-text", &[
            ("ws/a.gek", script),
            ("ws/sub/b.txt", script),
            ("ws/old.gek", "scn a\nbegin GameMode\nend"),
            ("ws/notes.txt", "Name: My Mod"),
            ("ws/a.esp", script),
            ("ws/folder.gek/c.txt", script),
            ("other/a.gek", script),
        ]);
        folder.write("ws/bytes.gek", b"name a;\n\xff");
        let folders = [folder.0.join("ws")];
        let text = |file: &str| script_text(&folders, &folder.0.join(file));

        for file in ["ws/a.gek", "ws/sub/b.txt", "ws/folder.gek/c.txt"] {
            assert_eq!(text(file).as_deref(), Some(script), "{file}");
        }
        // What is no script, what no script is kept in, what is not there
        // and what is not text.
        for file in ["ws/old.gek", "ws/notes.txt", "ws/a.esp", "ws/gone.gek", "ws/bytes.gek"] {
            assert_eq!(text(file), None, "{file}");
        }
        // A folder is no file, and a file of another folder is not found.
        assert_eq!(text("ws/folder.gek"), None);
        assert_eq!(text("other/a.gek"), None);
        assert_eq!(script_text(&[], &folder.0.join("ws/a.gek")), None);
    }
}
