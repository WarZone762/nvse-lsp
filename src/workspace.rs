//! Which files are scripts, for the server that a folder is opened in and for
//! the command line that is pointed at one.

use std::path::{Path, PathBuf};

use itertools::Itertools;
use tower_lsp_server::gen_lsp_types::{TextDocumentItem, Uri};
use walkdir::WalkDir;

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
        language_id: "NVSEScript".into(),
        version: 0,
        text,
    }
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
    if !has_extension(path, &["txt"]) {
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

    use super::{SCRIPT_EXTENSIONS, is_script};
    use crate::test_support::{Fixture, fixtures};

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
}
