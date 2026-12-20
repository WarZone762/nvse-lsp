# NVSEScript LSP

A Language Server Protocol implementation for the new xNVSE scripting language.

# Features

- [x] Parsing diagnostics
- [x] Semantic tokens
- [x] Go to definition
- [x] References
- [x] Rename
- [x] Hover
- [x] Formatting
- [x] Checking and formatting from the command line

Everything else is WIP

# Command line

The server also checks and formats scripts without an editor. Without a
command, `nvse-lsp` is the server.

```sh
nvse-lsp check                 # every script under the current folder
nvse-lsp check scripts a.gek   # folders and files
nvse-lsp fmt                   # format in place
nvse-lsp fmt --check           # print a diff, and change nothing
```

A folder is searched for scripts in the new syntax: `.gek`, `.geck` and `.txt`
files that start with `name`. A file that is named is taken as a script
whatever it is. The scripts of one `check` are one workspace, as the folders
of an editor are.

## `check`

Diagnostics go to the output, and everything else to the error output.
`--message-format` chooses how they are printed:

- `human`, the default: the code, with colors on a terminal.

  ```
  error: Cannot convert from 12 to string
   --> scripts/a.gek:3:14
    |
  3 |   string s = 12;
    |              ^^
  ```

- `short`: a line for each, `scripts/a.gek:3:14: error: Cannot convert from 12 to string`.
- `json`: an object on a line for each, with `file`, `line`, `column`,
  `end_line`, `end_column`, `severity` (`error` or `warning`), `message` and
  `rests_on`. Lines and columns count from 1, a column counts characters, and
  the end is the first character after the diagnostic. `rests_on` is `script`,
  `bundled declaration` or `override declaration`: a bundled declaration can
  be wrong, so what rests on one is a warning.

## `fmt`

`--indent-width <N>` sets the spaces of an indent, 4 by default, and `--tabs`
indents with tabs. A script with syntax errors is not formatted, and its
errors are printed. `--check` prints what would change as a unified diff.

## Exit codes

| Code | `check`                 | `fmt`                                                    |
| ---- | ----------------------- | -------------------------------------------------------- |
| 0    | no script has an error  | every script is formatted                                |
| 1    | a script has an error   | a script has syntax errors, or `--check` found a change  |
| 2    | a script can't be read  | a script can't be read or written                        |
