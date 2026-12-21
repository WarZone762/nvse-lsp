---
name: txt-scripts
description: "Check an xNVSE script that is kept in a `.txt` file with `nvse-lsp check`. Use whenever you create or edit a `.txt` file that starts with `name <identifier>;`, which is a Fallout: New Vegas script in the new xNVSE syntax. The language server attaches to `.gek` and `.geck` files only, so a `.txt` script gets no diagnostics unless you run `nvse-lsp check --message-format short <file>` after the edit."
---

# xNVSE scripts in `.txt` files

Scripts in the new xNVSE syntax are kept in `.gek`, `.geck` and `.txt` files.
The language server of this plugin attaches to `.gek` and `.geck`, where
diagnostics arrive after each edit and the LSP tool works. It does not attach to
`.txt`, because most `.txt` files are not scripts. For a `.txt` script, get the
same diagnostics from the command line.

## Which `.txt` files

A `.txt` file is a script when its text starts with `name`, an identifier and a
`;`, with nothing before `name`:

```
name MyScript;
```

Leave any other `.txt` file alone: `nvse-lsp check <file>` takes whatever file
it is given as a script.

## After an edit

Run the check on the file, after the edit or the last of a run of edits:

```sh
nvse-lsp check --message-format short path/to/script.txt
```

Each diagnostic is one line, `path:line:column: severity: message`, with lines
and columns counted from 1. The last line, on the error output, is a summary.
The exit code is 0 when no script has an error, 1 when one has, and 2 when a
file could not be read.

When the script uses other scripts of the mod, check their folder instead, and
read the lines of your file:

```sh
nvse-lsp check --message-format short path/to/scripts
```

The scripts of one run are one workspace, so what one of them declares is known
to the others. A folder is searched for `.gek` and `.geck` files that start with
`name`, and for `.txt` files that are scripts.

## Reading the result

- Fix the errors that your edit made. A diagnostic that was there before it is
  not yours to fix unless you were asked to.
- A warning is one of two things: code that compiles and does something else
  than it reads as, or a fault that rests on a declaration that is bundled with
  the server, which can be wrong. Read it, and say so when you leave one in
  place.
- The check reports what it can prove and nothing else. It is silent about a
  command, form or variable that it does not know, since a plugin of the user
  may declare it. A clean run does not show that every name exists.

## When `nvse-lsp` is missing

If the command is not found, or does not know `check`, say so and go on without
the check. The plugin does not come with the binary: its README says how to
install it.
