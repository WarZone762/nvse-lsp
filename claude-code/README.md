# nvse-lsp for Claude Code

A [Claude Code](https://claude.com/claude-code) plugin that gives Claude the
language server when it works on scripts in the new xNVSE script syntax:

- the diagnostics of a `.gek` or `.geck` file after each edit
- go to definition, references and hover, through the LSP tool of Claude Code
- for a script in a `.txt` file, a skill that has Claude run `nvse-lsp check`

## Install

Need to have `nvse-lsp` in `PATH`. Download from
[releases](https://github.com/WarZone762/nvse-lsp/releases), move the
executable into a directory that is on the `PATH`.

Can also install with cargo from this repo:
```sh
cargo install --path .
```

Then add the plugin in Claude Code:

```
/plugin marketplace add WarZone762/nvse-lsp
/plugin install nvse-lsp@nvse-lsp
```

The server starts when Claude first works on a `.gek` or `.geck` file.

## Scripts in `.txt` files

Claude Code chooses a language server by the extension of a file. To avoid
attaching to every `.txt` file, the plugin has a skill, `nvse-lsp:txt-scripts`,
which tells Claude to run `nvse-lsp check` on a `.txt` file that starts with
`name <identifier>;` after it edits one. That takes a `nvse-lsp` with the
`check` command.

## When it does not work

- `/plugin` has an **Errors** tab. `Executable not found in $PATH: "nvse-lsp"`
  there means that Claude Code does not find the binary.
- `claude --debug` logs why a language server failed to start.

## Development

Load the plugin from a checkout, without installing it:

```sh
claude --plugin-dir ./claude-code
```

`claude plugin validate ./claude-code` checks the plugin, and
`claude plugin validate .` checks the marketplace at the root of the repository.
