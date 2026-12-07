#!/usr/bin/env sh
set -eu

BIN=./target/release/nvse-lsp
CASES=test_data/new_compiler/cases
ASTS=test_data/new_compiler/ast

find "$CASES" -type f -name '*.gek' | while IFS= read -r file; do
    echo "Generating AST for $file"
    case=${file#"$CASES"/}
    "$BIN" generate-ast "$file" -o "$ASTS/${case%.gek}.ast"
done
