SRCS := $(shell find src -name '*.rs')
TARGET_DEBUG = target/debug/nvse-lsp
TARGET_RELEASE = target/release/nvse-lsp
GRAMMAR = nvse-lsp.nvim/tree-sitter-nvsescript
PARSER = nvse-lsp.nvim/parser/nvsescript.so

.PHONY: parser generate-parser

run: run-debug

run-debug: ${TARGET_DEBUG} ${PARSER}
	nvim +'set rtp+=./nvse-lsp.nvim | lua require("nvse-lsp").setup({cmd = {"./${TARGET_DEBUG}"}})' .

run-release: ${TARGET_RELEASE} ${PARSER}
	nvim +'set rtp+=./nvse-lsp.nvim | lua require("nvse-lsp").setup({cmd = {"./${TARGET_RELEASE}"}})' .

${TARGET_DEBUG}: ${SRCS}
	cargo build

${TARGET_RELEASE}: ${SRCS}
	cargo build --release

generate-ast: ${TARGET_RELEASE}
	scripts/generate-ast.sh

# The parser Neovim colors the code of a hover with. It takes a C compiler and
# nothing else: `parser.c` is checked in, and no rule here makes it from
# `grammar.js`, so that an install never needs the `tree-sitter` CLI.
parser: ${PARSER}

${PARSER}: ${GRAMMAR}/src/parser.c
	mkdir -p ${@D}
	${CC} -shared -fPIC -Os -I ${GRAMMAR}/src -o $@ $<

# To run after a change of `grammar.js`. ABI 15 is the newest that Neovim 0.11
# loads, which is the oldest Neovim that the plugin runs on. It takes a
# `tree-sitter` CLI of 0.27 or newer: an older one wants a `tree-sitter.json`
# for that ABI, and writes ABI 14 without it.
generate-parser:
	cd ${GRAMMAR} && tree-sitter generate --abi 15
