#![feature(const_ops, const_trait_impl, debug_closure_helpers, gen_blocks, get_mut_unchecked)]

mod ast;
mod backend;
mod db;
mod doc;
mod features;
mod game_data;
mod hir;
mod lexer;
mod parser;
mod syntax_node;
mod tree_builder;

use std::{fs, panic, path::PathBuf, thread};

use clap::{Parser, Subcommand};
use doc::Doc;
use features::*;
use tower_lsp::{LspService, Server};

use crate::backend::Backend;

#[derive(Parser)]
struct Args {
    #[command(subcommand)]
    command: Option<Command>,
}

#[derive(Subcommand)]
enum Command {
    /// Genarate AST for a file
    GenerateAst {
        /// Input file path
        file: PathBuf,
        /// Output file path
        #[arg(short, long)]
        output: Option<PathBuf>,
    },
}

/// The stack of the thread the server runs on. Every pass over a script
/// recurses once per level of its syntax tree, which is at most
/// [`parser::Parser::MAX_DEPTH`] levels deep. A debug build needs about 2 MiB
/// for the deepest tree, and a release build under 1 MiB.
pub const STACK_SIZE: usize = 8 * 1024 * 1024;

fn main() {
    let args = Args::parse();
    if let Some(Command::GenerateAst { file, output }) = args.command {
        let text = fs::read_to_string(&file).expect("failed to read input file");
        let out = tree_builder::generate_ast(&text);
        let out_file = output.unwrap_or_else(|| PathBuf::from(format!("{}.ast", file.display())));
        if let Some(parent) = out_file.parent() {
            fs::create_dir_all(parent).expect("failed to create parent directories");
        }

        fs::write(out_file, out).expect("failed to write to the output file");

        return;
    }

    // tower-lsp runs the handlers on the thread that drives the server. The
    // main thread's stack is whatever the platform gives it, which on Windows
    // is 1 MiB.
    let server = thread::Builder::new()
        .name("server".into())
        .stack_size(STACK_SIZE)
        .spawn(serve)
        .expect("failed to start the server thread");
    if let Err(err) = server.join() {
        panic::resume_unwind(err);
    }
}

#[tokio::main]
async fn serve() {
    let stdin = tokio::io::stdin();
    let stdout = tokio::io::stdout();

    let (service, socket) = LspService::new(Backend::new);
    Server::new(stdin, stdout, socket).serve(service).await;
}
