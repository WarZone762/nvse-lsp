#![feature(const_ops, const_trait_impl, gen_blocks, get_mut_unchecked)]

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
#[cfg(test)]
mod test_support;
mod tree_builder;
mod validation;

use std::{
    fs, panic,
    path::PathBuf,
    process::ExitCode,
    sync::{
        Arc,
        atomic::{AtomicBool, Ordering},
    },
    thread,
};

use clap::{Parser, Subcommand};
use doc::Doc;
use features::*;
use tokio::runtime::Runtime;
use tower_lsp_server::{LspService, Server};

use crate::backend::Backend;

#[derive(Parser)]
struct Args {
    #[command(subcommand)]
    command: Option<Command>,
}

#[derive(Subcommand)]
enum Command {
    /// Generate AST for a file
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

fn main() -> ExitCode {
    let args = Args::parse();
    if let Some(Command::GenerateAst { file, output }) = args.command {
        let text = fs::read_to_string(&file).expect("failed to read input file");
        let out = tree_builder::generate_ast(&text);
        let out_file = output.unwrap_or_else(|| PathBuf::from(format!("{}.ast", file.display())));
        if let Some(parent) = out_file.parent() {
            fs::create_dir_all(parent).expect("failed to create parent directories");
        }

        fs::write(out_file, out).expect("failed to write to the output file");

        return ExitCode::SUCCESS;
    }

    // tower-lsp-server runs the handlers on the thread that drives it. The
    // main thread's stack is whatever the platform gives it, which on Windows
    // is 1 MiB.
    let server = thread::Builder::new()
        .name("server".into())
        .stack_size(STACK_SIZE)
        .spawn(serve)
        .expect("failed to start the server thread");
    match server.join() {
        Ok(code) => code,
        Err(err) => panic::resume_unwind(err),
    }
}

/// Serves the client until it tells the server to exit, or closes the
/// server's input. The protocol has the client ask the server to shut down
/// first, and the exit code says whether the server got to do so: an `exit`
/// that doesn't wait for the answer cancels the shutdown, which then counts
/// as never asked for.
fn serve() -> ExitCode {
    let runtime = Runtime::new().expect("failed to start the runtime");
    let shut_down = Arc::new(AtomicBool::new(false));

    runtime.block_on(async {
        let (service, socket) = LspService::new(|client| Backend::new(client, shut_down.clone()));
        Server::new(tokio::io::stdin(), tokio::io::stdout(), socket).serve(service).await;
    });
    // tokio reads the input on a thread of its own, which nothing can
    // interrupt. A runtime that is dropped waits for that thread, and so for
    // a client that tells the server to exit to also close the input.
    runtime.shutdown_background();

    if shut_down.load(Ordering::Relaxed) { ExitCode::SUCCESS } else { ExitCode::FAILURE }
}
