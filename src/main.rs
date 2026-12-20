#![feature(const_ops, const_trait_impl, gen_blocks, get_mut_unchecked)]

mod ast;
mod backend;
mod cli;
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
mod workspace;

use std::{
    fs, panic,
    path::{Path, PathBuf},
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

/// A language server for the scripts of the new xNVSE compiler. It serves a
/// client on its input and output, unless it is given a command
#[derive(Parser)]
struct Args {
    #[command(subcommand)]
    command: Option<Command>,
}

#[derive(Subcommand)]
enum Command {
    /// Check scripts, and print what is wrong with them
    ///
    /// The scripts are checked as one workspace, as the server checks the
    /// folders of a client: what a script says of a name is known to the
    /// others. A folder is searched for the files of scripts in the new
    /// syntax, and a file is checked whatever it is.
    ///
    /// Diagnostics go to the output, and all else to the error output. The
    /// exit code is 0 if no script has an error, 1 if one has, and 2 if a
    /// script could not be read.
    Check(cli::CheckArgs),
    /// Format scripts
    ///
    /// A folder is searched for the files of scripts in the new syntax, and
    /// a file is formatted whatever it is. A script that has syntax errors
    /// stays as it is.
    ///
    /// The exit code is 0 if every script is formatted, 1 if one has syntax
    /// errors or `--check` found one that isn't, and 2 if a script could not
    /// be read or written.
    Fmt(cli::FmtArgs),
    /// Generate AST for a file
    GenerateAst {
        /// Input file path
        file: PathBuf,
        /// Output file path
        #[arg(short, long)]
        output: Option<PathBuf>,
    },
}

/// The stack of the thread that everything runs on. Every pass over a script
/// recurses once per level of its syntax tree, which is at most
/// [`parser::Parser::MAX_DEPTH`] levels deep. A debug build needs about 2 MiB
/// for the deepest tree, and a release build under 1 MiB.
pub const STACK_SIZE: usize = 8 * 1024 * 1024;

fn main() -> ExitCode {
    let args = Args::parse();
    let run = move || match args.command {
        None => serve(),
        Some(Command::Check(args)) => cli::run(|output| cli::check(&args, output)),
        Some(Command::Fmt(args)) => cli::run(|output| cli::fmt(&args, output)),
        Some(Command::GenerateAst { file, output }) => generate_ast(&file, output),
    };

    // tower-lsp-server runs the handlers on the thread that drives it, and a
    // command reads its scripts on the thread that it runs on. The main
    // thread's stack is whatever the platform gives it, which on Windows is
    // 1 MiB.
    let thread = thread::Builder::new()
        .name("main".into())
        .stack_size(STACK_SIZE)
        .spawn(run)
        .expect("failed to start the thread to run on");
    match thread.join() {
        Ok(code) => code,
        Err(err) => panic::resume_unwind(err),
    }
}

fn generate_ast(file: &Path, output: Option<PathBuf>) -> ExitCode {
    let text = fs::read_to_string(file).expect("failed to read input file");
    let out = tree_builder::generate_ast(&text);
    let out_file = output.unwrap_or_else(|| PathBuf::from(format!("{}.ast", file.display())));
    if let Some(parent) = out_file.parent() {
        fs::create_dir_all(parent).expect("failed to create parent directories");
    }

    fs::write(out_file, out).expect("failed to write to the output file");

    ExitCode::SUCCESS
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
