//! `zelkova-lsp`, the Zelkova language server: it speaks the Language Server Protocol on
//! stdin and stdout, and shows what a check finds in an editor's Problems list.
//!
//! What it checks, when, and what it publishes is [`server`]'s account; how an error of the
//! compiler becomes a diagnostic of the protocol is [`diagnostics`]'s; how a byte offset
//! becomes a line and a character is [`position`]'s.
//!
//! It runs [`zelkova_compiler::check_package_with_tests`], which prints and writes nothing,
//! so stdout carries the protocol and nothing else, and no file is ever written. It
//! therefore knows what a check knows: the errors only a build raises, after the check has
//! passed — a specialisation that never ends, a facade with no companion — are
//! `zelkova compile`'s to report.

mod diagnostics;
mod position;
mod server;
mod uri;

use std::process::ExitCode;

use lsp_server::Connection;
use server::Ended;

fn main() -> ExitCode {
    let (connection, io_threads) = Connection::stdio();
    let ended = server::run(&connection);
    // The writer thread ends when the connection's sender does, and not before.
    drop(connection);

    match ended {
        Ended::Exited { after_shutdown } => {
            // Waits for the last message to be written. A failure is input that was not the
            // protocol, which is what ended the server.
            if let Err(error) = io_threads.join() {
                eprintln!("zelkova-lsp: {error}");
                return ExitCode::FAILURE;
            }
            if after_shutdown {
                ExitCode::SUCCESS
            } else {
                ExitCode::FAILURE
            }
        }
        // The reader thread may still be waiting for a message, so nothing is joined.
        Ended::OutputClosed => ExitCode::FAILURE,
    }
}
