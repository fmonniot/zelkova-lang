//! The protocol: what the server is told, when it checks, and what it publishes.
//!
//! The server is one loop. A message that could change what a check finds — a document
//! opened, changed, saved or closed, or a file changed on disk — asks for a check. The check
//! runs once no other message has come for [`SETTLE`], so of several changes waiting only
//! the newest is checked. The loop reads nothing while a check runs, so a client that asks the
//! server to end, or is gone, in the middle of one is noticed when the check is done.
//!
//! # What is checked
//!
//! Every package a document has been opened in, each whole and with its tests, every time.
//! [`owner`] says which package a document is in. A package stays checked once its documents
//! are closed, so that what the editor lists goes on matching the files, until its
//! `zelkova.toml` is gone.
//!
//! An open document is read from the editor, and every other file from disk
//! ([`Overlay`]). A manifest is always read from disk.
//!
//! # What is published
//!
//! After each check, for every open document in a package and every file with something to
//! say, everything the checks of every package found in it, each finding once: a file of a
//! dependency can be read by several. A file that had something published and has nothing
//! now, open or not, is sent an empty list, which is how the protocol clears one.
//!
//! # Staying up
//!
//! A check runs on a thread of its own ([`isolated`]): a panic in it is logged and leaves the
//! package's diagnostics as they were, and the thread's stack is large, because the
//! compiler's recursion is as deep as the source is nested and running out would end the
//! process.

use std::collections::{BTreeMap, BTreeSet};
use std::path::{Path, PathBuf};
use std::time::Duration;

use lsp_server::{Connection, ErrorCode, Message, Notification, Request, RequestId, Response};
use lsp_types::notification::{
    DidChangeTextDocument, DidChangeWatchedFiles, DidCloseTextDocument, DidOpenTextDocument,
    DidSaveTextDocument, Exit, LogMessage, Notification as _, PublishDiagnostics,
};
use lsp_types::request::{Initialize, RegisterCapability, Request as _, Shutdown};
use lsp_types::{
    DidChangeTextDocumentParams, DidChangeWatchedFilesRegistrationOptions,
    DidCloseTextDocumentParams, DidOpenTextDocumentParams, FileSystemWatcher, GlobPattern,
    InitializeResult, LogMessageParams, MessageType, PositionEncodingKind,
    PublishDiagnosticsParams, Registration, RegistrationParams, ServerCapabilities, ServerInfo,
    TextDocumentSyncCapability, TextDocumentSyncKind, TextDocumentSyncOptions, Url,
};
use zelkova_compiler::manifest::MANIFEST_FILE_NAME;
use zelkova_compiler::source::overlay::normalise;
use zelkova_compiler::source::{Overlay, SourceRoot};

use crate::diagnostics::{self, ByFile, OpenUris};
use crate::position::Encoding;

/// How long no message has to come for before a check starts.
const SETTLE: Duration = Duration::from_millis(20);

/// The stack of the thread a check runs on. It is reserved and not used until needed.
const CHECK_STACK: usize = 512 * 1024 * 1024;

/// Why the server stopped.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Ended {
    /// The client sent `exit`, or its end of the input closed.
    Exited { after_shutdown: bool },
    /// Nothing can be written to the client any more.
    OutputClosed,
}

/// What is left of a loop once the client cannot be written to.
struct Gone;

/// Serve the client at the other end of `connection` until it asks the server to exit, or is
/// gone.
pub(crate) fn run(connection: &Connection) -> Ended {
    let mut server = Server {
        connection,
        encoding: Encoding::Utf16,
        initialized: false,
        can_watch: false,
        shut_down: false,
        documents: BTreeMap::new(),
        packages: BTreeMap::new(),
        published: BTreeSet::new(),
    };
    match server.serve() {
        Ok(()) => Ended::Exited {
            after_shutdown: server.shut_down,
        },
        Err(Gone) => Ended::OutputClosed,
    }
}

/// A document the editor holds open.
struct Document {
    path: PathBuf,
    version: i32,
    text: String,
}

struct Server<'a> {
    connection: &'a Connection,
    encoding: Encoding,
    /// Whether the client has been answered `initialize`.
    initialized: bool,
    /// Whether the client can be asked to watch files.
    can_watch: bool,
    shut_down: bool,
    documents: BTreeMap<Url, Document>,
    /// What the last check of each package found, by the package's directory.
    packages: BTreeMap<PathBuf, ByFile>,
    /// Every URI whose last published list was not empty.
    published: BTreeSet<Url>,
}

/// What a message leaves to do.
enum After {
    Nothing,
    Check,
    Exit,
}

impl Server<'_> {
    fn serve(&mut self) -> Result<(), Gone> {
        while let Ok(message) = self.connection.receiver.recv() {
            let mut check = false;
            let mut next = Some(message);
            while let Some(message) = next {
                match self.handle(message)? {
                    After::Exit => return Ok(()),
                    After::Check => check = true,
                    After::Nothing => {}
                }
                next = if check {
                    self.connection.receiver.recv_timeout(SETTLE).ok()
                } else {
                    None
                };
            }
            if check && !self.shut_down {
                self.check()?;
            }
        }
        Ok(())
    }

    fn handle(&mut self, message: Message) -> Result<After, Gone> {
        match message {
            Message::Request(request) => {
                let response = self.answer(request);
                self.send(response.into())?;
                Ok(After::Nothing)
            }
            Message::Notification(notification) => self.notified(notification),
            // Only ever the answer to `watch_files`, which asks for nothing back.
            Message::Response(_) => Ok(After::Nothing),
        }
    }

    fn answer(&mut self, request: Request) -> Response {
        let error = |code: ErrorCode, message: String| {
            Response::new_err(request.id.clone(), code as i32, message)
        };
        match request.method.as_str() {
            _ if self.shut_down => error(
                ErrorCode::InvalidRequest,
                "the server has been shut down".to_string(),
            ),
            Initialize::METHOD if !self.initialized => {
                self.initialized = true;
                // Read alone and leniently: a client whose parameters hold something
                // unexpected elsewhere is still one to serve.
                let client = &request.params["capabilities"];
                let watching = &client["workspace"]["didChangeWatchedFiles"];
                self.can_watch = watching["dynamicRegistration"] == true;
                let offered: Vec<PositionEncodingKind> =
                    serde_json::from_value(client["general"]["positionEncodings"].clone())
                        .unwrap_or_default();
                self.encoding = Encoding::negotiate(&offered);
                Response::new_ok(request.id, initialize_result(self.encoding))
            }
            Initialize::METHOD => error(
                ErrorCode::InvalidRequest,
                "the server is already initialized".to_string(),
            ),
            _ if !self.initialized => error(
                ErrorCode::ServerNotInitialized,
                "the server is not initialized".to_string(),
            ),
            Shutdown::METHOD => {
                self.shut_down = true;
                Response::new_ok(request.id, ())
            }
            method => error(
                ErrorCode::MethodNotFound,
                format!("`{method}` is not supported"),
            ),
        }
    }

    fn notified(&mut self, notification: Notification) -> Result<After, Gone> {
        let Notification { method, params } = notification;
        if method == Exit::METHOD {
            return Ok(After::Exit);
        }
        if !self.initialized {
            return Ok(After::Nothing);
        }
        match method.as_str() {
            "initialized" => {
                self.watch_files()?;
                Ok(After::Nothing)
            }
            DidOpenTextDocument::METHOD => {
                let Some(DidOpenTextDocumentParams { text_document }) = self.read(params)? else {
                    return Ok(After::Nothing);
                };
                let uri = text_document.uri;
                let Some(path) = file_path(&uri) else {
                    return Ok(After::Nothing);
                };
                if owner(&path).is_none() {
                    let message = format!(
                        "{} is not checked: it is not a `.zel` file under the `src/` or `tests/` \
                         of a package",
                        path.display()
                    );
                    self.log(MessageType::INFO, message)?;
                }
                let document = Document {
                    path,
                    version: text_document.version,
                    text: text_document.text,
                };
                self.documents.insert(uri, document);
                Ok(After::Check)
            }
            DidChangeTextDocument::METHOD => {
                let Some(DidChangeTextDocumentParams {
                    text_document,
                    content_changes,
                }) = self.read(params)?
                else {
                    return Ok(After::Nothing);
                };
                let Some(document) = self.documents.get_mut(&text_document.uri) else {
                    return Ok(After::Nothing);
                };
                // The server asks for whole documents, so the last change is the document.
                let Some(change) = content_changes.into_iter().next_back() else {
                    return Ok(After::Nothing);
                };
                document.version = text_document.version;
                document.text = change.text;
                Ok(After::Check)
            }
            DidCloseTextDocument::METHOD => {
                let Some(DidCloseTextDocumentParams { text_document }) = self.read(params)? else {
                    return Ok(After::Nothing);
                };
                self.documents.remove(&text_document.uri);
                Ok(After::Check)
            }
            // Neither says anything a check does not read from disk for itself.
            DidSaveTextDocument::METHOD | DidChangeWatchedFiles::METHOD => Ok(After::Check),
            // One the server does not know. The protocol lets it be ignored.
            _ => Ok(After::Nothing),
        }
    }

    /// A notification's parameters, or `None`, with a line in the client's log, when they are
    /// not what the protocol says.
    fn read<P: serde::de::DeserializeOwned>(
        &self,
        params: serde_json::Value,
    ) -> Result<Option<P>, Gone> {
        match serde_json::from_value(params) {
            Ok(params) => Ok(Some(params)),
            Err(error) => {
                self.log(
                    MessageType::WARNING,
                    format!("ignored a notification that could not be read: {error}"),
                )?;
                Ok(None)
            }
        }
    }

    /// Ask the client to say when a source or a manifest changes on disk, if it can.
    fn watch_files(&self) -> Result<(), Gone> {
        if !self.can_watch {
            return Ok(());
        }
        let watchers = ["**/*.zel", "**/zelkova.toml"]
            .into_iter()
            .map(|glob| FileSystemWatcher {
                glob_pattern: GlobPattern::String(glob.to_string()),
                kind: None,
            })
            .collect();
        let params = RegistrationParams {
            registrations: vec![Registration {
                id: "watch-sources".to_string(),
                method: DidChangeWatchedFiles::METHOD.to_string(),
                register_options: serde_json::to_value(DidChangeWatchedFilesRegistrationOptions {
                    watchers,
                })
                .ok(),
            }],
        };
        self.send(
            Request {
                id: RequestId::from("watch-sources".to_string()),
                method: RegisterCapability::METHOD.to_string(),
                params: serde_json::to_value(params).unwrap_or_default(),
            }
            .into(),
        )
    }

    /// Check every package there is a reason to, and publish what the checks find.
    fn check(&mut self) -> Result<(), Gone> {
        let mut overlay = Overlay::new();
        let mut open = OpenUris::default();
        let mut opened_in = BTreeSet::new();
        for (uri, document) in &self.documents {
            overlay.insert(&document.path, document.text.clone());
            open.insert(normalise(&document.path), uri.clone());
            opened_in.extend(owner(&document.path));
        }

        for package in opened_in {
            self.packages.entry(package).or_default();
        }
        self.packages
            .retain(|package, _| package.join(MANIFEST_FILE_NAME).is_file());

        let mut crashed = Vec::new();
        for (package, found) in &mut self.packages {
            match isolated(|| diagnostics::check(package, &overlay, self.encoding, &open)) {
                Some(now) => *found = now,
                None => crashed.push(package.clone()),
            }
        }
        for package in crashed {
            self.log(
                MessageType::ERROR,
                format!(
                    "the check of {} crashed, so its diagnostics are out of date",
                    package.display()
                ),
            )?;
        }

        self.publish(&open)
    }

    /// Send every list [`check`](Self::check) says to.
    fn publish(&mut self, open: &OpenUris) -> Result<(), Gone> {
        let mut by_uri: BTreeMap<Url, Vec<lsp_types::Diagnostic>> = BTreeMap::new();
        for (uri, document) in &self.documents {
            if owner(&document.path).is_some() {
                by_uri.insert(uri.clone(), Vec::new());
            }
        }
        for (path, found) in self.packages.values().flatten() {
            for uri in open.of(path) {
                let list = by_uri.entry(uri).or_default();
                for diagnostic in found {
                    if !list.contains(diagnostic) {
                        list.push(diagnostic.clone());
                    }
                }
            }
        }
        for uri in std::mem::take(&mut self.published) {
            by_uri.entry(uri).or_default();
        }

        for (uri, diagnostics) in by_uri {
            if !diagnostics.is_empty() {
                self.published.insert(uri.clone());
            }
            let params = PublishDiagnosticsParams {
                version: self.documents.get(&uri).map(|document| document.version),
                uri,
                diagnostics,
            };
            self.notify::<PublishDiagnostics>(params)?;
        }
        Ok(())
    }

    /// Write a line in the client's log.
    fn log(&self, typ: MessageType, message: String) -> Result<(), Gone> {
        self.notify::<LogMessage>(LogMessageParams { typ, message })
    }

    fn notify<N: lsp_types::notification::Notification>(
        &self,
        params: N::Params,
    ) -> Result<(), Gone> {
        self.send(
            Notification {
                method: N::METHOD.to_string(),
                params: serde_json::to_value(params).unwrap_or_default(),
            }
            .into(),
        )
    }

    fn send(&self, message: Message) -> Result<(), Gone> {
        self.connection.sender.send(message).map_err(|_| Gone)
    }
}

fn initialize_result(encoding: Encoding) -> InitializeResult {
    InitializeResult {
        capabilities: ServerCapabilities {
            position_encoding: Some(encoding.kind()),
            text_document_sync: Some(TextDocumentSyncCapability::Options(
                TextDocumentSyncOptions {
                    open_close: Some(true),
                    change: Some(TextDocumentSyncKind::FULL),
                    save: Some(true.into()),
                    ..TextDocumentSyncOptions::default()
                },
            )),
            ..ServerCapabilities::default()
        },
        server_info: Some(ServerInfo {
            name: "zelkova-lsp".to_string(),
            version: Some(env!("CARGO_PKG_VERSION").to_string()),
        }),
    }
}

/// The path of the file `uri` names, or `None` when it names no file: a buffer that was never
/// saved, or another scheme's view of a file, such as an old revision of it.
fn file_path(uri: &Url) -> Option<PathBuf> {
    if uri.scheme() != "file" {
        return None;
    }
    uri.to_file_path().ok()
}

/// The directory of the package the file at `path` is a module of: the nearest one above it
/// that holds a `zelkova.toml` and has the file under its `src/` or `tests/`.
///
/// `path` need not exist. It is looked up as it is written and then as [`normalise`] spells
/// it, so a file reached through a symbolic link is found either way. `None` for a path that
/// does not end in `.zel`, which no package loads.
fn owner(path: &Path) -> Option<PathBuf> {
    if path.extension().is_none_or(|extension| extension != "zel") {
        return None;
    }
    let holds = |package: &&Path, path: &Path| {
        package.join(MANIFEST_FILE_NAME).is_file()
            && [SourceRoot::Src, SourceRoot::Tests]
                .iter()
                .any(|root| path.starts_with(package.join(root.directory())))
    };
    [path.to_path_buf(), normalise(path)]
        .iter()
        .find_map(|path| path.ancestors().find(|package| holds(package, path)))
        .map(normalise)
}

/// Run `check` on a thread with a stack of [`CHECK_STACK`], and answer `None` if it panics or
/// the thread cannot be started.
fn isolated<T: Send>(check: impl FnOnce() -> T + Send) -> Option<T> {
    std::thread::scope(|scope| {
        std::thread::Builder::new()
            .name("check".to_string())
            .stack_size(CHECK_STACK)
            .spawn_scoped(scope, check)
            .ok()?
            .join()
            .ok()
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_check_that_panics_is_no_answer_and_ends_nothing() {
        assert_eq!(isolated(|| 1), Some(1));
        assert_eq!(isolated(|| -> i32 { panic!("a check panicked") }), None);
    }
}
