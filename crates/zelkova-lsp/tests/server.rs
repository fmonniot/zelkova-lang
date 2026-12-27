//! The real `zelkova-lsp` binary, driven over its stdin and stdout.
//!
//! Every read has a time limit, so a server that stops answering fails its test. A test
//! waits for what a file is sent rather than for a number of messages: how many checks run is
//! a matter of timing, and what each file ends up with is not.

use std::io::{BufRead, BufReader, Read, Write};
use std::path::{Path, PathBuf};
use std::process::{Child, ChildStdin, Command, ExitStatus, Stdio};
use std::sync::mpsc::{Receiver, channel};
use std::time::{Duration, Instant};

use indoc::indoc;
use serde_json::{Value, json};

/// How long any one thing the server owes may take. A check of these packages takes
/// milliseconds; the rest is a loaded machine.
const LIMIT: Duration = Duration::from_secs(60);

struct Client {
    child: Child,
    stdin: Option<ChildStdin>,
    messages: Receiver<Value>,
    version: i32,
}

impl Client {
    /// Start a server and initialize it, offering `encodings`.
    fn start(encodings: Value) -> Client {
        let mut client = Client::spawn();
        client.request(
            1,
            "initialize",
            json!({
                "processId": null,
                "rootUri": null,
                "capabilities": { "general": { "positionEncodings": encodings } },
            }),
        );
        let response = client.response(1);
        assert_eq!(
            response["result"]["capabilities"]["textDocumentSync"]["change"], 1,
            "{response}"
        );
        client.notify("initialized", json!({}));
        client
    }

    fn spawn() -> Client {
        let mut child = Command::new(env!("CARGO_BIN_EXE_zelkova-lsp"))
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()
            .unwrap();
        let stdin = child.stdin.take();
        let mut stdout = BufReader::new(child.stdout.take().unwrap());
        let (sender, messages) = channel();
        // Anything on stdout that is not a message of the protocol ends this thread, and so
        // fails whatever the test waits for next.
        std::thread::spawn(move || {
            loop {
                let mut header = String::new();
                if stdout.read_line(&mut header).unwrap_or(0) == 0 {
                    return;
                }
                let length = header
                    .trim_end()
                    .strip_prefix("Content-Length: ")
                    .unwrap_or_else(|| panic!("not the protocol: {header:?}"))
                    .parse()
                    .unwrap();
                stdout.read_line(&mut header).unwrap();
                let mut body = vec![0; length];
                stdout.read_exact(&mut body).unwrap();
                if sender.send(serde_json::from_slice(&body).unwrap()).is_err() {
                    return;
                }
            }
        });
        Client {
            child,
            stdin,
            messages,
            version: 0,
        }
    }

    fn write(&mut self, message: Value) {
        let body = message.to_string();
        let stdin = self.stdin.as_mut().unwrap();
        write!(stdin, "Content-Length: {}\r\n\r\n{body}", body.len()).unwrap();
        stdin.flush().unwrap();
    }

    fn request(&mut self, id: i32, method: &str, params: Value) {
        self.write(json!({ "jsonrpc": "2.0", "id": id, "method": method, "params": params }));
    }

    fn notify(&mut self, method: &str, params: Value) {
        self.write(json!({ "jsonrpc": "2.0", "method": method, "params": params }));
    }

    fn open(&mut self, uri: &str, text: &str) {
        self.version += 1;
        self.notify(
            "textDocument/didOpen",
            json!({ "textDocument": {
                "uri": uri, "languageId": "zelkova", "version": self.version, "text": text,
            } }),
        );
    }

    fn change(&mut self, uri: &str, text: &str) {
        self.version += 1;
        self.notify(
            "textDocument/didChange",
            json!({
                "textDocument": { "uri": uri, "version": self.version },
                "contentChanges": [{ "text": text }],
            }),
        );
    }

    fn close(&mut self, uri: &str) {
        self.notify(
            "textDocument/didClose",
            json!({ "textDocument": { "uri": uri } }),
        );
    }

    /// The next message `wanted` answers something for. Every other one is dropped.
    fn wait<T>(&mut self, what: &str, wanted: impl Fn(&Value) -> Option<T>) -> T {
        let deadline = Instant::now() + LIMIT;
        let mut dropped = Vec::new();
        loop {
            let left = deadline.saturating_duration_since(Instant::now());
            match self.messages.recv_timeout(left) {
                Ok(message) => match wanted(&message) {
                    Some(found) => return found,
                    None => dropped.push(message.to_string()),
                },
                Err(error) => panic!("{what}: {error}\nreceived:\n{}", dropped.join("\n")),
            }
        }
    }

    fn response(&mut self, id: i32) -> Value {
        self.wait(&format!("the response to {id}"), |message| {
            (message["id"] == id && message.get("method").is_none()).then(|| message.clone())
        })
    }

    /// The next list published for `uri` that is empty, or is not, as `empty` says.
    fn published(&mut self, uri: &str, empty: bool) -> Vec<Value> {
        self.wait(
            &format!("diagnostics for {uri}, empty: {empty}"),
            |message| {
                let list = message["params"]["diagnostics"].as_array()?;
                (message["params"]["uri"] == uri && list.is_empty() == empty).then(|| list.clone())
            },
        )
    }

    /// The one diagnostic of the next list published for `uri` that has any.
    fn diagnostic(&mut self, uri: &str) -> Value {
        let mut list = self.published(uri, false);
        assert_eq!(list.len(), 1, "{list:#?}");
        list.remove(0)
    }

    fn cleared(&mut self, uri: &str) {
        self.published(uri, true);
    }

    fn ended(&mut self) -> ExitStatus {
        let deadline = Instant::now() + LIMIT;
        while Instant::now() < deadline {
            if let Some(status) = self.child.try_wait().unwrap() {
                return status;
            }
            std::thread::sleep(Duration::from_millis(10));
        }
        panic!("the server is still running");
    }
}

impl Drop for Client {
    fn drop(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

/// A directory of this test's own, empty, holding `files`.
fn directory(name: &str, files: &[(&str, &str)]) -> PathBuf {
    let directory = Path::new(env!("CARGO_TARGET_TMPDIR")).join(name);
    let _ = std::fs::remove_dir_all(&directory);
    for (path, text) in files {
        let path = directory.join(path);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, text).unwrap();
    }
    // The server names a file by its canonical path when the client has not opened it.
    directory.canonicalize().unwrap()
}

fn uri(directory: &Path, file: &str) -> String {
    format!("file://{}/{file}", directory.display())
}

fn range(line: u32, from: u32, to: u32) -> Value {
    json!({
        "start": { "line": line, "character": from },
        "end": { "line": line, "character": to },
    })
}

const MANIFEST: &str = indoc! {r#"
    name = "acme-app"
    version = "0.1.0"
    private-modules = []

    [dependencies]

    [test-dependencies]
"#};

const GOOD: &str = indoc! {"
    module Main exposing (one)

    type T = T

    type U = U

    one : T
    one = T
"};

/// [`GOOD`] with a `U` where a `T` is asked for, on line 7 at character 6.
fn bad() -> String {
    GOOD.replace("one = T", "one = U")
}

/// Mutation-checked by publishing an empty list for every file, which leaves the first wait
/// with nothing to find.
#[test]
fn a_type_error_is_published_where_it_is_and_cleared_when_it_is_fixed() {
    let package = directory(
        "fixed_in_the_buffer",
        &[("zelkova.toml", MANIFEST), ("src/Main.zel", GOOD)],
    );
    let main = uri(&package, "src/Main.zel");
    let mut client = Client::start(json!(["utf-16"]));

    client.open(&main, &bad());
    let diagnostic = client.diagnostic(&main);
    assert_eq!(diagnostic["range"], range(7, 6, 7));
    assert_eq!(diagnostic["severity"], 1);
    let message = diagnostic["message"].as_str().unwrap();
    assert!(message.starts_with("[Main] "), "{message}");
    // What the annotation's own label says is beside it, not in the message.
    let related = &diagnostic["relatedInformation"][0]["location"];
    assert_eq!(related["uri"], main.as_str());
    assert_eq!(related["range"]["start"]["line"], 6);

    client.change(&main, GOOD);
    client.cleared(&main);

    // Nothing but the two files the test wrote.
    let mut files: Vec<_> = std::fs::read_dir(&package)
        .unwrap()
        .map(|entry| entry.unwrap().file_name())
        .collect();
    files.sort();
    assert_eq!(files, ["src", "zelkova.toml"]);
}

/// The characters before the caret, `é` and `𝒙` inside a comment, are one and
/// two units of UTF-16, and two and four bytes. `𝒙` is outside the basic plane.
///
/// Mutation-checked by counting `char`s, and by counting bytes whatever was negotiated.
#[test]
fn characters_are_counted_in_the_negotiated_encoding() {
    let source = indoc! {"
        module Main exposing (one)

        type T = T

        type U = U

        one : T
        one = {- é𝒙 -} U
    "};
    let package = directory(
        "encodings",
        &[("zelkova.toml", MANIFEST), ("src/Main.zel", source)],
    );
    let main = uri(&package, "src/Main.zel");

    for (offered, agreed, character) in [
        (json!(["utf-16", "utf-8"]), "utf-8", 19),
        (json!(["utf-16"]), "utf-16", 16),
        (Value::Null, "utf-16", 16),
    ] {
        let mut client = Client::spawn();
        client.request(
            1,
            "initialize",
            json!({ "capabilities": { "general": { "positionEncodings": offered } } }),
        );
        let response = client.response(1);
        assert_eq!(
            response["result"]["capabilities"]["positionEncoding"],
            agreed
        );
        client.notify("initialized", json!({}));

        client.open(&main, source);
        assert_eq!(
            client.diagnostic(&main)["range"],
            range(7, character, character + 1),
            "{agreed}"
        );
    }
}

/// A name two modules expose is an error in `Main` that points into both; and `Lib`, never
/// opened, gets an error from disk and loses it again.
#[test]
fn a_file_that_is_not_open_is_published_and_cleared_too() {
    let main_source = indoc! {"
        module Main exposing (one)

        import Lib exposing (U, u)
        import Other exposing (u)

        one : U
        one = u
    "};
    let lib_source = indoc! {"
        module Lib exposing (U, u)

        type T = T

        type U = U

        u : U
        u = U
    "};
    let package = directory(
        "several_files",
        &[
            ("zelkova.toml", MANIFEST),
            ("src/Main.zel", main_source),
            ("src/Lib.zel", lib_source),
            ("src/Other.zel", &lib_source.replace("Lib", "Other")),
        ],
    );
    let main = uri(&package, "src/Main.zel");
    let lib = uri(&package, "src/Lib.zel");
    let mut client = Client::start(json!(null));

    client.open(&main, main_source);
    let diagnostic = client.diagnostic(&main);
    assert_eq!(diagnostic["range"], range(6, 6, 7));
    let mut related: Vec<_> = diagnostic["relatedInformation"]
        .as_array()
        .unwrap()
        .iter()
        .map(|related| {
            let location = &related["location"];
            (
                location["uri"].as_str().unwrap().to_string(),
                location["range"]["start"]["line"].as_u64().unwrap(),
            )
        })
        .collect();
    related.sort();
    assert_eq!(
        related,
        [(lib.clone(), 6), (uri(&package, "src/Other.zel"), 6)]
    );

    std::fs::write(
        package.join("src/Lib.zel"),
        lib_source.replace("u = U", "u = T"),
    )
    .unwrap();
    client.notify("workspace/didChangeWatchedFiles", json!({ "changes": [] }));
    assert_eq!(client.diagnostic(&lib)["range"], range(7, 4, 5));

    std::fs::write(package.join("src/Lib.zel"), lib_source).unwrap();
    client.notify(
        "textDocument/didSave",
        json!({ "textDocument": { "uri": main } }),
    );
    client.cleared(&lib);
}

/// Two types that do not match are two errors of one phase, two names imports do not find
/// are one error holding two, and so is a label written three times.
///
/// Mutation-checked by publishing `as_diagnostic` of each error of the check instead of its
/// `reports`, which answers one diagnostic for each of the three, and by leaving either group
/// out of `canonical::Error`'s `members`.
#[test]
fn each_error_is_a_diagnostic_of_its_own() {
    let package = directory(
        "several_errors",
        &[
            ("zelkova.toml", MANIFEST),
            ("src/Main.zel", GOOD),
            ("src/Lib.zel", "module Lib exposing (L)\n\ntype L = L\n"),
            ("src/Rib.zel", "module Rib exposing (L)\n\ntype L = L\n"),
        ],
    );
    let main = uri(&package, "src/Main.zel");
    let mut client = Client::start(json!(null));

    let lines = |list: Vec<Value>| {
        let mut starts: Vec<_> = list
            .iter()
            .map(|diagnostic| {
                let start = &diagnostic["range"]["start"];
                (start["line"].as_u64(), start["character"].as_u64())
            })
            .collect();
        starts.sort();
        starts
    };

    client.open(&main, &format!("{}\ntwo : U\ntwo = T\n", bad()));
    let types = lines(client.published(&main, false));
    assert_eq!(types, [(Some(7), Some(6)), (Some(10), Some(6))]);

    client.change(
        &main,
        &GOOD.replace(
            "\ntype T",
            "\nimport Lib exposing (nope)\nimport Rib exposing (nada)\n\ntype T",
        ),
    );
    let names = lines(client.published(&main, false));
    assert_eq!(names, [(Some(2), Some(21)), (Some(3), Some(21))]);

    let repeated = "\ntwo : { a : T }\ntwo = { a = T, a = T, a = T }\n";
    client.change(&main, &format!("{GOOD}{repeated}"));
    let labels = lines(client.published(&main, false));
    assert_eq!(labels, [(Some(10), Some(15)), (Some(10), Some(22))]);
}

#[test]
fn a_warning_is_published_as_one() {
    let source = format!("{}\n", GOOD.replace("\ntype T", "\nimport Lib\n\ntype T"));
    let package = directory(
        "warning",
        &[
            ("zelkova.toml", MANIFEST),
            ("src/Main.zel", &source),
            ("src/Lib.zel", "module Lib exposing (L)\n\ntype L = L\n"),
        ],
    );
    let main = uri(&package, "src/Main.zel");
    let mut client = Client::start(json!(null));

    client.open(&main, &source);
    let diagnostic = client.diagnostic(&main);
    assert_eq!(diagnostic["severity"], 2);
    assert_eq!(diagnostic["range"]["start"]["line"], 2);
}

/// Neither a manifest nor a missing dependency has a place in any `.zel` file.
#[test]
fn an_error_of_a_manifest_is_published_on_the_manifest() {
    let depends_on = |path: &str| {
        MANIFEST.replace(
            "[dependencies]",
            &format!("[dependencies.acme-lib]\npath = \"{path}\""),
        )
    };
    let root = directory(
        "manifests",
        &[
            ("app/zelkova.toml", MANIFEST),
            ("app/src/Main.zel", &bad()),
            ("lib/zelkova.toml", "name = \"Not Legal\""),
        ],
    );
    let main = uri(&root, "app/src/Main.zel");
    let manifest = uri(&root, "app/zelkova.toml");
    let changed = |client: &mut Client, text: &str| {
        std::fs::write(root.join("app/zelkova.toml"), text).unwrap();
        client.notify("workspace/didChangeWatchedFiles", json!({ "changes": [] }));
    };
    let mut client = Client::start(json!(null));
    client.open(&main, &bad());
    client.diagnostic(&main);

    // One that is not even TOML. What it hides is cleared.
    changed(&mut client, "name = ");
    client.cleared(&main);
    let diagnostic = client.diagnostic(&manifest);
    assert_eq!(diagnostic["range"], range(0, 0, 0));

    // One that names a directory that is not there.
    changed(&mut client, &depends_on("../nowhere"));
    let diagnostic = client.diagnostic(&manifest);
    let message = diagnostic["message"].as_str().unwrap();
    assert!(message.contains("nowhere"), "{message}");

    // One whose dependency's own manifest is broken: that is the file to open.
    changed(&mut client, &depends_on("../lib"));
    client.cleared(&manifest);
    client.diagnostic(&uri(&root, "lib/zelkova.toml"));

    changed(&mut client, MANIFEST);
    client.diagnostic(&main);
    client.cleared(&uri(&root, "lib/zelkova.toml"));
}

/// A package without a `src/`, which is a buffer's before it is a directory's.
#[test]
fn an_error_about_a_directory_is_published_on_the_manifest() {
    let package = directory("no_src", &[("zelkova.toml", MANIFEST)]);
    let mut client = Client::start(json!(null));

    client.open(&uri(&package, "src/Main.zel"), GOOD);
    let diagnostic = client.diagnostic(&uri(&package, "zelkova.toml"));
    let message = diagnostic["message"].as_str().unwrap();
    assert!(message.contains("does not exist"), "{message}");
}

/// `Main` on disk and `Main` in the buffer differ, in both directions.
#[test]
fn a_closed_document_is_read_from_disk_again() {
    let package = directory(
        "closed",
        &[("zelkova.toml", MANIFEST), ("src/Main.zel", &bad())],
    );
    let main = uri(&package, "src/Main.zel");
    let mut client = Client::start(json!(null));

    client.open(&main, GOOD);
    client.cleared(&main);
    client.close(&main);
    client.diagnostic(&main);

    client.open(&main, GOOD);
    client.cleared(&main);
    std::fs::write(package.join("src/Main.zel"), GOOD).unwrap();
    client.change(&main, &bad());
    client.diagnostic(&main);
    client.close(&main);
    client.cleared(&main);
}

/// A module of `tests/`, which only a check that includes the tests reads.
#[test]
fn a_test_module_is_checked_with_its_package() {
    let source = indoc! {"
        module MainTests exposing (two)

        import Main exposing (one)

        type V = V

        two : V
        two = one
    "};
    let package = directory(
        "tests_root",
        &[
            ("zelkova.toml", MANIFEST),
            ("src/Main.zel", GOOD),
            ("tests/MainTests.zel", source),
        ],
    );
    let tests = uri(&package, "tests/MainTests.zel");
    let mut client = Client::start(json!(null));

    client.open(&tests, source);
    assert_eq!(client.diagnostic(&tests)["range"], range(7, 6, 9));
}

/// An error in a dependency is the dependency's, whether the dependency is open or only
/// read; when both packages are checked it is published once.
#[test]
fn a_file_of_a_dependency_is_checked_in_its_own_package() {
    let app = MANIFEST.replace(
        "[dependencies]",
        "[dependencies.acme-lib]\npath = \"../lib\"\nwrapped = false",
    );
    let lib = MANIFEST.replace("acme-app", "acme-lib");
    let lib_source = "module Lib exposing (T(..), t)\n\ntype T = T\n\nt : T\nt = T\n";
    let app_source = "module App exposing (a)\n\nimport Lib exposing (T, t)\n\na : T\na = t\n";
    let root = directory(
        "dependency",
        &[
            ("app/zelkova.toml", &app),
            ("app/src/App.zel", app_source),
            ("lib/zelkova.toml", &lib),
            ("lib/src/Lib.zel", lib_source),
        ],
    );
    let (app, lib) = (uri(&root, "app/src/App.zel"), uri(&root, "lib/src/Lib.zel"));
    let mut client = Client::start(json!(null));

    client.open(&app, app_source);
    client.cleared(&app);

    // Published once, though the check of either package finds it.
    client.open(&lib, &lib_source.replace("t = T", "t = nope"));
    let not_compiled = client.diagnostic(&uri(&root, "app/zelkova.toml"));
    let message = not_compiled["message"].as_str().unwrap();
    assert!(message.contains("acme-lib"), "{message}");
    client.diagnostic(&lib);

    client.change(&lib, lib_source);
    client.cleared(&uri(&root, "app/zelkova.toml"));
    client.cleared(&lib);
}

/// A module that is a buffer and not yet a file, imported by one that is a file. The client's
/// own spelling of its URI is what comes back, escapes included.
#[test]
fn a_buffer_with_no_file_is_part_of_its_package() {
    let importer = "module Main exposing (n)\n\nimport Sub.New exposing (N, n)\n";
    let package = directory(
        "with a space & é",
        &[("zelkova.toml", MANIFEST), ("src/Main.zel", importer)],
    );
    let escaped = package
        .to_str()
        .unwrap()
        .replace("with a space & é", "with%20a%20space%20%26%20%c3%a9");
    let new = format!("file://{escaped}/src/Sub/New.zel");
    let mut client = Client::start(json!(null));

    client.open(
        &new,
        "module Sub.New exposing (N, n)\n\ntype N = N\n\nn : N\nn = nope\n",
    );
    assert_eq!(client.diagnostic(&new)["range"], range(5, 4, 8));
}

/// Nothing is published for any of these, and none of them ends the server or stands in for a
/// file: a source outside every package, a file of a package that is not a source of it, a
/// buffer that was never saved, and another scheme's view of a source.
#[test]
fn a_document_of_no_package_is_left_alone() {
    let root = directory(
        "outside",
        &[("app/zelkova.toml", MANIFEST), ("app/src/Main.zel", GOOD)],
    );
    let main = uri(&root, "app/src/Main.zel");
    let mut client = Client::start(json!(null));

    let outside = uri(&root, "Loose.zel");
    let beside = uri(&root, "app/Loose.zel");
    let old = main.replace("file:", "git:");
    for uri in [&outside, &beside, "untitled:Untitled-1", &old] {
        client.open(uri, &bad());
    }
    client.open(&main, GOOD);

    client.wait("an answer for the one source", |message| {
        let uri = message["params"]["uri"].as_str()?;
        assert_eq!(uri, main, "{message}");
        assert_eq!(message["params"]["diagnostics"], json!([]), "{message}");
        Some(())
    });
}

/// The newest of the changes is the one whose diagnostics stand. Each publication says which
/// version of the document it is about.
#[test]
fn the_newest_change_is_checked() {
    let package = directory(
        "burst",
        &[("zelkova.toml", MANIFEST), ("src/Main.zel", GOOD)],
    );
    let main = uri(&package, "src/Main.zel");
    let mut client = Client::start(json!(null));

    client.open(&main, GOOD);
    for _ in 0..200 {
        client.change(&main, &bad());
        client.change(&main, GOOD);
    }
    client.change(&main, &bad());
    let last = client.version;
    let list = client.wait("the last version", |message| {
        let params = &message["params"];
        (params["version"] == last).then(|| params["diagnostics"].clone())
    });
    assert_eq!(list.as_array().unwrap().len(), 1, "{list}");
}

/// Requests and notifications the server does not know, parameters that are not what the
/// protocol says, and sources broken in several ways, each answered for before the next.
///
/// Mutation-checked for the nested one by giving the check's thread the default stack.
#[test]
fn nothing_a_client_sends_ends_the_server() {
    let package = directory(
        "abuse",
        &[("zelkova.toml", MANIFEST), ("src/Main.zel", GOOD)],
    );
    let main = uri(&package, "src/Main.zel");
    let mut client = Client::spawn();

    client.request(1, "textDocument/hover", json!({}));
    assert_eq!(client.response(1)["error"]["code"], -32002);
    client.notify("textDocument/didOpen", json!({}));
    client.request(2, "initialize", json!({}));
    assert!(client.response(2)["result"].is_object());
    client.notify("initialized", json!({}));

    client.request(3, "textDocument/hover", json!({}));
    assert_eq!(client.response(3)["error"]["code"], -32601);
    client.notify("$/setTrace", json!({ "value": "off" }));
    client.notify("textDocument/didOpen", json!({ "textDocument": 3 }));
    client.notify("textDocument/didChange", json!([]));
    client.change(&main, "never opened");

    client.open(&main, GOOD);
    // Deep enough to overflow the stack of an ordinary thread.
    let nested = format!(
        "module Main exposing (one)\n\ntype T = T | F T\n\none : T\none = {}T{}\n",
        "F (".repeat(1000),
        ")".repeat(1000)
    );
    for source in [
        "",
        "\u{feff}",
        "module",
        "module Main exposing (..)\n\tx = 1",
        "module Main exposing (..)\n\nx = \"é𝒙",
        "module Main exposing (..)\r\n\r\nx = '𝒙",
        "module Main exposing (..)\n\nx =\n  case",
        "\0\0\0",
        &nested,
        GOOD,
    ] {
        client.change(&main, source);
        let version = client.version;
        client.wait(&format!("a check of {source:.60?}"), |message| {
            (message["params"]["version"] == version).then_some(())
        });
    }
}

#[test]
fn shutdown_then_exit_ends_the_server_well() {
    let mut client = Client::start(json!(null));
    client.request(2, "shutdown", Value::Null);
    assert_eq!(client.response(2)["result"], Value::Null);
    client.request(3, "shutdown", Value::Null);
    assert_eq!(client.response(3)["error"]["code"], -32600);
    client.notify("exit", Value::Null);
    assert!(client.ended().success());
}

#[test]
fn exit_alone_ends_the_server_badly() {
    let mut client = Client::start(json!(null));
    client.notify("exit", Value::Null);
    assert_eq!(client.ended().code(), Some(1));
}

/// An editor that crashed leaves no server behind.
#[test]
fn the_server_ends_when_its_input_closes() {
    let mut client = Client::start(json!(null));
    client.stdin = None;
    assert_eq!(client.ended().code(), Some(1));
}

/// Only a client that says it can is asked to watch files.
#[test]
fn a_client_that_can_is_asked_to_watch_the_sources() {
    let mut client = Client::spawn();
    client.request(
        1,
        "initialize",
        json!({ "capabilities": { "workspace": {
            "didChangeWatchedFiles": { "dynamicRegistration": true },
        } } }),
    );
    client.response(1);
    client.notify("initialized", json!({}));

    let asked = client.wait("a registration", |message| {
        (message["method"] == "client/registerCapability").then(|| message.clone())
    });
    let registration = &asked["params"]["registrations"][0];
    assert_eq!(registration["method"], "workspace/didChangeWatchedFiles");
    let globs = registration["registerOptions"]["watchers"].to_string();
    assert!(globs.contains("zelkova.toml"), "{globs}");
}
