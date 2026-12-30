//! End-to-end protocol smoke test for `hew lsp`.
//!
//! Spawns the language server as a child process and drives a real LSP session
//! over stdio: `initialize` → `initialized` → `textDocument/didOpen`, then waits
//! for the `textDocument/publishDiagnostics` notification. The session is a
//! complete client/server handshake, so a regression that breaks the JSON-RPC
//! framing, the capability advertisement, or the diagnostics pipeline fails here
//! instead of slipping past the `--version` check.
//!
//! The binary defaults to the freshly built `hew lsp` (`CARGO_BIN_EXE_hew`),
//! but CI points `HEW_BIN` at the release artifact so the shipped binary is
//! exercised directly.

use std::collections::{BTreeMap, BTreeSet};
use std::io::{BufRead, BufReader, Read, Write};
use std::path::{Path, PathBuf};
use std::process::{Child, ChildStdin, ChildStdout, Command, Stdio};
use std::sync::mpsc::{self, Receiver, RecvTimeoutError};
use std::time::{Duration, Instant};

use serde_json::{json, Value};

/// Overall budget for the handshake + first diagnostics publish. Generous so the
/// 100ms analysis debounce and a cold child process never make CI flaky.
const SESSION_BUDGET: Duration = Duration::from_secs(30);

/// A source file that always produces a type-checker diagnostic: `undefined_var`
/// is unresolved, so the analysis pipeline must emit at least one error.
const BAD_SOURCE: &str = "fn main() -> i32 { undefined_var }\n";

fn hew_binary() -> PathBuf {
    hew_testutil::slots::hold_for_process();
    std::env::var_os("HEW_BIN")
        .map_or_else(|| PathBuf::from(env!("CARGO_BIN_EXE_hew")), PathBuf::from)
}

fn server_command() -> Command {
    let mut command = Command::new(hew_binary());
    command.arg("lsp");
    command
}

/// Frame and send a single JSON-RPC message with the LSP `Content-Length` header.
fn send(stdin: &mut ChildStdin, message: &Value) {
    let body = serde_json::to_vec(message).expect("serialize message");
    write!(stdin, "Content-Length: {}\r\n\r\n", body.len()).expect("write header");
    stdin.write_all(&body).expect("write body");
    stdin.flush().expect("flush stdin");
}

/// Read one framed JSON-RPC message; returns `None` on clean EOF.
fn read_message(reader: &mut BufReader<ChildStdout>) -> Option<Value> {
    let mut content_length: Option<usize> = None;
    loop {
        let mut line = String::new();
        if reader.read_line(&mut line).ok()? == 0 {
            return None; // EOF
        }
        let trimmed = line.trim_end();
        if trimmed.is_empty() {
            break; // blank line terminates headers
        }
        if let Some(value) = trimmed.strip_prefix("Content-Length:") {
            content_length = value.trim().parse().ok();
        }
    }
    let len = content_length?;
    let mut body = vec![0u8; len];
    reader.read_exact(&mut body).ok()?;
    serde_json::from_slice(&body).ok()
}

/// Spawn a background reader so the main thread can apply a wall-clock deadline.
fn spawn_reader(stdout: ChildStdout) -> Receiver<Value> {
    let (tx, rx) = mpsc::channel();
    std::thread::spawn(move || {
        let mut reader = BufReader::new(stdout);
        while let Some(message) = read_message(&mut reader) {
            if tx.send(message).is_err() {
                break;
            }
        }
    });
    rx
}

fn recv_until<F: Fn(&Value) -> bool>(rx: &Receiver<Value>, deadline: Instant, pred: F) -> Value {
    loop {
        let remaining = deadline
            .checked_duration_since(Instant::now())
            .unwrap_or_default();
        match rx.recv_timeout(remaining) {
            Ok(message) if pred(&message) => return message,
            Ok(_) => {}
            Err(RecvTimeoutError::Timeout) => panic!("timed out waiting for expected LSP message"),
            Err(RecvTimeoutError::Disconnected) => panic!("hew lsp exited before expected message"),
        }
    }
}

/// RAII guard that kills and reaps the spawned server on every exit path —
/// including a panicking assertion or `recv_until` timeout that fires before the
/// polite `shutdown()` runs. Without it, a failing run would leak an orphaned
/// `hew lsp` child. (#2298)
struct ServerProcess {
    child: Child,
}

impl Drop for ServerProcess {
    fn drop(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

/// Send the polite shutdown/exit pair; the final kill+reap is the guard's `Drop`.
fn shutdown(stdin: &mut ChildStdin) {
    send(stdin, &json!({"jsonrpc":"2.0","id":99,"method":"shutdown"}));
    send(stdin, &json!({"jsonrpc":"2.0","method":"exit"}));
}

fn assert_tool_commands(command: impl Fn() -> Command) {
    for tool in ["lsp", "observe"] {
        let help = command()
            .args([tool, "--help"])
            .output()
            .expect("tool help");
        assert!(help.status.success(), "{tool}: {help:?}");
        assert!(
            String::from_utf8_lossy(&help.stdout).contains(&format!("hew {tool}")),
            "{tool}: {help:?}"
        );
        let version = command()
            .args([tool, "--version"])
            .output()
            .expect("tool version");
        assert!(version.status.success(), "{tool}: {version:?}");
        let invalid = command()
            .args([tool, "--unknown-option"])
            .output()
            .expect("invalid option");
        assert_eq!(invalid.status.code(), Some(2), "{tool}: {invalid:?}");
        assert!(String::from_utf8_lossy(&invalid.stderr).contains("unexpected argument"));
    }
    for arguments in [
        vec!["lsp", "--pkg-path"],
        vec!["lsp", "--pkg-path="],
        vec!["lsp", "--pkg-path", "one", "--pkg-path", "two"],
    ] {
        let error = command()
            .args(arguments)
            .output()
            .expect("invalid package path");
        assert_eq!(error.status.code(), Some(2), "{error:?}");
        assert!(String::from_utf8_lossy(&error.stderr).contains("--pkg-path"));
    }
    let observer = command()
        .args(["observe", "--demo"])
        .output()
        .expect("nonterminal observer");
    assert_eq!(observer.status.code(), Some(1), "{observer:?}");
    assert!(String::from_utf8_lossy(&observer.stderr).contains("requires a terminal"));
}

fn copy_std_tree(source: &Path, destination: &Path) {
    std::fs::create_dir_all(destination).expect("create installed std directory");
    for entry in std::fs::read_dir(source).expect("read std directory") {
        let entry = entry.expect("read std entry");
        let target = destination.join(entry.file_name());
        if entry.file_type().expect("std entry type").is_dir() {
            copy_std_tree(&entry.path(), &target);
        } else {
            std::fs::copy(entry.path(), target).expect("install std file");
        }
    }
}

#[test]
fn installed_hew_serves_tools_without_siblings() {
    let installation = tempfile::tempdir().expect("isolated installation");
    let bin_dir = installation.path().join("bin");
    std::fs::create_dir_all(&bin_dir).expect("create installed bin directory");
    let binary = bin_dir.join(format!("hew{}", std::env::consts::EXE_SUFFIX));
    std::fs::copy(hew_binary(), &binary).expect("install hew");
    copy_std_tree(
        &Path::new(env!("CARGO_MANIFEST_DIR")).join("../std"),
        &installation.path().join("share/hew/std"),
    );
    let command = || {
        let mut command = Command::new(&binary);
        command
            .env("PATH", "")
            .env_remove("HEW_STD")
            .current_dir(installation.path());
        command
    };
    assert_tool_commands(command);
    let mut server = ServerProcess {
        child: command()
            .arg("lsp")
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::null())
            .spawn()
            .expect("spawn hew lsp"),
    };

    let mut stdin = server.child.stdin.take().expect("child stdin");
    let rx = spawn_reader(server.child.stdout.take().expect("child stdout"));
    let deadline = Instant::now() + SESSION_BUDGET;
    let uri = "file:///protocol_smoke/main.hew";

    // 1. initialize → expect a valid handshake advertising capabilities.
    send(
        &mut stdin,
        &json!({
            "jsonrpc": "2.0",
            "id": 1,
            "method": "initialize",
            "params": { "processId": null, "capabilities": {}, "rootUri": null }
        }),
    );
    let init = recv_until(&rx, deadline, |m| m.get("id") == Some(&json!(1)));
    let caps = &init["result"]["capabilities"];
    assert!(
        !caps["textDocumentSync"].is_null(),
        "initialize must advertise textDocumentSync, got: {init}"
    );
    assert!(
        !caps["definitionProvider"].is_null(),
        "initialize must advertise definitionProvider, got: {init}"
    );

    // 2. initialized + didOpen of a file with a known type error.
    send(
        &mut stdin,
        &json!({"jsonrpc":"2.0","method":"initialized","params":{}}),
    );
    send(
        &mut stdin,
        &json!({
            "jsonrpc": "2.0",
            "method": "textDocument/didOpen",
            "params": { "textDocument": {
                "uri": uri, "languageId": "hew", "version": 1, "text": BAD_SOURCE
            }}
        }),
    );

    // 3. expect publishDiagnostics for our document with at least one error.
    let publish = recv_until(&rx, deadline, |m| {
        m.get("method") == Some(&json!("textDocument/publishDiagnostics"))
            && m["params"]["uri"] == json!(uri)
            && m["params"]["diagnostics"]
                .as_array()
                .is_some_and(|d| !d.is_empty())
    });
    let diags = publish["params"]["diagnostics"].as_array().unwrap();
    assert!(
        diags.iter().any(|d| d["source"] == json!("hew-types")),
        "expected a hew-types diagnostic, got: {diags:?}"
    );

    send(
        &mut stdin,
        &json!({"jsonrpc":"2.0","id":99,"method":"shutdown"}),
    );
    let response = recv_until(&rx, deadline, |message| message["id"] == 99);
    assert!(
        response.get("error").is_none(),
        "shutdown failed: {response}"
    );
    send(&mut stdin, &json!({"jsonrpc":"2.0","method":"exit"}));
    loop {
        if let Some(status) = server.child.try_wait().expect("server exit status") {
            assert!(status.success(), "server shutdown: {status}");
            break;
        }
        assert!(
            Instant::now() < deadline,
            "server did not exit after shutdown"
        );
        std::thread::sleep(Duration::from_millis(10));
    }
}

struct TestProject(PathBuf);

#[test]
fn lsp_compile_time_input_navigation_and_watched_creation() {
    let project = TestProject::new("compile-time-inputs");
    let source = "fn main() { println(include_str!(\"assets/message.txt\")); }\n";
    let main = project.write("main.hew", source);
    #[cfg(unix)]
    let main = {
        let alias = project.0.join("editor");
        std::os::unix::fs::symlink(&project.0, &alias).expect("create editor path alias");
        alias.join(main.file_name().unwrap())
    };
    let mut session = RenameSession::new(Some(&project), &[]);
    let initial = session.open(&main, source, 1);
    assert!(
        initial["params"]["diagnostics"]
            .as_array()
            .unwrap()
            .iter()
            .any(|diagnostic| diagnostic["code"] == "E_INCLUDE_NOT_FOUND"),
        "expected a missing input diagnostic, got: {initial}"
    );

    let asset = project.write("assets/message.txt", "Hew café\n");
    let watched_asset = main.parent().unwrap().join("assets/message.txt");
    send(
        &mut session.stdin,
        &json!({"jsonrpc":"2.0","method":"workspace/didChangeWatchedFiles",
            "params":{"changes":[{"uri":file_uri(&watched_asset),"type":1}]}}),
    );
    let updated = recv_until(&session.rx, Instant::now() + SESSION_BUDGET, |message| {
        message["method"] == "textDocument/publishDiagnostics"
            && message["params"]["uri"] == file_uri(&main)
    });
    assert_eq!(updated["params"]["diagnostics"], json!([]));

    let position = json!({"textDocument":{"uri":file_uri(&main)},
        "position":position_of(source, "assets/message.txt")});
    let hover = session.request("textDocument/hover", position.clone());
    assert!(hover["result"].to_string().contains("message.txt"));
    assert!(hover["result"].to_string().contains("10 bytes"));
    let definition = session.request("textDocument/definition", position);
    assert_eq!(
        definition["result"]["uri"],
        file_uri(&asset.canonicalize().expect("canonical asset path"))
    );
}

impl TestProject {
    fn new(label: &str) -> Self {
        let unique = std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .expect("clock")
            .as_nanos();
        let root =
            std::env::temp_dir().join(format!("hew-lsp-{label}-{}-{unique}", std::process::id()));
        std::fs::create_dir(&root).expect("create test project");
        Self(root)
    }

    fn write(&self, relative: &str, source: &str) -> PathBuf {
        let path = self.0.join(relative);
        std::fs::create_dir_all(path.parent().expect("source parent"))
            .expect("create source directory");
        std::fs::write(&path, source).expect("write project source");
        path
    }

    /// Exercise editor spelling independently of the compiler's physical path.
    fn editor_path(&self, relative: &str) -> PathBuf {
        #[cfg(unix)]
        {
            let alias = self.0.join("editor");
            if !alias.exists() {
                std::os::unix::fs::symlink(&self.0, &alias).expect("create editor path alias");
            }
            alias.join(relative)
        }
        #[cfg(not(unix))]
        self.0.join(relative)
    }
}

impl Drop for TestProject {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

#[test]
fn lsp_test_failure_diagnostic_and_seeded_rerun_roundtrip() {
    let unique = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .expect("clock")
        .as_nanos();
    let root = std::env::temp_dir().join(format!("hew-lsp-test-{}-{unique}", std::process::id()));
    std::fs::create_dir(&root).expect("create test project");
    let _project = TestProject(root.clone());
    let file = root.join("main.hew");
    let failing = "#[test]\nfn fails() { assert(1 == 2); }\n";
    std::fs::write(&file, failing).expect("write test source");
    // Exercise an editor URI that names the same file differently from the
    // canonical selector returned by test discovery.
    #[cfg(unix)]
    let editor_file = {
        let alias = root.join("editor-alias");
        std::os::unix::fs::symlink(&root, &alias).expect("create editor path alias");
        alias.join("main.hew")
    };
    #[cfg(not(unix))]
    let editor_file = file.clone();
    let uri = url::Url::from_file_path(&editor_file)
        .expect("test file URI")
        .to_string();
    let root_uri = url::Url::from_file_path(&root)
        .expect("test root URI")
        .to_string();

    let mut server = ServerProcess {
        child: server_command()
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::null())
            .spawn()
            .expect("spawn hew lsp"),
    };
    let mut stdin = server.child.stdin.take().expect("child stdin");
    let rx = spawn_reader(server.child.stdout.take().expect("child stdout"));
    let deadline = Instant::now() + Duration::from_mins(1);
    send(
        &mut stdin,
        &json!({"jsonrpc":"2.0","id":1,"method":"initialize",
        "params":{"processId":null,"capabilities":{"workspace":{"diagnostics":{"refreshSupport":true}}},"rootUri":root_uri}}),
    );
    recv_until(&rx, deadline, |m| m.get("id") == Some(&json!(1)));
    send(
        &mut stdin,
        &json!({"jsonrpc":"2.0","method":"initialized","params":{}}),
    );
    send(
        &mut stdin,
        &json!({"jsonrpc":"2.0","method":"textDocument/didOpen",
        "params":{"textDocument":{"uri":uri,"languageId":"hew","version":1,"text":failing}}}),
    );
    recv_until(&rx, deadline, |m| {
        m["method"] == "textDocument/publishDiagnostics" && m["params"]["uri"] == uri
    });

    assert_test_diagnostic_pull_before_refresh_ack(&mut stdin, &rx, deadline, &uri, 90, false);
    send(
        &mut stdin,
        &json!({"jsonrpc":"2.0","id":2,"method":"hew/tests",
        "params":{"textDocument":{"uri":uri}}}),
    );
    let inventory = recv_until(&rx, deadline, |m| m.get("id") == Some(&json!(2)));
    let selector = inventory["result"][0]["selector"]
        .as_str()
        .expect("discovered test selector");
    send(
        &mut stdin,
        &json!({"jsonrpc":"2.0","id":3,"method":"workspace/executeCommand",
        "params":{"command":"hew.runTest","arguments":[selector]}}),
    );
    assert_test_diagnostic_pull_before_refresh_ack(&mut stdin, &rx, deadline, &uri, 91, false);
    let failed = recv_until(&rx, deadline, |m| {
        m["method"] == "textDocument/publishDiagnostics"
            && m["params"]["uri"] == uri
            && m["params"]["diagnostics"]
                .as_array()
                .is_some_and(|diagnostics| diagnostics.iter().any(|d| d["source"] == "hew test"))
    });
    let diagnostic = failed["params"]["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .find(|diagnostic| diagnostic["source"] == "hew test")
        .unwrap();
    assert_eq!(diagnostic["range"]["start"]["line"], 1);
    assert_eq!(diagnostic["range"]["start"]["character"], 13);
    assert!(diagnostic["message"].as_str().unwrap().contains("left: 1"));
    assert!(diagnostic["message"].as_str().unwrap().contains("right: 2"));

    assert_test_diagnostic_pull_before_refresh_ack(&mut stdin, &rx, deadline, &uri, 92, true);
    assert_seeded_rerun_and_edit_clear(&mut stdin, &rx, deadline, &uri);
    assert_test_diagnostic_pull_before_refresh_ack(&mut stdin, &rx, deadline, &uri, 93, false);
    shutdown(&mut stdin);
}

/// Clients may pull before acknowledging refresh. This must work while test
/// failures are cleared and published, as well as after source edits.
fn assert_test_diagnostic_pull_before_refresh_ack(
    stdin: &mut ChildStdin,
    rx: &Receiver<Value>,
    deadline: Instant,
    uri: &str,
    id: i64,
    expect_failure: bool,
) {
    let refresh = recv_until(rx, deadline, |message| {
        message["method"] == "workspace/diagnostic/refresh"
    });
    send(
        stdin,
        &json!({"jsonrpc":"2.0","id":id,"method":"textDocument/diagnostic",
        "params":{"textDocument":{"uri":uri}}}),
    );
    let report = recv_until(rx, deadline, |message| {
        message["id"] == id && message.get("method").is_none()
    });
    assert!(report["error"].is_null(), "{report}");
    let items = report["result"]["items"].as_array().expect("full report");
    assert_eq!(
        items
            .iter()
            .any(|diagnostic| diagnostic["source"] == "hew test"),
        expect_failure,
        "{report}"
    );
    send(
        stdin,
        &json!({"jsonrpc":"2.0","id":refresh["id"],"result":null}),
    );
}

fn assert_seeded_rerun_and_edit_clear(
    stdin: &mut ChildStdin,
    rx: &Receiver<serde_json::Value>,
    deadline: Instant,
    uri: &str,
) {
    send(
        stdin,
        &json!({"jsonrpc":"2.0","id":4,"method":"textDocument/codeLens",
        "params":{"textDocument":{"uri":uri}}}),
    );
    let lenses = recv_until(rx, deadline, |m| m.get("id") == Some(&json!(4)));
    let rerun = lenses["result"]
        .as_array()
        .expect("code lenses")
        .iter()
        .find(|lens| {
            lens["command"]["title"]
                .as_str()
                .is_some_and(|title| title.contains("Rerun with seed"))
        })
        .expect("seeded rerun lens");
    assert!(rerun["command"]["arguments"][0]["seed"]
        .as_str()
        .and_then(|seed| seed.parse::<u64>().ok())
        .is_some());

    let passing = "#[test]\nfn fails() { assert(1 == 1); }\n";
    send(
        stdin,
        &json!({"jsonrpc":"2.0","method":"textDocument/didChange",
        "params":{"textDocument":{"uri":uri,"version":2},"contentChanges":[{"text":passing}]}}),
    );
    let cleared = recv_until(rx, deadline, |m| {
        m["method"] == "textDocument/publishDiagnostics" && m["params"]["uri"] == uri
    });
    assert!(cleared["params"]["diagnostics"]
        .as_array()
        .is_some_and(|diagnostics| diagnostics.iter().all(|d| d["source"] != "hew test")));
}

// The MIR dead-store lint went with the legacy MIR pipeline, so there is no
// lint to surface over the wire. The harness control below stays: it proves a
// real LSP session still publishes diagnostics for these URIs.

fn diagnostics_for(source: &str, uri: &str) -> Vec<Value> {
    let mut server = ServerProcess {
        child: server_command()
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::null())
            .spawn()
            .expect("spawn hew lsp"),
    };
    let mut stdin = server.child.stdin.take().expect("child stdin");
    let rx = spawn_reader(server.child.stdout.take().expect("child stdout"));
    let deadline = Instant::now() + SESSION_BUDGET;

    send(
        &mut stdin,
        &json!({"jsonrpc":"2.0","id":1,"method":"initialize",
                "params":{"processId":null,"capabilities":{},"rootUri":null}}),
    );
    recv_until(&rx, deadline, |m| m.get("id") == Some(&json!(1)));
    send(
        &mut stdin,
        &json!({"jsonrpc":"2.0","method":"initialized","params":{}}),
    );
    send(
        &mut stdin,
        &json!({"jsonrpc":"2.0","method":"textDocument/didOpen",
                "params":{"textDocument":{"uri":uri,"languageId":"hew","version":1,"text":source}}}),
    );
    let publish = recv_until(&rx, deadline, |m| {
        m.get("method") == Some(&json!("textDocument/publishDiagnostics"))
            && m["params"]["uri"] == json!(uri)
    });
    let diags = publish["params"]["diagnostics"]
        .as_array()
        .cloned()
        .unwrap_or_default();
    shutdown(&mut stdin);
    diags
}

/// Proves a real LSP session publishes diagnostics for a known-bad source.
#[test]
fn lsp_control_harness_still_publishes_diagnostics() {
    let diags = diagnostics_for(BAD_SOURCE, "file:///lsp/harness_control.hew");
    assert!(
        !diags.is_empty(),
        "harness must still publish for a known-bad source"
    );
}

/// Rename scenarios use the same framing, reader and process guard as the smoke
/// tests above. Keep the client's unsaved buffers separate from disk, as an
/// editor does when it applies a `WorkspaceEdit` without saving the documents.
struct RenameSession {
    _server: ServerProcess,
    stdin: ChildStdin,
    rx: Receiver<Value>,
    next_id: u64,
    buffers: BTreeMap<String, (String, i32)>,
    responses: Vec<Value>,
}

fn file_uri(path: &Path) -> String {
    url::Url::from_file_path(path)
        .expect("file URI")
        .to_string()
}

impl RenameSession {
    fn new(root: Option<&TestProject>, folders: &[&TestProject]) -> Self {
        Self::with_inlay_refresh(root, folders, false)
    }

    fn with_inlay_refresh(
        root: Option<&TestProject>,
        folders: &[&TestProject],
        refresh: bool,
    ) -> Self {
        let mut server = ServerProcess {
            child: server_command()
                .stdin(Stdio::piped())
                .stdout(Stdio::piped())
                .stderr(Stdio::null())
                .spawn()
                .expect("spawn hew lsp"),
        };
        let stdin = server.child.stdin.take().expect("child stdin");
        let rx = spawn_reader(server.child.stdout.take().expect("child stdout"));
        let mut session = Self {
            _server: server,
            stdin,
            rx,
            next_id: 1,
            buffers: BTreeMap::new(),
            responses: Vec::new(),
        };
        let workspace_folders: Vec<Value> = folders
            .iter()
            .enumerate()
            .map(|(index, project)| {
                json!({"uri":file_uri(&project.0),"name":format!("project-{index}")})
            })
            .collect();
        session.request(
            "initialize",
            json!({
                "processId": null,
                "rootUri": root.map(|project| file_uri(&project.0)),
                "workspaceFolders": if folders.is_empty() { Value::Null } else { json!(workspace_folders) },
                "capabilities": {"workspace":{"workspaceEdit":{"documentChanges":true}, "inlayHint":{"refreshSupport":refresh}}}
            }),
        );
        send(
            &mut session.stdin,
            &json!({"jsonrpc":"2.0","method":"initialized","params":{}}),
        );
        session
    }

    fn request(&mut self, method: &str, params: Value) -> Value {
        let id = self.start_request(method, params);
        self.wait_for_responses(&[id])
    }

    fn start_request(&mut self, method: &str, params: Value) -> u64 {
        let id = self.next_id;
        self.next_id += 1;
        let mut request = json!({"jsonrpc":"2.0","id":id,"method":method});
        request["params"] = params;
        send(&mut self.stdin, &request);
        id
    }

    // Assert which response arrives first, even when indexing a closed
    // workspace takes longer under load. Nextest guards against a hung server.
    fn wait_for_responses(&mut self, ids: &[u64]) -> Value {
        let matches = |message: &Value| message["id"].as_u64().is_some_and(|id| ids.contains(&id));
        if let Some(index) = self.responses.iter().position(matches) {
            return self.responses.remove(index);
        }
        for message in &self.rx {
            if matches(&message) {
                return message;
            }
            if message["id"].as_u64().is_some() {
                self.responses.push(message);
            }
        }
        panic!("hew lsp exited before response IDs {ids:?}");
    }

    fn open(&mut self, path: &Path, source: &str, version: i32) -> Value {
        let uri = file_uri(path);
        self.open_uri(&uri, source, version)
    }

    fn open_uri(&mut self, uri: &str, source: &str, version: i32) -> Value {
        self.buffers
            .insert(uri.to_string(), (source.to_string(), version));
        send(
            &mut self.stdin,
            &json!({"jsonrpc":"2.0","method":"textDocument/didOpen",
                "params":{"textDocument":{"uri":uri,"languageId":"hew",
                    "version":version,"text":source}}}),
        );
        recv_until(&self.rx, Instant::now() + SESSION_BUDGET, |message| {
            message["method"] == "textDocument/publishDiagnostics"
                && message["params"]["uri"] == uri
        })
    }

    fn change(&mut self, path: &Path) -> Value {
        let uri = file_uri(path);
        let (source, version) = self.buffers.get(&uri).expect("open document");
        send(
            &mut self.stdin,
            &json!({"jsonrpc":"2.0","method":"textDocument/didChange",
                "params":{"textDocument":{"uri":uri,"version":version},
                    "contentChanges":[{"text":source}]}}),
        );
        recv_until(&self.rx, Instant::now() + SESSION_BUDGET, |message| {
            message["method"] == "textDocument/publishDiagnostics"
                && message["params"]["uri"] == uri
        })
    }

    fn change_without_waiting(&mut self, path: &Path, source: &str, version: i32) {
        let uri = file_uri(path);
        self.change_uri_without_waiting(&uri, source, version);
    }

    fn change_uri_without_waiting(&mut self, uri: &str, source: &str, version: i32) {
        self.buffers
            .insert(uri.to_string(), (source.to_string(), version));
        send(
            &mut self.stdin,
            &json!({"jsonrpc":"2.0","method":"textDocument/didChange",
                "params":{"textDocument":{"uri":uri,"version":version},
                    "contentChanges":[{"text":source}]}}),
        );
    }

    fn prepare(&mut self, path: &Path, source: &str, needle: &str) -> Value {
        self.request(
            "textDocument/prepareRename",
            json!({"textDocument":{"uri":file_uri(path)},
                "position":position_of(source, needle)}),
        )
    }

    fn rename(&mut self, path: &Path, source: &str, needle: &str, new_name: &str) -> Value {
        self.request(
            "textDocument/rename",
            json!({"textDocument":{"uri":file_uri(path)},
                "position":position_of(source, needle),"newName":new_name}),
        )
    }

    fn start_rename(&mut self, path: &Path, source: &str, needle: &str, new_name: &str) -> u64 {
        self.start_request(
            "textDocument/rename",
            json!({"textDocument":{"uri":file_uri(path)},
                "position":position_of(source, needle),"newName":new_name}),
        )
    }

    fn source(&self, path: &Path) -> String {
        self.buffers.get(&file_uri(path)).map_or_else(
            || std::fs::read_to_string(path).expect("read closed source"),
            |(source, _)| source.clone(),
        )
    }

    fn apply(&mut self, response: &Value) -> BTreeSet<String> {
        assert!(response["error"].is_null(), "rename failed: {response}");
        let edit = &response["result"];
        assert!(!edit.is_null(), "rename must return edits: {response}");
        let mut changes = BTreeMap::<String, Vec<Value>>::new();
        if let Some(documents) = edit["changes"].as_object() {
            for (uri, edits) in documents {
                changes.insert(uri.clone(), edits.as_array().expect("text edits").clone());
            }
        }
        if let Some(documents) = edit["documentChanges"].as_array() {
            for document in documents {
                let uri = document["textDocument"]["uri"]
                    .as_str()
                    .expect("text document edit URI");
                if let Some((_, version)) = self.buffers.get(uri) {
                    assert_eq!(document["textDocument"]["version"], *version);
                } else {
                    assert!(
                        document["textDocument"]["version"].is_null(),
                        "closed document has no client version: {document}"
                    );
                }
                assert!(
                    changes
                        .insert(
                            uri.to_string(),
                            document["edits"].as_array().expect("text edits").clone(),
                        )
                        .is_none(),
                    "duplicate document edit: {uri}"
                );
            }
        }
        assert!(
            !changes.is_empty(),
            "rename must return a nonempty edit: {response}"
        );
        let touched = changes.keys().cloned().collect();
        for (uri, edits) in changes {
            if let Some((source, version)) = self.buffers.get_mut(&uri) {
                *source = apply_text_edits(source, &edits);
                *version += 1;
            } else {
                let path = url::Url::parse(&uri)
                    .expect("edit URI")
                    .to_file_path()
                    .expect("closed edit file path");
                let updated = apply_text_edits(&self.source(&path), &edits);
                std::fs::write(path, updated).expect("apply closed-file edits");
            }
        }
        touched
    }
}

impl Drop for RenameSession {
    fn drop(&mut self) {
        shutdown(&mut self.stdin);
    }
}

fn position_of(source: &str, needle: &str) -> Value {
    let offset = source.find(needle).expect("rename cursor substring");
    let prefix = &source[..offset];
    let line = prefix.bytes().filter(|byte| *byte == b'\n').count();
    let column = prefix.rsplit('\n').next().unwrap().encode_utf16().count();
    json!({"line":line,"character":column})
}

fn position_offset(source: &str, position: &Value) -> usize {
    let line = usize::try_from(position["line"].as_u64().expect("line")).unwrap();
    let character = usize::try_from(position["character"].as_u64().expect("character")).unwrap();
    let mut line_start = 0;
    for _ in 0..line {
        line_start += source[line_start..].find('\n').expect("line exists") + 1;
    }
    let mut utf16 = 0;
    for (offset, ch) in source[line_start..].char_indices() {
        if utf16 == character {
            return line_start + offset;
        }
        assert_ne!(ch, '\n', "character lies beyond line");
        utf16 += ch.len_utf16();
        assert!(utf16 <= character, "edit splits a UTF-16 code point");
    }
    assert_eq!(utf16, character, "character lies beyond document");
    source.len()
}

fn apply_text_edits(source: &str, edits: &[Value]) -> String {
    let mut replacements: Vec<_> = edits
        .iter()
        .map(|edit| {
            (
                position_offset(source, &edit["range"]["start"]),
                position_offset(source, &edit["range"]["end"]),
                edit["newText"].as_str().expect("replacement text"),
            )
        })
        .collect();
    replacements.sort_by_key(|replacement| std::cmp::Reverse(replacement.0));
    for pair in replacements.windows(2) {
        assert!(pair[1].1 <= pair[0].0, "overlapping rename edits: {pair:?}");
    }
    let mut updated = source.to_string();
    for (start, end, replacement) in replacements {
        assert!(start <= end, "reversed rename range");
        updated.replace_range(start..end, replacement);
    }
    updated
}

fn assert_clean(publish: &Value) {
    let diagnostics = publish["params"]["diagnostics"]
        .as_array()
        .expect("published diagnostics");
    assert!(
        diagnostics
            .iter()
            .all(|diagnostic| diagnostic["severity"] != 1),
        "renamed source must type-check: {diagnostics:?}"
    );
}

fn assert_rename_refused(response: &Value) {
    assert_eq!(
        response["error"]["code"], -32803,
        "atomic refusal: {response}"
    );
    assert!(
        response.get("result").is_none(),
        "refusal must not return partial edits: {response}"
    );
    assert!(response["error"]["message"]
        .as_str()
        .is_some_and(|message| !message.is_empty()));
}

#[cfg(unix)]
fn link_workspace_boundaries(project: &TestProject, outside: &TestProject) {
    std::os::unix::fs::symlink(&outside.0, project.0.join("linked"))
        .expect("create outside directory symlink");
    std::os::unix::fs::symlink(&project.0, project.0.join("cycle"))
        .expect("create workspace cycle");
}

#[test]
fn lsp_exported_function_rename_updates_closed_import_forms_by_identity() {
    let project = TestProject::new("rename-imports");
    let util_source = "pub fn greet() -> i32 { 1 }\nfn wrapper() -> i32 { greet() }\n";
    let util = project.write("util.hew", util_source);
    let whole = project.write(
        "whole.hew",
        "import util;\nfn main() { println(util.greet()); }\n",
    );
    let module_alias = project.write("module_alias.hew", "import util as library;\ntype Holder { greet: i32; }\nfn main() { let welcome = 7; println(library.greet()); println(welcome); }\nfn shadowed(library: Holder) -> i32 { library.greet }\n");
    let named = project.write("named.hew", "import util.{ greet };\nfn main() { println(greet()); }\nfn shadowed() -> i32 { let greet = 8; greet }\n");
    let named_alias = project.write(
        "named_alias.hew",
        "import util.{ greet as call };\nfn main() { println(call()); }\n",
    );
    let self_alias = project.write(
        "self_alias.hew",
        "import util.{ greet as greet };\nfn main() { println(greet()); }\n",
    );
    // Equal declaration offsets and spellings in another physical module must
    // not merge symbol identities across separate analyzes.
    let other_source = "pub fn greet() -> i32 { 2 }\n";
    let other = project.write("other.hew", other_source);
    let other_consumer_source = "import other;\nfn main() { println(other.greet()); }\n";
    let other_consumer = project.write("other_consumer.hew", other_consumer_source);
    let unrelated_source = "fn broken() -> i32 { missing }\n";
    let unrelated = project.write("unrelated.hew", unrelated_source);
    let excluded_source = "import util.{ greet };\nfn welcome() -> i32 { greet() }\n";
    let worktree = project.write("worktrees/other/main.hew", excluded_source);
    let outside = TestProject::new("rename-outside");
    let outside_source = "pub fn greet() -> i32 { 3 }\n";
    let outside_file = outside.write("util.hew", outside_source);
    #[cfg(unix)]
    link_workspace_boundaries(&project, &outside);

    let mut session = RenameSession::new(Some(&project), &[]);
    assert_clean(&session.open(&util, util_source, 1));
    let bad = session.open(&unrelated, unrelated_source, 1);
    assert!(bad["params"]["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .any(|d| d["severity"] == 1));
    assert_clean(&session.open(&outside_file, outside_source, 1));
    let response = session.rename(&util, util_source, "greet", "welcome");
    let touched = session.apply(&response);
    assert_eq!(
        touched,
        [
            &util,
            &whole,
            &module_alias,
            &named,
            &named_alias,
            &self_alias
        ]
        .into_iter()
        .map(|path| file_uri(path))
        .collect()
    );
    assert_eq!(
        session.source(&util),
        "pub fn welcome() -> i32 { 1 }\nfn wrapper() -> i32 { welcome() }\n"
    );
    assert_eq!(
        session.source(&whole),
        "import util;\nfn main() { println(util.welcome()); }\n"
    );
    assert_eq!(
        session.source(&module_alias),
        "import util as library;\ntype Holder { greet: i32; }\nfn main() { let welcome = 7; println(library.welcome()); println(welcome); }\nfn shadowed(library: Holder) -> i32 { library.greet }\n"
    );
    assert_eq!(
        session.source(&named),
        "import util.{ welcome };\nfn main() { println(welcome()); }\nfn shadowed() -> i32 { let greet = 8; greet }\n"
    );
    assert_eq!(
        session.source(&named_alias),
        "import util.{ welcome as call };\nfn main() { println(call()); }\n"
    );
    assert_eq!(
        session.source(&self_alias),
        "import util.{ welcome as greet };\nfn main() { println(greet()); }\n"
    );
    assert_eq!(session.source(&other), other_source);
    assert_eq!(session.source(&other_consumer), other_consumer_source);
    assert_eq!(session.source(&unrelated), unrelated_source);
    assert_eq!(session.source(&worktree), excluded_source);
    assert_eq!(session.source(&outside_file), outside_source);

    // Apply the returned edits, then analyze the resulting programs through a
    // fresh protocol session with the definition's unsaved buffer first.
    let mut verification = RenameSession::new(Some(&project), &[]);
    assert_clean(&verification.open(&util, &session.source(&util), 2));
    for path in [
        &whole,
        &module_alias,
        &named,
        &named_alias,
        &self_alias,
        &other_consumer,
    ] {
        assert_clean(&verification.open(path, &session.source(path), 1));
    }
}

#[test]
fn lsp_exported_function_rename_from_qualified_call_uses_unsaved_workspace_buffers() {
    let project = TestProject::new("rename-unsaved");
    let sibling = TestProject::new("rename-second-root");
    let legacy_root = TestProject::new("rename-root-uri-fallback");
    let saved_util = "pub fn greet() -> i32 { 1 }\n";
    let unsaved_util =
        "// unsaved definition\nfn helper() -> i32 { 7 }\npub fn greet() -> i32 { helper() }\n";
    let util = project.write("util.hew", saved_util);
    let saved_main = "import util;\nfn main() { println(util.greet()); }\n";
    let unsaved_main = "// unsaved consumer\nimport util as library;\nfn main() { let salute = 9; println(library.greet()); println(library.greet()); println(salute); }\n";
    let main = project.write("main.hew", saved_main);
    let closed = project.write(
        "closed.hew",
        "import util.{ greet as call };\nfn closed() -> i32 { call() }\n",
    );
    let sibling_util = sibling.write("util.hew", saved_util);
    let sibling_source = "import util;\nfn main() { println(util.greet()); }\n";
    let sibling_main = sibling.write("main.hew", sibling_source);
    let outside_source = "pub fn greet() -> i32 { 4 }\n";
    let outside = legacy_root.write("util.hew", outside_source);
    let mut session = RenameSession::new(Some(&legacy_root), &[&project, &sibling]);
    assert_clean(&session.open(&util, saved_util, 1));
    assert_clean(&session.open(&main, saved_main, 1));
    assert_clean(&session.open(&outside, outside_source, 1));
    let prepared = session.prepare(&main, saved_main, "greet");
    assert!(
        prepared["error"].is_null() && !prepared["result"].is_null(),
        "qualified exported function must be renameable: {prepared}"
    );
    // Request immediately after didChange: waiting for publishDiagnostics here
    // would hide a stale debounced-analysis snapshot and permit wrong ranges.
    session.change_without_waiting(&util, unsaved_util, 7);
    session.change_without_waiting(&main, unsaved_main, 12);
    let response = session.rename(&main, unsaved_main, "greet", "salute");
    let touched = session.apply(&response);
    assert_eq!(
        touched,
        [&util, &main, &closed]
            .into_iter()
            .map(|path| file_uri(path))
            .collect()
    );
    assert_eq!(
        session.source(&util),
        "// unsaved definition\nfn helper() -> i32 { 7 }\npub fn salute() -> i32 { helper() }\n"
    );
    assert_eq!(
        session.source(&main),
        "// unsaved consumer\nimport util as library;\nfn main() { let salute = 9; println(library.salute()); println(library.salute()); println(salute); }\n"
    );
    assert_eq!(
        session.source(&closed),
        "import util.{ salute as call };\nfn closed() -> i32 { call() }\n"
    );
    assert_eq!(
        std::fs::read_to_string(&util).unwrap(),
        saved_util,
        "open definition stays unsaved"
    );
    assert_eq!(
        std::fs::read_to_string(&main).unwrap(),
        saved_main,
        "open consumer stays unsaved"
    );
    assert_eq!(session.source(&sibling_util), saved_util);
    assert_eq!(session.source(&sibling_main), sibling_source);
    assert_eq!(session.source(&outside), outside_source);
    let mut verification = RenameSession::new(Some(&legacy_root), &[&project, &sibling]);
    assert_clean(&verification.open(&util, &session.source(&util), 8));
    assert_clean(&verification.open(&main, &session.source(&main), 13));
    assert_clean(&verification.open(&closed, &session.source(&closed), 1));
    assert_clean(&verification.open(&sibling_main, sibling_source, 1));
}

#[test]
fn lsp_named_import_alias_and_original_token_have_distinct_rename_roles() {
    let project = TestProject::new("rename-local-alias");
    let util_source = "pub fn greet() -> i32 { 1 }\n";
    let util = project.write("util.hew", util_source);
    let main_source = "import util.{ greet as greet };\nfn main() { println(greet()); }\n";
    let main = project.write("main.hew", main_source);
    let closed_source = "import util;\nfn main() { println(util.greet()); }\n";
    let closed = project.write("closed.hew", closed_source);
    let mut session = RenameSession::new(Some(&project), &[]);
    assert_clean(&session.open(&main, main_source, 3));
    let response = session.rename(&main, main_source, "greet());", "invoke");
    assert_eq!(
        session.apply(&response),
        [file_uri(&main)].into_iter().collect()
    );
    assert_eq!(
        session.source(&main),
        "import util.{ greet as invoke };\nfn main() { println(invoke()); }\n"
    );
    assert_eq!(session.source(&util), util_source);
    assert_eq!(session.source(&closed), closed_source);
    assert_clean(&session.change(&main));
    let aliased_source = session.source(&main);
    let exported = session.rename(&main, &aliased_source, "greet as", "salute");
    assert_eq!(
        session.apply(&exported),
        [&util, &main, &closed]
            .into_iter()
            .map(|path| file_uri(path))
            .collect()
    );
    assert_eq!(
        session.source(&main),
        "import util.{ salute as invoke };\nfn main() { println(invoke()); }\n"
    );
    assert_eq!(session.source(&util), "pub fn salute() -> i32 { 1 }\n");
    assert_eq!(
        session.source(&closed),
        "import util;\nfn main() { println(util.salute()); }\n"
    );
    let mut verification = RenameSession::new(Some(&project), &[]);
    assert_clean(&verification.open(&main, &session.source(&main), 5));
    assert_clean(&verification.open(&closed, &session.source(&closed), 1));
}

#[test]
fn lsp_exported_function_rename_refuses_incomplete_importers_and_capture_atomically() {
    let project = TestProject::new("rename-refusal");
    let util_source = "pub fn greet() -> i32 { 1 }\n";
    let util = project.write("util.hew", util_source);
    let main_source = "import util;\nfn main() { println(util.greet()); }\n";
    let main = project.write("main.hew", main_source);
    let incomplete_source = "import util;\nfn broken( { util.greet() }\n";
    let incomplete = project.write("incomplete.hew", incomplete_source);
    let mut session = RenameSession::new(Some(&project), &[]);
    assert_clean(&session.open(&util, util_source, 1));
    let refused = session.rename(&util, util_source, "greet", "salute");
    assert_rename_refused(&refused);
    assert_eq!(session.source(&util), util_source);
    assert_eq!(session.source(&main), main_source);
    assert_eq!(session.source(&incomplete), incomplete_source);

    let unresolved_source = "import util;\nfn broken() -> i32 { missing + util.greet() }\n";
    std::fs::write(&incomplete, unresolved_source).expect("repair parse error");
    let unresolved = session.rename(&util, util_source, "greet", "salute");
    assert_rename_refused(&unresolved);
    assert_eq!(session.source(&util), util_source);
    assert_eq!(session.source(&main), main_source);
    assert_eq!(session.source(&incomplete), unresolved_source);

    // Repairing the unresolved source uncovers a semantic capture: an importer
    // has a local binding that would take over the renamed unqualified call.
    let capture_source = "import util.{ greet };\nfn broken() -> i32 { let salute = 3; greet() }\n";
    std::fs::write(&incomplete, capture_source).expect("repair importer");
    let capture = session.rename(&util, util_source, "greet", "salute");
    assert_rename_refused(&capture);
    assert_eq!(session.source(&util), util_source);
    assert_eq!(session.source(&main), main_source);
    assert_eq!(session.source(&incomplete), capture_source);

    // The same spelling beside a qualified call is harmless. Recovery must
    // return the complete edit set, with no stale refusal or partial cache.
    let recovered_source = "import util;\nfn broken() -> i32 { let salute = 3; util.greet() }\n";
    std::fs::write(&incomplete, recovered_source).expect("repair capture");
    let recovered = session.rename(&util, util_source, "greet", "salute");
    assert_eq!(
        session.apply(&recovered),
        [&util, &main, &incomplete]
            .into_iter()
            .map(|path| file_uri(path))
            .collect()
    );
    assert_eq!(
        session.source(&incomplete),
        "import util;\nfn broken() -> i32 { let salute = 3; util.salute() }\n"
    );
    let mut verification = RenameSession::new(Some(&project), &[]);
    assert_clean(&verification.open(&util, &session.source(&util), 2));
    assert_clean(&verification.open(&main, &session.source(&main), 1));
    assert_clean(&verification.open(&incomplete, &session.source(&incomplete), 1));
}

#[test]
fn lsp_binding_rename_preserves_fields_and_expands_parameter_shorthand() {
    let cases = [
        (
            "type Endpoint { port: i64; }\nfn main() {\n    let port = 5432;\n    let e = Endpoint { port: port };\n    { let port = 80; println(port); }\n    println(e.port);\n    println(port);\n}\n",
            "port = 5432",
            "pp",
            "type Endpoint { port: i64; }\nfn main() {\n    let pp = 5432;\n    let e = Endpoint { port: pp };\n    { let port = 80; println(port); }\n    println(e.port);\n    println(pp);\n}\n",
        ),
        (
            "type Win { lo: i64; hi: i64; }\nfn widen(w: Win, lo: i64) -> Win { Win { ..w, lo } }\nfn main() { let w = Win { lo: 1, hi: 2 }; println(widen(w, 3).lo); }\n",
            "lo: i64) ->",
            "low",
            "type Win { lo: i64; hi: i64; }\nfn widen(w: Win, low: i64) -> Win { Win { ..w, lo: low } }\nfn main() { let w = Win { lo: 1, hi: 2 }; println(widen(w, 3).lo); }\n",
        ),
    ];
    for (source, needle, new_name, expected) in cases {
        for prefix in ["", "import missing;\n"] {
            let source = format!("{prefix}{source}");
            let expected = format!("{prefix}{expected}");
            let parsed = hew_parser::parse(&source);
            assert!(parsed.errors.is_empty());
            let mut edits = hew_analysis::rename::plan_rename(
                &source,
                &parsed,
                source.find(needle).expect("selected declaration"),
                new_name,
            )
            .expect("standalone planner can use recoverable checker identities");
            edits.sort_by_key(|edit| std::cmp::Reverse(edit.span.start));
            let mut standalone = source.clone();
            for edit in edits {
                standalone.replace_range(edit.span.start..edit.span.end, &edit.new_text);
            }
            assert_eq!(
                standalone, expected,
                "standalone rename must match the protocol edits"
            );

            let uri = "untitled:binding-identity";
            let mut session = RenameSession::new(None, &[]);
            let original = session.open_uri(uri, &source, 1);
            if prefix.is_empty() {
                assert_clean(&original);
            }
            let response = session.request(
                "textDocument/rename",
                json!({"textDocument":{"uri":uri},"position":position_of(&source, needle),"newName":new_name}),
            );
            assert_eq!(
                session.apply(&response),
                [uri.to_string()].into_iter().collect()
            );
            assert_eq!(session.buffers[uri].0, expected);
            let mut verification = RenameSession::new(None, &[]);
            let publish = verification.open_uri(uri, &expected, 2);
            if prefix.is_empty() {
                assert_clean(&publish);
            } else {
                let errors: Vec<_> = publish["params"]["diagnostics"]
                    .as_array()
                    .expect("diagnostics")
                    .iter()
                    .filter(|diagnostic| diagnostic["severity"] == 1)
                    .collect();
                assert!(!errors.is_empty(), "missing import remains visible");
                assert!(
                    errors
                        .iter()
                        .all(|diagnostic| diagnostic["code"] == "E_MODULE_NOT_FOUND"),
                    "rename must preserve all binding and field identities: {errors:?}"
                );
            }
        }
    }
}

#[test]
fn lsp_untitled_local_rename_preserves_fresh_buffers_without_project_roots() {
    let uri = "untitled:Untitled-1";
    let source = "fn main() { let answer = 7; println(answer); }\n";
    let mut session = RenameSession::new(None, &[]);
    assert_clean(&session.open_uri(uri, source, 1));
    let prepared = session.request(
        "textDocument/prepareRename",
        json!({"textDocument":{"uri":uri},"position":position_of(source, "answer")}),
    );
    assert!(
        prepared["error"].is_null() && !prepared["result"].is_null(),
        "untitled local binding must be renameable: {prepared}"
    );
    let response = session.request(
        "textDocument/rename",
        json!({"textDocument":{"uri":uri},"position":position_of(source, "answer"),"newName":"result"}),
    );
    assert_eq!(
        session.apply(&response),
        [uri.to_string()].into_iter().collect()
    );
    assert_eq!(
        session.buffers[uri].0,
        "fn main() { let result = 7; println(result); }\n"
    );

    // Local rename remains useful in an incomplete scratch buffer. Neither the
    // absent filesystem path nor this separate unresolved function should make
    // it fall through to project-wide exported-function analysis.
    let unsaved = "// latest scratch buffer\nfn main() { let answer = 7; println(answer); }\nfn unrelated() -> i32 { missing }\n";
    session.change_uri_without_waiting(uri, unsaved, 9);
    let fresh = session.request(
        "textDocument/rename",
        json!({"textDocument":{"uri":uri},"position":position_of(unsaved, "answer"),"newName":"result"}),
    );
    assert_eq!(
        session.apply(&fresh),
        [uri.to_string()].into_iter().collect()
    );
    let expected = "// latest scratch buffer\nfn main() { let result = 7; println(result); }\nfn unrelated() -> i32 { missing }\n";
    assert_eq!(session.buffers[uri].0, expected);
    let mut verification = RenameSession::new(None, &[]);
    let publish = verification.open_uri(uri, expected, 10);
    let errors: Vec<_> = publish["params"]["diagnostics"]
        .as_array()
        .expect("scratch diagnostics")
        .iter()
        .filter(|diagnostic| diagnostic["severity"] == 1)
        .collect();
    assert!(!errors.is_empty(), "unrelated source error is retained");
    assert!(
        errors.iter().all(|diagnostic| diagnostic["message"]
            .as_str()
            .is_some_and(|message| message.contains("missing"))),
        "rename must not introduce a local binding error: {errors:?}"
    );
}

/// A declaration in an unsaved buffer is found through the checker's name for
/// that buffer, which must be the one the rename plan uses.
#[test]
fn lsp_untitled_declaration_rename_changes_its_uses() {
    let uri = "untitled:Untitled-1";
    let source = "type Endpoint { port: i64; }\nfn show(e: Endpoint) { println(e.port); }\nfn main() {\n    let port = 5432;\n    show(Endpoint { port });\n}\n";
    let mut session = RenameSession::new(None, &[]);
    assert_clean(&session.open_uri(uri, source, 1));
    for (at, new_name) in [("port", "p2"), ("Endpoint", "Peer"), ("show", "print_port")] {
        let text = session.buffers[uri].0.clone();
        let response = session.request(
            "textDocument/rename",
            json!({"textDocument":{"uri":uri},"position":position_of(&text, at),"newName":new_name}),
        );
        assert_eq!(
            session.apply(&response),
            [uri.to_string()].into_iter().collect(),
            "{response}"
        );
        let text = session.buffers[uri].0.clone();
        session.change_uri_without_waiting(uri, &text, 2);
    }
    assert_eq!(
        session.buffers[uri].0,
        "type Peer { p2: i64; }\nfn print_port(e: Peer) { println(e.p2); }\nfn main() {\n    let port = 5432;\n    print_port(Peer { p2: port });\n}\n"
    );
}

#[test]
fn lsp_directory_module_external_function_rename_keeps_import_roles_and_file_ranges() {
    let project = TestProject::new("rename-directory-imports");
    project.write(
        "hew.toml",
        "[package]\nname = \"app\"\nedition = \"2026\"\n",
    );
    let util_source = "pub fn greet() -> i32 { 1 }\n";
    let util = project.write("util.hew", util_source);
    let entry_source = "import app.util.{ greet };\npub fn other() -> i32 { 2 }\npub fn direct() -> i32 { greet() }\n";
    let entry = project.write("greeting/greeting.hew", entry_source);
    let peer_source = "import app.util as utility;\nimport app.util.{ greet as call };\npub fn aliased() -> i32 { call() }\npub fn qualified() -> i32 { utility.greet() }\n";
    let peer = project.write("greeting/peer.hew", peer_source);
    let expected_files: BTreeSet<_> = [&util, &entry, &peer]
        .into_iter()
        .map(|path| file_uri(path))
        .collect();

    // Both unopened directory sources are assembled through a synthetic root.
    // Their import tokens and occurrences must still map to physical files.
    let mut declaration_session = RenameSession::new(Some(&project), &[]);
    assert_clean(&declaration_session.open(&util, util_source, 1));
    let declaration = declaration_session.rename(&util, util_source, "greet", "go");
    assert_eq!(declaration_session.apply(&declaration), expected_files);
    assert_eq!(
        declaration_session.source(&util),
        "pub fn go() -> i32 { 1 }\n"
    );
    assert_eq!(
        declaration_session.source(&entry),
        "import app.util.{ go };\npub fn other() -> i32 { 2 }\npub fn direct() -> i32 { go() }\n"
    );
    let renamed_peer = "import app.util as utility;\nimport app.util.{ go as call };\npub fn aliased() -> i32 { call() }\npub fn qualified() -> i32 { utility.go() }\n";
    assert_eq!(declaration_session.source(&peer), renamed_peer);
    // Save only the client-owned definition before starting the next session;
    // WorkspaceEdit application already wrote the closed entry and peer files.
    std::fs::write(&util, declaration_session.source(&util)).expect("save renamed definition");
    drop(declaration_session);

    // An original imported token in a directory peer is an export rename, even
    // when its local alias has another spelling and stays local to this file.
    let mut imported_session = RenameSession::new(Some(&project), &[]);
    assert_clean(&imported_session.open(&peer, renamed_peer, 5));
    let prepared = imported_session.prepare(&peer, renamed_peer, "go as");
    assert!(
        prepared["error"].is_null() && !prepared["result"].is_null(),
        "directory peer imported token must be renameable: {prepared}"
    );
    let imported = imported_session.rename(&peer, renamed_peer, "go as", "hi");
    assert_eq!(imported_session.apply(&imported), expected_files);
    assert_eq!(imported_session.source(&util), "pub fn hi() -> i32 { 1 }\n");
    assert_eq!(
        imported_session.source(&entry),
        "import app.util.{ hi };\npub fn other() -> i32 { 2 }\npub fn direct() -> i32 { hi() }\n"
    );
    let final_peer = "import app.util as utility;\nimport app.util.{ hi as call };\npub fn aliased() -> i32 { call() }\npub fn qualified() -> i32 { utility.hi() }\n";
    assert_eq!(imported_session.source(&peer), final_peer);
    assert_eq!(
        std::fs::read_to_string(&peer).unwrap(),
        renamed_peer,
        "open directory peer stays unsaved"
    );
    let mut verification = RenameSession::new(Some(&project), &[]);
    assert_clean(&verification.open(&peer, final_peer, 6));
    assert_clean(&verification.open(&entry, &imported_session.source(&entry), 1));
}

#[test]
fn lsp_non_function_declaration_rename_survives_an_unrelated_missing_import() {
    let project = TestProject::new("rename-incomplete-declarations");
    let source = "import missing;\ntype Thing { value: i32; }\nfn main() {}\n";
    let file = project.write("main.hew", source);
    let fresh_source = "// latest unsaved declarations\nimport missing;\ntype Thing { value: i32; }\nfn main() {}\n";
    for (needle, new_name, expected) in [
        (
            "Thing",
            "Other",
            "// latest unsaved declarations\nimport missing;\ntype Other { value: i32; }\nfn main() {}\n",
        ),
        (
            "value",
            "other",
            "// latest unsaved declarations\nimport missing;\ntype Thing { other: i32; }\nfn main() {}\n",
        ),
    ] {
        let mut session = RenameSession::new(Some(&project), &[]);
        let original = session.open(&file, source, 1);
        assert!(
            original["params"]["diagnostics"]
                .as_array()
                .expect("original import diagnostics")
                .iter()
                .any(|diagnostic| diagnostic["code"] == "E_MODULE_NOT_FOUND")
        );
        session.change_without_waiting(&file, fresh_source, 7);
        let prepared = session.prepare(&file, fresh_source, needle);
        assert!(
            prepared["error"].is_null() && !prepared["result"].is_null(),
            "unrelated missing import must not disable {needle} declaration rename: {prepared}"
        );
        let response = session.rename(&file, fresh_source, needle, new_name);
        assert_eq!(
            session.apply(&response),
            [file_uri(&file)].into_iter().collect()
        );
        assert_eq!(session.source(&file), expected);
        assert_eq!(
            std::fs::read_to_string(&file).unwrap(),
            source,
            "declaration edits stay unsaved"
        );
        let mut verification = RenameSession::new(Some(&project), &[]);
        let publish = verification.open(&file, expected, 8);
        let errors: Vec<_> = publish["params"]["diagnostics"]
            .as_array()
            .expect("renamed import diagnostics")
            .iter()
            .filter(|diagnostic| diagnostic["severity"] == 1)
            .collect();
        assert!(!errors.is_empty(), "missing import diagnostic must remain");
        assert!(
            errors
                .iter()
                .all(|diagnostic| diagnostic["code"] == "E_MODULE_NOT_FOUND"),
            "declaration rename must preserve only the original import error: {errors:?}"
        );
    }
}

#[test]
fn lsp_incomplete_import_rename_cannot_borrow_an_unrelated_field_identity() {
    let project = TestProject::new("rename-import-field-collision");
    let util_source = "pub fn greet() -> i32 { 1 }\n";
    let util = project.write("util.hew", util_source);
    let closed_source = "import util;\nfn main() { println(util.greet()); }\n";
    let closed = project.write("closed.hew", closed_source);
    let source = "import util.{ greet };\nimport missing;\ntype Holder { greet: i32; }\nfn main() { println(greet()); }\n";
    let main = project.write("main.hew", source);
    let mut session = RenameSession::new(Some(&project), &[]);
    let diagnostics = session.open(&main, source, 9);
    assert!(diagnostics["params"]["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .any(|diagnostic| diagnostic["code"] == "E_MODULE_NOT_FOUND"));
    let response = session.rename(&main, source, "greet", "salute");
    assert_rename_refused(&response);
    assert_eq!(session.source(&main), source);
    assert_eq!(std::fs::read_to_string(&main).unwrap(), source);
    assert_eq!(std::fs::read_to_string(&util).unwrap(), util_source);
    assert_eq!(std::fs::read_to_string(&closed).unwrap(), closed_source);
}

#[cfg(unix)]
#[test]
fn lsp_unsaved_export_rename_resolves_symlink_boundaries_before_missing_leaf() {
    let project = TestProject::new("rename-unsaved-boundary");
    let outside = TestProject::new("rename-unsaved-outside");
    let sentinel_source = "pub fn sentinel() -> i32 { 2 }\n";
    let sentinel = outside.write("preserved.hew", sentinel_source);
    std::os::unix::fs::symlink(&outside.0, project.0.join("linked"))
        .expect("create outside directory link");
    let source = "pub fn greet() -> i32 { 1 }\n";
    let escaped = project.0.join("linked/new.hew");
    assert!(!escaped.exists());
    let mut outside_session = RenameSession::new(Some(&project), &[]);
    assert_clean(&outside_session.open(&escaped, source, 5));
    let refused = outside_session.rename(&escaped, source, "greet", "salute");
    assert_rename_refused(&refused);
    assert_eq!(outside_session.source(&escaped), source);
    assert!(
        !escaped.exists(),
        "refusal must not create the escaped file"
    );
    assert!(!outside.0.join("new.hew").exists());
    assert_eq!(std::fs::read_to_string(&sentinel).unwrap(), sentinel_source);
    drop(outside_session);

    // A nonexistent leaf is still a valid unsaved document when its nearest
    // existing physical ancestor belongs to the configured project root.
    let inside = project.0.join("new.hew");
    assert!(!inside.exists());
    let mut inside_session = RenameSession::new(Some(&project), &[]);
    assert_clean(&inside_session.open(&inside, source, 11));
    let response = inside_session.rename(&inside, source, "greet", "salute");
    assert!(
        response["result"]["documentChanges"].is_array(),
        "advertised documentChanges must protect the unsaved client version: {response}"
    );
    assert_eq!(
        inside_session.apply(&response),
        [file_uri(&inside)].into_iter().collect()
    );
    let expected = "pub fn salute() -> i32 { 1 }\n";
    assert_eq!(inside_session.source(&inside), expected);
    assert!(!inside.exists(), "successful buffer rename remains unsaved");
    assert!(!outside.0.join("new.hew").exists());
    assert_eq!(std::fs::read_to_string(&sentinel).unwrap(), sentinel_source);
    let mut verification = RenameSession::new(Some(&project), &[]);
    assert_clean(&verification.open(&inside, expected, 12));
}

#[test]
fn lsp_local_non_function_reference_rename_survives_missing_import() {
    let source =
        "import missing;\ntype Thing { value: i32; }\nfn read(item: Thing) -> i32 { item.value }\n";
    for (needle, replacement) in [("Thing)", "Other"), ("value }", "other")] {
        let project = TestProject::new("rename-nonfunction-reference");
        let main = project.write("main.hew", source);
        let mut session = RenameSession::new(Some(&project), &[]);
        session.open(&main, source, 1);
        let response = session.rename(&main, source, needle, replacement);
        assert!(
            response["error"].is_null(),
            "local reference remains eligible: {response}"
        );
        assert_eq!(
            session.apply(&response),
            [file_uri(&main)].into_iter().collect()
        );
        assert!(session.source(&main).contains(replacement));
        if replacement == "other" {
            assert_eq!(session.source(&main), "import missing;\ntype Thing { other: i32; }\nfn read(item: Thing) -> i32 { item.other }\n");
        }
    }
}

#[test]
fn lsp_local_field_cannot_enable_partial_imported_function_rename() {
    for (import, call) in [
        ("import util.{ greet };", "greet()"),
        ("import util as utility;", "(utility.greet)()"),
    ] {
        let project = TestProject::new("rename-field-function-ambiguity");
        let util_source = "pub fn greet() -> i32 { 1 }\n";
        let util = project.write("util.hew", util_source);
        let closed_source = "import util;\nfn main() { println(util.greet()); }\n";
        let closed = project.write("closed.hew", closed_source);
        let source = format!("{import}\nimport missing;\ntype Holder {{ greet: i32; }}\nfn read(item: Holder) -> i32 {{ item.greet }}\nfn main() {{ println({call}); }}\n");
        let main = project.write("main.hew", &source);
        let mut session = RenameSession::new(Some(&project), &[]);
        session.open(&main, &source, 1);
        let response = session.rename(&main, &source, "greet }", "salute");
        assert_rename_refused(&response);
        assert_eq!(session.source(&main), source);
        assert_eq!(std::fs::read_to_string(&util).unwrap(), util_source);
        assert_eq!(std::fs::read_to_string(&closed).unwrap(), closed_source);
    }
}

#[cfg(unix)]
#[test]
fn lsp_unsaved_symlink_export_rename_updates_closed_importer() {
    let project = TestProject::new("rename-unsaved-symlink-import");
    let physical = project.0.join("actual");
    std::fs::create_dir(&physical).expect("create physical source directory");
    std::os::unix::fs::symlink(&physical, project.0.join("linked"))
        .expect("create inside directory link");
    let fresh = project.0.join("linked/fresh.hew");
    let source = "pub fn greet() -> i32 { 1 }\n";
    let main_source = "import linked.fresh as utility;\nfn main() { println(utility.greet()); }\n";
    let main = project.write("main.hew", main_source);
    let mut session = RenameSession::new(Some(&project), &[]);
    assert_clean(&session.open(&fresh, source, 11));
    let response = session.rename(&fresh, source, "greet", "salute");
    assert_eq!(
        session.apply(&response),
        [file_uri(&fresh), file_uri(&main)].into_iter().collect()
    );
    let expected = "pub fn salute() -> i32 { 1 }\n";
    assert_eq!(session.source(&fresh), expected);
    assert_eq!(
        session.source(&main),
        "import linked.fresh as utility;\nfn main() { println(utility.salute()); }\n"
    );
    assert!(!fresh.exists(), "buffer rename remains unsaved");
    assert!(!physical.join("fresh.hew").exists());
    let mut verification = RenameSession::new(Some(&project), &[]);
    assert_clean(&verification.open(&fresh, expected, 12));
    assert_clean(&verification.open(&main, &session.source(&main), 1));
}

/// An editor that opens a workspace through a symlink (macOS's `/var`, a
/// Windows 8.3 name) names every file through that spelling. Closed consumers
/// found on disk must come back under it too, or the client edits a document
/// it never opened; the physical path stays only the source's identity.
#[cfg(unix)]
#[test]
fn lsp_rename_and_symbols_keep_the_workspace_root_spelling() {
    let project = TestProject::new("rename-root-spelling");
    let holder = TestProject::new("rename-root-spelling-alias");
    let alias = TestProject(holder.0.join("workspace"));
    std::os::unix::fs::symlink(&project.0, &alias.0).expect("link workspace alias");
    let util_source = "pub fn greet() -> i32 { 1 }\n";
    project.write("util.hew", util_source);
    project.write(
        "main.hew",
        "import util;\nfn main() { println(util.greet()); }\n",
    );
    project.write(
        "caller.hew",
        "import util.{ greet };\npub fn call() -> i32 { greet() }\n",
    );
    let util = alias.0.join("util.hew");
    let main = alias.0.join("main.hew");
    let caller = alias.0.join("caller.hew");

    let mut session = RenameSession::new(Some(&alias), &[]);
    assert_clean(&session.open(&util, util_source, 1));
    let symbols = session.request("workspace/symbol", json!({"query":"greet"}));
    let symbol_uris: BTreeSet<String> = symbols["result"]
        .as_array()
        .expect("workspace symbols")
        .iter()
        .map(|symbol| symbol["location"]["uri"].as_str().unwrap().to_string())
        .collect();
    assert_eq!(symbol_uris, [file_uri(&util)].into_iter().collect());

    let response = session.rename(&util, util_source, "greet", "salute");
    assert_eq!(
        session.apply(&response),
        [&util, &main, &caller]
            .into_iter()
            .map(|path| file_uri(path))
            .collect()
    );
    assert_eq!(
        session.source(&main),
        "import util;\nfn main() { println(util.salute()); }\n"
    );
    assert_eq!(
        session.source(&caller),
        "import util.{ salute };\npub fn call() -> i32 { salute() }\n"
    );
}

#[test]
fn lsp_shared_dependency_rename_keeps_manifest_root_scopes_distinct() {
    let alpha = TestProject::new("rename-reuse-alpha");
    let beta = TestProject::new("rename-reuse-beta");
    let manifest = "[package]\nname = \"app\"\nedition = \"2026\"\n";
    alpha.write("hew.toml", manifest);
    beta.write("hew.toml", manifest);
    let saved_alpha = "pub fn greet() -> i32 { 1 }\n";
    let alpha_util = alpha.write("util.hew", saved_alpha);
    let alpha_entry = alpha.write(
        "greeting/greeting.hew",
        "import app.util.{ greet };\npub fn entry() -> i32 { greet() }\n",
    );
    let alpha_peer = alpha.write("greeting/peer.hew", "import app.util as library;\nimport app.util.{ greet as call };\npub fn peer() -> i32 { call() + library.greet() }\n");
    let beta_source = "pub fn greet() -> string { \"beta\" }\n";
    let beta_util = beta.write("util.hew", beta_source);
    let beta_entry_source = "import app.util.{ greet };\npub fn entry() -> string { greet() }\n";
    let beta_entry = beta.write("greeting/greeting.hew", beta_entry_source);
    let beta_peer_source = "import app.util as library;\nimport app.util.{ greet as call };\npub fn peer() -> string { call() + library.greet() }\n";
    let beta_peer = beta.write("greeting/peer.hew", beta_peer_source);
    let fresh_alpha = "// latest shared dependency\nfn helper() -> i32 { 7 }\npub fn greet() -> i32 { helper() }\n";
    let mut session = RenameSession::new(None, &[&alpha, &beta]);
    assert_clean(&session.open(&alpha_util, saved_alpha, 1));
    assert_clean(&session.open(&beta_util, beta_source, 1));
    session.change_without_waiting(&alpha_util, fresh_alpha, 7);
    let response = session.rename(&alpha_util, fresh_alpha, "greet", "salute");
    assert_eq!(
        session.apply(&response),
        [&alpha_util, &alpha_entry, &alpha_peer]
            .into_iter()
            .map(|path| file_uri(path))
            .collect()
    );
    let expected_alpha = "// latest shared dependency\nfn helper() -> i32 { 7 }\npub fn salute() -> i32 { helper() }\n";
    assert_eq!(session.source(&alpha_util), expected_alpha);
    assert_eq!(
        session.source(&alpha_entry),
        "import app.util.{ salute };\npub fn entry() -> i32 { salute() }\n"
    );
    assert_eq!(session.source(&alpha_peer), "import app.util as library;\nimport app.util.{ salute as call };\npub fn peer() -> i32 { call() + library.salute() }\n");
    assert_eq!(session.source(&beta_util), beta_source);
    assert_eq!(session.source(&beta_entry), beta_entry_source);
    assert_eq!(session.source(&beta_peer), beta_peer_source);
    assert_eq!(
        std::fs::read_to_string(&alpha_util).unwrap(),
        saved_alpha,
        "shared dependency remains unsaved"
    );

    // The same package/import spelling is valid in both roots with different
    // signatures; dependency facts from either real root cannot serve the other.
    let mut verification = RenameSession::new(None, &[&alpha, &beta]);
    assert_clean(&verification.open(&alpha_util, expected_alpha, 8));
    assert_clean(&verification.open(&alpha_peer, &session.source(&alpha_peer), 1));
    assert_clean(&verification.open(&alpha_entry, &session.source(&alpha_entry), 1));
    assert_clean(&verification.open(&beta_peer, beta_peer_source, 1));
    assert_clean(&verification.open(&beta_entry, beta_entry_source, 1));
}

#[test]
fn lsp_shared_dependency_rename_rechecks_capture_errors_and_changed_consumers() {
    let project = TestProject::new("rename-reuse-requests");
    project.write(
        "hew.toml",
        "[package]\nname = \"app\"\nedition = \"2026\"\n",
    );
    let saved_util = "pub fn greet() -> i32 { 1 }\n";
    let util = project.write("util.hew", saved_util);
    let capture_source =
        "import app.util.{ greet };\npub fn use_named(salute: fn() -> i32) -> i32 { greet() }\n";
    let named = project.write("named.hew", capture_source);
    let alias_source = "import app.util as library;\nimport app.util.{ greet as call };\npub fn use_alias() -> i32 { call() + library.greet() }\n";
    let alias = project.write("alias.hew", alias_source);
    let expected_files: BTreeSet<_> = [&util, &named, &alias]
        .into_iter()
        .map(|path| file_uri(path))
        .collect();
    let mut session = RenameSession::new(Some(&project), &[]);
    assert_clean(&session.open(&util, saved_util, 1));

    // This capture still type-checks: the parameter and export have the same
    // callable type. Proposed analysis must check identity, not just errors.
    let capture = session.rename(&util, saved_util, "greet", "salute");
    assert_rename_refused(&capture);
    assert!(
        capture["error"]["message"]
            .as_str()
            .is_some_and(|message| message.contains("capture")),
        "same-typed binding capture must be diagnosed: {capture}"
    );
    assert_eq!(session.source(&util), saved_util);
    assert_eq!(session.source(&named), capture_source);
    assert_eq!(session.source(&alias), alias_source);

    let repaired_named = "import app.util.{ greet as original };\npub fn use_named(salute: fn() -> i32) -> i32 { original() }\n";
    std::fs::write(&named, repaired_named).expect("repair same-typed capture");
    let broken_util = "// changed shared dependency\npub fn greet() -> i32 { missing }\n";
    session.change_without_waiting(&util, broken_util, 5);
    let broken = session.rename(&util, broken_util, "greet", "salute");
    assert_rename_refused(&broken);
    assert_eq!(session.source(&util), broken_util);
    assert_eq!(session.source(&named), repaired_named);
    assert_eq!(session.source(&alias), alias_source);

    let repaired_util = "// repaired shared dependency\npub fn greet() -> i32 { 4 }\n";
    session.change_without_waiting(&util, repaired_util, 6);
    let recovered = session.rename(&util, repaired_util, "greet", "salute");
    assert_eq!(session.apply(&recovered), expected_files);
    let renamed_util = "// repaired shared dependency\npub fn salute() -> i32 { 4 }\n";
    assert_eq!(session.source(&util), renamed_util);
    assert_eq!(session.source(&named), "import app.util.{ salute as original };\npub fn use_named(salute: fn() -> i32) -> i32 { original() }\n");
    assert_eq!(session.source(&alias), "import app.util as library;\nimport app.util.{ salute as call };\npub fn use_alias() -> i32 { call() + library.salute() }\n");
    assert_clean(&session.change(&util));

    // A later request sees new closed-consumer text and its different aliases,
    // even though this server has already analyzed the same dependency paths.
    let changed_alias = "// edited unopened consumer\nimport app.util as utility;\nimport app.util.{ salute as invoke };\npub fn use_alias() -> i32 { invoke() + utility.salute() }\n";
    std::fs::write(&alias, changed_alias).expect("change closed consumer aliases");
    let subsequent = session.rename(&util, renamed_util, "salute", "done");
    assert_eq!(session.apply(&subsequent), expected_files);
    let final_util = "// repaired shared dependency\npub fn done() -> i32 { 4 }\n";
    assert_eq!(session.source(&util), final_util);
    assert_eq!(session.source(&named), "import app.util.{ done as original };\npub fn use_named(salute: fn() -> i32) -> i32 { original() }\n");
    assert_eq!(session.source(&alias), "// edited unopened consumer\nimport app.util as utility;\nimport app.util.{ done as invoke };\npub fn use_alias() -> i32 { invoke() + utility.done() }\n");
    assert_eq!(
        std::fs::read_to_string(&util).unwrap(),
        saved_util,
        "successive dependency edits remain unsaved"
    );
    let mut verification = RenameSession::new(Some(&project), &[]);
    assert_clean(&verification.open(&util, final_util, 8));
    assert_clean(&verification.open(&named, &session.source(&named), 1));
    assert_clean(&verification.open(&alias, &session.source(&alias), 1));
}

const RESPONSIVE_CONSUMERS: usize = 100;
const RESPONSIVE_CONTROL: &str = "fn main() { let marker = 7; println(marker); }\n";
const RESPONSIVE_UTIL: &str = "pub fn greet() -> i32 { 1 }\n";

fn responsive_rename_fixture(label: &str) -> (TestProject, PathBuf, PathBuf, Vec<PathBuf>) {
    let project = TestProject::new(label);
    let util = project.write("util.hew", RESPONSIVE_UTIL);
    let control = project.write("control.hew", RESPONSIVE_CONTROL);
    let consumers = (0..RESPONSIVE_CONSUMERS)
        .map(|index| {
            project.write(
                &format!("consumer_{index:03}.hew"),
                &format!("import util;\npub fn read_{index}() -> i32 {{ util.greet() }}\n"),
            )
        })
        .collect();
    (project, util, control, consumers)
}

fn assert_hover_before_rename(session: &mut RenameSession, control: &Path, rename_id: u64) {
    let hover_id = session.start_request("textDocument/hover",
        json!({"textDocument":{"uri":file_uri(control)},"position":position_of(RESPONSIVE_CONTROL, "marker")}));
    let response = session.wait_for_responses(&[hover_id, rename_id]);
    assert_eq!(
        response["id"], hover_id,
        "hover must be served while project rename is pending: {response}"
    );
    assert!(
        response["error"].is_null() && !response["result"].is_null(),
        "control hover must succeed: {response}"
    );
}

#[test]
fn lsp_pending_project_rename_serves_hover_and_rejects_stale_open_and_disk_sources() {
    let (project, util, control, consumers) = responsive_rename_fixture("rename-responsive-edits");
    let mut session = RenameSession::new(Some(&project), &[]);
    assert_clean(&session.open(&control, RESPONSIVE_CONTROL, 1));
    assert_clean(&session.open(&util, RESPONSIVE_UTIL, 1));
    let active = session.start_rename(&util, RESPONSIVE_UTIL, "greet", "salute");
    assert_hover_before_rename(&mut session, &control, active);

    let fresh_util = "// current unsaved definition\npub fn greet() -> i32 { 2 }\n";
    let changed_consumer =
        "import util as library;\npub fn read_0() -> i32 { library.greet() + library.greet() }\n";
    session.change_without_waiting(&util, fresh_util, 2);
    std::fs::write(&consumers[0], changed_consumer).expect("edit closed consumer during rename");
    let stale = session.wait_for_responses(&[active]);
    assert_rename_refused(&stale);
    assert_eq!(session.source(&util), fresh_util);
    assert_eq!(session.source(&consumers[0]), changed_consumer);

    let retry = session.start_rename(&util, fresh_util, "greet", "salute");
    let response = session.wait_for_responses(&[retry]);
    let expected_files: BTreeSet<_> = std::iter::once(&util)
        .chain(consumers.iter())
        .map(|path| file_uri(path))
        .collect();
    assert_eq!(session.apply(&response), expected_files);
    let renamed_util = "// current unsaved definition\npub fn salute() -> i32 { 2 }\n";
    assert_eq!(session.source(&util), renamed_util);
    assert_eq!(
        session.source(&consumers[0]),
        "import util as library;\npub fn read_0() -> i32 { library.salute() + library.salute() }\n"
    );
    for (index, consumer) in consumers.iter().enumerate().skip(1) {
        assert_eq!(
            session.source(consumer),
            format!("import util;\npub fn read_{index}() -> i32 {{ util.salute() }}\n")
        );
    }
    assert_clean(&session.change(&util));

    // A disk-only change can land before the worker's initial disk capture.
    // Both outcomes are safe: refuse the stale snapshot, or return a complete
    // edit for the newly captured source. Applying stale ranges is never safe.
    let disk_active = session.start_rename(&util, renamed_util, "salute", "done");
    assert_hover_before_rename(&mut session, &control, disk_active);
    let disk_source = "// newly edited closed consumer\nimport util as current;\npub fn read_1() -> i32 { current.salute() + current.salute() }\n";
    std::fs::write(&consumers[1], disk_source).expect("edit disk-only consumer during rename");
    let disk_response = session.wait_for_responses(&[disk_active]);
    let current = if disk_response["error"].is_null() {
        disk_response
    } else {
        assert_rename_refused(&disk_response);
        assert_eq!(session.source(&consumers[1]), disk_source);
        let retry = session.start_rename(&util, renamed_util, "salute", "done");
        session.wait_for_responses(&[retry])
    };
    assert_eq!(session.apply(&current), expected_files);
    let final_util = "// current unsaved definition\npub fn done() -> i32 { 2 }\n";
    assert_eq!(session.source(&util), final_util);
    assert_eq!(
        session.source(&consumers[0]),
        "import util as library;\npub fn read_0() -> i32 { library.done() + library.done() }\n"
    );
    assert_eq!(session.source(&consumers[1]), "// newly edited closed consumer\nimport util as current;\npub fn read_1() -> i32 { current.done() + current.done() }\n");
    for (index, consumer) in consumers.iter().enumerate().skip(2) {
        assert_eq!(
            session.source(consumer),
            format!("import util;\npub fn read_{index}() -> i32 {{ util.done() }}\n")
        );
    }
    assert_eq!(
        std::fs::read_to_string(&util).unwrap(),
        RESPONSIVE_UTIL,
        "responsive rename edits remain unsaved"
    );
    assert_eq!(session.source(&control), RESPONSIVE_CONTROL);
    let mut verification = RenameSession::new(Some(&project), &[]);
    assert_clean(&verification.open(&util, final_util, 4));
    assert_clean(&verification.open(&consumers[0], &session.source(&consumers[0]), 1));
    assert_clean(&verification.open(&consumers[1], &session.source(&consumers[1]), 1));
}

#[test]
fn lsp_cancelled_project_rename_and_queued_snapshot_cannot_deliver_stale_edits() {
    let (project, util, control, consumers) = responsive_rename_fixture("rename-responsive-cancel");
    let mut session = RenameSession::new(Some(&project), &[]);
    assert_clean(&session.open(&control, RESPONSIVE_CONTROL, 1));
    assert_clean(&session.open(&util, RESPONSIVE_UTIL, 1));
    let active = session.start_rename(&util, RESPONSIVE_UTIL, "greet", "discarded");
    assert_hover_before_rename(&mut session, &control, active);
    send(
        &mut session.stdin,
        &json!({"jsonrpc":"2.0","method":"$/cancelRequest","params":{"id":active}}),
    );

    // The queued request owns the original version before it waits for the
    // cancelled request's still-running CPU work to release its permit.
    let queued = session.start_rename(&util, RESPONSIVE_UTIL, "greet", "salute");
    assert_hover_before_rename(&mut session, &control, queued);
    let fresh_util = "// changed after queueing\npub fn greet() -> i32 { 9 }\n";
    session.change_without_waiting(&util, fresh_util, 7);
    let cancelled = session.wait_for_responses(&[active]);
    assert!(
        !cancelled["error"].is_null() && cancelled.get("result").is_none(),
        "cancelled request must never return a WorkspaceEdit: {cancelled}"
    );
    let stale_queued = session.wait_for_responses(&[queued]);
    assert_rename_refused(&stale_queued);
    assert_eq!(session.source(&util), fresh_util);
    for (index, consumer) in consumers.iter().enumerate() {
        assert_eq!(
            session.source(consumer),
            format!("import util;\npub fn read_{index}() -> i32 {{ util.greet() }}\n")
        );
    }

    let retry = session.start_rename(&util, fresh_util, "greet", "salute");
    let response = session.wait_for_responses(&[retry]);
    assert_eq!(
        session.apply(&response),
        std::iter::once(&util)
            .chain(consumers.iter())
            .map(|path| file_uri(path))
            .collect()
    );
    let expected = "// changed after queueing\npub fn salute() -> i32 { 9 }\n";
    assert_eq!(session.source(&util), expected);
    for (index, consumer) in consumers.iter().enumerate() {
        assert_eq!(
            session.source(consumer),
            format!("import util;\npub fn read_{index}() -> i32 {{ util.salute() }}\n")
        );
    }
    assert_eq!(std::fs::read_to_string(&util).unwrap(), RESPONSIVE_UTIL);
    let mut verification = RenameSession::new(Some(&project), &[]);
    assert_clean(&verification.open(&util, expected, 8));
    assert_clean(&verification.open(&consumers[0], &session.source(&consumers[0]), 1));
}

/// A field rename over the wire writes a shorthand initializer's label out, so
/// the renamed program still reads the same binding.
#[test]
fn lsp_field_rename_writes_shorthand_label_out() {
    const SOURCE: &str = "type Endpoint { host: string; port: i64; }\nfn main() {\n    let port = 5432;\n    let host = \"h\";\n    let e = Endpoint { host, port };\n    println(e.port);\n}\n";
    let mut server = ServerProcess {
        child: server_command()
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::null())
            .spawn()
            .expect("spawn hew lsp"),
    };
    let mut stdin = server.child.stdin.take().expect("child stdin");
    let rx = spawn_reader(server.child.stdout.take().expect("child stdout"));
    let deadline = Instant::now() + SESSION_BUDGET;
    let uri = "file:///lsp/shorthand_rename.hew";

    send(
        &mut stdin,
        &json!({"jsonrpc":"2.0","id":1,"method":"initialize",
                "params":{"processId":null,"capabilities":{},"rootUri":null}}),
    );
    recv_until(&rx, deadline, |m| m.get("id") == Some(&json!(1)));
    send(
        &mut stdin,
        &json!({"jsonrpc":"2.0","method":"initialized","params":{}}),
    );
    send(
        &mut stdin,
        &json!({"jsonrpc":"2.0","method":"textDocument/didOpen",
                "params":{"textDocument":{"uri":uri,"languageId":"hew","version":1,"text":SOURCE}}}),
    );
    // Analysis publishes diagnostics once the document is checked.
    recv_until(&rx, deadline, |m| {
        m.get("method") == Some(&json!("textDocument/publishDiagnostics"))
            && m["params"]["uri"] == json!(uri)
    });
    send(
        &mut stdin,
        &json!({"jsonrpc":"2.0","id":2,"method":"textDocument/rename",
                "params":{"textDocument":{"uri":uri},
                          "position":{"line":0,"character":30},"newName":"p2"}}),
    );
    let rename = recv_until(&rx, deadline, |m| m.get("id") == Some(&json!(2)));
    let mut edits = rename["result"]["changes"][uri]
        .as_array()
        .cloned()
        .unwrap_or_else(|| panic!("rename must edit the document, got: {rename}"));
    edits.sort_by_key(|edit| {
        (
            edit["range"]["start"]["line"].as_u64(),
            edit["range"]["start"]["character"].as_u64(),
        )
    });
    let spans: Vec<_> = edits
        .iter()
        .map(|edit| {
            (
                edit["range"]["start"]["line"].as_u64().unwrap(),
                edit["range"]["start"]["character"].as_u64().unwrap(),
                edit["range"]["end"]["character"].as_u64().unwrap(),
                edit["newText"].as_str().unwrap().to_string(),
            )
        })
        .collect();
    assert_eq!(
        spans,
        vec![
            (0, 30, 34, "p2".to_string()),
            (4, 29, 29, "p2: ".to_string()),
            (5, 14, 18, "p2".to_string()),
        ]
    );

    send(
        &mut stdin,
        &json!({"jsonrpc":"2.0","id":3,"method":"textDocument/references",
                "params":{"textDocument":{"uri":uri},
                          "position":{"line":5,"character":15},
                          "context":{"includeDeclaration":true}}}),
    );
    let references = recv_until(&rx, deadline, |m| m.get("id") == Some(&json!(3)));
    let mut starts: Vec<_> = references["result"]
        .as_array()
        .unwrap_or_else(|| panic!("references must answer, got: {references}"))
        .iter()
        .map(|site| {
            (
                site["range"]["start"]["line"].as_u64().unwrap(),
                site["range"]["start"]["character"].as_u64().unwrap(),
            )
        })
        .collect();
    starts.sort_unstable();
    assert_eq!(starts, vec![(0, 30), (4, 29), (5, 14)]);

    shutdown(&mut stdin);
}

#[test]
fn lsp_macro_expansion_and_generated_definition() {
    let project = TestProject::new("macros");
    let source = "macro make { ($name:ident) => items { fn $name() -> i32 { 42 } } }\nmake!(answer)\nfn main() { println(answer()); }\nmacro case { ($name:ident) => items { #[test] fn $name() { assert(answer() == 42); } } }\ncase!(generated_test)\n";
    let path = project.write("main.hew", source);
    let mut session = RenameSession::new(Some(&project), &[]);
    assert_clean(&session.open(&path, source, 1));
    let expansion = session.request(
        "hew/expandMacro",
        json!({
            "textDocument": {"uri": file_uri(&path)},
            "position": position_of(source, "make!(answer)"),
        }),
    );
    let text = expansion["result"].as_str().expect("expansion text");
    assert!(text.contains("fn answer()"), "{expansion}");
    assert!(text.contains("42"), "{expansion}");
    let whole = session.request(
        "hew/expandMacro",
        json!({
            "textDocument": {"uri": file_uri(&path)}, "includeMetadata": true,
        }),
    );
    assert!(whole["result"]["text"]
        .as_str()
        .unwrap()
        .contains("fn main()"));
    assert_eq!(whole["result"]["inspectionOnly"], true);
    let origins = whole["result"]["origins"].as_array().unwrap();
    assert_eq!(origins.len(), 2);
    assert_eq!(origins[0]["name"], "make");
    assert_eq!(
        origins[0]["invocation"]["span"]["start"],
        source.find("make!(answer)").unwrap()
    );
    let absent = session.request(
        "hew/expandMacro",
        json!({
            "textDocument": {"uri": file_uri(&path)}, "position": {"line": 2, "character": 0},
        }),
    );
    assert!(absent["result"].is_null());
    let definition = session.request(
        "textDocument/definition",
        json!({
            "textDocument": {"uri": file_uri(&path)},
            "position": position_of(source, "answer()"),
        }),
    );
    let targets = definition["result"]
        .as_array()
        .expect("generated source targets");
    assert_eq!(targets.len(), 2, "{definition}");
    assert_eq!(targets[0]["range"]["start"]["line"], 1);
    assert_eq!(targets[1]["range"]["start"]["line"], 0);
    let hover = session.request(
        "textDocument/hover",
        json!({
            "textDocument": {"uri": file_uri(&path)},
            "position": position_of(source, "answer()"),
        }),
    );
    assert!(
        hover["result"]["contents"]["value"]
            .as_str()
            .is_some_and(|text| text.contains("Generated by [`make!`]")),
        "{hover}"
    );
    let inventory = session.request(
        "hew/tests",
        json!({"textDocument": {"uri": file_uri(&path)}}),
    );
    let tests = inventory["result"].as_array().expect("test inventory");
    assert_eq!(tests.len(), 1, "{inventory}");
    assert_eq!(tests[0]["identity"], "main.hew::generated_test");
    assert_eq!(tests[0]["range"]["start"]["line"], 4);
    let lenses = session.request(
        "textDocument/codeLens",
        json!({"textDocument": {"uri": file_uri(&path)}}),
    );
    assert!(
        lenses["result"].as_array().unwrap().iter().any(|lens| {
            lens["command"]["title"] == "▶ Run test" && lens["range"]["start"]["line"] == 4
        }),
        "{lenses}"
    );
    let updated = source.replace("42", "43");
    session.buffers.insert(file_uri(&path), (updated, 2));
    assert_clean(&session.change(&path));
    let refreshed = session.request(
        "hew/expandMacro",
        json!({
            "textDocument": {"uri": file_uri(&path)},
        }),
    );
    let text = refreshed["result"].as_str().unwrap();
    assert!(text.contains("43"), "{text}");
    assert!(!text.contains("42"), "{text}");
}

#[test]
fn lsp_imported_macro_inspection_keeps_rule_source() {
    let project = TestProject::new("imported-macro-inspection");
    let rule = project.write(
        "macros.hew",
        "pub macro add { ($x:expr) => expr { $x + 1 } }\n",
    );
    let source = "import macros.{add};\nfn main() { println(add!(41)); }\n";
    let path = project.write("main.hew", source);
    let mut session = RenameSession::new(Some(&project), &[]);
    assert_clean(&session.open(&path, source, 1));
    let expansion = session.request(
        "hew/expandMacro",
        json!({
            "textDocument": {"uri": file_uri(&path)},
            "position": position_of(source, "add!(41)"),
            "includeMetadata": true,
        }),
    );
    let view = &expansion["result"];
    assert_eq!(view["text"], "41 + 1");
    assert_eq!(
        view["origins"][0]["definition"]["file"],
        rule.canonicalize().unwrap().to_str().unwrap()
    );
    assert_eq!(
        view["origins"][0]["invocation"]["span"]["start"],
        source.find("add!(41)").unwrap()
    );
}

#[test]
fn lsp_generation_diagnostics_do_not_execute_the_generator() {
    let project = TestProject::new("generation");
    project.write("hew.toml", "[package]\nname = \"generated_example\"\nversion = \"0.1.0\"\n[[generate]]\nname = \"schema\"\nrun = \"tools/generate.hew\"\ninputs = [\"schema.json\"]\noutputs = \"models\"\n");
    project.write(
        "tools/generate.hew",
        "fn main() { panic(\"opening an editor must not execute this\"); }\n",
    );
    let source = "// @generated by hew generate (schema) from schema.json; do not edit\npub fn answer()->i64{42}\n";
    let path = project.write("models/value.hew", source);
    let mut session = RenameSession::new(Some(&project), &[]);
    let publish = session.open(&path, source, 1);
    let diagnostics = publish["params"]["diagnostics"].as_array().unwrap();
    assert!(
        diagnostics
            .iter()
            .any(|diagnostic| diagnostic["code"] == "W_GENERATED_SOURCE"),
        "{publish}"
    );
    assert!(
        diagnostics
            .iter()
            .any(|diagnostic| diagnostic["code"] == "W_GENERATE_STALE"),
        "{publish}"
    );
    let actions = session.request(
        "textDocument/codeAction",
        json!({
            "textDocument": {"uri": file_uri(&path)},
            "range": {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 0}},
            "context": {"diagnostics": diagnostics},
        }),
    );
    assert!(
        actions["result"]
            .as_array()
            .unwrap()
            .iter()
            .any(|action| action["command"]["command"] == "hew.generate"),
        "{actions}"
    );
    let formatting = session.request("textDocument/formatting", json!({
        "textDocument": {"uri": file_uri(&path)}, "options": {"tabSize": 4, "insertSpaces": true},
    }));
    assert_eq!(formatting["result"], json!([]));
    assert!(!path
        .parent()
        .unwrap()
        .parent()
        .unwrap()
        .join(".hew")
        .exists());

    // A fresh stamp suppresses the warning. A data-file watch event must bring
    // it back without opening that data file or executing the generator.
    project.write("schema.json", "{}");
    let root = project.0.canonicalize().unwrap();
    let manifest = hew_pkg::manifest::parse_manifest(&root.join("hew.toml")).unwrap();
    let step = &manifest.generate[0];
    let output = root.join(&step.outputs);
    let mut stamp = hew_pkg::generate::stamp(
        &root,
        &root,
        std::slice::from_ref(&output),
        step,
        [],
        hew_compile::VERSION,
    )
    .unwrap();
    stamp.output_digest =
        hew_pkg::generate::output_digest(&hew_pkg::generate::output_files(&output).unwrap());
    project.write(
        ".hew/generate/schema.stamp",
        &serde_json::to_string(&stamp).unwrap(),
    );
    let publish = session.change(&path);
    assert!(
        !publish["params"]["diagnostics"]
            .as_array()
            .unwrap()
            .iter()
            .any(|diagnostic| diagnostic["code"] == "W_GENERATE_STALE"),
        "{publish}"
    );
    let input = project.write("schema.json", "{\"changed\":true}");
    send(
        &mut session.stdin,
        &json!({"jsonrpc":"2.0","method":"workspace/didChangeWatchedFiles",
            "params":{"changes":[{"uri":file_uri(&input),"type":2}]}}),
    );
    let publish = recv_until(&session.rx, Instant::now() + SESSION_BUDGET, |message| {
        message["method"] == "textDocument/publishDiagnostics"
            && message["params"]["uri"] == file_uri(&path)
    });
    assert!(
        publish["params"]["diagnostics"]
            .as_array()
            .unwrap()
            .iter()
            .any(|diagnostic| diagnostic["code"] == "W_GENERATE_STALE"),
        "{publish}"
    );
    assert!(!root.join(".hew/generate/lock").exists());
}

fn provider_position(path: &Path, source: &str, needle: &str) -> Value {
    json!({"textDocument":{"uri":file_uri(path)},"position":position_of(source, needle)})
}

fn range_text<'a>(source: &'a str, range: &Value) -> &'a str {
    &source[position_offset(source, &range["start"])..position_offset(source, &range["end"])]
}

#[test]
fn lsp_editor_type_definition_uses_imported_unsaved_types_and_utf16() {
    let project = TestProject::new("editor-type-definition");
    let original =
        "pub type Widget { value: i64; }\npub fn make() -> Widget { Widget { value: 42 } }\n";
    project.write("model.hew", original);
    let library = project.editor_path("model.hew");
    let fresh = format!("// unsaved library header\n{original}");
    let source =
        "import model;\nfn inspect(unused_param: model.Widget) {}\nfn main() { let w = model.make(); let unused = model.make(); let (left, right) = (model.make(), 2); println(\"🦊\"); println(w.value); }\n";
    project.write("main.hew", source);
    let file = project.editor_path("main.hew");
    let mut session = RenameSession::new(Some(&project), &[]);
    assert_clean(&session.open(&library, &fresh, 1));
    assert_clean(&session.open(&file, source, 1));
    for needle in ["w =", "w.value", "unused =", "left,", "unused_param:"] {
        let response = session.request(
            "textDocument/typeDefinition",
            provider_position(&file, source, needle),
        );
        assert!(response["error"].is_null(), "{response}");
        assert_eq!(response["result"]["uri"], file_uri(&library), "{response}");
        assert_eq!(range_text(&fresh, &response["result"]["range"]), "Widget");
        assert_eq!(response["result"]["range"]["start"]["line"], 1);
    }
    let primitive = session.request(
        "textDocument/typeDefinition",
        provider_position(&library, &fresh, "42"),
    );
    assert!(
        primitive["error"].is_null() && primitive["result"].is_null(),
        "{primitive}"
    );
    let missing = session.request(
        "textDocument/typeDefinition",
        json!({"textDocument":{"uri":"untitled:missing"},"position":{"line":0,"character":0}}),
    );
    assert!(
        missing["error"].is_null() && missing["result"].is_null(),
        "{missing}"
    );
}

#[test]
fn lsp_editor_implementations_select_exact_trait_method_and_receiver() {
    let project = TestProject::new("editor-implementations");
    let source = "type Widget { value: i64; }\ntype Other { value: i64; }\ntrait Read { fn read(self) -> i64; }\ntrait Unrelated { fn read(self) -> i64; }\nimpl Read for Widget { fn read(self) -> i64 { self.value } }\nimpl Read for Other { fn read(self) -> i64 { self.value } }\nimpl Unrelated for Widget { fn read(self) -> i64 { 99 } }\nfn main() {}\n";
    project.write("main.hew", source);
    let file = project.editor_path("main.hew");
    let mut session = RenameSession::new(Some(&project), &[]);
    assert_clean(&session.open(&file, source, 1));
    for (needle, lines) in [
        ("Read {", vec![4, 5]),
        ("read(self)", vec![4, 5]),
        ("Widget {", vec![4, 6]),
        ("Unrelated {", vec![6]),
    ] {
        let response = session.request(
            "textDocument/implementation",
            provider_position(&file, source, needle),
        );
        assert!(response["error"].is_null(), "{response}");
        let locations = response["result"]
            .as_array()
            .expect("implementation locations");
        assert_eq!(
            locations
                .iter()
                .map(|location| location["range"]["start"]["line"].as_u64().unwrap())
                .collect::<Vec<_>>(),
            lines,
            "{response}"
        );
        for location in locations {
            assert_eq!(location["uri"], file_uri(&file));
            assert_eq!(range_text(source, &location["range"]), "read");
        }
    }
    let none = session.request(
        "textDocument/implementation",
        provider_position(&file, source, "main()"),
    );
    assert!(
        none["error"].is_null() && none["result"].is_null(),
        "{none}"
    );
}

#[test]
fn lsp_editor_highlights_preserve_binding_and_field_boundaries() {
    let project = TestProject::new("editor-highlights");
    let source = "type Pair { value: i64; }\nfn main() {\n    let (value, other) = (1, 2);\n    println(\"🦊\"); println(value);\n    { let value = 7; println(value); }\n    let p = Pair { value };\n    println(p.value);\n    println(value + other);\n}\n";
    let file = project.write("main.hew", source);
    let mut session = RenameSession::new(Some(&project), &[]);
    assert_clean(&session.open(&file, source, 1));
    for (needle, lines) in [
        ("value +", vec![2, 3, 5, 7]),
        ("value = 7", vec![4, 4]),
        ("p.value", vec![5, 6]),
    ] {
        let response = session.request(
            "textDocument/documentHighlight",
            provider_position(&file, source, needle),
        );
        assert!(response["error"].is_null(), "{response}");
        let highlights = response["result"].as_array().expect("highlights");
        assert_eq!(
            highlights
                .iter()
                .map(|highlight| highlight["range"]["start"]["line"].as_u64().unwrap())
                .collect::<Vec<_>>(),
            lines,
            "{response}"
        );
        let text = if needle == "p.value" { "p" } else { "value" };
        for highlight in highlights {
            assert_eq!(range_text(source, &highlight["range"]), text);
        }
    }
    let field_position = position_of(source, "p.value");
    let mut params = provider_position(&file, source, "p.value");
    params["position"]["character"] = json!(field_position["character"].as_u64().unwrap() + 2);
    let fields = session.request("textDocument/documentHighlight", params);
    let highlights = fields["result"].as_array().expect("field highlights");
    assert_eq!(
        highlights
            .iter()
            .map(|highlight| highlight["range"]["start"]["line"].as_u64().unwrap())
            .collect::<Vec<_>>(),
        vec![0, 5, 6],
        "{fields}"
    );
    let none = session.request(
        "textDocument/documentHighlight",
        provider_position(&file, source, "🦊"),
    );
    assert!(
        none["error"].is_null() && none["result"].is_null(),
        "{none}"
    );
}

#[test]
fn lsp_editor_selection_ranges_form_strict_nested_utf16_chains() {
    let project = TestProject::new("editor-selections");
    let source = "fn main() { println(\"🦊\"); let answer = (20 + 22); println(answer); }\n";
    let file = project.write("main.hew", source);
    let mut session = RenameSession::new(Some(&project), &[]);
    assert_clean(&session.open(&file, source, 1));
    let positions = vec![
        position_of(source, "answer);"),
        position_of(source, "22"),
        json!({"line":1,"character":0}),
    ];
    let response = session.request(
        "textDocument/selectionRange",
        json!({"textDocument":{"uri":file_uri(&file)},"positions":positions}),
    );
    assert!(response["error"].is_null(), "{response}");
    let ranges = response["result"].as_array().expect("selection ranges");
    assert_eq!(ranges.len(), positions.len());
    assert_eq!(range_text(source, &ranges[0]["range"]), "answer");
    assert_eq!(range_text(source, &ranges[1]["range"]), "22");
    for (index, selection) in ranges.iter().enumerate() {
        let cursor = position_offset(source, &positions[index]);
        let mut child = None;
        let mut current = selection;
        loop {
            let range = &current["range"];
            let start = position_offset(source, &range["start"]);
            let end = position_offset(source, &range["end"]);
            assert!(start <= cursor && cursor <= end, "{current}");
            if let Some((child_start, child_end)) = child {
                assert!(
                    start <= child_start
                        && child_end <= end
                        && (start, end) != (child_start, child_end)
                );
            }
            child = Some((start, end));
            if current["parent"].is_null() {
                assert_eq!((start, end), (0, source.len()));
                break;
            }
            current = &current["parent"];
        }
    }
}

#[test]
fn lsp_editor_pull_diagnostics_wait_for_changes_and_dependency_refresh() {
    let project = TestProject::new("editor-diagnostics");
    let good = "pub fn value() -> i64 { 42 }\n";
    let dependency = project.write("model.hew", good);
    let source = "import model;\nfn main() { let answer: i64 = model.value(); println(answer); }\n";
    let file = project.write("main.hew", source);
    let mut session = RenameSession::new(Some(&project), &[]);
    assert_clean(&session.open(&dependency, good, 1));
    let push = session.open(&file, source, 1);
    assert_clean(&push);
    let params = json!({"textDocument":{"uri":file_uri(&file)}});
    let first = session.request("textDocument/diagnostic", params.clone());
    assert!(first["error"].is_null(), "{first}");
    assert_eq!(first["result"]["kind"], "full");
    assert_eq!(first["result"]["items"], push["params"]["diagnostics"]);
    let mut previous = params.clone();
    previous["previousResultId"] = first["result"]["resultId"].clone();
    let same = session.request("textDocument/diagnostic", previous.clone());
    assert_eq!(same["result"]["kind"], "unchanged", "{same}");
    session.change_without_waiting(&dependency, "pub fn value() -> string { \"bad\" }\n", 2);
    let bad = session.request("textDocument/diagnostic", previous.clone());
    assert_eq!(bad["result"]["kind"], "full", "{bad}");
    assert!(
        !bad["result"]["items"]
            .as_array()
            .expect("diagnostics")
            .is_empty(),
        "{bad}"
    );
    assert_ne!(bad["result"]["resultId"], first["result"]["resultId"]);
    previous["previousResultId"] = bad["result"]["resultId"].clone();
    let same_bad = session.request("textDocument/diagnostic", previous.clone());
    assert_eq!(same_bad["result"]["kind"], "unchanged", "{same_bad}");
    session.change_without_waiting(&dependency, good, 3);
    let fixed = session.request("textDocument/diagnostic", previous.clone());
    assert_eq!(fixed["result"]["kind"], "full", "{fixed}");
    assert_eq!(fixed["result"]["items"], json!([]));
    previous["previousResultId"] = fixed["result"]["resultId"].clone();
    session.change_without_waiting(&file, &format!("// harmless edit\n{source}"), 2);
    let unchanged = session.request("textDocument/diagnostic", previous);
    assert_eq!(unchanged["result"]["kind"], "unchanged", "{unchanged}");
    let closed_source = "fn main() { undefined_value; }\n";
    let closed = project.write("closed.hew", closed_source);
    let closed_report = session.request(
        "textDocument/diagnostic",
        json!({"textDocument":{"uri":file_uri(&closed)}}),
    );
    assert_eq!(closed_report["result"]["kind"], "full", "{closed_report}");
    assert!(!closed_report["result"]["items"]
        .as_array()
        .expect("closed diagnostics")
        .is_empty());
    let missing = session.request(
        "textDocument/diagnostic",
        json!({"textDocument":{"uri":file_uri(&project.0.join("missing.hew"))}}),
    );
    assert_eq!(missing["error"]["code"], -32602, "{missing}");
}

#[test]
fn lsp_editor_pull_client_receives_diagnostic_refresh_requests() {
    let project = TestProject::new("editor-diagnostic-refresh");
    let file = project.write("main.hew", BAD_SOURCE);
    let uri = file_uri(&file);
    let mut server = ServerProcess {
        child: server_command()
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::null())
            .spawn()
            .expect("spawn hew lsp"),
    };
    let mut stdin = server.child.stdin.take().expect("stdin");
    let rx = spawn_reader(server.child.stdout.take().expect("stdout"));
    send(
        &mut stdin,
        &json!({"jsonrpc":"2.0","id":42,"method":"initialize","params":{
            "processId":null,"capabilities":{"workspace":{"diagnostics":{"refreshSupport":true}}}
        }}),
    );
    let initialized = recv_until(&rx, Instant::now() + SESSION_BUDGET, |m| m["id"] == 42);
    let caps = &initialized["result"]["capabilities"];
    for provider in [
        "typeDefinitionProvider",
        "implementationProvider",
        "documentHighlightProvider",
        "selectionRangeProvider",
    ] {
        assert_eq!(caps[provider], true, "{initialized}");
    }
    assert_eq!(caps["diagnosticProvider"]["interFileDependencies"], true);
    assert_eq!(caps["diagnosticProvider"]["workspaceDiagnostics"], false);
    send(
        &mut stdin,
        &json!({"jsonrpc":"2.0","method":"initialized","params":{}}),
    );
    for (version, source) in [(1, BAD_SOURCE), (2, "fn main() {}\n")] {
        let notification = if version == 1 {
            json!({"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{
                "uri":uri,"languageId":"hew","version":version,"text":source
            }}})
        } else {
            json!({"jsonrpc":"2.0","method":"textDocument/didChange","params":{
                "textDocument":{"uri":uri,"version":version},"contentChanges":[{"text":source}]
            }})
        };
        send(&mut stdin, &notification);
        let refresh = recv_until(&rx, Instant::now() + SESSION_BUDGET, |m| {
            m["method"] == "workspace/diagnostic/refresh"
        });
        send(
            &mut stdin,
            &json!({"jsonrpc":"2.0","id":refresh["id"],"result":null}),
        );
        send(
            &mut stdin,
            &json!({"jsonrpc":"2.0","id":43+version,"method":"textDocument/diagnostic","params":{"textDocument":{"uri":uri}}}),
        );
        let report = recv_until(&rx, Instant::now() + SESSION_BUDGET, |m| {
            m["id"] == 43 + version && m.get("method").is_none()
        });
        assert_eq!(report["result"]["kind"], "full", "{report}");
        assert_eq!(
            report["result"]["items"]
                .as_array()
                .expect("diagnostics")
                .is_empty(),
            version == 2,
            "{report}"
        );
    }
    shutdown(&mut stdin);
}

#[test]
fn lsp_editor_cancelled_pull_and_close_do_not_keep_pending_generations_alive() {
    let project = TestProject::new("editor-diagnostic-cancel-close");
    let good = "fn main() {}\n";
    let file = project.write("main.hew", good);
    let uri = file_uri(&file);
    let mut session = RenameSession::new(Some(&project), &[]);
    assert_clean(&session.open(&file, good, 1));
    let params = json!({"textDocument":{"uri":uri}});
    let initial = session.request("textDocument/diagnostic", params.clone());
    session.change_without_waiting(&file, BAD_SOURCE, 2);
    // A watcher refresh must keep the pending authored buffer, even though
    // the analyzed snapshot and the file on disk still contain `good`.
    send(
        &mut session.stdin,
        &json!({"jsonrpc":"2.0","method":"workspace/didChangeWatchedFiles",
        "params":{"changes":[{"uri":uri,"type":2}]}}),
    );
    let cancelled_id = session.start_request("textDocument/diagnostic", params.clone());
    send(
        &mut session.stdin,
        &json!({"jsonrpc":"2.0","method":"$/cancelRequest","params":{"id":cancelled_id}}),
    );
    let cancelled = session.wait_for_responses(&[cancelled_id]);
    assert_eq!(cancelled["error"]["code"], -32800, "{cancelled}");
    let bad = session.request("textDocument/diagnostic", params.clone());
    assert_eq!(bad["result"]["kind"], "full", "{bad}");
    assert!(
        !bad["result"]["items"]
            .as_array()
            .expect("diagnostics")
            .is_empty(),
        "{bad}"
    );
    session.change_without_waiting(&file, "fn main() { another_missing; }\n", 3);
    send(
        &mut session.stdin,
        &json!({"jsonrpc":"2.0","method":"textDocument/didClose","params":{"textDocument":{"uri":uri}}}),
    );
    let mut previous = params;
    previous["previousResultId"] = initial["result"]["resultId"].clone();
    let closed = session.request("textDocument/diagnostic", previous.clone());
    assert_eq!(closed["result"]["kind"], "full", "{closed}");
    assert_eq!(closed["result"]["items"], json!([]));
    assert_ne!(closed["result"]["resultId"], initial["result"]["resultId"]);
    assert_clean(&session.open(&file, good, 4));
    let reopened = session.request("textDocument/diagnostic", previous);
    assert_eq!(reopened["result"]["items"], json!([]), "{reopened}");
}

#[test]
fn lsp_analysis_context_updates_navigation_and_respects_dirty_documents() {
    let project = TestProject::new("analysis-context");
    let source = "import sdk_services;\nfn main() { assert(sdk_services.answer() == 42); }\n";
    project.write("router.hew", source);
    let main = project.editor_path("router.hew");
    let generated = project.editor_path("sdk_services.hew");
    let generated_uri = file_uri(&generated);
    let mut session = RenameSession::new(Some(&project), &[]);
    let initial = session.open(&main, source, 1);
    assert!(!initial["params"]["diagnostics"]
        .as_array()
        .unwrap()
        .is_empty());
    let context = |text: Option<&str>| {
        json!({"textDocument":{"uri":file_uri(&main)},
        "sources":text.map_or_else(Vec::new, |text| vec![json!({"uri":generated_uri,"text":text})])})
    };
    let diagnostics = |session: &mut RenameSession| {
        let response = session.request(
            "textDocument/diagnostic",
            json!({"textDocument":{"uri":file_uri(&main)}}),
        );
        assert!(response.get("error").is_none(), "{response}");
        response["result"]["items"]
            .as_array()
            .unwrap()
            .iter()
            .filter(|diagnostic| diagnostic["severity"] == 1)
            .cloned()
            .collect::<Vec<_>>()
    };
    let integer = "pub fn answer() -> i32 { 42 }\n";
    let string = "pub fn answer() -> string { \"different context\" }\n";
    let response = session.request("hew/analysisContext", context(Some(integer)));
    assert!(response.get("error").is_none(), "{response}");
    assert!(diagnostics(&mut session).is_empty());
    let position = position_of(source, "answer");
    let definition = session.request(
        "textDocument/definition",
        json!({"textDocument":{"uri":file_uri(&main)},"position":position}),
    );
    assert_eq!(definition["result"]["uri"], generated_uri);
    let completion = session.request(
        "textDocument/completion",
        json!({"textDocument":{"uri":file_uri(&main)},"position":position}),
    );
    assert!(
        completion["result"].to_string().contains("answer"),
        "{completion}"
    );
    session.request("hew/analysisContext", context(Some(string)));
    assert!(!diagnostics(&mut session).is_empty());
    session.open(&generated, integer, 1);
    session.request("hew/analysisContext", context(Some(string)));
    assert!(
        diagnostics(&mut session).is_empty(),
        "authored buffer must win over SDK context"
    );
    session.change_uri_without_waiting(&generated_uri, "pub fn answer() -> bool { true }\n", 2);
    session.request("hew/analysisContext", context(Some(integer)));
    assert!(
        !diagnostics(&mut session).is_empty(),
        "pending dirty buffer must win before debounce"
    );
    send(
        &mut session.stdin,
        &json!({"jsonrpc":"2.0","method":"textDocument/didClose", "params":{"textDocument":{"uri":generated_uri}}}),
    );
    assert!(
        diagnostics(&mut session).is_empty(),
        "closing an authored buffer restores its SDK context"
    );
    session.request("hew/analysisContext", context(None));
    assert!(
        !diagnostics(&mut session).is_empty(),
        "detachment removes generated inputs"
    );
    assert!(
        !generated.exists(),
        "analysis must never write a generated module into the source tree"
    );
}

#[test]
fn lsp_workspace_index_handles_incremental_edits_close_fallback_and_external_disk_changes() {
    let project = TestProject::new("workspace-index-lifecycle");
    let builtins = project.write(
        "std/builtins.hew",
        "pub fn println(value: dyn Display) {}\n",
    );
    let helper_disk = "pub fn disk_helper() -> i64 { 1 }\n";
    let helper = project.write("helper.hew", helper_disk);
    let main_source = concat!(
        "fn main() {\n",
        "    println(1);\n",
        "    disk_helper();\n",
        "    live_helper();\n",
        "    ext_helper();\n",
        "}\n",
    );
    let main = project.write("main.hew", main_source);
    let main_uri = file_uri(&main);
    let helper_uri = file_uri(&helper);
    let builtins_uri = file_uri(&builtins);

    let mut session = RenameSession::new(Some(&project), &[]);
    session.open(&main, main_source, 1);

    let def_at = |session: &mut RenameSession, needle: &str| {
        session.request(
            "textDocument/definition",
            json!({
                "textDocument": {"uri": main_uri},
                "position": position_of(main_source, needle),
            }),
        )
    };

    // 1. Lazy workspace index resolves stdlib `println` and closed disk `disk_helper`.
    assert_eq!(
        def_at(&mut session, "println")["result"]["uri"],
        builtins_uri
    );
    assert_eq!(
        def_at(&mut session, "disk_helper")["result"]["uri"],
        helper_uri
    );
    assert!(def_at(&mut session, "live_helper")["result"].is_null());

    // 2. Open helper.hew and edit in memory without saving to disk.
    let helper_live = "pub fn live_helper() -> i64 { 2 }\n";
    session.open(&helper, helper_disk, 1);
    session.change_uri_without_waiting(&helper_uri, helper_live, 2);
    assert_eq!(
        def_at(&mut session, "live_helper")["result"]["uri"],
        helper_uri
    );
    assert!(def_at(&mut session, "disk_helper")["result"].is_null());

    // 3. Close helper.hew without saving; workspace index falls back to disk.
    send(
        &mut session.stdin,
        &json!({
            "jsonrpc": "2.0",
            "method": "textDocument/didClose",
            "params": {"textDocument": {"uri": helper_uri}},
        }),
    );
    assert!(def_at(&mut session, "live_helper")["result"].is_null());
    assert_eq!(
        def_at(&mut session, "disk_helper")["result"]["uri"],
        helper_uri
    );

    // 4. External disk change (without watcher) refreshes definitions and references.
    let external_helper = "pub fn ext_helper() -> i64 {\n    println(99);\n    3\n}\n";
    std::fs::write(&helper, external_helper).expect("write external helper change");
    assert_eq!(
        def_at(&mut session, "ext_helper")["result"]["uri"],
        helper_uri
    );

    let refs_println = session.request(
        "textDocument/references",
        json!({
            "textDocument": {"uri": main_uri},
            "position": position_of(main_source, "println"),
            "context": {"includeDeclaration": true},
        }),
    );
    let ref_uris: BTreeSet<&str> = refs_println["result"]
        .as_array()
        .expect("workspace references array")
        .iter()
        .filter_map(|loc| loc["uri"].as_str())
        .collect();
    assert!(
        ref_uris.contains(helper_uri.as_str())
            && ref_uris.contains(main_uri.as_str())
            && ref_uris.contains(builtins_uri.as_str()),
        "workspace references must include externally added println call: {refs_println}"
    );

    // 5. Explicit didSave on an open file keeps the cached index consistent.
    send(
        &mut session.stdin,
        &json!({
            "jsonrpc": "2.0",
            "method": "textDocument/didSave",
            "params": {"textDocument": {"uri": main_uri}, "text": main_source},
        }),
    );
    assert_eq!(
        def_at(&mut session, "ext_helper")["result"]["uri"],
        helper_uri
    );
}

#[test]
fn lsp_refreshes_importer_inlays_on_edit_close_and_watched_change() {
    let project = TestProject::new("inlay-refresh");
    let library = "pub fn compute() -> i64 { 1 }";
    let edited = "pub fn compute() -> i64 { sleep(1ms); 2 }";
    let lib = project.write("lib.hew", library);
    let source = "import lib; fn main() { println(lib.compute()); }";
    let main = project.write("main.hew", source);
    let mut session = RenameSession::with_inlay_refresh(Some(&project), &[], true);
    let acknowledge = |session: &mut RenameSession| {
        let refresh = recv_until(&session.rx, Instant::now() + SESSION_BUDGET, |message| {
            message["method"] == "workspace/inlayHint/refresh"
        });
        send(
            &mut session.stdin,
            &json!({"jsonrpc":"2.0","id":refresh["id"],"result":null}),
        );
    };
    session.open(&main, source, 1);
    // The open buffer has the text `main` already read, so only the edit
    // below changes its hints.
    session.open(&lib, library, 1);
    session.change_without_waiting(&lib, edited, 2);
    acknowledge(&mut session);
    send(
        &mut session.stdin,
        &json!({"jsonrpc":"2.0","method":"textDocument/didClose",
        "params":{"textDocument":{"uri":file_uri(&lib)}}}),
    );
    acknowledge(&mut session);
    project.write("lib.hew", edited);
    send(
        &mut session.stdin,
        &json!({"jsonrpc":"2.0","method":"workspace/didChangeWatchedFiles",
        "params":{"changes":[{"uri":file_uri(&lib),"type":2}]}}),
    );
    acknowledge(&mut session);
}

/// Completing an import path offers the modules the import resolver would find.
#[test]
fn lsp_completes_import_paths_with_importable_modules() {
    let project = TestProject::new("import-completion");
    project.write(
        "hew.toml",
        "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
    );
    project.write("routes.hew", "pub fn count() -> i64 { 1 }\n");
    project.write(
        "routes_test.hew",
        "#[test]\nfn counts() { assert(count() == 1); }\n",
    );
    project.write("store/store.hew", "pub fn open() {}\n");
    project.write("store/index.hew", "pub fn find() {}\n");
    project.write("notes/readme.txt", "no modules here\n");
    let source = "import std.net.\nimport \nimport store.\nfn main() {}\n";
    let main = project.write("main.hew", source);
    let mut session = RenameSession::new(Some(&project), &[]);
    session.open(&main, source, 1);
    let mut offered = |line: usize| {
        let character = source.lines().nth(line).unwrap().len();
        let response = session.request(
            "textDocument/completion",
            json!({"textDocument":{"uri":file_uri(&main)},
                "position":{"line":line,"character":character}}),
        );
        response["result"]
            .as_array()
            .unwrap()
            .iter()
            .map(|item| item["label"].as_str().unwrap().to_string())
            .collect::<Vec<_>>()
    };
    let net = offered(0);
    for module in ["dns", "http", "url"] {
        assert!(net.iter().any(|label| label == module), "{net:?}");
    }
    assert!(!net.iter().any(|label| label == "fn"), "{net:?}");
    assert_eq!(offered(1), ["routes", "std", "store"]);
    assert_eq!(offered(2), Vec::<String>::new());
}

#[test]
fn lsp_completion_follows_the_edited_record_receiver_and_match() {
    let project = TestProject::new("typed-completion");
    let source = "type Fee { tax: i64; due: i64; }\nenum Bill { Paid(i64); Pending; }\nfn amount(b: Bill) -> i64 {\n    let fee = Fee { tax: 1, due: 2 };\n    if fee.due == 0 { return 0; }\n    match b { .Paid(n) => n, .Pending => fee.tax, }\n}\n";
    let main = project.write("main.hew", source);
    let mut session = RenameSession::new(Some(&project), &[]);
    session.open(&main, source, 1);
    for (version, (original, replacement, prefix, expected)) in [
        ("due: 2", "", "tax: 1,", vec!["due"]),
        ("due == 0", "== 0", "if fee.", vec!["due", "tax"]),
        ("Paid(n) => n", "", "match b { .", vec!["Paid", "Pending"]),
    ]
    .into_iter()
    .enumerate()
    {
        let draft = source.replace(original, replacement);
        let offset = draft.find(prefix).unwrap() + prefix.len();
        let before = &draft[..offset];
        let uri = file_uri(&main);
        session.buffers.insert(
            uri.clone(),
            (draft.clone(), i32::try_from(version).unwrap() + 2),
        );
        let diagnostics = session.change(&main);
        assert!(!diagnostics["params"]["diagnostics"]
            .as_array()
            .unwrap()
            .is_empty());
        let response = session.request("textDocument/completion",json!({
            "textDocument":{"uri":uri},
            "position":{"line":before.matches('\n').count(),"character":before.rsplit('\n').next().unwrap().len()}
        }));
        let labels = response["result"]
            .as_array()
            .unwrap()
            .iter()
            .map(|item| item["label"].as_str().unwrap())
            .collect::<Vec<_>>();
        assert_eq!(labels, expected, "{draft}");
    }
}
