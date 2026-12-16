//! End-to-end coverage for the three diagnostic channels (V060-DIAG-1):
//! exit code, text prefix, and the `--format json` `channel` field.
//!
//! User is exercised here from the CLI. No `.hew` program on `main` reaches
//! the Internal channel through the CLI (it requires a
//! compiler-invariant failure, not a legal program), so Internal is asserted
//! at unit level instead: see `hew-types/src/error.rs`'s
//! `every_type_error_kind_has_canonical_code_channel_and_doc_summary` for
//! channel classification, and `hew-cli/src/diagnostic.rs`'s
//! `type_diagnostic_channel_prefix_renders_user_limitation_and_internal` for
//! the rendered prefix.

mod support;

use std::fs;
use std::io::{BufRead, BufReader, Read, Write};
use std::ops::Range;
use std::path::Path;
use std::process::{Child, ChildStdin, ChildStdout, Command, Stdio};
use std::sync::mpsc::{self, Receiver, RecvTimeoutError};
use std::time::{Duration, Instant};

use serde_json::{json, Value};
use support::{describe_output, hew_binary, strip_ansi};

fn write_fixture(source: &str) -> (tempfile::TempDir, std::path::PathBuf) {
    let dir = support::tempdir();
    let path = dir.path().join("main.hew");
    fs::write(&path, source).expect("write fixture");
    (dir, path)
}

fn run(args: &[&str]) -> std::process::Output {
    Command::new(hew_binary())
        .args(args)
        .output()
        .expect("hew binary must run")
}

fn parse_json_array(output: &std::process::Output) -> Vec<Value> {
    let stdout = String::from_utf8_lossy(&output.stdout);
    let value: Value = serde_json::from_str(&stdout).unwrap_or_else(|error| {
        panic!(
            "stdout must be a parseable JSON array; parse error: {error}\nstdout:\n{stdout}\n{}",
            describe_output(output)
        )
    });
    value
        .as_array()
        .unwrap_or_else(|| panic!("top-level JSON must be an array; got:\n{stdout}"))
        .clone()
}

/// A plain type error: the User channel. Exit 1, no channel prefix on the
/// rendered text (today's rendering), and `"channel": "user"` in JSON.
const USER_FIXTURE: &str = "fn main() {\n    let x: i64 = \"oops\";\n}\n";

#[test]
fn user_channel_exits_1_with_no_prefix_and_json_channel_user() {
    let (_dir, path) = write_fixture(USER_FIXTURE);

    let text_output = run(&["check", path.to_str().unwrap()]);
    assert_eq!(
        text_output.status.code(),
        Some(1),
        "a User-channel diagnostic must exit 1\n{}",
        describe_output(&text_output),
    );
    let stderr = strip_ansi(&String::from_utf8_lossy(&text_output.stderr));
    assert!(
        !stderr.contains("compiler limitation:") && !stderr.contains("internal compiler error:"),
        "a User-channel diagnostic must carry no channel prefix; got:\n{stderr}",
    );

    let json_output = run(&["check", "--format=json", path.to_str().unwrap()]);
    assert_eq!(json_output.status.code(), Some(1));
    let diagnostics = parse_json_array(&json_output);
    let mismatch = diagnostics
        .iter()
        .find(|d| d["code"] == "E_TYPE_MISMATCH")
        .expect("expected a Mismatch diagnostic");
    assert_eq!(
        mismatch["channel"], "user",
        "a type error's JSON channel field must be \"user\": {mismatch}",
    );
}

// ── 5-surface parity helpers (CLI text, CLI JSON, LSP, WASM/sandbox, Live) ──

struct LspGuard {
    child: Child,
}

impl Drop for LspGuard {
    fn drop(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

fn lsp_send(stdin: &mut ChildStdin, message: &Value) {
    let body = serde_json::to_vec(message).expect("serialize LSP message");
    write!(stdin, "Content-Length: {}\r\n\r\n", body.len()).expect("write LSP header");
    stdin.write_all(&body).expect("write LSP body");
    stdin.flush().expect("flush LSP stdin");
}

fn lsp_read_message(reader: &mut BufReader<ChildStdout>) -> Option<Value> {
    let mut content_length: Option<usize> = None;
    loop {
        let mut line = String::new();
        if reader.read_line(&mut line).ok()? == 0 {
            return None;
        }
        let trimmed = line.trim_end();
        if trimmed.is_empty() {
            break;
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

fn lsp_recv_until<F: Fn(&Value) -> bool>(
    rx: &Receiver<Value>,
    deadline: Instant,
    pred: F,
) -> Value {
    loop {
        let remaining = deadline
            .checked_duration_since(Instant::now())
            .unwrap_or_default();
        match rx.recv_timeout(remaining) {
            Ok(message) if pred(&message) => return message,
            Ok(_) => {}
            Err(RecvTimeoutError::Timeout) => panic!("timed out waiting for LSP message"),
            Err(RecvTimeoutError::Disconnected) => panic!("hew lsp exited before expected message"),
        }
    }
}

fn lsp_publish_diagnostics(path: &Path, source: &str) -> Vec<Value> {
    let mut child = Command::new(hew_binary())
        .arg("lsp")
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::null())
        .spawn()
        .expect("spawn hew lsp");
    let mut stdin = child.stdin.take().expect("lsp stdin");
    let stdout = child.stdout.take().expect("lsp stdout");
    let _guard = LspGuard { child };
    let (tx, rx) = mpsc::channel();
    std::thread::spawn(move || {
        let mut reader = BufReader::new(stdout);
        while let Some(message) = lsp_read_message(&mut reader) {
            if tx.send(message).is_err() {
                break;
            }
        }
    });

    let deadline = Instant::now() + Duration::from_secs(20);
    let uri = url::Url::from_file_path(path)
        .expect("file URI")
        .to_string();

    lsp_send(
        &mut stdin,
        &json!({
            "jsonrpc": "2.0",
            "id": 1,
            "method": "initialize",
            "params": { "processId": null, "rootUri": null, "capabilities": {} }
        }),
    );
    let _ = lsp_recv_until(&rx, deadline, |msg| msg["id"] == 1);
    lsp_send(
        &mut stdin,
        &json!({ "jsonrpc": "2.0", "method": "initialized", "params": {} }),
    );
    lsp_send(
        &mut stdin,
        &json!({
            "jsonrpc": "2.0",
            "method": "textDocument/didOpen",
            "params": {
                "textDocument": {
                    "uri": uri,
                    "languageId": "hew",
                    "version": 1,
                    "text": source
                }
            }
        }),
    );

    let published = lsp_recv_until(&rx, deadline, |msg| {
        msg["method"] == "textDocument/publishDiagnostics" && msg["params"]["uri"] == uri
    });
    lsp_send(
        &mut stdin,
        &json!({ "jsonrpc": "2.0", "id": 99, "method": "shutdown" }),
    );
    lsp_send(&mut stdin, &json!({ "jsonrpc": "2.0", "method": "exit" }));
    published["params"]["diagnostics"]
        .as_array()
        .expect("LSP diagnostics array")
        .clone()
}

fn byte_offset_to_line_col_0based(source: &str, byte_offset: usize) -> (u64, u64) {
    let clamped = byte_offset.min(source.len());
    let prefix = &source[..clamped];
    let line = prefix.bytes().filter(|&b| b == b'\n').count() as u64;
    let line_start = prefix.rfind('\n').map_or(0, |pos| pos + 1);
    let col_utf16: usize = source[line_start..clamped]
        .chars()
        .map(char::len_utf16)
        .sum();
    (line, col_utf16 as u64)
}

fn wasm_phase_for_stage(stage: &str) -> &'static str {
    match stage {
        "hew-parser" => "parse",
        "hew-types" => "typecheck",
        "hew-hir" => "hir",
        "hew-sir" => "sir",
        "hew-compile" => "frontend",
        other => panic!("unexpected stage {other}"),
    }
}

/// Assert identical `(code, channel, stage, byte span)` across all five
/// surfaces: CLI text, CLI `--format=json`, LSP (`hew lsp`), WASM playground +
/// WASM sandbox, and `LiveFrontend`.
#[expect(
    clippy::too_many_arguments,
    clippy::too_many_lines,
    reason = "parity helper compares one fixture across all five compiler surfaces"
)]
fn assert_five_surface_parity(
    fixture_name: &str,
    source: &str,
    live_decls: &str,
    live_call: Option<&str>,
    expected_code: &str,
    expected_channel: &str,
    expected_stage: &str,
    expected_exit: i32,
    expected_help: &[&str],
) {
    let started = Instant::now();
    let (_dir, path) = write_fixture(source);

    // 1. CLI --format=json
    let json_output = run(&["check", "--format=json", path.to_str().unwrap()]);
    assert_eq!(
        json_output.status.code(),
        Some(expected_exit),
        "{fixture_name}: JSON exit mismatch\n{}",
        describe_output(&json_output)
    );
    let json_diags = parse_json_array(&json_output);
    let json_diag = json_diags
        .iter()
        .find(|d| d["code"] == expected_code)
        .unwrap_or_else(|| {
            panic!("{fixture_name}: CLI JSON missing `{expected_code}`: {json_diags:#?}")
        });
    assert_eq!(json_diag["channel"], expected_channel, "{fixture_name}");
    assert_eq!(json_diag["source"], expected_stage, "{fixture_name}");
    let start_byte = usize::try_from(json_diag["span"]["start_byte"].as_u64().unwrap()).unwrap();
    let end_byte = usize::try_from(json_diag["span"]["end_byte"].as_u64().unwrap()).unwrap();
    assert!(
        end_byte > start_byte,
        "{fixture_name}: expected non-empty span in CLI JSON, got {json_diag}"
    );
    let expected_span: Range<usize> = start_byte..end_byte;
    let start_line = json_diag["span"]["start_line"].as_u64().unwrap();
    let start_col = json_diag["span"]["start_col"].as_u64().unwrap();
    let carries_help = |help: &Value| {
        expected_help.iter().all(|line| {
            help.as_array()
                .is_some_and(|lines| lines.iter().any(|l| l == line))
        })
    };
    assert!(
        carries_help(&json_diag["help"]),
        "{fixture_name}: CLI JSON must carry help {expected_help:?}; got {json_diag}"
    );

    // 2. CLI text
    let text_output = run(&["check", path.to_str().unwrap()]);
    assert_eq!(
        text_output.status.code(),
        Some(expected_exit),
        "{fixture_name}: CLI text exit mismatch\n{}",
        describe_output(&text_output)
    );
    let stderr = strip_ansi(&String::from_utf8_lossy(&text_output.stderr));
    assert!(
        !stderr.contains("E_HIR"),
        "{fixture_name}: CLI text must never emit phantom E_HIR:\n{stderr}"
    );
    let expected_loc = format!("{}:{start_line}:{start_col}:", path.display());
    assert!(
        stderr.contains(&expected_loc),
        "{fixture_name}: CLI text must locate `{expected_loc}`; got:\n{stderr}"
    );
    if expected_channel == "limitation" {
        assert!(
            stderr.contains("compiler limitation:"),
            "{fixture_name}: limitation channel must render prefix; got:\n{stderr}"
        );
    } else if expected_channel == "user" {
        assert!(
            !stderr.contains("compiler limitation:")
                && !stderr.contains("internal compiler error:"),
            "{fixture_name}: user channel must carry no channel prefix; got:\n{stderr}"
        );
    }
    for line in expected_help {
        assert!(
            stderr.contains(&format!("= help: {line}")),
            "{fixture_name}: CLI text must render help `{line}`; got:\n{stderr}"
        );
    }
    if expected_stage == "hew-hir" || expected_stage == "hew-sir" {
        assert!(
            stderr.contains(expected_code),
            "{fixture_name}: CLI text must carry canonical code `{expected_code}`; got:\n{stderr}"
        );
    }

    // 3. LSP (`hew lsp` over JSON-RPC)
    let lsp_diags = lsp_publish_diagnostics(&path, source);
    let lsp_diag = lsp_diags
        .iter()
        .find(|d| d["code"] == expected_code)
        .unwrap_or_else(|| panic!("{fixture_name}: LSP missing `{expected_code}`: {lsp_diags:#?}"));
    assert_eq!(lsp_diag["source"], expected_stage, "{fixture_name}");
    assert_eq!(
        lsp_diag["data"]["channel"], expected_channel,
        "{fixture_name}"
    );
    let (lsp_start_line, lsp_start_char) =
        byte_offset_to_line_col_0based(source, expected_span.start);
    let (lsp_end_line, lsp_end_char) = byte_offset_to_line_col_0based(source, expected_span.end);
    assert_eq!(
        lsp_diag["range"],
        json!({
            "start": { "line": lsp_start_line, "character": lsp_start_char },
            "end": { "line": lsp_end_line, "character": lsp_end_char }
        }),
        "{fixture_name}: LSP range disagrees with CLI span"
    );
    let lsp_message = lsp_diag["message"].as_str().unwrap_or_default();
    assert!(
        expected_help.iter().all(|line| lsp_message.contains(line)),
        "{fixture_name}: LSP message must carry help {expected_help:?}; got {lsp_message:?}"
    );

    // 4. WASM playground (`hew_wasm::analyze`) & WASM sandbox (`compile_to_sandbox_bytecode`)
    let expected_phase = wasm_phase_for_stage(expected_stage);
    let pg_raw = hew_wasm::analyze(source).expect("hew_wasm::analyze");
    let pg_json: Value = serde_json::from_str(&pg_raw).expect("parse analyze JSON");
    let pg_diag = pg_json["diagnostics"]
        .as_array()
        .expect("playground diagnostics")
        .iter()
        .find(|d| d["kind"] == expected_code)
        .unwrap_or_else(|| {
            panic!("{fixture_name}: WASM playground missing `{expected_code}`: {pg_json}")
        });
    assert_eq!(pg_diag["channel"], expected_channel, "{fixture_name}");
    assert_eq!(pg_diag["phase"], expected_phase, "{fixture_name}");
    assert_eq!(
        usize::try_from(pg_diag["start_offset"].as_u64().unwrap()).unwrap()
            ..usize::try_from(pg_diag["end_offset"].as_u64().unwrap()).unwrap(),
        expected_span,
        "{fixture_name}: WASM playground span disagrees with CLI span"
    );
    assert!(
        carries_help(&pg_diag["suggestions"]),
        "{fixture_name}: WASM playground must carry help {expected_help:?}; got {pg_diag}"
    );

    let sb = hew_wasm::sandbox::compile_to_sandbox_bytecode(source, None)
        .expect("sandbox compile should return diagnostics rather than error");
    assert!(sb.bytecode.is_none(), "{fixture_name}: sandbox must refuse");
    let sb_diag = sb
        .diagnostics
        .iter()
        .find(|d| d.kind == expected_code)
        .unwrap_or_else(|| {
            panic!(
                "{fixture_name}: WASM sandbox missing `{expected_code}`: {:?}",
                sb.diagnostics
            )
        });
    assert_eq!(sb_diag.channel, expected_channel, "{fixture_name}");
    assert_eq!(sb_diag.phase, expected_phase, "{fixture_name}");
    assert_eq!(
        sb_diag.start_offset..sb_diag.end_offset,
        expected_span,
        "{fixture_name}: WASM sandbox span disagrees with CLI span"
    );
    assert!(
        expected_help
            .iter()
            .all(|line| sb_diag.suggestions.iter().any(|help| help == line)),
        "{fixture_name}: WASM sandbox must carry help {expected_help:?}; got {:?}",
        sb_diag.suggestions
    );

    // 5. Live frontend (`hew_compile::live::frontend::LiveFrontend`)
    let live_dir = support::tempdir();
    let mut live = hew_compile::live::frontend::LiveFrontend::new(
        live_dir.path().to_path_buf(),
        hew_compile::FrontendOptions::default(),
    );
    let session = hew_compile::Session::new(
        hew_compile::SessionTarget::native(),
        hew_compile::DiagnosticPolicy::default(),
    );
    let live_failure = match live.prepare(
        &session,
        live_decls,
        hew_compile::live::frontend::InputKind::Declarations,
    ) {
        Err(hew_compile::live::frontend::Error::Frontend(failure)) => failure,
        Err(other) => panic!("{fixture_name}: unexpected live decl error: {other}"),
        Ok(prepared) => {
            live.commit(prepared, &[]).expect("commit live decls");
            let call = live_call.expect("live_call required when declarations succeed");
            match live.prepare(
                &session,
                call,
                hew_compile::live::frontend::InputKind::Statements,
            ) {
                Err(hew_compile::live::frontend::Error::Frontend(failure)) => failure,
                other => panic!("{fixture_name}: expected live frontend failure, got: {other:?}"),
            }
        }
    };
    let live_diag = live_failure
        .diagnostics
        .iter()
        .find(|d| d.code() == expected_code)
        .unwrap_or_else(|| {
            panic!(
                "{fixture_name}: LiveFrontend missing `{expected_code}`: {:#?}",
                live_failure.diagnostics
            )
        });
    assert_eq!(
        live_diag.channel().as_json_str(),
        expected_channel,
        "{fixture_name}"
    );
    assert_eq!(live_diag.source_stage(), expected_stage, "{fixture_name}");
    assert_eq!(
        live_diag.span(),
        Some(expected_span),
        "{fixture_name}: LiveFrontend span disagrees with CLI span"
    );
    let live_help = match &live_diag.kind {
        hew_compile::FrontendDiagnosticKind::Message(message) => message.help.as_slice(),
        _ => &[],
    };
    assert!(
        expected_help
            .iter()
            .all(|line| live_help.iter().any(|help| help == line)),
        "{fixture_name}: LiveFrontend must carry help {expected_help:?}; got {live_help:?}"
    );

    assert!(
        started.elapsed() < Duration::from_secs(30),
        "{fixture_name}: 5-surface parity check took too long ({:?})",
        started.elapsed()
    );
}

#[test]
fn f1_limit_checker_reports_identical_limitation_across_all_five_surfaces() {
    let decls = "pub fn f<T>(x: T, n: i64) -> i64 {\n    if n == 0 { return 0; }\n    f((x, x), n - 1)\n}\n";
    let source = format!("{decls}fn main() {{ println(f(1, 3)); }}\n");
    assert_five_surface_parity(
        "f1_limit (checker)",
        &source,
        &source,
        None,
        "E_LIMIT_SPECIALIZATION",
        "limitation",
        "hew-types",
        3,
        &[],
    );
}

#[test]
fn f1_limit_sir_reports_identical_limitation_across_all_five_surfaces() {
    let source = "pub fn f<T>(n: i64) -> i64 {\n    if n == 0 { return 0; }\n    f<(T, T)>(n - 1)\n}\nfn main() { println(f<i64>(3)); }\n";
    assert_five_surface_parity(
        "f1_limit_sir (SIR)",
        source,
        source,
        Some("println(f<i64>(3));"),
        "E_LIMIT_SPECIALIZATION",
        "limitation",
        "hew-sir",
        3,
        &[],
    );
}

#[test]
fn c_export_preserves_sir_specialization_diagnostic() {
    let declaration =
        "fn f<T>(n: i64) -> i64 {\n    if n == 0 { return 0; }\n    f<(T, T)>(n - 1)\n}\n";
    let source = format!("{declaration}pub fn entry() -> i64 {{ f<i64>(3) }}\n");
    let (dir, path) = write_fixture(&source);
    let object = dir.path().join("export.o");
    let output = run(&[
        "build",
        "--format=json",
        "--emit-obj",
        "--export-c",
        "entry=hew_entry",
        path.to_str().unwrap(),
        "-o",
        object.to_str().unwrap(),
    ]);
    assert_eq!(
        output.status.code(),
        Some(3),
        "{}",
        describe_output(&output)
    );
    let diagnostics = parse_json_array(&output);
    let diagnostic = diagnostics
        .iter()
        .find(|d| d["code"] == "E_LIMIT_SPECIALIZATION")
        .unwrap_or_else(|| panic!("missing SIR specialization diagnostic: {diagnostics:#?}"));
    assert_eq!(diagnostic["channel"], "limitation");
    assert_eq!(diagnostic["source"], "hew-sir");
    assert_eq!(diagnostic["file"], path.to_str().unwrap());
    let start = usize::try_from(diagnostic["span"]["start_byte"].as_u64().unwrap()).unwrap();
    let end = usize::try_from(diagnostic["span"]["end_byte"].as_u64().unwrap()).unwrap();
    assert_eq!(&source[start..end], declaration);
    assert!(!object.exists() && !object.with_extension("h").exists());
}

#[test]
fn sir_ownership_refusal_reports_identical_diagnostic_across_all_five_surfaces() {
    let decls = "#[resource]\npub type Seat { number: i64; }\nimpl Seat { pub fn close(consume self) { println(self.number); } }\npub fn bad() -> i64 {\n    var seats: Vec<Seat> = [Seat { number: 2 }];\n    var t = 0;\n    for s in seats { t = t + s.number; seats.push(Seat { number: 9 }); }\n    t\n}\n";
    let source = format!("{decls}fn main() {{ println(bad()); }}\n");
    assert_five_surface_parity(
        "E_OWN_CONSUME_BORROWED",
        &source,
        decls,
        Some("println(bad());"),
        "E_OWN_CONSUME_BORROWED",
        "user",
        "hew-sir",
        1,
        &[],
    );
}

/// A generator owns its captures, so a borrowed `fn` parameter it reads has
/// nothing to move in. Every surface carries both accepted rewrites.
#[test]
fn sir_capture_refusal_carries_its_help_across_all_five_surfaces() {
    let decls = "pub gen fn mapped(n: i64, f: fn(i64) -> i64) -> i64 {\n    var i = 0;\n    while i < n {\n        yield f(i);\n        i = i + 1;\n    }\n}\npub fn total(k: i64) -> i64 {\n    var sum = 0;\n    for v in mapped(3, |x: i64| x * k) { sum = sum + v; }\n    sum\n}\n";
    let source = format!("{decls}fn main() {{ println(total(2)); }}\n");
    assert_five_surface_parity(
        "E_OWN_CONSUME_BORROWED capture",
        &source,
        decls,
        Some("println(total(2));"),
        "E_OWN_CONSUME_BORROWED",
        "user",
        "hew-sir",
        1,
        &[
            "declare the parameter `consume f: fn(i64) -> i64` to move it into the generator",
            "or declare it `f: fn[clone](i64) -> i64` so the generator can copy it",
        ],
    );
}

#[test]
fn checker_const_cycle_reports_identical_diagnostic_across_all_five_surfaces() {
    let source = "pub const A: i64 = B;\npub const B: i64 = A;\nfn main() -> i64 { A }\n";
    assert_five_surface_parity(
        "E_CONST_INITIALIZER (constant cycle)",
        source,
        source,
        Some("let _ = A;"),
        "E_CONST_INITIALIZER",
        "user",
        "hew-types",
        1,
        &[],
    );
}

#[test]
fn checker_const_cycle_emits_one_user_diagnostic() {
    let source = "const A: i64 = B;\nconst B: i64 = A;\nfn main() -> i64 { A }\n";
    let (_dir, path) = write_fixture(source);

    let text = run(&["check", path.to_str().unwrap()]);
    let json_out = run(&["check", "--format=json", path.to_str().unwrap()]);
    assert_eq!(text.status.code(), Some(1), "{}", describe_output(&text));
    assert_eq!(
        json_out.status.code(),
        Some(1),
        "{}",
        describe_output(&json_out)
    );

    let stderr = strip_ansi(&String::from_utf8_lossy(&text.stderr));
    let diagnostics = parse_json_array(&json_out);
    let [cycle] = diagnostics.as_slice() else {
        panic!("expected one constant cycle diagnostic in JSON: {diagnostics:#?}");
    };
    assert_eq!(cycle["code"], "E_CONST_INITIALIZER");
    assert_eq!(cycle["source"], "hew-types");
    assert_eq!(cycle["channel"], "user");
    assert_eq!(
        stderr.matches("cyclic constant initializer:").count(),
        1,
        "CLI text must describe the cycle once; got:\n{stderr}"
    );
    assert!(!stderr.contains("E_HIR"), "{stderr}");
}
