//! End-to-end tests for `hew check --show-costs` (text, JSON, WASI) and `--explain-cow` parity.

mod support;

use std::process::Command;

use serde_json::Value;
use support::{describe_output, hew_binary, strip_ansi};

fn write_fixture(name: &str, content: &str) -> (tempfile::TempDir, std::path::PathBuf) {
    let dir = support::tempdir();
    let path = dir.path().join(name);
    std::fs::write(&path, content).expect("write fixture");
    (dir, path)
}

#[test]
#[expect(
    clippy::too_many_lines,
    reason = "verifies text, structured JSON, and plain diagnostic JSON on one fixture"
)]
fn show_costs_text_and_json_cover_waits_copies_and_closes() {
    let source = "\
#[resource]
type Lease {
    id: i64;
}

impl Lease {
    fn close(consume self) {
        println(self.id);
    }
}

actor Printer {
    receive fn print_message(msg: string) -> i64 {
        msg.len()
    }
}

fn work(early: bool) {
    let lease = Lease { id: 1 };
    if early {
        return;
    }
    let printer = spawn Printer;
    let greeting = \"hello\";
    let _ = printer
        .print_message(
            greeting
        );
    println(greeting);
    println(lease.id);
}

fn main() {
    work(false);
}
";
    let (_dir, path) = write_fixture("service.hew", source);
    let path_str = path.to_str().unwrap();

    // 1. Human-readable text output
    let text_out = Command::new(hew_binary())
        .args(["check", "--show-costs", path_str])
        .output()
        .expect("hew binary must run");
    assert!(
        text_out.status.success(),
        "hew check --show-costs failed:\n{}",
        describe_output(&text_out)
    );
    let stdout = strip_ansi(&String::from_utf8_lossy(&text_out.stdout));
    assert!(
        stdout.contains("copy ") && stdout.contains("retain string"),
        "expected retain copy in text output:\n{stdout}"
    );
    assert!(
        stdout.contains("wait — Printer.print_message completion"),
        "expected actor wait in text output:\n{stdout}"
    );
    assert!(
        stdout.contains("close lease — Lease.close, early return"),
        "expected early return close in text output:\n{stdout}"
    );
    assert!(
        stdout.contains("close lease — Lease.close, scope exit"),
        "expected scope exit close in text output:\n{stdout}"
    );

    // 2. Structured JSON output (`--show-costs --format json`)
    let json_out = Command::new(hew_binary())
        .args(["check", "--show-costs", "--format", "json", path_str])
        .output()
        .expect("hew binary must run");
    assert!(
        json_out.status.success(),
        "hew check --show-costs --format json failed:\n{}",
        describe_output(&json_out)
    );
    let json_stdout = String::from_utf8_lossy(&json_out.stdout);
    let parsed: Value = serde_json::from_str(&json_stdout).unwrap_or_else(|err| {
        panic!("invalid JSON from --show-costs --format json: {err}\n{json_stdout}")
    });
    let events = parsed["events"].as_array().expect("events array");
    assert!(parsed["diagnostics"].is_array(), "diagnostics array");
    let ask_line = source
        .lines()
        .position(|l| l.contains("let _ = printer"))
        .unwrap()
        + 1;
    let arg_line = source.lines().position(|l| l.trim() == "greeting").unwrap() + 1;
    assert!(
        events.iter().any(|e| {
            e["category"] == "wait"
                && e["action"] == "actor_ask"
                && e["generated"] == false
                && e["span"]["start_line"]
                    .as_u64()
                    .is_some_and(|line| line >= ask_line as u64 && line < arg_line as u64)
        }),
        "expected multiline ask wait attributed to invocation lines {ask_line}..{arg_line}: {events:#?}"
    );
    assert!(
        events.iter().any(|e| {
            e["category"] == "copy"
                && e["action"] == "retain"
                && e["subject"] == "greeting"
                && e["generated"] == false
        }),
        "expected retain event for live greeting: {events:#?}"
    );
    assert!(
        events.iter().any(|e| {
            e["category"] == "close"
                && e["action"] == "early_return_close"
                && e["subject"] == "lease"
        }),
        "expected early_return_close event: {events:#?}"
    );
    assert!(
        events.iter().any(|e| {
            e["category"] == "close" && e["action"] == "scope_exit_close" && e["subject"] == "lease"
        }),
        "expected scope_exit_close event: {events:#?}"
    );

    // 3. Plain `--format json` without `--show-costs` remains a diagnostic array.
    let plain_json = Command::new(hew_binary())
        .args(["check", "--format", "json", path_str])
        .output()
        .expect("hew binary must run");
    assert!(plain_json.status.success());
    let plain_val: Value =
        serde_json::from_str(&String::from_utf8_lossy(&plain_json.stdout)).unwrap();
    assert!(
        plain_val.is_array(),
        "plain `hew check --format json` must stay a JSON array: {plain_val}"
    );
}

#[test]
fn show_costs_supports_wasi_target_and_composes_with_explain_cow() {
    let source = "\
fn main() {
    let greeting = \"hello\";
    let moved = greeting;
    println(moved);
}
";
    let (_dir, path) = write_fixture("wasi_cost.hew", source);
    let wasi_out = Command::new(hew_binary())
        .args([
            "check",
            "--show-costs",
            "--format",
            "json",
            "--target",
            "wasm32-wasip1",
            path.to_str().unwrap(),
        ])
        .output()
        .expect("hew binary must run");
    assert!(
        wasi_out.status.success(),
        "hew check --show-costs --target wasm32-wasip1 failed:\n{}",
        describe_output(&wasi_out)
    );
    let parsed: Value = serde_json::from_str(&String::from_utf8_lossy(&wasi_out.stdout)).unwrap();
    let events = parsed["events"].as_array().unwrap();
    assert!(
        !events.iter().any(|e| {
            !e["generated"].as_bool().unwrap_or(true)
                && e["category"] == "copy"
                && e["action"] == "retain"
                && e["subject"] == "greeting"
        }),
        "moved dead string must not report retain under WASI either: {events:#?}"
    );

    // Combine `--show-costs` and `--explain-cow` on the shared actor fixture.
    let fixture = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests")
        .join("fixtures")
        .join("explain_cow_actor_sends.hew");
    let combined = Command::new(hew_binary())
        .args([
            "check",
            "--show-costs",
            "--explain-cow",
            fixture.to_str().unwrap(),
        ])
        .output()
        .expect("hew binary must run");
    assert!(
        combined.status.success(),
        "combined check failed:\n{}",
        describe_output(&combined)
    );
    let combined_stdout = strip_ansi(&String::from_utf8_lossy(&combined.stdout));
    assert!(combined_stdout.contains("send -"), "{combined_stdout}");
    assert!(combined_stdout.contains("wait —"), "{combined_stdout}");
}

#[test]
fn show_costs_json_on_error_still_emits_diagnostic_array_and_exits_nonzero() {
    let (_dir, path) = write_fixture("bad.hew", "fn main() { let x: i64 = \"oops\"; }\n");
    let out = Command::new(hew_binary())
        .args([
            "check",
            "--show-costs",
            "--format",
            "json",
            path.to_str().unwrap(),
        ])
        .output()
        .expect("hew binary must run");
    assert_eq!(out.status.code(), Some(1));
    let parsed: Value = serde_json::from_str(&String::from_utf8_lossy(&out.stdout)).unwrap();
    let arr = parsed
        .as_array()
        .expect("error path emits diagnostic array");
    assert!(arr.iter().any(|d| d["code"] == "E_TYPE_MISMATCH"));
}
