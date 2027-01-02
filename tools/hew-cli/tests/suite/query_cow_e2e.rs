//! Source-level checks for reports from verified semantic ownership operations.

use crate::support;

use std::path::Path;
use support::{hew_binary, strip_ansi};

#[test]
fn explain_cow_composes_codec_borrows_and_actor_sends() {
    let dir = support::tempdir();
    std::fs::write(
        dir.path().join("packet.hew"),
        r#"
#[wire] pub type Packet { #[serial(key = "id")] value: i64 @1; }
pub fn make(value: i64) -> Packet { Packet { value: value } }
"#,
    )
    .unwrap();
    let file = dir.path().join("codec_send.hew");
    std::fs::write(
        &file,
        r#"
import std.encoding.json;
import packet;
actor Printer { receive fn show(text: string) { println(text); } }
fn main() {
    let printer = spawn Printer;
    println("élève 🦫"); let encoded = json.encode([packet.make(42)]);
    printer.show(encoded).expect("print");
}
"#,
    )
    .unwrap();
    let output = std::process::Command::new(hew_binary())
        .args(["query", "cow", file.to_str().unwrap()])
        .output()
        .unwrap();
    assert!(output.status.success(), "{output:?}");
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        stdout.lines().any(|line| line.contains("codec -")
            && line.contains("Packet")
            && line.contains("Json")),
        "{stdout}"
    );
    assert!(
        stdout
            .lines()
            .any(|line| line.contains("codec plan -") && line.contains("\"id\"")),
        "{stdout}"
    );
    assert!(
        stdout
            .lines()
            .any(|line| line.contains("send -") && line.contains("string")),
        "{stdout}"
    );
}

fn fixture_path() -> std::path::PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests")
        .join("fixtures")
        .join("explain_cow_actor_sends.hew")
}

#[test]
fn explain_cow_distinguishes_retained_transferred_and_bit_copy_arguments() {
    let fixture = fixture_path();
    let fixture_str = fixture.to_str().expect("fixture path is valid UTF-8");

    let output = std::process::Command::new(hew_binary())
        .args(["query", "cow", fixture_str])
        .output()
        .expect("hew binary must run");

    assert!(
        output.status.success(),
        "hew query cow must exit 0 on a valid file\nstdout: {}\nstderr: {}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr),
    );

    let stdout = strip_ansi(&String::from_utf8_lossy(&output.stdout));

    // Collect only the send-entry lines (not the trailing "file: OK" on stderr).
    let send_lines: Vec<&str> = stdout.lines().filter(|l| l.contains("send -")).collect();
    assert_eq!(
        send_lines.len(),
        4,
        "expected exactly 4 send entries in the output, got {}:\n{stdout}",
        send_lines.len()
    );

    let transfer_line = send_lines
        .iter()
        .find(|line| line.ends_with("string: move"))
        .copied();
    assert!(
        transfer_line.is_some(),
        "expected a fresh string ownership transfer, got:\n{stdout}"
    );

    assert!(
        send_lines
            .iter()
            .any(|line| line.contains("string: move (retain)")),
        "expected the still-live string to be retained:\n{stdout}"
    );

    let copy_line = send_lines
        .iter()
        .find(|line| line.contains("i64: move (bit copy)"))
        .copied();
    assert!(
        copy_line.is_some(),
        "expected one bit-copy argument, got:\n{stdout}"
    );

    assert!(
        send_lines
            .iter()
            .any(|line| line.contains("payload 1 bytes: move")),
        "expected the source bytes argument without a metadata operand:\n{stdout}"
    );

    // Every entry must name the fixture file.
    let fixture_name = fixture
        .file_name()
        .and_then(|n| n.to_str())
        .unwrap_or("explain_cow_actor_sends.hew");
    for line in &send_lines {
        assert!(
            line.contains(fixture_name) || line.contains(fixture_str),
            "entry must name the fixture file, got: {line:?}"
        );
    }
}

/// `hew query cow` produces no send lines when the file has no
/// actor sends.
#[test]
fn explain_cow_no_sends_produces_no_send_lines() {
    let dir = support::tempdir();
    let file = dir.path().join("no_sends.hew");
    std::fs::write(&file, "fn main() {\n    let x = 1 + 2;\n}\n").expect("write fixture");

    let output = std::process::Command::new(hew_binary())
        .args(["query", "cow", file.to_str().unwrap()])
        .output()
        .expect("hew binary must run");

    assert!(
        output.status.success(),
        "hew query cow must succeed on a file with no actors\nstdout: {}\nstderr: {}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr),
    );

    let stdout = strip_ansi(&String::from_utf8_lossy(&output.stdout));
    let send_lines: Vec<&str> = stdout.lines().filter(|l| l.contains("send -")).collect();
    assert!(
        send_lines.is_empty(),
        "no actor sends: expected no send lines in output, got: {send_lines:?}"
    );
}

#[test]
fn json_lists_each_decision_with_its_position_and_no_second_document() {
    let output = std::process::Command::new(hew_binary())
        .args(["query", "cow", "--format", "json"])
        .arg(fixture_path())
        .output()
        .expect("hew binary must run");
    assert!(output.status.success(), "{output:?}");
    let report: serde_json::Value = serde_json::from_slice(&output.stdout).expect("one document");
    assert_eq!(report["schema"], "hew.query/1");
    let sends: Vec<_> = report["decisions"]
        .as_array()
        .expect("decisions")
        .iter()
        .filter(|decision| decision["kind"] == "send")
        .collect();
    assert_eq!(sends.len(), 4, "{report}");
    assert!(sends.iter().all(|send| send["line"].as_u64() > Some(1)));
    assert!(sends.iter().any(|send| send["type"] == "string"
        && send["action"] == "move"
        && send["preparation"] == "retain"));

    let dir = support::tempdir();
    let broken = dir.path().join("broken.hew");
    std::fs::write(&broken, "fn main() { let x: i64 = \"no\"; }\n").expect("write fixture");
    let output = std::process::Command::new(hew_binary())
        .args(["query", "cow", "--format", "json"])
        .arg(&broken)
        .output()
        .expect("hew binary must run");
    assert_eq!(output.status.code(), Some(1));
    let report: serde_json::Value = serde_json::from_slice(&output.stdout).expect("one document");
    assert_eq!(report["diagnostics"][0]["code"], "E_TYPE_MISMATCH");
}
