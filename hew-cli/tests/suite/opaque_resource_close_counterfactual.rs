//! Canonicality of an opaque resource's `close` body is retired: the checker
//! no longer requires a single free call with no other side effects. What
//! still fails closed is ordinary affine discipline inside that body — a
//! `close` that consumes `self` twice is a use-after-move like anywhere else,
//! and a `close` that never consumes `self` leaves its receiver unreleased.

#![cfg(unix)]

use crate::support;

use std::process::Command;

use support::{describe_output, hew_binary, repo_root};

fn write_fixture(dir: &std::path::Path, close_body: &str) -> std::path::PathBuf {
    let module_dir = dir.join("std/encoding");
    std::fs::create_dir_all(&module_dir).expect("create exact owner module path");
    let module = format!(
        r#"
#[resource]
#[opaque]
pub type Value {{}}

impl Value {{
    fn close(consume self) {{
        {close_body}
    }}
}}

extern "C" {{
    fn hew_data_from_null() -> Value;
    fn hew_data_free(consume value: Value);
}}
"#
    );
    std::fs::write(module_dir.join("json.hew"), module).expect("write resource module");
    let root = dir.join("main.hew");
    std::fs::write(&root, "import \"std/encoding/json.hew\";\nfn main() {}\n")
        .expect("write root module");
    root
}

#[test]
fn opaque_close_that_consumes_self_twice_is_rejected() {
    let dir = tempfile::Builder::new()
        .prefix("opaque-close-counterfactual-")
        .tempdir()
        .expect("tempdir");
    let root = write_fixture(
        dir.path(),
        "unsafe { hew_data_free(self) };\n        unsafe { hew_data_free(self) };",
    );

    let output = Command::new(hew_binary())
        .args(["check", root.to_str().expect("source path utf-8")])
        .current_dir(dir.path())
        .env("HEWPATH", repo_root())
        .output()
        .expect("run counterfactual check");
    assert!(
        !output.status.success(),
        "an opaque close that consumes self twice must be rejected"
    );
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        stderr.contains("use of moved value `self`"),
        "expected a use-after-move refusal naming self:\n{}",
        describe_output(&output)
    );
}

/// An opaque receiver has no members to release member-wise, so its own
/// `close` must consume it on every path. A body that never calls the
/// underlying free function leaves the receiver unconsumed and is refused at
/// the receiver.
#[test]
fn opaque_close_that_never_frees_is_rejected() {
    let dir = tempfile::Builder::new()
        .prefix("opaque-close-counterfactual-")
        .tempdir()
        .expect("tempdir");
    let root = write_fixture(dir.path(), r#"println("closed without freeing");"#);

    let output = Command::new(hew_binary())
        .args(["check", root.to_str().expect("source path utf-8")])
        .current_dir(dir.path())
        .env("HEWPATH", repo_root())
        .output()
        .expect("run counterfactual check");
    assert!(
        !output.status.success(),
        "an opaque close that never frees must be rejected"
    );
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        stderr.contains("json.hew:7:22: error[E_OWN_CLOSE_RECEIVER]:")
            && stderr.contains("must consume its receiver on every path through its own `close`"),
        "expected the close-receiver refusal at the receiver:\n{}",
        describe_output(&output)
    );
}
