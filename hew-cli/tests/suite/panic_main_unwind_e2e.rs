//! `panic()` in main context unwinds with cleanup (hew-lang/hew#3074).
//!
//! The vertical-slice fixture carries the same contract, but that harness is
//! fail-fast and stops at the first unrelated regression, so the drop proof
//! lives here too where it runs on its own.
//!
//! What the observation rests on: `Conn` is a `#[resource]` type whose `close`
//! prints, and it is live when `main` panics. Its output can only appear if the
//! failure traversed the semantic cleanup path. This contract is the same on
//! every native target; a target-specific absence of cleanup is not success.

use crate::support;

use std::path::Path;

use support::{describe_output, repo_root, require_codegen, run_bounded_hew_run, tempdir};

/// `main` panics with a live `#[resource]` binding.
const PANIC_WITH_LIVE_RESOURCE: &str = r#"#[resource]
type Conn {
    fd: i64;
}

impl Conn {
    fn close(consume self) {
        print(self.fd);
        println("");
    }
}

fn main() -> i64 {
    let c: Conn = Conn { fd: 7 };
    println("work");
    panic("boom");
    0
}
"#;

/// The same program without the panic. Counterfactual for the close output:
/// it proves `7` marks a scope exit that ran, not a line the fixture prints
/// unconditionally, and it pins the status difference to the panic alone.
const RETURNS_WITH_LIVE_RESOURCE: &str = r#"#[resource]
type Conn {
    fd: i64;
}

impl Conn {
    fn close(consume self) {
        print(self.fd);
        println("");
    }
}

fn main() -> i64 {
    let c: Conn = Conn { fd: 7 };
    println("work");
    0
}
"#;

fn write_source(dir: &Path, name: &str, source: &str) -> std::path::PathBuf {
    let path = dir.join(name);
    std::fs::write(&path, source).expect("write fixture source");
    path
}

#[test]
fn main_context_panic_runs_the_live_resource_close_and_keeps_the_panic_status() {
    require_codegen();
    let dir = tempdir();
    let source = write_source(
        dir.path(),
        "panic_live_resource.hew",
        PANIC_WITH_LIVE_RESOURCE,
    );

    let output = run_bounded_hew_run(&source, repo_root());

    assert_eq!(
        output.status.code(),
        Some(1),
        "every unrecovered fault exits 1 with the typed stderr line (D440); {}",
        describe_output(&output)
    );

    let stdout = String::from_utf8_lossy(&output.stdout);
    assert_eq!(
        stdout.replace("\r\n", "\n"),
        "work\n7\n",
        "the live resource must close on every native target: {}",
        describe_output(&output)
    );

    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        stderr.contains("boom"),
        "the panic message belongs on stderr; {}",
        describe_output(&output)
    );
    assert!(
        !stderr.contains("panicked at"),
        "the unwind is Hew's, so Rust's default panic hook must stay silent; {}",
        describe_output(&output)
    );
}

#[test]
fn the_same_program_without_a_panic_exits_clean_with_the_same_close_output() {
    require_codegen();
    let dir = tempdir();
    let source = write_source(
        dir.path(),
        "return_live_resource.hew",
        RETURNS_WITH_LIVE_RESOURCE,
    );

    let output = run_bounded_hew_run(&source, repo_root());

    assert_eq!(
        output.status.code(),
        Some(0),
        "the counterfactual returns normally; {}",
        describe_output(&output)
    );
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert_eq!(
        stdout.replace("\r\n", "\n"),
        "work\n7\n",
        "the normal-return close output is what the panic path must match; {}",
        describe_output(&output)
    );
}
