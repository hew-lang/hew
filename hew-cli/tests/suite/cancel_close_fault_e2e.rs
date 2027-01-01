//! A `close` that fails while unwinding a cancelled frame drops the
//! cancellation marker and becomes the primary reported failure
//! (HEW-SPEC-2026 §3.7.8.4), while pure shutdown cancellation reports no fault.

use crate::support;

use std::process::Command;
use support::{describe_output, hew_binary, require_codegen, run_bounded_command, tempdir};

fn run_case(name: &str, source: &str, opt: &str) -> (Option<i32>, String, String) {
    let directory = tempdir();
    let input = directory.path().join(format!("{name}.hew"));
    std::fs::write(&input, source).unwrap();
    let binary = hew_testutil::compiled_binary_path(directory.path(), &format!("{name}-O{opt}"));

    let mut build = Command::new(hew_binary());
    build
        .args(["build", crate::support::LINK])
        .arg(&input)
        .args(["--opt-level", opt, "-o"])
        .arg(&binary);
    let output = run_bounded_command(build, format!("build {name} O{opt}"));
    assert!(output.status.success(), "{}", describe_output(&output));

    // The program's own timers choose when it shuts down, so its clock decides
    // the outcome and a slow host must not.
    let mut run = Command::new(&binary);
    run.env("HEW_DETERMINISTIC", "");
    let output = run_bounded_command(run, format!("run {name} O{opt}"));
    (
        output.status.code(),
        String::from_utf8_lossy(&output.stdout).into_owned(),
        String::from_utf8_lossy(&output.stderr).into_owned(),
    )
}

#[test]
fn pure_shutdown_cancellation_with_clean_close_reports_no_fault() {
    require_codegen();
    let source = r#"#[resource]
type CleanGuard {
    id: i64;
}

impl CleanGuard {
    fn close(consume self) {
        println("CLEAN_CLOSE");
    }
}

actor Stopper {
    receive fn stop_program() {
        sleep(20ms);
        shutdown(within: 20ms);
    }
}

fn main() {
    let _guard = CleanGuard { id: 1 };
    let stopper = spawn Stopper;
    let _ = mailbox(stopper).stop_program();
    sleep(30s);
}
"#;
    for opt in ["0", "2"] {
        let (code, stdout, stderr) = run_case("clean_cancel_close", source, opt);
        // The shutdown cut itself fails the run with status 1, but `main`'s
        // pure shutdown cancellation must not emit a `hew: failure:` report.
        assert_eq!(
            code,
            Some(1),
            "shutdown cut exits 1 at O{opt}\nstdout:\n{stdout}\nstderr:\n{stderr}"
        );
        assert!(
            stdout.contains("CLEAN_CLOSE\n"),
            "resource close must run on shutdown cancellation at O{opt}\nstdout:\n{stdout}"
        );
        assert!(
            !stderr.contains("hew: failure:"),
            "pure shutdown cancellation must not report a fault at O{opt}\nstderr:\n{stderr}"
        );
    }
}

#[test]
fn failing_close_on_shutdown_cancellation_reports_close_failure_as_primary() {
    require_codegen();
    let source = r#"#[resource]
type FailingGuard {
    id: i64;
}

impl FailingGuard {
    fn close(consume self) {
        panic("close failed on cancel");
    }
}

actor Stopper {
    receive fn stop_program() {
        sleep(20ms);
        shutdown(within: 20ms);
    }
}

fn main() {
    let _guard = FailingGuard { id: 1 };
    let stopper = spawn Stopper;
    let _ = mailbox(stopper).stop_program();
    sleep(30s);
}
"#;
    for opt in ["0", "2"] {
        let (code, stdout, stderr) = run_case("failing_cancel_close", source, opt);
        assert_eq!(
            code,
            Some(1),
            "failing close on shutdown cancellation must exit 1 at O{opt}\nstdout:\n{stdout}\nstderr:\n{stderr}"
        );
        assert!(
            stderr.contains("hew: failure: UserPanic (212)")
                && stderr.contains("close failed on cancel"),
            "failing close must be promoted to primary failure at O{opt}\nstderr:\n{stderr}"
        );
        assert!(
            !stderr.contains("Cancelled") && !stderr.contains("secondary failure"),
            "cancellation marker must be dropped when close fails at O{opt}\nstderr:\n{stderr}"
        );
    }
}

#[test]
fn cancelled_select_loser_with_clean_close_exits_zero() {
    require_codegen();
    let source = r#"import std.stream;

#[resource]
type CleanGuard {
    id: i64;
}

impl CleanGuard {
    fn close(consume self) {
        println("SELECT_CLEAN_CLOSE");
    }
}

fn slow_loser(start: stream.Sink<i64>, gate: stream.Stream<i64>) -> i64 {
    let _guard = CleanGuard { id: 1 };
    start.send(1).expect("started");
    gate.recv();
    0
}

fn fast_winner(started: stream.Stream<i64>) -> i64 {
    started.recv().expect("started");
    7
}

fn main() {
    let (start, started): (stream.Sink<i64>, stream.Stream<i64>) = stream.pipe(0).expect("start");
    let (_hold, gate): (stream.Sink<i64>, stream.Stream<i64>) = stream.pipe(0).expect("gate");
    let value = select {
        v from slow_loser(start, gate) => v,
        v from fast_winner(started) => v,
    };
    println(value);
}
"#;
    for opt in ["0", "2"] {
        let (code, stdout, stderr) = run_case("clean_select_cancel", source, opt);
        assert_eq!(
            code,
            Some(0),
            "pure select cancellation with clean close must exit 0 at O{opt}\nstdout:\n{stdout}\nstderr:\n{stderr}"
        );
        assert_eq!(stdout, "SELECT_CLEAN_CLOSE\n7\n");
        assert!(stderr.is_empty(), "unexpected stderr at O{opt}:\n{stderr}");
    }
}
