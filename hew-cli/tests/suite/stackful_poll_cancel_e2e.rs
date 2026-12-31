//! Stackful safepoints must observe cancellation that arrives while parked
//! (HEW-SPEC-2026 §9, matching coroutine safepoints).

use crate::support;

use std::process::Command;
use support::{describe_output, hew_binary, require_codegen, run_bounded_command, tempdir};

#[test]
fn stackful_poll_observes_cancellation_arriving_while_parked() {
    require_codegen();
    let source = r#"fn spin_and_mark() -> i64 {
    var i: i64 = 0;
    defer println(f"DEFER_AT:{i}");
    // A native worker can start before the parent enqueues the sibling.
    // Only cancellation can finish this turn, regardless of that head start.
    // The first poll runs at iteration 3998 on a target that switches
    // stacks, and 3997 on one that lowers this function as a coroutine.
    // When `park_turn()` yields to `fail_now()`, `fail_now()` cancels the scope
    // while this frame is parked. On resume, `hew_stackful_poll` must observe
    // that cancellation immediately instead of running another 4000 iterations
    // and printing `AFTER_POLL:...`.
    loop {
        if i % 4000 == 3999 {
            println(f"AFTER_POLL:{i}");
        }
        i = i + 1;
    }
}

fn fail_now() -> i64 {
    defer println("FAIL_DEFER");
    println("FAIL_NOW");
    panic("cancel sibling");
    0
}

fn main() {
    scope {
        let a = fork spin_and_mark();
        let b = fork fail_now();
        let _ = await a;
        let _ = await b;
    } handle failure {
        println("RECOVERED");
    };
}
"#;
    // A target that switches stacks counts this function's polls on the
    // worker's countdown: its entry and 3998 iterations spend the 4000-tick
    // budget, the last at i == 3998. Elsewhere `spin_and_mark` runs as a
    // child coroutine on its fork's invocation countdown, where the fork
    // body's entry safepoint spends one more tick, so the poll fires at
    // i == 3997. This matches `hew_cabi::stack_switch::stackful_polls`.
    let first_poll = if cfg!(all(
        any(target_arch = "x86_64", target_arch = "aarch64"),
        any(
            target_os = "linux",
            target_os = "macos",
            target_os = "freebsd"
        ),
    )) {
        3998
    } else {
        3997
    };
    let directory = tempdir();
    let input = directory.path().join("stackful_poll_cancel.hew");
    std::fs::write(&input, source).unwrap();
    for opt in ["0", "2"] {
        let binary = hew_testutil::compiled_binary_path(directory.path(), &format!("poll-{opt}"));
        let mut build = Command::new(hew_binary());
        build
            .arg("build")
            .arg(&input)
            .args(["--opt-level", opt, "-o"])
            .arg(&binary);
        let output = run_bounded_command(build, format!("build stackful poll cancel O{opt}"));
        assert!(output.status.success(), "{}", describe_output(&output));

        // Under the deterministic single-threaded driver, `spin_and_mark` parks
        // on its first safepoint, `fail_now` cancels the scope while it is
        // parked, and `spin_and_mark` must unwind immediately on resume at
        // that same iteration.
        let mut det = Command::new(&binary);
        det.env("HEW_DETERMINISTIC", "");
        let output = run_bounded_command(det, format!("run deterministic stackful poll O{opt}"));
        assert!(output.status.success(), "{}", describe_output(&output));
        assert!(output.stderr.is_empty(), "{}", describe_output(&output));
        assert_eq!(
            String::from_utf8_lossy(&output.stdout),
            format!("FAIL_NOW\nFAIL_DEFER\nDEFER_AT:{first_poll}\nRECOVERED\n"),
            "stackful poll missed cancellation arriving while parked (deterministic O{opt})"
        );

        // On the native single-worker scheduler (`HEW_WORKERS=1`), once
        // `FAIL_DEFER` runs while `spin_and_mark` is parked, no `AFTER_POLL:`
        // line may follow before `DEFER_AT:`.
        let mut worker = Command::new(&binary);
        worker.env("HEW_WORKERS", "1");
        let output = run_bounded_command(worker, format!("run single-worker stackful poll O{opt}"));
        assert!(output.status.success(), "{}", describe_output(&output));
        assert!(output.stderr.is_empty(), "{}", describe_output(&output));
        let stdout = String::from_utf8_lossy(&output.stdout);
        let lines: Vec<&str> = stdout.lines().collect();
        let fail_defer_idx = lines
            .iter()
            .position(|line| *line == "FAIL_DEFER")
            .unwrap_or_else(|| panic!("missing FAIL_DEFER at O{opt}:\n{stdout}"));
        assert!(
            lines
                .get(fail_defer_idx + 1)
                .is_some_and(|line| line.starts_with("DEFER_AT:")),
            "stackful poll executed past its resumed safepoint after cancellation at O{opt}:\n{stdout}"
        );
        assert_eq!(
            lines.last().copied(),
            Some("RECOVERED"),
            "scope did not recover at O{opt}:\n{stdout}"
        );
    }
}
