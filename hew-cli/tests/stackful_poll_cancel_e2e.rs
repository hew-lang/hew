//! Stackful safepoints must observe cancellation that arrives while parked
//! (HEW-SPEC-2026 §9, matching coroutine safepoints).

mod support;

use std::process::Command;
use support::{describe_output, hew_binary, require_codegen, run_bounded_command, tempdir};

#[test]
fn stackful_poll_observes_cancellation_arriving_while_parked() {
    require_codegen();
    let source = r#"fn spin_and_mark(limit: i64) -> i64 {
    var i: i64 = 0;
    defer println(f"DEFER_AT:{i}");
    var acc: i64 = 1;
    // The stackful poll runs at iteration `k * 4000 - 2` (3998, 7998, ...).
    // When `park_turn()` yields to `fail_now()`, `fail_now()` cancels the scope
    // while this frame is parked. On resume, `hew_stackful_poll` must observe
    // that cancellation immediately instead of running another 4000 iterations
    // and printing `AFTER_POLL:...`.
    while i < limit {
        if i % 4000 == 3999 {
            println(f"AFTER_POLL:{i}");
        }
        acc = (acc * 1103515245 + 12345 + i) % 2147483647;
        i = i + 1;
    }
    acc
}

fn fail_now() -> i64 {
    defer println("FAIL_DEFER");
    println("FAIL_NOW");
    panic("cancel sibling");
    0
}

fn main() {
    let limit = timestamp.now().unix_secs_floor() * 0 + 200000;
    scope {
        let a = fork spin_and_mark(limit);
        let b = fork fail_now();
        let _ = await a;
        let _ = await b;
    } handle failure {
        println("RECOVERED");
    };
}
"#;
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
        // on its first stackful safepoint (i == 3998), `fail_now` cancels the
        // scope while it is parked, and `spin_and_mark` must unwind immediately
        // on resume at i == 3998 without reaching i == 3999.
        let mut det = Command::new(&binary);
        det.env("HEW_DETERMINISTIC", "");
        let output = run_bounded_command(det, format!("run deterministic stackful poll O{opt}"));
        assert!(output.status.success(), "{}", describe_output(&output));
        assert!(output.stderr.is_empty(), "{}", describe_output(&output));
        assert_eq!(
            String::from_utf8_lossy(&output.stdout),
            "FAIL_NOW\nFAIL_DEFER\nDEFER_AT:3998\nRECOVERED\n",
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
