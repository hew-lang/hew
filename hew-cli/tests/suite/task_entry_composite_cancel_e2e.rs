//! #2437 permanent regression coverage: composite-returning `fork`/`await`
//! through the `TaskEntry` adapter, on the standard (non-cancelled) path.
//!
//! These three tests cover the happy path, an owned-field composite, and a
//! task entry whose body contains a loop. They never trigger cancellation,
//! so they prove the cancel-exit path does not disturb the ordinary
//! `return`ed-value path for any of these composite shapes.

use crate::support;

use support::{repo_root, require_codegen, run_bounded_hew_run, strip_ansi};

fn run_fixture_and_assert_expected(fixture: &str) {
    require_codegen();

    let source = repo_root().join(format!("tests/vertical-slice/accept/{fixture}.hew"));
    let expected = std::fs::read_to_string(
        repo_root().join(format!("tests/vertical-slice/accept/{fixture}.expected")),
    )
    .unwrap_or_else(|e| panic!("read {fixture}.expected: {e}"));

    let output = run_bounded_hew_run(&source, repo_root());

    assert!(
        output.status.success(),
        "{fixture} should run cleanly; stdout: {}\nstderr: {}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr),
    );
    let actual = strip_ansi(&String::from_utf8_lossy(&output.stdout));
    assert_eq!(actual, expected, "stdout mismatch for {fixture}");
}

/// `fork`+`await` over a plain scalar-field
/// composite (`type Point { x: i64, y: i64 }`), never cancelled. Must
/// print `x=11 y=22`.
#[test]
fn task_entry_composite_cancel_happy_path_unchanged() {
    run_fixture_and_assert_expected("task_entry_composite_cancel_happy_path");
}

/// `fork`+`await` over a composite with an owned
/// heap field (`type Wrapped { s: string, n: i64 }`). The zero-initialized
/// cancel-path composite never reaches this happy path — this proves the
/// fix does not disturb normal owned-field round-tripping.
#[test]
fn task_entry_composite_cancel_owned_field_round_trips() {
    run_fixture_and_assert_expected("task_entry_composite_cancel_owned_field");
}

/// `compute()` contains a loop, so its `TaskEntry`
/// adapter also carries a loop back-edge cooperate site alongside the
/// function-entry one. The composite cancel-exit handling is per arm, not per
/// cooperate site, so it must generalize here too.
#[test]
fn task_entry_composite_cancel_loop_back_edge_generalizes() {
    run_fixture_and_assert_expected("task_entry_composite_cancel_loop_back_edge");
}
