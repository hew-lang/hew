//! Launch the same isolated package builds and live worker demo as the guide.

use crate::support;

use std::process::Command;

fn check_demo(args: &[&str], events: &[&str]) {
    let compiler = std::env::var_os("HEW_DIST_E2E_HEW_BIN").map_or_else(
        || {
            support::require_codegen();
            support::hew_binary()
        },
        std::path::PathBuf::from,
    );
    let root = support::repo_root();
    let mut command = Command::new(
        std::env::var_os("PYTHON")
            .unwrap_or_else(|| if cfg!(windows) { "python" } else { "python3" }.into()),
    );
    command
        .arg(root.join("examples/distributed/closed_worker/run.py"))
        .arg("--hew")
        .arg(compiler)
        .args(args)
        .env(
            "HEW_STD",
            std::env::var_os("HEW_STD").unwrap_or_else(|| root.join("std").into_os_string()),
        );
    let output = support::try_run_bounded_command(
        command,
        "closed worker demo",
        std::time::Duration::from_mins(5),
    )
    .expect("launch the closed worker example with Python 3");
    assert!(
        output.status.success(),
        "{}",
        support::describe_output(&output)
    );
    let transcript = String::from_utf8(output.stdout).unwrap();
    for &expected in events {
        assert_eq!(
            transcript.lines().filter(|line| *line == expected).count(),
            1,
            "{transcript}"
        );
    }
}

#[test]
fn closed_worker_recovers_an_interrupted_job_and_checks_upgrades() {
    check_demo(
        &[],
        &[
            "CHECK B for coordinator: compatible",
            "CHECK upgraded for coordinator: compatible",
            "CHECK B for next: missing service operation `Worker.capacity`",
            "CHECK upgraded for next: compatible",
            "CHECK incompatible for coordinator: changed tag of `Operand.value` from @1 to @9",
            "CHECK fallible for coordinator: added `fails string`",
            "READY coordinator",
            "DONE A 1 16",
            "DONE B 2 25",
            "IN_FLIGHT A 3",
            "RETRY 3",
            "DONE B 3 36",
            "DONE B 4 49",
            "REFUSED incompatible",
            "REFUSED fallible",
            "DONE upgraded 5 64",
            "DONE B 6 81",
            "READY next",
            "REFUSED B missing capacity",
            "DONE capacity=1 7 100",
            "DONE upgraded 8 121",
            "STOP B calls=8",
            "STOP upgraded calls=6",
            "STOP incompatible calls=0",
            "STOP fallible calls=0",
        ],
    );
}

#[test]
fn a_drained_view_stays_revoked_across_reconnect() {
    check_demo(
        &["--retire"],
        &[
            "IN_FLIGHT original 9",
            "DRAIN original outstanding=1",
            "DONE updated 10 100",
            "DONE original 9 81",
            "DECLINED original draining",
            "RETIRED original outstanding=0",
            "REFUSED original revoked",
            "REFUSED original after reconnect attempts=2",
            "DONE updated 11 121",
            "STOP provider original-attempts=2 worker-calls=4",
        ],
    );
}

#[test]
fn a_committed_reservation_survives_a_lost_reply_and_rollback() {
    check_demo(
        &["--recover"],
        &[
            "REFUSED warehouse missing available",
            "QUEUED 27",
            "BUSY 30",
            "COMMITTED warehouse 27",
            "UNKNOWN 27",
            "RECOVERING depth=2",
            "RECOVERED 27 left=8",
            "RESERVED 28 left=5",
            "RECOVERED 29 left=4",
            "REPLAYED 27 left=8",
            "RESTORED 30 left=3",
            "ORIGINAL 31 left=2",
            "QUEUED 31",
            "BUSY 33",
            "UPDATED 32 left=1",
            "REPLAYED 31 left=2",
            "QUEUED 33",
            "DEAD previous warehouse",
            "RESTORED 33 left=0",
            "REPLAYED 32 left=1",
            "Full inbox: 2 pending, 16 refused",
        ],
    );
}
