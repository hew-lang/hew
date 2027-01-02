//! Every kind of wait, in every place a program can wait (HEW-SPEC-2026 §5.9).
//! A wait that nothing can end is reported as a stall, and one that something
//! will end is not. An engine that misjudges one pair of the two either hangs
//! or cuts a healthy program.

use crate::support;

use std::path::Path;
use std::process::Command;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::time::Duration;

use support::{
    describe_output, hew_binary, require_codegen, run_bounded_command, try_run_bounded_command,
};

/// Nothing can end these.
const ENDLESS: &[&str] = &[
    "never-recv",
    "never-send",
    "never-select",
    "never-semaphore",
    "never-call",
    "never-stopped",
    "never-mailbox",
    "never-fork",
    "never-generator",
];

/// A timer, another actor or the host ends these.
const ENDING: &[&str] = &[
    "sleep",
    "late-recv",
    "late-send",
    "late-semaphore",
    "late-call",
    "timeout",
    "offload",
    "process",
    "tcp",
];

const PLACES: &[&str] = &[
    "main",
    "task",
    "nested",
    "turn",
    "turn-task",
    "message",
    "message-task",
    "kept",
];

/// The runs need far less. A hung one is killed here.
const TIMEOUT: Duration = Duration::from_secs(30);

fn compile(dir: &Path) -> std::path::PathBuf {
    let binary = hew_testutil::compiled_binary_path(dir, "every_wait");
    let mut command = Command::new(hew_binary());
    command
        .args(["build", support::LINK, "-o"])
        .arg(&binary)
        .arg(support::repo_root().join("tools/hew-cli/tests/fixtures/every_wait.hew"))
        .current_dir(support::repo_root());
    let output = run_bounded_command(command, "hew build every_wait.hew");
    assert!(output.status.success(), "{}", describe_output(&output));
    binary
}

/// What is wrong with the run of `wait` in `place`, if anything.
fn fault(binary: &Path, env: &[(&str, &str)], wait: &str, place: &str) -> Option<String> {
    let endless = ENDLESS.contains(&wait);
    let mut command = Command::new(binary);
    command.args([wait, place]).envs(env.iter().copied());
    let output = match try_run_bounded_command(command, format!("{wait} in {place}"), TIMEOUT) {
        Ok(output) => output,
        Err(error) => return Some(error.to_string()),
    };
    let reported = String::from_utf8_lossy(&output.stderr).contains("hew: program cannot finish: ");
    let went_on = String::from_utf8_lossy(&output.stdout).contains("waited");
    let sound = if endless {
        output.status.code() == Some(1) && reported
    } else {
        output.status.success() && !reported && went_on
    };
    (!sound).then(|| format!("{wait} in {place}: {}", describe_output(&output)))
}

fn check_every_wait(env: &[(&str, &str)]) {
    require_codegen();
    let dir = tempfile::tempdir().expect("temporary directory");
    let binary = compile(dir.path());
    let runs: Vec<_> = ENDLESS
        .iter()
        .chain(ENDING)
        .flat_map(|wait| PLACES.iter().map(move |place| (*wait, *place)))
        .collect();
    let next = AtomicUsize::new(0);
    let faults: Vec<String> = std::thread::scope(|scope| {
        let workers: Vec<_> = (0..4)
            .map(|_| {
                scope.spawn(|| {
                    let mut faults = Vec::new();
                    while let Some((wait, place)) = runs.get(next.fetch_add(1, Ordering::Relaxed)) {
                        faults.extend(fault(&binary, env, wait, place));
                    }
                    faults
                })
            })
            .collect();
        workers
            .into_iter()
            .flat_map(|worker| worker.join().expect("runner"))
            .collect()
    });
    assert!(
        faults.is_empty(),
        "{} of {} runs:\n{}",
        faults.len(),
        runs.len(),
        faults.join("\n")
    );
}

#[test]
fn every_wait_ends_or_is_reported_on_worker_threads() {
    check_every_wait(&[]);
}

#[test]
fn every_wait_ends_or_is_reported_on_the_driver() {
    check_every_wait(&[("HEW_DETERMINISTIC", "schedule=fifo")]);
}
