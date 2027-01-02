//! `HEW_SEED` selects the scheduler's PRNG seed at `hew_sched_init`.
//!
//! The seed fixes work-stealing victim selection; it does not serialize the
//! OS threads that send and dispatch messages, so cross-actor dispatch order
//! is not part of what a seed replays. Each case runs the helper in a fresh
//! process because the scheduler initializes once per process.

use std::process::{Command, Output};

use hew_runtime::deterministic::hew_deterministic_get_seed;

fn helper(seed: Option<&str>) -> Output {
    let mut command = Command::new(std::env::current_exe().unwrap());
    command
        .env("HEW_WORKERS", "1")
        .env("HEW_DEATH_TEST", "seed_helper")
        .arg("--exact")
        .arg("seed_helper")
        .arg("--nocapture");
    match seed {
        Some(seed) => command.env("HEW_SEED", seed),
        None => command.env_remove("HEW_SEED"),
    };
    let output = command.output().unwrap();
    assert!(output.status.success(), "helper failed: {output:?}");
    output
}

fn reported_seed(output: &Output) -> u64 {
    let stdout = String::from_utf8(output.stdout.clone()).expect("helper output is UTF-8");
    stdout
        .lines()
        .find_map(|line| line.split_once("SEED ").map(|(_, value)| value.to_owned()))
        .unwrap_or_else(|| panic!("helper omitted its scheduler seed: {stdout}"))
        .parse()
        .expect("helper seed is a u64")
}

#[test]
fn hew_seed_env_controls_scheduler_seed() {
    assert_eq!(reported_seed(&helper(Some("42"))), 42);
    assert_eq!(reported_seed(&helper(Some("42"))), 42);

    let unset_a = reported_seed(&helper(None));
    let unset_b = reported_seed(&helper(None));
    assert_ne!(unset_a, 0, "unset HEW_SEED must install a randomized seed");
    assert_ne!(
        unset_a, unset_b,
        "unset HEW_SEED must keep randomized startup"
    );

    let garbage_a = helper(Some("not_a_number"));
    let garbage_b = helper(Some("not_a_number"));
    let stderr = String::from_utf8(garbage_a.stderr.clone()).unwrap();
    assert!(
        stderr.contains("HEW_SEED='not_a_number' not parseable as u64"),
        "malformed HEW_SEED should emit warning, got: {stderr}"
    );
    assert_ne!(
        reported_seed(&garbage_a),
        reported_seed(&garbage_b),
        "malformed HEW_SEED must fall back to randomized startup"
    );
}

#[test]
fn seed_helper() {
    if std::env::var("HEW_DEATH_TEST").map_or(true, |v| v != "seed_helper") {
        return;
    }
    hew_runtime::scheduler::hew_sched_init();
    println!("SEED {}", hew_deterministic_get_seed());
}
