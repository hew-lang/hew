//! Repeat selected nextest tests, each time under another seeded schedule.
//!
//! `hew_testutil::schedule` puts every program the tests run through the shared
//! command runner on the deterministic driver; this command chooses the seeds,
//! and says which of the selected tests never reached it.

use std::process::Command;

use hew_testutil::schedule;

use crate::command::{requests, run_attached};
use crate::ratchet;

type Result<T> = std::result::Result<T, String>;

const DEFAULT_COUNT: u64 = 50;

pub(crate) fn usage() -> String {
    [
        "usage: cargo xtask test-schedules [--count N] [--seed S] -- <nextest options>",
        "",
        "  --count N  run each test under N seeded schedules (default: 50, or 1 with --seed)",
        "  --seed S   the first seed; a failure names its own",
    ]
    .join("\n")
}

#[derive(Debug, PartialEq, Eq)]
struct Options<'a> {
    count: u64,
    seed: u64,
    selection: &'a [String],
}

fn parse(args: &[String]) -> Result<Options<'_>> {
    let split = args.iter().position(|arg| arg == "--").ok_or_else(usage)?;
    let (own, selection) = (&args[..split], &args[split + 1..]);
    let (mut count, mut seed) = (None, None);
    for pair in own.chunks(2) {
        match pair {
            [flag, value] if flag == "--count" => {
                count = Some(
                    value
                        .parse()
                        .ok()
                        .filter(|count| *count > 0)
                        .ok_or_else(|| {
                            format!("--count must be a positive integer, got {value:?}")
                        })?,
                );
            }
            [flag, value] if flag == "--seed" => {
                seed = Some(schedule::parse_seed(value).ok_or_else(|| {
                    format!("--seed must be a decimal or 0x hexadecimal integer, got {value:?}")
                })?);
            }
            _ => return Err(usage()),
        }
    }
    Ok(Options {
        count: count.unwrap_or(if seed.is_some() { 1 } else { DEFAULT_COUNT }),
        seed: seed.unwrap_or(1),
        selection,
    })
}

pub(crate) fn run(args: &[String]) -> Result<()> {
    let options = parse(args)?;
    let selected = select(options.selection)?;
    let records =
        tempfile::tempdir().map_err(|error| format!("create seeded test records: {error}"))?;
    println!(
        "test-schedules: {} tests, seeds {:#x}..={:#x}; programs run on the deterministic driver, \
         and the clock may run up to {} ms ahead of ready work",
        selected.len(),
        options.seed,
        options.seed.wrapping_add(options.count - 1),
        schedule::HOST_LAG_MS,
    );
    requests::install()?;
    let mut nextest = Command::new("cargo");
    nextest
        .args(["nextest", "run", "--no-fail-fast", "--no-tests", "fail"])
        .args(["--stress-count", &options.count.to_string()])
        .args(options.selection)
        .env(schedule::SEED_ENV, format!("{:#x}", options.seed))
        .env(schedule::SEEDED_TESTS_ENV, records.path());
    let status = run_attached(&mut nextest)?;
    if let Some(signal) = requests::latest() {
        drop(records);
        requests::end_by(signal);
    }
    let unseeded: Vec<_> = selected
        .iter()
        .filter(|(binary, test)| {
            !records
                .path()
                .join(schedule::record_name(binary, test))
                .exists()
        })
        .collect();
    for (binary, test) in &unseeded {
        println!(
            "UNSEEDED {binary} {test}: ran {} times on host threads",
            options.count
        );
    }
    println!(
        "test-schedules: {} of {} tests ran their programs under seeded schedules",
        selected.len() - unseeded.len(),
        selected.len(),
    );
    if !status.is_some_and(|status| status.success()) {
        return Err(
            "a test failed; its output names the seed, and `--seed` replays it".to_string(),
        );
    }
    if unseeded.len() == selected.len() {
        return Err("no selected test runs a program a seed can schedule".to_string());
    }
    Ok(())
}

/// The binary id and name of every test the nextest options select.
fn select(selection: &[String]) -> Result<Vec<(String, String)>> {
    let output = Command::new("cargo")
        .args(["nextest", "list", "--message-format", "json"])
        .args(selection)
        .stderr(std::process::Stdio::inherit())
        .output()
        .map_err(|error| format!("run cargo nextest list: {error}"))?;
    if !output.status.success() {
        return Err("cargo nextest list failed".to_string());
    }
    let text = String::from_utf8(output.stdout)
        .map_err(|error| format!("nextest inventory is not UTF-8: {error}"))?;
    ratchet::selected_tests(&text)
}
