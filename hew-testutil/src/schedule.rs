//! Seeded schedules for programs a repeated test runs.
//!
//! A repeated run explores orders instead of loading the host: each run puts
//! the program on the runtime's deterministic driver under another seed, and
//! the seed alone replays it.

use std::ffi::OsStr;
use std::path::Path;
use std::process::Command;

/// The variable that puts a compiled program on the deterministic driver.
pub const DETERMINISTIC_ENV: &str = "HEW_DETERMINISTIC";

/// Virtual milliseconds the clock may run ahead of a program's ready work.
///
/// A program that claims to run on worker threads meets hosts that take this
/// long to run a ready thread, so its short deadlines may pass first. A
/// deadline longer than this never expires only because work was slow to start.
pub const HOST_LAG_MS: u64 = 100;

/// The same for a program that may expect nothing of how soon its work runs:
/// any wait of up to this long may end between two of its steps.
pub const STARVED_LAG_MS: u64 = 3000;

/// What the exploring clock may do while the program's work is ready.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Clock {
    /// Time stands still, as the program's own deterministic run promises.
    Exact,
    /// Time may run ahead, as on a host that is slow to run ready threads.
    Lagging,
    /// Time may run far ahead, as on a host with hardly any processor time.
    Starved,
}

impl Clock {
    /// How a report names the clock.
    #[must_use]
    pub fn label(self) -> &'static str {
        match self {
            Self::Exact => "exact",
            Self::Lagging => "lagging",
            Self::Starved => "starved",
        }
    }
}

/// The driver configuration that runs a program under `seed`.
#[must_use]
pub fn seeded(seed: u64, clock: Clock) -> String {
    match clock {
        Clock::Exact => format!("schedule=random,seed={seed:#x}"),
        Clock::Lagging => format!("schedule=random,seed={seed:#x},lag={HOST_LAG_MS}"),
        Clock::Starved => format!("schedule=random,seed={seed:#x},lag={STARVED_LAG_MS}"),
    }
}

/// Parse a seed as decimal or `0x` hexadecimal.
#[must_use]
pub fn parse_seed(text: &str) -> Option<u64> {
    match text.strip_prefix("0x") {
        Some(hex) => u64::from_str_radix(hex, 16).ok(),
        None => text.parse().ok(),
    }
}

/// The first seed of a run that explores schedules.
pub const SEED_ENV: &str = "HEW_TEST_SEED";

/// The directory where a test leaves a file named for it once one of its
/// programs has run under a seed.
pub const SEEDED_TESTS_ENV: &str = "HEW_TEST_SEEDED_TESTS";

/// Put the program `command` runs on this run's seeded schedule, when a run
/// explores schedules. Returns whether it did.
///
/// The seed is `HEW_TEST_SEED` plus nextest's stress-run index. A test says
/// what it needs through `HEW_DETERMINISTIC` on its command: left alone, the
/// program claims to run on worker threads and gets a lagging clock; set empty,
/// it owns the driver's exact clock; removed, or naming a schedule of its own,
/// it stays as the test wrote it.
pub(crate) fn seed(command: &mut Command) -> bool {
    let Some(first) = std::env::var_os(SEED_ENV) else {
        return false;
    };
    if !runs_a_program(command) {
        return false;
    }
    let Some(clock) = requested_clock(command) else {
        return false;
    };
    let first = first
        .to_str()
        .and_then(parse_seed)
        .unwrap_or_else(|| panic!("{SEED_ENV} must be a seed, got {}", first.display()));
    let run = std::env::var("NEXTEST_STRESS_CURRENT")
        .ok()
        .and_then(|index| index.parse().ok())
        .unwrap_or(0);
    let seed = first.wrapping_add(run);
    let schedule = seeded(seed, clock);
    eprintln!("seed {seed:#x}: {DETERMINISTIC_ENV}={schedule} {command:?}");
    command.env(DETERMINISTIC_ENV, schedule);
    true
}

/// Whether the compiler's diagnostics refuse to put a program on the driver:
/// it reaches a socket, a process or a foreign call, or makes an indirect call
/// that might.
#[must_use]
pub fn refused(diagnostics: &str) -> bool {
    diagnostics.contains("error[E_DETERMINISTIC_")
}

/// Take `command` off the seeded schedule again.
pub(crate) fn unseed(command: &mut Command) {
    eprintln!("the program needs its host, so no seed applies: {command:?}");
    command.env_remove(DETERMINISTIC_ENV);
}

/// Record that the running test had a program under a seed.
pub(crate) fn record() {
    if let (Some(directory), Ok(binary), Ok(test)) = (
        std::env::var_os(SEEDED_TESTS_ENV),
        std::env::var("NEXTEST_BINARY_ID"),
        std::env::var("NEXTEST_TEST_NAME"),
    ) {
        let record = Path::new(&directory).join(record_name(&binary, &test));
        std::fs::write(&record, "")
            .unwrap_or_else(|error| panic!("record a seeded test {}: {error}", record.display()));
    }
}

/// The file name that records one seeded test.
#[must_use]
pub fn record_name(binary: &str, test: &str) -> String {
    format!("{binary} {test}")
        .replace("::", "+")
        .replace('/', "%")
}

/// Whether `command` runs a compiled Hew program: the program itself, or
/// `hew run`. Every other tool a test spawns is left alone.
fn runs_a_program(command: &Command) -> bool {
    let program = Path::new(command.get_program());
    if program.file_stem() == Some(OsStr::new("hew")) {
        return command.get_args().next() == Some(OsStr::new("run"));
    }
    program.is_absolute()
}

/// The clock the test's command leaves to the explorer.
fn requested_clock(command: &Command) -> Option<Clock> {
    match command
        .get_envs()
        .find(|(name, _)| *name == OsStr::new(DETERMINISTIC_ENV))
    {
        None => Some(Clock::Lagging),
        Some((_, Some(config))) if config.is_empty() => Some(Clock::Exact),
        Some(_) => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_command_says_which_clock_its_program_can_take() {
        let program = std::env::current_exe().unwrap();
        let mut command = Command::new(&program);
        assert_eq!(requested_clock(&command), Some(Clock::Lagging));
        command.env(DETERMINISTIC_ENV, "");
        assert_eq!(requested_clock(&command), Some(Clock::Exact));
        command.env(DETERMINISTIC_ENV, "schedule=fifo");
        assert_eq!(requested_clock(&command), None);
        command.env_remove(DETERMINISTIC_ENV);
        assert_eq!(requested_clock(&command), None);
    }

    #[test]
    fn only_compiled_programs_and_hew_run_are_seeded() {
        let mut build = Command::new("/opt/hew/bin/hew");
        build.args(["build", "run"]);
        assert!(!runs_a_program(&build));
        let mut run = Command::new("/opt/hew/bin/hew");
        run.arg("run");
        assert!(runs_a_program(&run));
        assert!(!runs_a_program(&Command::new("clang")));
        assert!(runs_a_program(&Command::new(
            std::env::current_exe().unwrap()
        )));
    }
}
