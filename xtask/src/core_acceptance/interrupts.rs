//! Every program, asked to stop at a moment nobody chose.
//!
//! A test that sends a signal sends it where its author thought of one. Here a
//! seed picks the moment, the signal and the time the program is given, so in
//! time each program is stopped at every step it has.

use std::fmt::Write as _;
use std::path::Path;
use std::time::{Duration, Instant};

use super::{summarise, Case, Profile, Row, Runner};
use crate::command::{run_command, run_signalled, CommandResult};

/// `HEW_SHUTDOWN_WITHIN` for a run. Without one the program may finish its
/// work first, however long that takes, and a second signal ends it.
const WITHIN: [Option<&str>; 3] = [None, Some("1ms"), Some("0ns")];

/// How long a program without a deadline may finish its work before the second
/// signal.
const PATIENCE: Duration = Duration::from_secs(1);

/// How long a program may take to end once it has to.
const GRACE: Duration = Duration::from_secs(20);

struct Interrupt {
    /// Where in the undisturbed run the signal falls, from 0 to 1.
    moment: f64,
    signal: i32,
    within: Option<&'static str>,
}

impl Interrupt {
    fn pick(seed: u64, program: &str) -> Self {
        let mut random = Random::new(seed, program);
        Self {
            moment: random.fraction(),
            signal: if random.draw() >> 63 == 0 {
                libc::SIGINT
            } else {
                libc::SIGTERM
            },
            within: WITHIN[((random.draw() >> 32) % 3) as usize],
        }
    }
}

/// Numbers that a seed picks, different for each program.
pub(super) struct Random(u64);

impl Random {
    pub(super) fn new(seed: u64, program: &str) -> Self {
        Self(
            program
                .bytes()
                .fold(seed, |state, byte| mix(state.wrapping_add(byte.into()))),
        )
    }

    fn draw(&mut self) -> u64 {
        self.0 = mix(self.0);
        self.0
    }

    /// From 0 to 1.
    pub(super) fn fraction(&mut self) -> f64 {
        f64::from((self.draw() >> 32) as u32) / f64::from(u32::MAX)
    }
}

/// One step of splitmix64.
fn mix(state: u64) -> u64 {
    let mut mixed = state.wrapping_add(0x9E37_79B9_7F4A_7C15);
    mixed = (mixed ^ (mixed >> 30)).wrapping_mul(0xBF58_476D_1CE4_E5B9);
    mixed = (mixed ^ (mixed >> 27)).wrapping_mul(0x94D0_49BB_1331_11EB);
    mixed ^ (mixed >> 31)
}

impl Runner<'_> {
    /// Run `row` to its end once for its length, then stop it `--repeat`
    /// times. What a stopped program prints depends on the moment, so only how
    /// it ends is checked: in time, and not by a crash.
    pub(super) fn interrupt(
        &self,
        case: &Case,
        profile: Profile,
        binary: &Path,
        (index, row): (usize, &Row),
        log: &mut String,
    ) -> bool {
        let label = format!("{} profile={} {}", case.id, profile.label(), row.label());
        let command = || self.run_command_for(case, profile, binary, (index, row));
        let started = Instant::now();
        let undisturbed =
            command().and_then(|mut command| run_command(&mut command, self.timeout(case)));
        let length = started.elapsed();
        if !matches!(undisturbed, Ok(CommandResult::Completed { .. })) {
            let _ = writeln!(log, "FAIL {label} class=undisturbed-run {undisturbed:?}");
            return false;
        }

        let first = self.options.noise.unwrap_or(1);
        for run in 0..self.options.repeat as u64 {
            let seed = first.wrapping_add(run);
            let interrupt = Interrupt::pick(seed, &label);
            let after = length.mul_f64(interrupt.moment);
            let result = command().and_then(|mut command| {
                if let Some(within) = interrupt.within {
                    command.env("HEW_SHUTDOWN_WITHIN", within);
                }
                let again = interrupt.within.is_none().then_some(PATIENCE);
                run_signalled(&mut command, interrupt.signal, after, again, GRACE)
            });
            if let Err(problem) = verdict(result) {
                let _ = writeln!(
                    log,
                    "FAIL {label} signal={} after={after:?}/{length:?} within={} {problem}\n\
                     REPLAY make core-interrupts CORE_INTERRUPTS_SEED={seed:#x} CORE_INTERRUPTS_REPEAT=1 CORE_ACCEPTANCE_ARGS='--case {} --opt-level {}'",
                    interrupt.signal,
                    interrupt.within.unwrap_or("none"),
                    case.id,
                    profile.cli_level(),
                );
                return false;
            }
        }
        let _ = writeln!(log, "PASS {label} interrupted={}", self.options.repeat);
        true
    }
}

fn verdict(result: Result<CommandResult, String>) -> Result<(), String> {
    use std::os::unix::process::ExitStatusExt as _;

    let (class, stdout, stderr) = match result? {
        CommandResult::TimedOut { stdout, stderr } => {
            ("class=never-ended".to_string(), stdout, stderr)
        }
        CommandResult::Completed {
            status,
            ended,
            stdout,
            stderr,
        } => match status.signal() {
            // A program also ends by the signal it was sent.
            None | Some(libc::SIGINT | libc::SIGTERM) if !stderr.contains("panicked at") => {
                return Ok(());
            }
            _ => (
                format!("class=program-crash ended=\"{ended}\""),
                stdout,
                stderr,
            ),
        },
    };
    Err(format!(
        "{class}{}{}",
        summarise(&stdout),
        summarise(&stderr)
    ))
}

#[cfg(test)]
mod tests {
    use std::process::Command;
    use std::time::Duration;

    use super::{run_signalled, verdict, Interrupt};

    fn stopped(script: &str) -> Result<(), String> {
        let mut command = Command::new("sh");
        command.args(["-c", script]);
        let moment = Duration::from_millis(200);
        verdict(run_signalled(
            &mut command,
            libc::SIGTERM,
            moment,
            Some(moment),
            Duration::from_secs(2),
        ))
    }

    #[test]
    fn a_program_must_end_and_not_by_a_crash() {
        assert_eq!(stopped("exec sleep 60"), Ok(()));
        assert_eq!(stopped("trap 'exit 1' TERM; sleep 60 & wait"), Ok(()));
        // The first signal lets it finish its work, and the second ends it.
        assert_eq!(
            stopped("trap 'trap - TERM' TERM; while :; do sleep 0.05; done"),
            Ok(())
        );
        let hung = stopped("trap '' TERM; exec sleep 60").unwrap_err();
        assert!(hung.contains("class=never-ended"), "{hung}");
        let crashed = stopped("trap 'kill -SEGV $$' TERM; sleep 60 & wait").unwrap_err();
        assert!(crashed.contains("class=program-crash"), "{crashed}");
    }

    #[test]
    fn a_seed_picks_the_same_stop_again_and_reaches_every_kind() {
        let picks: Vec<_> = (0..64).map(|seed| Interrupt::pick(seed, "a")).collect();
        let again = Interrupt::pick(5, "a");
        assert_eq!(picks[5].moment.to_bits(), again.moment.to_bits());
        assert_eq!(picks[5].within, again.within);
        assert!(picks.iter().any(|pick| pick.moment < 0.1));
        assert!(picks.iter().any(|pick| pick.moment > 0.9));
        for signal in [libc::SIGINT, libc::SIGTERM] {
            assert!(picks.iter().any(|pick| pick.signal == signal));
        }
        for within in super::WITHIN {
            assert!(picks.iter().any(|pick| pick.within == within));
        }
    }
}
