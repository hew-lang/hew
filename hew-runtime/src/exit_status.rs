//! Process exit-status authority for a Hew runtime program.
//!
//! ## Why this module exists
//!
//! An actor fault that no supervisor recovered must make the process exit
//! non-zero. That is a property of the RUN, not of the shutdown path taken to
//! end it, so it lives here as one authority every termination path consults —
//! `hew_shutdown_wait`, the native `main`-return epilogue, the synthetic cancel
//! return, and the `exit()` builtin alike.
//!
//! ## Fault records
//!
//! A supervised crash opens one record at the crash site, before anyone hears
//! of it. An open record counts as failing. Its supervisor tree
//! (`supervision`) owns it from then on and settles it with exactly one
//! ruling, once that ruling has taken effect: a crash is [`Handled`] when the
//! restart that answers it has put every role back, not when it was decided.
//!
//! - [`Accepted`] is a ruling the program declared: a `temporary` child is
//!   never restarted, and an `#[on(crash)]` hook that answers `GiveUp` chose
//!   to leave the child down. Neither fails the run.
//! - [`Unrecovered`] is terminal: no later ruling on another record retracts
//!   it. A spent restart budget and a restart that was cut end here.
//! - A record whose ruling never arrives, as when an immediate shutdown joins
//!   the workers first, stays open and so fails the run.
//!
//! An unsupervised crash creates no record. Nothing can rule on it, so it is
//! unrecovered at once.
//!
//! [`Handled`]: FaultRuling::Handled
//! [`Accepted`]: FaultRuling::Accepted
//! [`Unrecovered`]: FaultRuling::Unrecovered
//!
//! ## The final exit code
//!
//! [`final_exit_code`] is the one place the status becomes a number:
//!
//! ```text
//! user_code = main's code, else the first non-zero shutdown(code:), else 0
//! final     = user_code    if user_code != 0
//!           = 1            if any record is Open or Unrecovered, the program
//!                          stalled, a shutdown deadline cancelled work, or a
//!                          cancelled actor never yielded
//!           = 0            otherwise
//! ```
//!
//! A deliberate non-zero code the program chose is never overwritten — it is
//! already a failure and carries more information than `1`. A `0` never masks a
//! fault or a program that could not finish its work.

use std::ffi::c_int;
use std::sync::atomic::{AtomicBool, AtomicI64, Ordering};

mod state;

pub(crate) use state::{ExitStatusAuthority, FaultRecord, FaultRuling};

/// The installed authority for this process.
static AUTHORITY: ExitStatusAuthority = ExitStatusAuthority::new();

/// Record a fault that no supervision authority can rule on.
///
/// Idempotent and monotonic within a runtime lifetime — the process exit status
/// only ever moves from success to failure.
pub(crate) fn record_unrecovered_actor_fault() {
    AUTHORITY.record_unrecovered();
}

/// Open a supervised crash's record, at the crash site, before its supervisor
/// hears of it, with how its role is named.
///
/// The returned id must reach a ruling. Until it does the fault counts as
/// failing, so a ruling that is never made, as when an immediate shutdown
/// joins the workers first, leaves the status non-zero rather than silently
/// successful.
pub(crate) fn open_supervised_fault(label: RoleLabel) -> FaultRecord {
    AUTHORITY.open_record(label)
}

/// Report why no restart answers a supervised crash that came after a stop was
/// requested.
pub(crate) fn report_declined_fault(record: FaultRecord) {
    if let Some(label) = AUTHORITY.label(record) {
        crate::output::report(&format!(
            "hew: {} is not restarted: a stop was requested before it crashed\n",
            label.path
        ));
    }
}

/// Settle a supervised crash with its tree's one ruling.
pub(crate) fn settle_supervised_fault(record: FaultRecord, ruling: FaultRuling) {
    AUTHORITY.settle(record, ruling);
    crate::program_end::idle_edge();
}

/// The crashes a restart under way answers, with whether that restart waits
/// out a delay.
fn restarting() -> Vec<(FaultRecord, bool)> {
    crate::supervisor::restarting_faults()
        .into_iter()
        .map(|(fault, delayed)| (FaultRecord::from_raw(fault.0.get()), delayed))
        .collect()
}

/// Whether a restart delay is work. After a shutdown request it is not: it runs
/// on for other work that waits for the child, and the end of that work ends it
/// (HEW-SPEC-2026 §5.9.3).
pub(crate) fn delays_hold() -> bool {
    !crate::program_end::is_requested()
}

/// Whether a restart that is work has yet to take effect.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn has_armed_restarts() -> bool {
    let delays = delays_hold();
    crate::supervisor::any_restart(|delayed| delays || !delayed)
}

/// Whether a restart can wake the program by itself, as one that waits out its
/// delay does, unless only the shutdown waits for that. One that waits for the
/// siblings it stops, or for a replacement's `init`, cannot: that is the
/// program's own work, so a stop hook or an `init` stuck there is a stall the
/// ladder reports (HEW-SPEC-2026 §5.9.5).
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn has_waking_armed_restarts() -> bool {
    !crate::supervisor::delays_yield() && crate::supervisor::any_restart(|delayed| delayed)
}

/// Each crash a restart under way answers.
#[cfg(feature = "stall-dump")]
pub(crate) fn describe_armed_restarts(out: &mut String) {
    use std::fmt::Write as _;
    for (record, delayed) in restarting() {
        let label = AUTHORITY.label(record).map(|label| label.path);
        let _ = writeln!(
            out,
            "armed restart record={} role={label:?} delayed={delayed}",
            record.as_raw()
        );
    }
}

/// The children that a restart has yet to bring back and that hold the program.
/// A `#[background]` child's backoff is not work (HEW-SPEC-2026 §5.9.1).
fn held_by_restarts() -> Vec<RoleLabel> {
    let delays = delays_hold();
    restarting()
        .into_iter()
        .filter(|(_, delayed)| delays || !delayed)
        .map(|(record, _)| AUTHORITY.label(record).unwrap_or_default())
        .filter(|label| !label.background)
        .chain(crate::supervisor::foreground_returns(delays))
        .collect()
}

/// Whether a restart of a child that is not `#[background]` has yet to take
/// effect.
pub(crate) fn has_foreground_armed_restarts() -> bool {
    held_by_restarts().iter().any(|label| !label.background)
}

/// The role path of each child whose restart holds the program, as its crash
/// report names it.
pub(crate) fn armed_restart_roles() -> Vec<String> {
    let mut roles: Vec<String> = held_by_restarts()
        .into_iter()
        .filter(|label| !label.background && !label.path.is_empty())
        .map(|label| label.path)
        .collect();
    roles.sort();
    roles
}

// ── Role attribution ────────────────────────────────────────────────────────

/// How a crashed role is named and counted while its record is open, read
/// when it crashed: a supervisor that escalates ends before the restart above
/// it brings the role back.
#[derive(Clone, Debug, Default)]
pub(crate) struct RoleLabel {
    /// The role's path, as its crash report names it.
    pub(crate) path: String,
    /// Whether the child's actor type is `#[background]`.
    pub(crate) background: bool,
}

/// Whether this runtime's fault accounting is still moving.
///
/// True while a crash is mid-publication ([`CrashPublication`]) or a supervised
/// record is still awaiting a ruling. Read by every termination path before it
/// resolves an exit code: reading the authority while either is true asks a
/// question whose answer has not been decided yet, which is what made a
/// program's exit status depend on which thread ran first.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn has_unsettled_faults() -> bool {
    AUTHORITY.unsettled()
}

/// A crash whose teardown has started and whose record is not open yet.
///
/// Held from the FIRST instruction of a crash-recovery frame — before the
/// terminal CAS, and therefore before the reply-channel crash fallback, the
/// mailbox close, and the queued-ask retirement that between them release every
/// thread waiting on the crashing actor. A thread woken by any of those runs on
/// immediately, and if the next thing it does is `exit(0)` it reads this
/// authority.
///
/// The scheduler's crash frames cannot open the real record themselves: only
/// `actor::hew_actor_trap_inner`, at the terminal CAS it wins, knows whether
/// the crash is supervised and owns the id the supervisor's ruling settles.
/// Between the wake and that publication the authority would otherwise read
/// CLEAN over a crash already in progress. This guard closes exactly that
/// window — it makes the run count as failing for its duration, and every
/// termination path waits it out ([`has_unsettled_faults`]) rather than
/// sampling the authority mid-crash.
///
/// It is a COUNT, not a record: a frame raises and lowers its own, so a crash
/// published by another thread can never consume or duplicate it.
pub(crate) struct CrashPublication;

impl CrashPublication {
    /// Raise the in-flight count for one crash teardown.
    pub(crate) fn begin() -> Self {
        AUTHORITY.begin_publication();
        Self
    }
}

impl Drop for CrashPublication {
    fn drop(&mut self) {
        AUTHORITY.end_publication();
        crate::program_end::idle_edge();
    }
}

/// True when this runtime carries a fault that was not recovered — either
/// terminally recorded, or still awaiting a ruling that may never come.
pub(crate) fn unrecovered_actor_fault() -> bool {
    AUTHORITY.faulted()
}

/// How many crashes make the run fail.
pub(crate) fn unrecovered_crashes() -> u64 {
    AUTHORITY.unrecovered_count()
}

/// How the run ended, apart from its actor faults: the code a shutdown request
/// asked for and whether the program failed to finish its accepted work.
struct RunOutcome {
    /// The first non-zero `shutdown(code:)`; zero while no request named one.
    requested_code: AtomicI64,
    /// The program stalled, a shutdown deadline cancelled work, or a cancelled
    /// actor never yielded.
    unfinished: AtomicBool,
}

impl RunOutcome {
    const fn new() -> Self {
        Self {
            requested_code: AtomicI64::new(0),
            unfinished: AtomicBool::new(false),
        }
    }

    fn request_code(&self, code: i64) {
        if code != 0 {
            let _ =
                self.requested_code
                    .compare_exchange(0, code, Ordering::AcqRel, Ordering::Acquire);
        }
    }

    fn user_code(&self, main_code: i64) -> i64 {
        if main_code != 0 {
            main_code
        } else {
            self.requested_code.load(Ordering::Acquire)
        }
    }

    fn reset(&self) {
        self.requested_code.store(0, Ordering::Release);
        self.unfinished.store(false, Ordering::Release);
    }
}

static OUTCOME: RunOutcome = RunOutcome::new();

/// Record the code a `shutdown(code:)` request named. The first non-zero code
/// wins; a zero code leaves the status to `main` and the fault record.
pub(crate) fn record_requested_code(code: i64) {
    OUTCOME.request_code(code);
}

/// Record that the program ended without finishing its accepted work: it
/// stalled, a shutdown deadline cancelled turns, or a cancelled actor never
/// yielded.
pub(crate) fn record_unfinished_work() {
    OUTCOME.unfinished.store(true, Ordering::Release);
}

/// Whether the program ended without finishing its accepted work.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn unfinished_work() -> bool {
    OUTCOME.unfinished.load(Ordering::Acquire)
}

/// The exit-code rule, as a pure function of its two inputs. See the module
/// docs; this is the only place the two are combined.
pub(crate) const fn exit_code_rule(user_code: i64, failed: bool) -> i64 {
    if user_code != 0 {
        user_code
    } else if failed {
        1
    } else {
        0
    }
}

/// Apply [`exit_code_rule`] against the installed authority. `main_code` is
/// the code `main` returned or `exit()` named; a zero defers to the first
/// non-zero shutdown request code.
pub(crate) fn final_exit_code(main_code: i64) -> i64 {
    let user_code = OUTCOME.user_code(main_code);
    let faulted = unrecovered_actor_fault();
    if faulted && user_code == 0 {
        crate::crash::report_unrecovered_exit();
    }
    exit_code_rule(
        user_code,
        faulted || OUTCOME.unfinished.load(Ordering::Acquire),
    )
}

/// Truncate a final exit code to the portable process-exit byte range
/// (0-255), the one place every process-exit path (the `exit()` builtin, a
/// `shutdown(code:)` request, the `main`-return epilogue) applies this rule.
///
/// POSIX does this at the OS level: `waitpid` masks whatever value `exit(3)`
/// is given. Windows keeps the full 32-bit exit code, and wasmtime hands
/// `proc_exit`'s code to a host that masks it. Applying the truncation here
/// makes it a portable rule: the observed status is one byte on every target.
///
/// A non-zero code never reads as success: one whose low byte is zero
/// (`exit(256)`) becomes 1.
pub(crate) fn to_process_exit_byte(code: i64) -> i32 {
    let byte = i32::try_from(code.rem_euclid(256)).expect("a remainder of 256 fits");
    if byte == 0 && code != 0 {
        1
    } else {
        byte
    }
}

/// C ABI: apply [`to_process_exit_byte`] directly.
///
/// A program with no actors, spawns or other process-runtime dependency
/// never calls `hew_native_runtime_finish` (codegen skips it entirely to
/// avoid pulling in the scheduler for a program that never needs it), so its
/// native `main` returns its raw status straight to the OS. Codegen calls
/// this symbol on that return value unconditionally, on every target.
#[no_mangle]
pub extern "C" fn hew_process_exit_byte(code: i32) -> i32 {
    crate::program_end::leave();
    // `main` has ended, so a signal has nothing left to ask of it.
    #[cfg(not(target_arch = "wasm32"))]
    crate::shutdown_signal::disarm_runtime_handlers();
    let status = to_process_exit_byte(final_exit_code(i64::from(code)));
    crate::output::flush();
    #[cfg(not(target_arch = "wasm32"))]
    crate::shutdown_signal::end_as_signalled();
    crate::test_report::finish(status);
    status
}

/// Clear the authority for a freshly initialized runtime, so a previous
/// runtime's fault cannot colour a new one.
pub fn reset_process_exit_status() {
    AUTHORITY.reset();
    OUTCOME.reset();
}

/// C ABI: the process exit status of a `main` that returned zero.
///
/// The [`final_exit_code`] of a zero `main` code, as a process exit byte: the
/// first non-zero shutdown request code, else `1` when an actor fault went
/// unrecovered or the program did not finish its accepted work, else `0`.
/// The native `main` return path reads this after its program-end epilogue
/// has joined the scheduler, so faults raised while stopping are included.
///
/// Safe to call on a runtime that was never initialized: no actor ever crashed,
/// so the answer is the requested code or `0`.
#[must_use]
pub extern "C" fn hew_runtime_exit_status() -> c_int {
    to_process_exit_byte(final_exit_code(0))
}

#[cfg(test)]
mod tests {
    use super::{
        exit_code_rule, ExitStatusAuthority, FaultRecord, FaultRuling, RoleLabel, RunOutcome,
    };

    /// A crash counts as failing from the instant its teardown begins, not from
    /// the instant its record is opened. The teardown wakes other threads in
    /// between; whatever they do next — `exit(0)` included — must not be able
    /// to read a clean status over a crash already under way.
    #[test]
    fn a_crash_counts_as_failing_while_its_publication_is_in_flight() {
        let authority = ExitStatusAuthority::new();
        assert!(!authority.faulted());

        authority.begin_publication();
        assert!(
            authority.faulted(),
            "a crash in teardown is not a clean run"
        );
        assert!(authority.unsettled());

        // The trap opens the real record before the frame lowers its count, so
        // there is no instant in between at which the run reads clean.
        let record = authority.open_record(RoleLabel::default());
        authority.end_publication();
        assert!(authority.faulted());

        assert!(authority.settle(record, FaultRuling::Handled));
        assert!(!authority.faulted(), "a recovered crash leaves no residue");
        assert!(!authority.unsettled());
    }

    /// Two crashes in flight at once each hold their own count: the first to
    /// finish publishing must not clear the second's window.
    #[test]
    fn concurrent_crash_publications_each_hold_the_status_open() {
        let authority = ExitStatusAuthority::new();
        authority.begin_publication();
        authority.begin_publication();
        authority.end_publication();
        assert!(
            authority.unsettled(),
            "the second crash is still mid-teardown"
        );
        authority.end_publication();
        assert!(!authority.unsettled());
    }

    /// A guard that outlives a reset must not wrap the counter and pin the next
    /// run's status at "a crash is in flight" forever.
    #[test]
    fn lowering_a_publication_count_past_zero_stays_at_zero() {
        let authority = ExitStatusAuthority::new();
        authority.begin_publication();
        authority.reset();
        authority.end_publication();
        assert!(!authority.unsettled());
        assert!(!authority.faulted());
    }

    /// A supervised crash counts as failing from the moment it is opened: its
    /// supervisor may never rule, and an unsettled fault must not read as
    /// success.
    #[test]
    fn an_open_record_is_failing_until_a_ruling_settles_it() {
        let authority = ExitStatusAuthority::new();
        assert!(!authority.faulted());
        let record = authority.open_record(RoleLabel::default());
        assert!(authority.faulted());
        assert!(authority.settle(record, FaultRuling::Handled));
        assert!(!authority.faulted());
    }

    /// A ruling settles exactly one record; a second ruling on the same record
    /// does not settle a sibling's.
    #[test]
    fn a_ruling_settles_exactly_one_record() {
        let authority = ExitStatusAuthority::new();
        let first = authority.open_record(RoleLabel::default());
        let second = authority.open_record(RoleLabel::default());
        assert!(authority.settle(first, FaultRuling::Handled));
        assert!(
            !authority.settle(first, FaultRuling::Handled),
            "a double-settle must not consume the sibling's record"
        );
        assert!(authority.faulted(), "the second record is still open");
        assert!(authority.settle(second, FaultRuling::Handled));
        assert!(!authority.faulted());
    }

    /// A policy the program declared (a `temporary` child, a hook answering
    /// `GiveUp`) settles the record without failing the run.
    #[test]
    fn an_accepted_ruling_settles_without_failing_the_run() {
        let authority = ExitStatusAuthority::new();
        let record = authority.open_record(RoleLabel::default());
        assert!(authority.faulted(), "an open record counts as failing");
        assert!(authority.settle(record, FaultRuling::Accepted));
        assert!(!authority.faulted());
    }

    /// Two unrelated supervisors: one recovers its child, the other does not.
    /// The handled one must not clear the unrecovered one.
    #[test]
    fn one_handled_supervisor_does_not_clear_an_unrecovered_sibling() {
        let authority = ExitStatusAuthority::new();
        let handled = authority.open_record(RoleLabel::default());
        let unrecovered = authority.open_record(RoleLabel::default());
        authority.settle(unrecovered, FaultRuling::Unrecovered);
        authority.settle(handled, FaultRuling::Handled);
        assert!(authority.faulted());
    }

    /// However many crashes wait at once, each is settled by its own ruling.
    #[test]
    fn a_thousand_open_records_are_all_recovered() {
        let authority = ExitStatusAuthority::new();
        let records: Vec<_> = (0..1000)
            .map(|_| authority.open_record(RoleLabel::default()))
            .collect();
        assert_eq!(authority.unrecovered_count(), 1000);
        for record in records {
            assert!(authority.settle(record, FaultRuling::Handled));
        }
        assert!(!authority.faulted());
    }

    /// `Unrecovered` is terminal: a later handled record cannot retract it.
    #[test]
    fn a_later_handled_record_cannot_retract_a_terminal_fault() {
        let authority = ExitStatusAuthority::new();
        authority.record_unrecovered();
        let record = authority.open_record(RoleLabel::default());
        authority.settle(record, FaultRuling::Handled);
        assert!(authority.faulted());
    }

    /// A graceful stop carries no record, so a supervisor that declines to
    /// restart it rules on no fault and the run stays successful.
    #[test]
    fn an_unrecovered_ruling_without_a_record_is_no_fault() {
        let authority = ExitStatusAuthority::new();
        assert!(!authority.settle(FaultRecord::NONE, FaultRuling::Unrecovered));
        assert!(!authority.faulted());
    }

    /// The shipped rule: a deliberate non-zero user code always wins, a zero
    /// user code never masks a fault.
    #[test]
    fn exit_code_rule_keeps_user_codes_and_reports_faults() {
        assert_eq!(exit_code_rule(0, false), 0);
        assert_eq!(exit_code_rule(0, true), 1);
        assert_eq!(exit_code_rule(7, false), 7);
        assert_eq!(exit_code_rule(7, true), 7);
    }

    /// The observed status is the code's low byte, except that a code whose
    /// low byte is zero still reads as a failure.
    #[test]
    fn a_non_zero_code_never_reads_as_success() {
        for (code, status) in [
            (0, 0),
            (1, 1),
            (255, 255),
            (256, 1),
            (257, 1),
            (-1, 255),
            (-256, 1),
            (512, 1),
            (i64::from(i32::MIN), 1),
        ] {
            assert_eq!(super::to_process_exit_byte(code), status, "exit({code})");
        }
    }

    /// `main`'s non-zero code wins; otherwise the first non-zero shutdown
    /// code does, and a zero request code never claims the slot.
    #[test]
    fn the_first_non_zero_request_code_stands_in_for_a_zero_main_code() {
        let outcome = RunOutcome::new();
        assert_eq!(outcome.user_code(0), 0);
        outcome.request_code(0);
        outcome.request_code(3);
        outcome.request_code(5);
        assert_eq!(outcome.user_code(0), 3);
        assert_eq!(outcome.user_code(4), 4, "main returning 4 wins");
        outcome.reset();
        assert_eq!(outcome.user_code(0), 0);
    }
}
