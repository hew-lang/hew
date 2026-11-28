//! When a Hew program ends (HEW-SPEC-2026 §5.9).
//!
//! A program runs until its work is done. Returning from `main` ends the root
//! task; it is not a request to stop, and nothing has a default time limit.
//! Work is a handler turn that is queued, running or suspended, a pending
//! one-shot timer, or a live task. An actor waiting for messages, a periodic
//! handler between ticks and an open listener nobody waits on are not work.
//!
//! A shutdown request (the `shutdown` builtin, or a termination signal that no
//! `os.shutdown_signal()` stream receives) ends a program that still has work:
//!
//! ```text
//!   Running ──request──▶ Requested{deadline, code}
//!      │                        │
//!      └─ root finished ────────┴─▶ done | cut | stalled ─▶ Stopping ─▶ Done
//! ```
//!
//! The request closes admission and cancels everything future-dated; accepted
//! work then finishes. A `within` deadline that arrives while work remains cuts
//! it: busy actors are terminated, reported, and the run fails. Work that
//! nothing can ever wake is a stall, reported at once. Stopping runs the same
//! sequence whichever way the program got there.
//!
//! This module owns the request record, the decision of when the program has
//! ended and the reports it prints. The platform executor supplies what work
//! remains, how admission closes, and how actors stop.

use std::ffi::c_void;
use std::fmt::Write as _;
use std::sync::{Condvar, Mutex, MutexGuard};
use std::time::Duration;

use crate::internal::types::HewActorState;
use crate::timer_wheel::HewTimerHandle;
use crate::util::{CondvarExt as _, MutexExt as _};

/// How long a terminated turn has to reach a suspension or safepoint before
/// it is reported unresponsive. It bounds noticing a cancellation, not doing
/// work, and runs on the wall clock: only foreign code can overrun it.
const CANCELLATION_GRACE: Duration = Duration::from_secs(1);

/// How a program with a finished root came to its end.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum End {
    /// No work remains.
    Done,
    /// A shutdown deadline arrived with work remaining.
    Cut,
    /// Work remains that nothing can ever wake.
    Stalled,
}

/// The externally visible step a program has reached, published to the
/// platform for its readers (`hew_shutdown_phase`, blocked sends).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Phase {
    /// A shutdown request closed admission; accepted work is finishing.
    Requested,
    /// The program's work ended; actors are stopping.
    Stopping,
    /// Every actor stopped.
    Done,
}

/// Who asked the program to stop.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Origin {
    /// The `shutdown` builtin.
    Program,
    /// A termination signal or console event with no subscriber.
    Signal,
}

/// What the end loop does next, given one observation of the program.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Next {
    Wait,
    End(End),
}

/// The end rule as a pure function of one observation. A deadline cuts only
/// work that remains; with none left the program is simply done.
pub(crate) fn decide(now_ns: u64, deadline_ns: Option<u64>, work_remains: bool) -> Next {
    if !work_remains {
        Next::End(End::Done)
    } else if deadline_ns.is_some_and(|deadline| now_ns >= deadline) {
        Next::End(End::Cut)
    } else {
        Next::Wait
    }
}

/// The deadline a request asked for, measured on the runtime clock.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct Deadline {
    pub(crate) at_ns: u64,
    pub(crate) within: Duration,
}

/// Merge a request's `within` into the current deadline: the earliest
/// absolute deadline wins. Returns the new deadline when it moved earlier.
pub(crate) fn earlier_deadline(
    current: Option<Deadline>,
    now_ns: u64,
    within: Option<Duration>,
) -> Option<Deadline> {
    let within = within?;
    let at_ns = now_ns.saturating_add(u64::try_from(within.as_nanos()).unwrap_or(u64::MAX));
    current
        .is_none_or(|current| at_ns < current.at_ns)
        .then_some(Deadline { at_ns, within })
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Coordinator {
    /// The root still runs and no cut is in progress.
    Unclaimed,
    /// The root finished and runs the end loop.
    Root,
    /// A deadline arrived while the root still ran and its cut is running.
    Deadline,
}

struct State {
    requested: bool,
    deadline: Option<Deadline>,
    root_finished_ns: Option<u64>,
    coordinator: Coordinator,
    /// The wheel entry that enforces the deadline while the root still runs.
    deadline_timer: Option<HewTimerHandle>,
    /// Runtime cleanup has begun: later requests have nothing to stop.
    closed: bool,
}

// SAFETY: the timer handle names a wheel entry by address and generation; it
// is only passed back to the process wheel, which validates it under its lock.
unsafe impl Send for State {}

/// The program-end record of one runtime.
pub(crate) struct ProgramEnd {
    state: Mutex<State>,
    changed: Condvar,
}

impl ProgramEnd {
    pub(crate) const fn new() -> Self {
        Self {
            state: Mutex::new(State {
                requested: false,
                deadline: None,
                root_finished_ns: None,
                coordinator: Coordinator::Unclaimed,
                deadline_timer: None,
                closed: false,
            }),
            changed: Condvar::new(),
        }
    }

    fn lock(&self) -> MutexGuard<'_, State> {
        self.state.lock_or_recover()
    }

    fn deadline_ns(&self) -> Option<u64> {
        self.lock().deadline.map(|deadline| deadline.at_ns)
    }

    /// Whether runtime cleanup has begun and requests are refused.
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn is_closed(&self) -> bool {
        self.lock().closed
    }

    /// Refuse every later request; runtime cleanup has begun. Returns false
    /// while a deadline cut is running.
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn close_for_cleanup(&self) -> bool {
        let mut state = self.lock();
        state.closed = true;
        state.coordinator != Coordinator::Deadline
    }
}

impl Default for ProgramEnd {
    fn default() -> Self {
        Self::new()
    }
}

fn now_ns() -> u64 {
    crate::clock::runtime_now_ns()
}

// ---------------------------------------------------------------------------
// Requests
// ---------------------------------------------------------------------------

/// Request an orderly end of the program.
///
/// `within_ns < 0` means no deadline; otherwise accepted work gets that many
/// nanoseconds before it is cut. With `has_code`, `code` becomes the exit
/// status unless `main` returns a non-zero one; a zero code, or none, leaves
/// the status to `main` and the fault record. Repeats are idempotent: the
/// earliest deadline and the first non-zero code win. The call only records
/// the request and returns at once; it never suspends.
#[no_mangle]
pub extern "C" fn hew_shutdown_request(within_ns: i64, code: i32, has_code: bool) {
    if has_code {
        crate::exit_status::record_requested_code(code);
    }
    let within = u64::try_from(within_ns).ok().map(Duration::from_nanos);
    request(Origin::Program, within);
}

/// Record a shutdown request and close admission on the first one.
///
/// Runs on the thread that made the request: a handler, `main`, the native
/// signal dispatcher, or the driver's process thread for a signal it was
/// handed.
pub(crate) fn request(origin: Origin, within: Option<Duration>) {
    let Some(program) = crate::platform::executor::program_end() else {
        return;
    };
    let now = now_ns();
    let (first, armed) = {
        let mut state = program.lock();
        if state.closed {
            return;
        }
        let first = !state.requested;
        state.requested = true;
        let moved = earlier_deadline(state.deadline, now, within);
        if let Some(deadline) = moved {
            state.deadline = Some(deadline);
        }
        // Until the root finishes, a wheel timer enforces the deadline. The
        // end loop measures it itself once it runs.
        let armed = moved
            .filter(|_| state.coordinator == Coordinator::Unclaimed)
            .map(|deadline| {
                let previous = state.deadline_timer.take();
                state.deadline_timer = arm_deadline_timer(deadline.at_ns);
                previous
            });
        (first, armed)
    };
    if let Some(Some(previous)) = armed {
        remove_deadline_timer(previous);
    }
    if first {
        crate::platform::executor::publish_shutdown_phase(Phase::Requested);
        crate::platform::executor::close_admission_for_shutdown();
    }
    if origin == Origin::Signal {
        announce_signal_stop(program);
    }
    program.changed.notify_all();
}

/// M2: a termination signal that finds work remaining says what it waits for
/// and how to end the program now.
fn announce_signal_stop(program: &ProgramEnd) {
    let work = census();
    if work.is_empty() {
        return;
    }
    let bound = program.lock().deadline.map_or_else(
        || "no deadline".to_owned(),
        |deadline| format!("within {}", literal_duration(deadline.within)),
    );
    let mut out = format!(
        "hew: stopping; finishing {} ({bound}). Signal again to end now.\n",
        actors(work.len())
    );
    write_lines(&mut out, &work);
    crate::output::write(crate::output::Stream::Err, out.as_bytes());
}

fn arm_deadline_timer(at_ns: u64) -> Option<HewTimerHandle> {
    let wheel = crate::timer_periodic::global_wheel();
    if wheel.is_null() {
        return None;
    }
    // SAFETY: the process wheel lives for the process; the callback owns no data.
    let handle = unsafe {
        crate::timer_wheel::timer_wheel_schedule_precise_handle(
            wheel,
            crate::timer_deadline::Deadline::from_nanos(at_ns),
            deadline_arrived,
            std::ptr::null_mut(),
        )
    };
    (!handle.entry.is_null()).then_some(handle)
}

fn remove_deadline_timer(handle: HewTimerHandle) {
    let wheel = crate::timer_periodic::global_wheel();
    if !wheel.is_null() {
        // SAFETY: the handle names this wheel's entry; a fired or removed
        // entry is ignored after validation under the wheel lock.
        let _ = unsafe {
            crate::timer_wheel::hew_timer_wheel_remove(wheel, handle.entry, handle.generation)
        };
    }
}

/// The deadline arrived while the root still ran. Claim the cut unless the
/// root finished first and its end loop measures the deadline.
unsafe extern "C" fn deadline_arrived(_data: *mut c_void) {
    let Some(program) = crate::platform::executor::program_end() else {
        return;
    };
    let claimed = {
        let mut state = program.lock();
        state.deadline_timer = None;
        let due = state
            .deadline
            .is_some_and(|deadline| now_ns() >= deadline.at_ns);
        let claim = due && !state.closed && state.coordinator == Coordinator::Unclaimed;
        if claim {
            state.coordinator = Coordinator::Deadline;
        }
        claim
    };
    program.changed.notify_all();
    if claimed {
        crate::platform::executor::start_deadline_cut();
    }
}

/// The deadline arrived while the root still runs: cut the actor work that
/// remains. The root keeps running; `within` bounds what is left after it,
/// and `scope within` bounds the root's own work.
pub(crate) fn cut_at_deadline() {
    let Some(program) = crate::platform::executor::program_end() else {
        return;
    };
    if program.lock().coordinator != Coordinator::Deadline {
        // The root finished first and its end loop applied the deadline.
        return;
    }
    if crate::platform::executor::program_work_remains() {
        cut(program);
    }
    let mut state = program.lock();
    if state.coordinator == Coordinator::Deadline {
        state.coordinator = Coordinator::Unclaimed;
    }
    drop(state);
    program.changed.notify_all();
}

/// Flush output, record the outcome and end the process with `status`.
pub(crate) fn exit_now(status: i32) -> ! {
    crate::output::flush();
    crate::test_report::finish(status);
    // JUSTIFIED: a cancelled turn never yielded, so its cleanup can never
    // run; the OS reclaims what it still holds.
    std::process::exit(status);
}

// ---------------------------------------------------------------------------
// The end loop
// ---------------------------------------------------------------------------

/// The process root finished: run until the program's work is done, cut by a
/// shutdown deadline, or stalled.
///
/// Periodic handlers keep ticking, listeners keep accepting and supervisors
/// keep restarting while work remains, exactly as before the root finished.
pub(crate) fn finish_root(program: &ProgramEnd) -> End {
    let deadline_timer = {
        let mut state = program.lock();
        state.root_finished_ns = Some(now_ns());
        while state.coordinator == Coordinator::Deadline {
            // A deadline cut is running. On the driver it waits for this
            // thread, so it runs here.
            if crate::driver::active() {
                drop(state);
                cut_at_deadline();
                state = program.lock();
            } else {
                state = program.changed.wait_or_recover(state);
            }
        }
        state.coordinator = Coordinator::Root;
        state.deadline_timer.take()
    };
    if let Some(handle) = deadline_timer {
        remove_deadline_timer(handle);
    }
    let mut stalled_samples = 0;
    loop {
        let deadline = program.deadline_ns();
        let work = crate::platform::executor::program_work_remains();
        if let Next::End(end) = decide(now_ns(), deadline, work) {
            return end;
        }
        if crate::driver::active() {
            if crate::driver::advance_program(deadline) == crate::driver::Advance::Stuck {
                return End::Stalled;
            }
            continue;
        }
        // A threaded observation is a sample, not a snapshot. A stall needs
        // a suspended turn that nothing can wake, seen on two samples one
        // poll apart; work that is only in passage between workers shows no
        // waiter and resolves on its own.
        if !crate::platform::executor::program_can_progress()
            && census().iter().any(ActorWork::is_suspended)
        {
            stalled_samples += 1;
            if stalled_samples >= 2 {
                return End::Stalled;
            }
        } else {
            stalled_samples = 0;
        }
        wait_for_change(program, deadline);
    }
}

/// How long the threaded end loop waits between observations. A request, a
/// deadline or new work found at the next sample ends the wait.
const OBSERVE_INTERVAL: Duration = Duration::from_millis(10);

fn wait_for_change(program: &ProgramEnd, deadline_ns: Option<u64>) {
    let interval = deadline_ns.map_or(OBSERVE_INTERVAL, |deadline| {
        OBSERVE_INTERVAL.min(Duration::from_nanos(deadline.saturating_sub(now_ns())))
    });
    if interval.is_zero() {
        return;
    }
    let state = program.lock();
    drop(program.changed.wait_timeout_or_recover(state, interval));
}

/// Report how the program's work ended and apply the cut. Returns once the
/// remaining actors may stop in order.
pub(crate) fn settle(program: &ProgramEnd, end: End) {
    crate::platform::executor::publish_shutdown_phase(Phase::Stopping);
    match end {
        End::Done => {}
        End::Cut => cut(program),
        End::Stalled => report_stall(),
    }
}

/// Report a stall: work remains that nothing can wake.
pub(crate) fn report_stall() {
    let work = census();
    let mut out = format!(
        "hew: program cannot finish: {} on work that cannot arrive\n",
        actors_verb(work.len(), "waits", "wait")
    );
    write_lines(&mut out, &work);
    crate::output::write(crate::output::Stream::Err, out.as_bytes());
    crate::exit_status::record_unfinished_work();
}

/// Cancel every actor still holding work: terminate semantics (queue
/// discarded, `#[on(stop)]` skipped, resources still closed), one report, and
/// a failed run. An actor that does not yield within the acknowledgement
/// grace ends the process without its cleanup.
fn cut(program: &ProgramEnd) {
    crate::platform::executor::publish_shutdown_phase(Phase::Stopping);
    let work = census();
    let within = program
        .lock()
        .deadline
        .map_or(Duration::ZERO, |deadline| deadline.within);
    let mut out = format!(
        "hew: shutdown deadline ({}) reached; cancelled {}\n",
        literal_duration(within),
        actors(work.len())
    );
    write_lines(&mut out, &work);
    crate::output::write(crate::output::Stream::Err, out.as_bytes());
    crate::exit_status::record_unfinished_work();

    let mut cancelled = Vec::with_capacity(work.len());
    for line in &work {
        if let Some(pin) = crate::lifetime::live_actors::pin_actor_by_id(line.id) {
            let completion = pin.actor().native_completion.clone();
            // SAFETY: the identity pin keeps this exact allocation live for
            // the request.
            unsafe { crate::actor::hew_actor_terminate(pin.as_ptr()) };
            if let Some(completion) = completion {
                cancelled.push((line, completion));
            }
        }
    }
    acknowledge(&mut cancelled);
    if cancelled.is_empty() {
        return;
    }
    let mut out = String::new();
    for (line, _) in cancelled {
        let handler = line
            .handler
            .as_ref()
            .map_or_else(String::new, |handler| format!(" (handler {handler})"));
        let _ = writeln!(
            out,
            "hew: {}#{} did not yield after cancellation{handler}; exiting without its cleanup",
            line.type_name, line.id
        );
    }
    crate::output::write(crate::output::Stream::Err, out.as_bytes());
    exit_now(1);
}

type Cancelled<'a> = (
    &'a ActorWork,
    std::sync::Arc<crate::actor_native::NativeActorCompletion>,
);

/// Wait for cancelled turns to unwind, keeping only those that never did.
fn acknowledge(cancelled: &mut Vec<Cancelled<'_>>) {
    let unwound = |cancelled: &mut Vec<Cancelled<'_>>| {
        cancelled.retain(|(_, completion)| !completion.is_finished());
        cancelled.is_empty()
    };
    if crate::driver::active() {
        // One thread runs every turn: a cancelled turn unwinds when it runs.
        while !unwound(cancelled) && crate::driver::run_to_quiescence() {}
    } else {
        let started = std::time::Instant::now();
        while !unwound(cancelled) && started.elapsed() < CANCELLATION_GRACE {
            std::thread::sleep(Duration::from_millis(2));
        }
    }
}

// ---------------------------------------------------------------------------
// Reports
// ---------------------------------------------------------------------------

/// The activity of a turn parked at a suspension.
const SUSPENDED: &str = "suspended";

/// A turn a worker is running now.
pub(crate) struct RunningTurn {
    pub(crate) actor_id: u64,
    pub(crate) handler: Option<String>,
    /// Where it runs: `worker 0`, or `the main thread`.
    pub(crate) place: String,
}

/// What one actor holding the program open is doing.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct ActorWork {
    pub(crate) id: u64,
    pub(crate) type_name: String,
    /// The handler a worker is running for it, when one is.
    pub(crate) handler: Option<String>,
    pub(crate) activity: Option<String>,
    pub(crate) queued: i64,
    pub(crate) timer_pending: bool,
}

impl ActorWork {
    fn is_suspended(&self) -> bool {
        self.activity.as_deref() == Some(SUSPENDED)
    }

    /// `Type#id[ handler name]: activity[, N queued][, timer pending]`.
    fn line(&self) -> String {
        let mut line = format!("{}#{}", self.type_name, self.id);
        if let Some(handler) = &self.handler {
            let _ = write!(line, " handler {handler}");
        }
        let mut parts = Vec::new();
        if let Some(activity) = &self.activity {
            parts.push(activity.clone());
        }
        if self.queued > 0 {
            parts.push(format!("{} queued", self.queued));
        }
        if self.timer_pending {
            parts.push("timer pending".to_owned());
        }
        let _ = write!(line, ": {}", parts.join(", "));
        line
    }
}

fn write_lines(out: &mut String, work: &[ActorWork]) {
    for line in work {
        let _ = writeln!(out, "hew:   {}", line.line());
    }
}

/// Every live actor that holds work, sorted by id.
pub(crate) fn census() -> Vec<ActorWork> {
    let running = crate::platform::executor::running_turns();
    let mut work: Vec<ActorWork> = live_actor_ids()
        .into_iter()
        .filter_map(|id| {
            let pin = crate::lifetime::live_actors::pin_actor_by_id(id)?;
            let actor = pin.actor();
            describe(actor, &running)
        })
        .collect();
    work.sort_by_key(|line| line.id);
    work
}

#[cfg(not(target_arch = "wasm32"))]
fn live_actor_ids() -> Vec<u64> {
    crate::lifetime::live_actors::snapshot_live_actor_ids()
}

#[cfg(target_arch = "wasm32")]
fn live_actor_ids() -> Vec<u64> {
    crate::lifetime::live_actors::snapshot_live_incarnations()
        .into_iter()
        .map(crate::lifetime::live_actors::ActorIncarnation::actor_id)
        .collect()
}

/// Describe one actor if it holds work: a turn queued, running or suspended,
/// queued messages, or a pending one-shot timer. A suspended turn whose ask
/// was cancelled no longer holds the program, as the scheduler's drain rule
/// has it.
fn describe(actor: &crate::actor::HewActor, running: &[RunningTurn]) -> Option<ActorWork> {
    use std::sync::atomic::Ordering;

    let turn = running.iter().find(|turn| turn.actor_id == actor.id);
    let state = actor.actor_state.load(Ordering::Acquire);
    let activity = if state == HewActorState::Running as i32 {
        Some(turn.map_or_else(
            || "running".to_owned(),
            |turn| format!("running on {}", turn.place),
        ))
    } else if state == HewActorState::Runnable as i32 {
        Some("runnable".to_owned())
    } else if state == HewActorState::Suspended as i32 && suspended_turn_holds_work(actor) {
        Some(SUSPENDED.to_owned())
    } else if state == HewActorState::Stopping as i32 {
        Some("stopping".to_owned())
    } else {
        None
    };
    let mailbox = actor.mailbox.cast::<crate::mailbox::HewMailbox>();
    // SAFETY: the caller's pin keeps the actor, and so its mailbox, live.
    let queued =
        unsafe { mailbox.as_ref() }.map_or(0, |mailbox| mailbox.count.load(Ordering::Acquire));
    let timer_pending =
        crate::timer_periodic::has_pending_one_shot_for(std::ptr::from_ref(actor).cast_mut());
    if activity.is_none() && queued <= 0 && !timer_pending {
        return None;
    }
    let handler = turn.and_then(|turn| turn.handler.clone());
    let dispatch = actor.dispatch.map_or(0, |dispatch| dispatch as usize);
    Some(ActorWork {
        id: actor.id,
        type_name: crate::profiler::actor_registry::lookup_dispatch_type_by_ptr_owned(dispatch),
        handler,
        activity,
        queued: queued.max(0),
        timer_pending,
    })
}

fn suspended_turn_holds_work(actor: &crate::actor::HewActor) -> bool {
    use std::sync::atomic::Ordering;

    if !actor.checked_invocation.load(Ordering::Acquire).is_null() {
        return true;
    }
    let gate = actor.parked_ask_channel.load(Ordering::Acquire);
    // SAFETY: the actor pin retains the parked gate until the actor releases
    // it; only its cancellation flag is read.
    gate.is_null()
        || !unsafe {
            (*gate.cast::<crate::reply_channel::HewReplyChannel>())
                .cancelled
                .load(Ordering::Acquire)
        }
}

/// M1: what holds the program open. Printed on SIGQUIT, SIGINFO and
/// Ctrl-Break, where the program carries on, and when a deterministic run
/// spends its step budget.
pub(crate) fn write_held_open_report() {
    let work = census();
    let root = crate::platform::executor::program_end()
        .and_then(|program| program.lock().root_finished_ns);
    let mut out = match root {
        Some(finished) => format!(
            "hew: main returned {} ago; held open by {}\n",
            elapsed_duration(Duration::from_nanos(now_ns().saturating_sub(finished))),
            actors(work.len())
        ),
        None => format!(
            "hew: main is running; {} work\n",
            actors_verb(work.len(), "holds", "hold")
        ),
    };
    write_lines(&mut out, &work);
    crate::output::write(crate::output::Stream::Err, out.as_bytes());
}

fn actors(count: usize) -> String {
    if count == 1 {
        "1 actor".to_owned()
    } else {
        format!("{count} actors")
    }
}

fn actors_verb(count: usize, singular: &str, plural: &str) -> String {
    if count == 1 {
        format!("1 actor {singular}")
    } else {
        format!("{count} actors {plural}")
    }
}

const UNITS: [(u128, &str); 6] = [
    (3_600_000_000_000, "h"),
    (60_000_000_000, "m"),
    (1_000_000_000, "s"),
    (1_000_000, "ms"),
    (1_000, "us"),
    (1, "ns"),
];

/// A requested duration as the Hew literal that spells it: the largest unit
/// that divides it exactly (`25s`, `1500ms`, `2m`).
pub(crate) fn literal_duration(duration: Duration) -> String {
    let nanos = duration.as_nanos();
    if nanos == 0 {
        return "0s".to_owned();
    }
    let (size, unit) = UNITS
        .iter()
        .find(|(size, _)| nanos.is_multiple_of(*size))
        .copied()
        .unwrap_or(UNITS[5]);
    format!("{}{unit}", nanos / size)
}

/// An observed duration in the largest whole unit it reaches (`42s`, `58m`).
pub(crate) fn elapsed_duration(duration: Duration) -> String {
    let nanos = duration.as_nanos();
    let (size, unit) = UNITS
        .iter()
        .find(|(size, _)| nanos >= *size)
        .copied()
        .unwrap_or(UNITS[2]);
    format!("{}{unit}", nanos / size)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_program_is_done_once_no_work_remains_whatever_the_deadline() {
        assert_eq!(decide(0, None, false), Next::End(End::Done));
        assert_eq!(decide(500, Some(100), false), Next::End(End::Done));
    }

    #[test]
    fn a_deadline_cuts_only_work_that_remains_at_its_instant() {
        assert_eq!(decide(99, Some(100), true), Next::Wait);
        assert_eq!(decide(100, Some(100), true), Next::End(End::Cut));
        assert_eq!(
            decide(1_000, None, true),
            Next::Wait,
            "no deadline, no limit"
        );
    }

    #[test]
    fn the_earliest_absolute_deadline_wins() {
        let first = earlier_deadline(None, 1_000, Some(Duration::from_nanos(500)))
            .expect("a first deadline is taken");
        assert_eq!(first.at_ns, 1_500);
        assert_eq!(
            earlier_deadline(Some(first), 1_200, Some(Duration::from_nanos(400))),
            None,
            "1600 is later than 1500"
        );
        let earlier = earlier_deadline(Some(first), 1_200, Some(Duration::from_nanos(100)))
            .expect("1300 is earlier");
        assert_eq!(earlier.at_ns, 1_300);
        assert_eq!(earlier.within, Duration::from_nanos(100));
        assert_eq!(
            earlier_deadline(Some(first), 1_200, None),
            None,
            "a request without `within` keeps the deadline"
        );
    }

    #[test]
    fn report_lines_name_the_actor_its_turn_and_its_queue() {
        let mut line = ActorWork {
            id: 4,
            type_name: "Sink".to_owned(),
            handler: None,
            activity: None,
            queued: 61,
            timer_pending: false,
        };
        assert_eq!(line.line(), "Sink#4: 61 queued");
        line.activity = Some("suspended".to_owned());
        line.timer_pending = true;
        assert_eq!(line.line(), "Sink#4: suspended, 61 queued, timer pending");
        line.handler = Some("write".to_owned());
        line.activity = Some("running on worker 1".to_owned());
        line.queued = 0;
        line.timer_pending = false;
        assert_eq!(line.line(), "Sink#4 handler write: running on worker 1");
    }

    #[test]
    fn report_counts_agree_with_their_noun() {
        assert_eq!(actors(1), "1 actor");
        assert_eq!(actors(2), "2 actors");
        assert_eq!(actors_verb(1, "waits", "wait"), "1 actor waits");
        assert_eq!(actors_verb(0, "waits", "wait"), "0 actors wait");
    }

    #[test]
    fn requested_durations_render_as_the_literal_that_spells_them() {
        assert_eq!(literal_duration(Duration::from_secs(25)), "25s");
        assert_eq!(literal_duration(Duration::ZERO), "0s");
        assert_eq!(literal_duration(Duration::from_millis(500)), "500ms");
        assert_eq!(literal_duration(Duration::from_millis(1_500)), "1500ms");
        assert_eq!(literal_duration(Duration::from_mins(2)), "2m");
        assert_eq!(literal_duration(Duration::from_hours(2)), "2h");
    }

    #[test]
    fn elapsed_durations_render_in_their_largest_whole_unit() {
        assert_eq!(elapsed_duration(Duration::from_millis(42_700)), "42s");
        assert_eq!(elapsed_duration(Duration::from_mins(58)), "58m");
        assert_eq!(elapsed_duration(Duration::from_millis(7)), "7ms");
        assert_eq!(elapsed_duration(Duration::ZERO), "0s");
    }
}
