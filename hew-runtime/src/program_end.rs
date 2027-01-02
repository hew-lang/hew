//! When a Hew program ends (HEW-SPEC-2026 §5.9).
//!
//! A program runs until its work is done. Returning from `main` ends the root
//! task; it is not a request to stop, and nothing has a default time limit.
//! Work is `main` itself, a handler turn that is queued, running or suspended,
//! a pending one-shot timer or restart, a live task, or a supervisor stop under
//! way. Once main returns, turns and tasks waiting only for Close may let the
//! program finish naturally.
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
//! Close ends listener admission, cancels periodic ticks and undue one-shots,
//! and wakes shutdown observers. Admitted work and restart backoffs continue.
//! A `within` deadline that arrives while work remains cuts
//! it: `main` is cancelled, busy actors are terminated, both are reported, and
//! the run fails. Work that nothing can ever wake is a stall, reported at once:
//! `main`, when it waits, and every parked handler turn are cancelled, so what
//! remains still finishes and stops in order.
//! Stopping runs the same sequence whichever way the program got there.
//!
//! This module owns the request record, the decision of when the program has
//! ended and the reports it prints. The platform executor supplies what work
//! remains, how admission closes, and how actors stop. The record belongs to
//! the process: a program that starts no actor runtime still has a `main` that
//! a deadline can cut. Installing a runtime starts a new program.

#[path = "program_end_observers.rs"]
pub(crate) mod observer;
pub use observer::CloseObserver;
use observer::{close_observers, observers};
pub(crate) use observer::{observer_only_turn, observing_tasks, TaskJoin};

#[path = "program_end_stop.rs"]
mod stop;
pub(crate) use stop::ProgramStop;

pub(crate) fn observe_close(wake: impl Fn() + Send + Sync + 'static) -> CloseObserver {
    CloseObserver::of_code(wake)
}

use std::ffi::c_void;
use std::fmt::Write as _;
use std::sync::atomic::{AtomicBool, AtomicU64, AtomicUsize, Ordering};
use std::sync::{Condvar, Mutex, MutexGuard};
use std::time::{Duration, Instant};

use crate::cancel_token::{
    hew_cancel_token_cancel, hew_cancel_token_release, hew_cancel_token_retain,
    HewCancellationToken,
};
use crate::internal::types::HewActorState;
use crate::timer_wheel::HewTimerHandle;
use crate::turn_wait::Wait;
use crate::util::{CondvarExt as _, MutexExt as _};
use crate::wake::blocking::Readiness;

/// How long a cancelled turn, or a cancelled `main`, has to reach a suspension
/// or safepoint before it is reported unresponsive. It bounds noticing a
/// cancellation, not doing work, and runs on the wall clock: only foreign code
/// can overrun it.
pub(crate) const CANCELLATION_GRACE: Duration = Duration::from_secs(1);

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

/// How far the program's end has come.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Stage {
    /// Work runs. A deadline that arrives cuts it.
    Running,
    /// A deadline arrived and its cut is under way.
    Cutting,
    /// What remained was cut, or a stall cancelled what waited. `main` may
    /// still be unwinding. After a stall, a deadline still cuts what the
    /// cleanup goes on to start.
    Ended,
    /// Actors are stopping: a deadline no longer bounds anything.
    Stopping,
    /// Runtime cleanup has begun, or the process is leaving: a request has
    /// nothing to stop.
    Closed,
}

/// `main`'s body, once it runs as a root task that cancellation can reach.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum MainTask {
    /// Not started.
    Unreachable,
    /// Running or suspended under this registration.
    Live(MainRoot),
    /// Ended by its cancellation.
    Cancelled,
    /// Returned or faulted on its own.
    Returned,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Admission {
    Open,
    Notifying,
    Closed,
}

struct State {
    admission: Admission,
    deadline: Option<Deadline>,
    main: MainTask,
    /// `main` returned and its children joined.
    root_finished_ns: Option<u64>,
    stage: Stage,
    /// The wheel entry whose firing applies the deadline.
    deadline_timer: Option<HewTimerHandle>,
    /// A stall was reported. A program reports one: it then ends.
    stall_reported: bool,
    /// A due deadline cut the program's work: what it left, an armed restart
    /// included, is the stop order's to end.
    cut: bool,
    /// The stage the cut under way interrupted. It resumes if nothing was cut.
    cut_from: Stage,
    /// Sticky observers that reached a suspension after expiry on a native
    /// worker. The cut publishes cancellation before releasing their readiness.
    #[cfg(not(target_arch = "wasm32"))]
    cut_observers: Vec<std::sync::Weak<crate::async_io::HewAsyncIo>>,
}

// SAFETY: the timer handle names a wheel entry by address and generation, and
// is only passed back to the process wheel, which validates it under its lock.
// The token pointer is a retained reference to a thread-safe token, and the
// latch and execution-context addresses are only compared.
unsafe impl Send for State {}

impl State {
    const fn new() -> Self {
        Self {
            admission: Admission::Open,
            deadline: None,
            main: MainTask::Unreachable,
            root_finished_ns: None,
            stage: Stage::Running,
            deadline_timer: None,
            stall_reported: false,
            cut: false,
            cut_from: Stage::Running,
            #[cfg(not(target_arch = "wasm32"))]
            cut_observers: Vec::new(),
        }
    }
}

impl State {
    /// Whether a deadline that arrives has work it may cut.
    fn deadline_applies(&self) -> bool {
        match self.stage {
            Stage::Running => true,
            Stage::Ended => !self.cut,
            Stage::Cutting | Stage::Stopping | Stage::Closed => false,
        }
    }
}

/// No deadline is armed.
const NO_DEADLINE: u64 = u64::MAX;

/// The program-end record of the process.
struct ProgramEnd {
    state: Mutex<State>,
    changed: Condvar,
    /// Counts `main`'s parks and wakes: odd while it is parked at a suspension,
    /// so a look before and after a scan tells whether it stayed in one wait.
    /// Written at every suspension, so it is kept out of the lock.
    main_wait: AtomicU64,
    /// The deadline that still has work to cut, or [`NO_DEADLINE`]. Read
    /// before every driver pick.
    due_at_ns: AtomicU64,
    /// A shutdown deadline has arrived: no stop waits for the hook of a
    /// `#[background]` actor any more.
    deadline_passed: AtomicBool,
    /// A cut watches for running turns, and a running `main`, to reach a
    /// safepoint. Read at every one.
    watching: AtomicBool,
    watched: Mutex<Watched>,
}

static PROGRAM: ProgramEnd = ProgramEnd {
    state: Mutex::new(State::new()),
    changed: Condvar::new(),
    main_wait: AtomicU64::new(0),
    due_at_ns: AtomicU64::new(NO_DEADLINE),
    deadline_passed: AtomicBool::new(false),
    watching: AtomicBool::new(false),
    watched: Mutex::new(Watched::new()),
};

#[cfg_attr(feature = "std-locks", track_caller)]
fn lock() -> MutexGuard<'static, State> {
    PROGRAM.state.lock_or_recover()
}

/// The program's record changed: wake its waiters and raise an idle edge.
fn changed() {
    PROGRAM.changed.notify_all();
    idle_edge();
}

// ---------------------------------------------------------------------------
// Idle edges
// ---------------------------------------------------------------------------

/// Moves of the program toward idle, counted while something waits for one. A
/// wait on the program's end samples the count before it looks and sleeps
/// until the count moves, so a move between the look and the sleep is never
/// lost; the driver's parked teardowns are polled again once it moves.
///
/// Raised where a term of the end's predicates can turn: the last busy worker
/// parks, `main` parks, a timer fires or is removed, an I/O wait, library
/// thread, blocking job, signal subscription, Close observer or producer's
/// admission ends, a crash's publication or a supervised fault settles, an
/// actor's end finishes, a supervisor's stop turns into termination, and the
/// program's own record changes.
static EDGES: AtomicU64 = AtomicU64::new(0);
/// Threads sampling or waiting for an edge. A raise with none only fences.
static EDGE_WAITERS: AtomicUsize = AtomicUsize::new(0);
/// Held only to wait on or notify [`EDGE`]; no other lock is taken under it.
static EDGE_LOCK: Mutex<()> = Mutex::new(());
static EDGE: Condvar = Condvar::new();

/// The program moved toward idle: wake whatever waits for its end, and the
/// work parked until it moves.
///
/// While `main` waits, whether the program has stalled can turn on any edge.
/// The last worker to park decides it, so with every worker parked one is
/// woken to park again; the raiser may hold locks the decision takes.
pub(crate) fn idle_edge() {
    raise_edge();
    wake_parked(false);
    #[cfg(not(target_arch = "wasm32"))]
    if !PROGRAM.main_wait.load(Ordering::SeqCst).is_multiple_of(2) && !crate::driver::active() {
        crate::scheduler::wake_a_parked_worker();
    }
}

/// Scheduled work that parks until the program moves: a supervisor teardown
/// waiting on what it stops (HEW-SPEC-2026 §5.10.5). It is a waiter, not a
/// source of progress unless what it waits on ends by itself, and never
/// decides a stall.
pub(crate) trait EdgeWaiter: Send + Sync {
    /// Publish the parked work to run again. Called with no lock held that
    /// the work's own poll takes.
    fn wake(self: std::sync::Arc<Self>);

    /// Whether what the parked work waits on ends with an edge whatever the
    /// program does: a supervisor pin that its holder drops within the
    /// runtime call that took it, or drained pins whose last release is
    /// about to raise its edge. That holder is progress no turn counts.
    /// Read live at each look for a stall, with the parked list locked.
    #[cfg(not(target_arch = "wasm32"))]
    fn ends_by_itself(&self) -> bool {
        false
    }

    /// What the parked work is and where it waits.
    #[cfg(feature = "stall-dump")]
    fn describe(&self) -> String {
        String::from("a waiter")
    }
}

/// The parked waits, each with the progress stamp it parked on.
#[cfg(feature = "stall-dump")]
pub(crate) fn describe_parked(out: &mut String) {
    // Copied out first: a waiter takes its own locks to describe itself.
    let copied = PARKED.try_lock().map(|parked| {
        parked
            .iter()
            .map(|entry| (entry.stamp, std::sync::Arc::clone(&entry.waiter)))
            .collect::<Vec<_>>()
    });
    let Ok(parked) = copied else {
        out.push_str("parked waits: locked\n");
        return;
    };
    let _ = writeln!(
        out,
        "parked waits={} progress={} looked_again={} waking={} edges={} edge_waiters={}",
        parked.len(),
        crate::platform::executor::progress_stamp(),
        LOOKED_AGAIN.load(Ordering::SeqCst),
        WAKING_PARKED.load(Ordering::SeqCst),
        EDGES.load(Ordering::SeqCst),
        EDGE_WAITERS.load(Ordering::SeqCst),
    );
    for (stamp, waiter) in parked {
        let _ = writeln!(out, "  parked at progress={stamp} {}", waiter.describe());
    }
}

/// Work parked until an edge: its sample keeps raises counted while it waits,
/// and its stamp is the program's progress as it was before it last looked.
struct Parked {
    waiter: std::sync::Arc<dyn EdgeWaiter>,
    _edge: EdgeSample,
    stamp: u64,
}

static PARKED: Mutex<Vec<Parked>> = Mutex::new(Vec::new());

/// The progress stamp the last idle-point wake reaches once each waiter it
/// woke has looked again. The driver counts every pick as a step, so those
/// looks move the stamp themselves; up to here, nothing else moved.
static LOOKED_AGAIN: AtomicU64 = AtomicU64::new(0);

/// Park `waiter` until the next idle edge. `edge` was sampled before the
/// waiter last looked, so an edge raised since then wakes it at once, and a
/// turn that ended since then, which raises no edge of its own, has the next
/// idle point wake it.
/// Once no worker is left to run it, the waiter runs again at once, to the
/// wait it can never leave.
pub(crate) fn park_until_edge(waiter: std::sync::Arc<dyn EdgeWaiter>, edge: EdgeSample) {
    let stamp = edge.stamp;
    let mut parked = PARKED.lock_or_recover();
    if edge.is_current()
        && (crate::driver::active() || crate::platform::executor::actor_progress_available())
    {
        parked.push(Parked {
            waiter,
            _edge: edge,
            stamp,
        });
        return;
    }
    let _waking = WakingParkedGuard::enter();
    drop(parked);
    waiter.wake();
}

/// Looks by parked work that took what it waits on further: a teardown that
/// moved on to its next wait, or finished. Such a look runs as scheduled
/// work, which no turn counts, so it counts here: work parked before it looks
/// again at the next idle point. A look that changes nothing counts nothing.
pub(crate) static WAITER_MOVES: AtomicU64 = AtomicU64::new(0);

/// A parked waiter's look took its work further.
pub(crate) fn waiter_moved() {
    WAITER_MOVES.fetch_add(1, Ordering::Release);
}

/// Waiters popped from [`PARKED`] (or rejected at park) whose `wake()` has
/// not yet published their scheduled work. While non-zero, `stuck_while` yields
/// and `can_progress` treats them as a live wake source so a stall check
/// cannot miss an in-flight wakeup.
static WAKING_PARKED: AtomicUsize = AtomicUsize::new(0);

/// Whether any thread is currently publishing wakes for parked edge waiters.
pub(crate) fn waking_parked() -> bool {
    WAKING_PARKED.load(Ordering::SeqCst) != 0
}

struct WakingParkedGuard;

impl WakingParkedGuard {
    fn enter() -> Self {
        WAKING_PARKED.fetch_add(1, Ordering::SeqCst);
        Self
    }
}

impl Drop for WakingParkedGuard {
    fn drop(&mut self) {
        WAKING_PARKED.fetch_sub(1, Ordering::SeqCst);
    }
}

/// Whether parked work waits on something that ends by itself: see
/// [`EdgeWaiter::ends_by_itself`].
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn parked_wait_ends_by_itself() -> bool {
    // A waiter takes its own locks to answer, and code that holds those locks
    // can raise an edge, which takes this one.
    let parked: Vec<_> = PARKED
        .lock_or_recover()
        .iter()
        .map(|entry| std::sync::Arc::clone(&entry.waiter))
        .collect();
    parked.iter().any(|waiter| waiter.ends_by_itself())
}

/// Wake the parked work: all of it on an idle edge, and at an idle point only
/// what parked before the program last moved. A poll that changes nothing
/// moves nothing, so an idle point that finds only its own parks goes on to
/// decide a stall. Returns whether any was woken.
fn wake_parked(stale_only: bool) -> bool {
    let (woken, _waking): (Vec<Parked>, Option<WakingParkedGuard>) = {
        let mut parked = PARKED.lock_or_recover();
        if parked.is_empty() {
            return false;
        }
        let woken = if stale_only {
            let now = crate::platform::executor::progress_stamp();
            if now <= LOOKED_AGAIN.load(Ordering::Acquire) {
                // Only the waiters' own looks ran since the last wake.
                return false;
            }
            let (stale, current): (Vec<Parked>, Vec<Parked>) = std::mem::take(&mut *parked)
                .into_iter()
                .partition(|entry| entry.stamp != now);
            *parked = current;
            let looks = if crate::driver::active() {
                stale.len() as u64
            } else {
                0
            };
            LOOKED_AGAIN.store(now + looks, Ordering::Release);
            stale
        } else {
            std::mem::take(&mut *parked)
        };
        let guard = (!woken.is_empty()).then(WakingParkedGuard::enter);
        (woken, guard)
    };
    let any = !woken.is_empty();
    for entry in woken {
        entry.waiter.wake();
    }
    any
}

/// How much work is parked until the program moves.
#[cfg(all(test, not(target_arch = "wasm32")))]
pub(crate) fn parked_for_test() -> usize {
    PARKED.lock_or_recover().len()
}

/// The driver found nothing ready: work parked since the program last moved
/// looks again before the driver decides anything. Returns whether any did.
pub(crate) fn wake_stale_parked() -> bool {
    wake_parked(true)
}

/// Wake whatever waits for an edge.
///
/// The fence pairs with the one in [`EdgeSample::take`]: a raise that finds no
/// waiter follows a change that a waiter registering later reads in its look.
fn raise_edge() {
    std::sync::atomic::fence(Ordering::SeqCst);
    if EDGE_WAITERS.load(Ordering::Relaxed) != 0 {
        EDGES.fetch_add(1, Ordering::SeqCst);
        let _guard = EDGE_LOCK.lock_or_recover();
        EDGE.notify_all();
    }
}

/// A frequent source of work ended: an I/O wait, a message's admission, a
/// timer, a blocking job. While a worker is awake the edge is left to the last
/// one to park, which raises its own: no end predicate can turn before then.
/// A `#[background]` actor's turns may keep a worker awake for good, so in a
/// program that declares one every source raises.
pub(crate) fn idle_edge_if_parked() {
    #[cfg(not(target_arch = "wasm32"))]
    {
        // Pairs with the fence after a worker counts itself parked: a raise
        // that finds a worker awake is followed by that worker's own edge.
        std::sync::atomic::fence(Ordering::SeqCst);
        if crate::scheduler::worker_awake() && !crate::actor_names::has_background() {
            return;
        }
    }
    idle_edge();
}

/// Every worker has parked: the threaded runtime's idle point. Work parked
/// since the program last moved looks again; otherwise a `main` that waits on
/// work nothing can wake has stalled, as the driver finds when it has nothing
/// to run.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn all_idle() {
    raise_edge();
    if wake_parked(true) {
        return;
    }
    recover_if_main_stuck();
}

/// The idle edges, and the program's progress, as a waiter found them before
/// it looked at the program.
pub(crate) struct EdgeSample {
    edges: u64,
    stamp: u64,
}

impl EdgeSample {
    pub(crate) fn take() -> Self {
        EDGE_WAITERS.fetch_add(1, Ordering::SeqCst);
        std::sync::atomic::fence(Ordering::SeqCst);
        Self {
            edges: EDGES.load(Ordering::SeqCst),
            stamp: crate::platform::executor::progress_stamp(),
        }
    }

    /// Whether no edge was raised since the sample.
    pub(crate) fn is_current(&self) -> bool {
        EDGES.load(Ordering::SeqCst) == self.edges
    }

    /// Sleep until an edge is raised since the sample, or until `until` on
    /// the monotonic clock.
    pub(crate) fn wait(self, until: Option<Instant>) {
        let mut guard = EDGE_LOCK.lock_or_recover();
        while self.is_current() {
            match until {
                None => guard = EDGE.wait_or_recover(guard),
                Some(until) => {
                    let left = until.saturating_duration_since(Instant::now());
                    if left.is_zero() {
                        return;
                    }
                    guard = EDGE.wait_timeout_or_recover(guard, left).0;
                }
            }
        }
    }
}

impl Drop for EdgeSample {
    fn drop(&mut self) {
        EDGE_WAITERS.fetch_sub(1, Ordering::SeqCst);
    }
}

/// Begin a new program: a runtime was installed.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn reset() {
    let previous = {
        let mut state = lock();
        let main = match state.main {
            live @ MainTask::Live(_) => live,
            _ => MainTask::Unreachable,
        };
        PROGRAM.due_at_ns.store(NO_DEADLINE, Ordering::SeqCst);
        PROGRAM.deadline_passed.store(false, Ordering::SeqCst);
        std::mem::replace(
            &mut *state,
            State {
                main,
                ..State::new()
            },
        )
    };
    SIGNAL_REQUESTED.store(false, Ordering::SeqCst);
    WAITED_FOR_SHUTDOWN.store(false, Ordering::SeqCst);
    MAIN_TAKES_PART.store(false, Ordering::SeqCst);
    STOP_ENDED_MAIN.store(false, Ordering::SeqCst);
    MAIN_ENDS_NEXT.store(false, Ordering::SeqCst);
    observer::reset();
    crate::supervisor::reset_trees();
    if let Some(handle) = previous.deadline_timer {
        remove_deadline_timer(handle);
    }
}

/// A termination signal with no subscriber asked the program to stop.
static SIGNAL_REQUESTED: AtomicBool = AtomicBool::new(false);

/// The program has called `os.wait_for_shutdown()`: it takes its own steps
/// when it stops, and one of them may be to read standard input.
static WAITED_FOR_SHUTDOWN: AtomicBool = AtomicBool::new(false);

pub(crate) fn note_wait_for_shutdown() {
    WAITED_FOR_SHUTDOWN.store(true, Ordering::SeqCst);
    note_main_takes_part();
}

/// `main` learns of a shutdown request by itself: it has waited for one or
/// for a connection, subscribed to the termination signal, or made the
/// request. Its new work then finishes like an accepted turn's. Any other
/// `main` ends at the first new work that Close refuses.
static MAIN_TAKES_PART: AtomicBool = AtomicBool::new(false);

/// The stop cancelled `main`: a signal did, or new work that Close refused.
static STOP_ENDED_MAIN: AtomicBool = AtomicBool::new(false);

/// Whether the running code belongs to `main`: its body, a task of it, or a
/// generator either one drives.
fn is_main_work() -> bool {
    !crate::execution_context::current_work_is_accepted()
        && crate::coro_root::current_work_is_process_roots()
}

/// The running code does what tells it of a shutdown request.
pub(crate) fn note_main_takes_part() {
    if !MAIN_TAKES_PART.load(Ordering::Relaxed) && is_main_work() {
        MAIN_TAKES_PART.store(true, Ordering::SeqCst);
        // A signal that found `main` running has not ended it yet.
        end_main_if_asked();
    }
}

/// Whether the running code is a `main` whose new work Close still admits,
/// until a deadline cuts it: one that takes part, or the cleanup of any. The
/// end of `main` runs its cleanup, so what that starts belongs to the end,
/// also when the end is a wait for input that a signal released.
pub(crate) fn main_finishes_its_work() -> bool {
    if !is_main_work() {
        return false;
    }
    let state = lock();
    match state.stage {
        Stage::Running if MAIN_TAKES_PART.load(Ordering::SeqCst) => true,
        Stage::Running | Stage::Ended => {
            !state.cut && matches!(state.main, MainTask::Live(main) if !main.cancels_running_code())
        }
        _ => false,
    }
}

/// Close refused new work of the running code. When that is a `main` the
/// request has not reached, end `main` here as an expired scope ends, with no
/// report: returns true, and the caller leaves its operation pending for the
/// cancellation to withdraw.
pub(crate) fn refusal_ends_main() -> bool {
    if !is_main_work() {
        return false;
    }
    {
        let state = lock();
        if state.admission == Admission::Open
            || state.stage != Stage::Running
            || !matches!(state.main, MainTask::Live(main) if main.cancels_running_code())
        {
            return false;
        }
    }
    STOP_ENDED_MAIN.store(true, Ordering::SeqCst);
    cancel_main();
    true
}

/// A signal asked `main` to end while it ran. It ends at the next suspension
/// or safepoint it reaches, unless it first does what makes it take part.
static MAIN_ENDS_NEXT: AtomicBool = AtomicBool::new(false);

/// `main` blocks its thread at a suspension where its stack cannot park.
static MAIN_BLOCKS: AtomicBool = AtomicBool::new(false);

/// A termination signal ends a `main` that has no part in the stop: in the
/// wait it is in, or at its next suspension or safepoint, as an expired scope
/// ends, with no report. Accepted turns finish.
fn signal_ends_main() {
    let waits = {
        // `main` stays registered, with what its wait reads, under the lock.
        let state = lock();
        let main = match state.main {
            MainTask::Live(main) if state.stage == Stage::Running => main,
            _ => return,
        };
        if MAIN_TAKES_PART.load(Ordering::SeqCst) {
            return;
        }
        STOP_ENDED_MAIN.store(true, Ordering::SeqCst);
        // `main` announces a wait before it reads this, and this is written
        // before the wait is read, so one of the two sees the other.
        MAIN_ENDS_NEXT.store(true, Ordering::SeqCst);
        main.is_waiting() || MAIN_BLOCKS.load(Ordering::SeqCst)
    };
    if waits {
        end_main_if_asked();
    }
}

/// `main` waits, or reached a safepoint: end it here if a signal asked to.
fn end_main_if_asked() {
    if !MAIN_ENDS_NEXT.swap(false, Ordering::SeqCst) {
        return;
    }
    if MAIN_TAKES_PART.load(Ordering::SeqCst) {
        STOP_ENDED_MAIN.store(false, Ordering::SeqCst);
    } else {
        cancel_main();
    }
}

/// Whether the stop has ended the `main` whose wait just found its result
/// ready. A wait asks this after it reads readiness: the signal ends `main`
/// before the stop acts, so a result that the stop itself produced is never
/// read without this being visible. The wait then reports that it is pending,
/// and its caller withdraws it as it does any cancelled wait. A deadline that
/// passes meanwhile does not count: a result that is ready wins against it.
pub(crate) fn main_ends_here() -> bool {
    if !STOP_ENDED_MAIN.load(Ordering::Acquire) || !is_main_work() {
        return false;
    }
    // A signal that found `main` running left it a note. `main` reads it here,
    // at a suspension. A task of `main` leaves it: `main` may still run, and
    // take part in the stop.
    if !crate::turn_poll::suppressed() && crate::coro_root::runs_in_process_root_body() {
        end_main_if_asked();
    }
    STOP_ENDED_MAIN.load(Ordering::Acquire) && crate::turn_poll::cancellation_is_pending()
}

/// The status a wait reports: `status`, or `pending` if the stop ended the
/// `main` that waits before it took the result.
pub(crate) fn wait_status<T: PartialEq>(status: T, pending: T) -> T {
    if status != pending && main_ends_here() {
        pending
    } else {
        status
    }
}

/// Held while the running code, if it is `main`, blocks its thread on a wait.
pub(crate) struct MainBlocks(bool);

impl MainBlocks {
    pub(crate) fn begin() -> Self {
        let main = crate::coro_root::runs_in_process_root_body();
        if main {
            MAIN_BLOCKS.store(true, Ordering::SeqCst);
            end_main_if_asked();
        }
        Self(main)
    }
}

impl Drop for MainBlocks {
    fn drop(&mut self) {
        if self.0 {
            MAIN_BLOCKS.store(false, Ordering::SeqCst);
        }
    }
}

/// Whether a request that the running code gives up on stays queued: it was
/// accepted before the signal that ended `main`, so its turn still runs.
pub(crate) fn leaves_accepted_requests() -> bool {
    STOP_ENDED_MAIN.load(Ordering::Relaxed)
        && SIGNAL_REQUESTED.load(Ordering::SeqCst)
        && is_main_work()
}

/// Whether the running code is a `main` that the stop ended and that has not
/// yet unwound. A refused start of a process or a listener has no wait to
/// withdraw, so `main` meets the refusal before its cancellation: unwrapping
/// it is the end the request asked for, not a failure.
pub(crate) fn main_unwraps_its_refusal() -> bool {
    STOP_ENDED_MAIN.load(Ordering::SeqCst)
        && is_main_work()
        && crate::turn_poll::cancellation_is_pending()
}

/// Whether a termination signal asked the program to stop and the program
/// leaves the stop to the runtime. Whoever sent the signal is not about to
/// type a line, so a wait for standard input then holds nothing open: once
/// only such waits remain, they are cancelled.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn signal_releases_stdin() -> bool {
    SIGNAL_REQUESTED.load(Ordering::SeqCst) && !WAITED_FOR_SHUTDOWN.load(Ordering::SeqCst)
}

/// Whether reads of standard input are what a signalled program waits on.
#[cfg(not(target_arch = "wasm32"))]
fn stdin_released() -> bool {
    signal_releases_stdin() && crate::reactor::queued_stdin_reads() != 0
}

#[cfg(target_arch = "wasm32")]
fn stdin_released() -> bool {
    false
}

/// Whether a pending timer of `wheel` can wake the program. Two kinds cannot: a
/// restart delay that a shutdown request left without a purpose, and, in a
/// program that waits for standard input after a signal, the shutdown deadline
/// with all that comes due after it.
///
/// # Safety
/// The wheel must be live for this call.
pub(crate) unsafe fn has_waking_timer(wheel: *mut crate::timer_wheel::HewTimerWheel) -> bool {
    let delays_yield = crate::supervisor::delays_yield();
    let cut_at_ns = if stdin_released() {
        PROGRAM.due_at_ns.load(Ordering::SeqCst)
    } else {
        NO_DEADLINE
    };
    let wakes = |callback, deadline: crate::timer_deadline::Deadline| {
        (cut_at_ns == NO_DEADLINE || deadline.saturated_nanos() < cut_at_ns)
            && !(delays_yield && crate::supervisor::ends_a_delay(callback))
    };
    // SAFETY: forwarded from the caller.
    unsafe { crate::timer_wheel::timer_wheel_holds(wheel, wakes) }
}

/// Whether a request was made.
pub(crate) fn is_requested() -> bool {
    lock().admission != Admission::Open
}

/// Whether the program is ending: a request was made, its work was cut or
/// reported as a stall, or its actors are stopping. A cancellation is then how
/// the run ends, not a fault.
pub(crate) fn is_ending() -> bool {
    let state = lock();
    state.admission != Admission::Open || !matches!(state.stage, Stage::Running | Stage::Closed)
}

/// The program's end arrived: a restart still in its replacement's `init` is
/// cancelled and a stop held behind a restart applies now.
fn end_arrived() {
    crate::supervisor::program_end();
}

/// Whether runtime cleanup has begun and requests are refused.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn is_closed() -> bool {
    lock().stage == Stage::Closed
}

/// Refuse every later request; runtime cleanup has begun. Returns false while
/// a deadline cut is running.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn close_for_cleanup() -> bool {
    let mut state = lock();
    if state.stage == Stage::Cutting {
        return false;
    }
    state.stage = Stage::Closed;
    drop(state);
    crate::supervisor::cut_restarts().carry_out();
    true
}

/// The process root returned and there is no runtime to stop: let a cut that
/// has begun report and fail the run before the status is read, and refuse
/// every later one.
pub(crate) fn leave() {
    let timer = {
        let mut state = lock();
        while state.stage == Stage::Cutting {
            state = PROGRAM.changed.wait_or_recover(state);
        }
        state.stage = Stage::Closed;
        state.deadline_timer.take()
    };
    if let Some(handle) = timer {
        remove_deadline_timer(handle);
    }
}

fn now_ns() -> u64 {
    crate::clock::runtime_now_ns()
}

// ---------------------------------------------------------------------------
// The process root
// ---------------------------------------------------------------------------

/// `main`'s body while it runs as a root task, so a cut can cancel it: its
/// retained token, and the latch that wakes it.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct MainRoot {
    context: *mut crate::execution_context::HewExecutionContext,
    token: *mut HewCancellationToken,
    readiness: *const Readiness,
    poll: crate::turn_poll::ThreadPoll,
}

/// Whether the running code is the body of a live `main` after Close. It may
/// still start an actor, which is no work until something calls it. Its forks,
/// nested host invocations and external producers have distinct execution
/// contexts, even when driven on the same thread.
pub(crate) fn main_can_spawn() -> bool {
    if !crate::coro_root::current_context_is_process_root() {
        return false;
    }
    let context = crate::execution_context::current_context();
    let state = lock();
    state.stage == Stage::Running
        && state.admission != Admission::Open
        && matches!(state.main, MainTask::Live(main) if main.context == context)
}

impl MainRoot {
    /// Register the outermost root of the process. A root entered while
    /// another runs, at a hosting boundary, is part of that root.
    ///
    /// # Safety
    /// `token` is the live cancellation token of the root task being driven,
    /// and `readiness` the latch its driver waits on until it ends.
    pub(crate) unsafe fn enter(
        token: *mut HewCancellationToken,
        readiness: &Readiness,
    ) -> Option<Self> {
        let mut state = lock();
        if matches!(state.main, MainTask::Live(_)) {
            return None;
        }
        // SAFETY: the caller lends a live token; the registration keeps it.
        unsafe { hew_cancel_token_retain(token) };
        let main = Self {
            token,
            readiness,
            context: crate::execution_context::current_context(),
            poll: crate::turn_poll::ThreadPoll::current(),
        };
        state.main = MainTask::Live(main);
        Some(main)
    }

    /// Wait on the root's latch at a suspension.
    pub(crate) fn park(self, readiness: &Readiness) {
        debug_assert!(std::ptr::eq(self.readiness, readiness));
        let parked = PROGRAM.main_wait.fetch_add(1, Ordering::SeqCst) + 1;
        end_main_if_asked();
        main_yielded();
        raise_edge();
        recover_if_main_stuck();
        readiness.wait_then(|| PROGRAM.main_wait.store(parked + 1, Ordering::SeqCst));
    }

    /// The body ended, by its cancellation when `cancelled`.
    pub(crate) fn finish(self, cancelled: bool) {
        {
            let mut state = lock();
            let cut = matches!(state.stage, Stage::Cutting | Stage::Ended);
            state.main = if cancelled && cut {
                MainTask::Cancelled
            } else {
                MainTask::Returned
            };
        }
        // SAFETY: the registration owned this reference.
        unsafe { hew_cancel_token_release(self.token) };
        changed();
    }

    /// Whether a cancellation of `main` reaches the code running on this
    /// thread. It passes cleanup by, which runs to its end.
    fn cancels_running_code(self) -> bool {
        crate::turn_poll::cancelled_through(self.token)
    }

    /// Whether it waits for something, rather than for its turn to run.
    fn is_waiting(self) -> bool {
        self.wait().is_some()
    }

    /// The park it waits in with no wake pending, if it waits. The wake is
    /// read first: `main` leaves the park before it consumes one.
    fn wait(self) -> Option<u64> {
        // SAFETY: the latch outlives the registration that names it.
        let readiness = unsafe { &*self.readiness };
        if readiness.is_pending() || crate::driver::root_is_ready(self.readiness) {
            return None;
        }
        let wait = PROGRAM.main_wait.load(Ordering::SeqCst);
        (wait % 2 == 1).then_some(wait)
    }

    /// Cancel it at its next suspension or safepoint.
    fn cancel(self) {
        // SAFETY: the registration holds a reference while the record names
        // it, and this call is made under no other owner of it.
        unsafe { hew_cancel_token_cancel(self.token, crate::fault::HEW_FAULT_CANCELLED) };
    }
}

/// What `main` is doing while it has not returned.
fn main_activity(state: &State) -> Option<&'static str> {
    if state.root_finished_ns.is_some() {
        return None;
    }
    match state.main {
        MainTask::Cancelled | MainTask::Returned => None,
        MainTask::Live(main) if main.is_waiting() => Some(SUSPENDED),
        MainTask::Live(_) | MainTask::Unreachable => Some(RUNNING),
    }
}

/// Cancel `main` at its next suspension or safepoint.
fn cancel_main() {
    let main = {
        let state = lock();
        let MainTask::Live(main) = state.main else {
            return;
        };
        // SAFETY: the registration's reference keeps the token live under the
        // lock; this one keeps it through the cancellation.
        unsafe { hew_cancel_token_retain(main.token) };
        main
    };
    // Cancellation wakes the parked root.
    main.cancel();
    // SAFETY: the reference retained above.
    unsafe { hew_cancel_token_release(main.token) };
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
pub extern "C" fn hew_shutdown_request(within_ns: i64, code: i64, has_code: bool) {
    if has_code {
        crate::exit_status::record_requested_code(code);
    }
    let within = u64::try_from(within_ns).ok().map(Duration::from_nanos);
    note_main_takes_part();
    request(Origin::Program, within);
}

/// Record a shutdown request and close admission on the first one.
///
/// Runs on the thread that made the request: a handler, `main`, the native
/// signal dispatcher, or the driver's process thread for a signal it was
/// handed.
/// Whether `main` ended by a trap or a panic.
static ROOT_FAULTED: AtomicBool = AtomicBool::new(false);

/// Record that `main` ended by a trap or a panic, after its report.
pub(crate) fn note_root_fault() {
    ROOT_FAULTED.store(true, Ordering::SeqCst);
}

/// A `main` that ended by a trap or a panic is a shutdown request
/// (HEW-SPEC-2026 §5.9.2), bounded by `HEW_SHUTDOWN_WITHIN` or else due at
/// once: the work it leaves is cut, idle actors stop in order, and the exit
/// status already records the fault.
pub(crate) fn request_if_root_failed() {
    if !ROOT_FAULTED.swap(false, Ordering::SeqCst) {
        return;
    }
    #[cfg(not(target_arch = "wasm32"))]
    let within = crate::shutdown_signal::operator_within_or_now();
    #[cfg(target_arch = "wasm32")]
    let within = Duration::ZERO;
    request(Origin::Program, Some(within));
}

/// A top-level supervisor that failed (its restart budget spent, or a child's
/// crash escalated past it) is a shutdown request (HEW-SPEC-2026 §5.9.2).
/// Unlike a failed `main`, the root task may still be running and can observe
/// the failure, so only `HEW_SHUTDOWN_WITHIN` bounds it: Close ends admission
/// and wakes shutdown observers, and the work left finishes.
pub(crate) fn request_for_failed_tree() {
    #[cfg(not(target_arch = "wasm32"))]
    let within = crate::shutdown_signal::operator_within();
    #[cfg(target_arch = "wasm32")]
    let within = None;
    request(Origin::Program, within);
}

pub(crate) fn request(origin: Origin, within: Option<Duration>) {
    if origin == Origin::Signal {
        SIGNAL_REQUESTED.store(true, Ordering::SeqCst);
    }
    let now = now_ns();
    let (first, replaced) = {
        let mut state = lock();
        if state.stage == Stage::Closed {
            return;
        }
        let first = state.admission == Admission::Open;
        if first {
            state.admission = Admission::Notifying;
        }
        let moved = earlier_deadline(state.deadline, now, within);
        if let Some(deadline) = moved {
            state.deadline = Some(deadline);
        }
        let replaced = moved
            .filter(|_| state.deadline_applies())
            .and_then(|deadline| {
                PROGRAM.due_at_ns.store(deadline.at_ns, Ordering::SeqCst);
                let replaced = state.deadline_timer.take();
                state.deadline_timer = arm_deadline_timer(deadline.at_ns);
                replaced
            });
        (first, replaced)
    };
    if let Some(replaced) = replaced {
        remove_deadline_timer(replaced);
    }
    close(origin, first);
    if origin == Origin::Signal && !announce_signal_stop() {
        announce_if_the_stop_lingers();
    }
    // A stall the Close leaves is decided after the announcement.
    if first {
        lock().admission = Admission::Closed;
    }
    changed();
}

/// End `main` if a signal asks for the stop, and at the `first` request refuse
/// new root work and wake what waits for that.
fn close(origin: Origin, first: bool) {
    if origin == Origin::Signal {
        // Before Close: that can end an actor `main` waits for, whose reply
        // would let `main` run on.
        signal_ends_main();
    }
    // At once: a restart that begins from here on runs as usual, and one that
    // begins before this is cancelled.
    end_arrived();
    if first {
        #[cfg(all(test, not(target_arch = "wasm32")))]
        crate::supervisor::order_hooks::hit(
            crate::supervisor::order_hooks::Point::AdmissionClosing,
            0,
        );
        crate::platform::executor::publish_shutdown_phase(Phase::Requested);
        crate::platform::executor::close_admission_for_shutdown();
        close_observers();
        // A root call parked on a full mailbox is refused at Close: each
        // capacity wait polls its admission again, and only an accepted
        // turn's call parks once more.
        crate::lifetime::live_actors::wake_capacity_waits();
    }
}

/// How long a stop that found no work to announce may take before it says
/// what it still runs. An ordinary cleanup is over by then and says nothing.
const QUIET_STOP: Duration = Duration::from_secs(1);

/// A signal's stop had nothing to finish but cleanup and stop hooks. If they
/// are slow, say what runs and how to end the program now. The driver runs on
/// virtual time, where nothing is slow.
#[cfg(not(target_arch = "wasm32"))]
fn announce_if_the_stop_lingers() {
    if crate::driver::active() {
        return;
    }
    // Without the thread the stop is only quieter.
    let _ = std::thread::Builder::new()
        .name("hew-stopping".into())
        .spawn(|| {
            std::thread::sleep(QUIET_STOP);
            announce_slow_stop();
        });
}

#[cfg(target_arch = "wasm32")]
fn announce_if_the_stop_lingers() {}

/// Whether a cut or a stall says how the stop ends, in a report of its own. A
/// cut that is due can begin before the signal that asked for it is announced.
fn ends_with_its_own_report(state: &State) -> bool {
    match state.stage {
        Stage::Running => state
            .deadline
            .is_some_and(|deadline| now_ns() >= deadline.at_ns),
        Stage::Cutting | Stage::Ended | Stage::Closed => true,
        Stage::Stopping => state.cut || state.stall_reported,
    }
}

#[cfg(not(target_arch = "wasm32"))]
fn announce_slow_stop() {
    let (main, bound) = {
        let state = lock();
        if ends_with_its_own_report(&state) {
            return;
        }
        // The deadline bounds only the work before Stop.
        let bound = if state.stage == Stage::Running {
            format!(" ({})", deadline_text(&state))
        } else {
            String::new()
        };
        (main_activity(&state), bound)
    };
    let work = census();
    if main.is_none() && work.is_empty() {
        return;
    }
    write_stopping_report(&bound, main, &work);
}

fn deadline_text(state: &State) -> String {
    state.deadline.map_or_else(
        || "no deadline".to_owned(),
        |deadline| format!("within {}", literal_duration(deadline.within)),
    )
}

fn write_stopping_report(bound: &str, main: Option<&str>, work: &Census) {
    let finishing = if work.is_empty() {
        "main".to_owned()
    } else {
        actors(work.len())
    };
    write_report(
        &format!("stopping; finishing {finishing}{bound}. Signal again to end now."),
        main,
        work,
    );
}

/// A termination signal that finds work remaining says what it waits for
/// and how to end the program now. Returns whether it did.
fn announce_signal_stop() -> bool {
    let (main, bound) = {
        let state = lock();
        if state.stage == Stage::Stopping || ends_with_its_own_report(&state) {
            return false;
        }
        // One the stop ended has only its cleanup left.
        let main = main_activity(&state).filter(|_| !STOP_ENDED_MAIN.load(Ordering::SeqCst));
        (main, deadline_text(&state))
    };
    let work = census();
    if main.is_none() && work.is_empty() {
        return false;
    }
    // A program that only waits at a prompt ends now.
    #[cfg(not(target_arch = "wasm32"))]
    if main == Some(SUSPENDED)
        && work.is_empty()
        && stdin_released()
        && crate::shutdown::only_stdin_holds()
    {
        return false;
    }
    write_stopping_report(&format!(" ({bound})"), main, &work);
    true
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

/// The deadline arrived. On the threaded runtime the cut waits for turns to
/// unwind, so it runs on the process thread once the root finished, and on a
/// thread of its own while it runs. The driver takes it before its next pick.
unsafe extern "C" fn deadline_arrived(_data: *mut c_void) {
    let root_runs = {
        let mut state = lock();
        state.deadline_timer = None;
        state.root_finished_ns.is_none()
    };
    if crate::driver::active() {
        return;
    }
    #[cfg(not(target_arch = "wasm32"))]
    if root_runs && claim_cut() {
        crate::platform::executor::start_deadline_cut();
    }
    let _ = root_runs;
    changed();
}

/// Whether the deadline has arrived with the program still running.
pub(crate) fn deadline_due() -> bool {
    let due = PROGRAM.due_at_ns.load(Ordering::Acquire);
    due != NO_DEADLINE && now_ns() >= due
}

/// Claim the one cut a due deadline makes.
fn claim_cut() -> bool {
    let mut state = lock();
    let due = state
        .deadline
        .is_some_and(|deadline| now_ns() >= deadline.at_ns);
    let claimed = due && state.deadline_applies();
    if claimed {
        state.cut_from = state.stage;
        state.stage = Stage::Cutting;
        PROGRAM.due_at_ns.store(NO_DEADLINE, Ordering::SeqCst);
    }
    claimed
}

/// A due deadline cuts what remains: `main`, when the root still runs, and
/// every actor with work.
/// Returns whether this call made it.
pub(crate) fn cut_if_due() -> bool {
    let claimed = claim_cut();
    if claimed {
        run_cut();
    }
    claimed
}

/// A sticky observer reaches a suspension boundary even when already ready.
/// The driver can apply an expired cut on this thread. A worker lends its
/// operation to the cut and parks until the cut publishes cancellation.
pub(crate) fn cut_before_observing(
    operation: &std::sync::Arc<crate::async_io::HewAsyncIo>,
) -> bool {
    if crate::driver::active() {
        if deadline_due() {
            cut_if_due();
        }
    } else {
        #[cfg(not(target_arch = "wasm32"))]
        {
            let mut state = lock();
            if state.stage == Stage::Cutting || (state.deadline_applies() && deadline_due()) {
                state
                    .cut_observers
                    .push(std::sync::Arc::downgrade(operation));
                return true;
            }
        }
    }
    let _ = operation;
    false
}

/// Run the cut this caller claimed.
pub(crate) fn run_cut() {
    let ended = cut();
    #[cfg(not(target_arch = "wasm32"))]
    let observers;
    {
        let mut state = lock();
        debug_assert_eq!(state.stage, Stage::Cutting);
        state.stage = if ended { Stage::Ended } else { state.cut_from };
        state.cut = ended;
        #[cfg(not(target_arch = "wasm32"))]
        {
            observers = std::mem::take(&mut state.cut_observers);
        }
    }
    #[cfg(not(target_arch = "wasm32"))]
    for observer in observers.into_iter().filter_map(|weak| weak.upgrade()) {
        observer.complete(Ok(crate::async_io::IoValue::Count(0)));
    }
    changed();
}

/// Record an unfinished run, flush output and end the process with its status.
fn exit_unfinished() -> ! {
    crate::supervisor::write_reports();
    crate::exit_status::record_unfinished_work();
    let status = crate::exit_status::hew_runtime_exit_status();
    crate::profiler::record();
    crate::output::flush();
    crate::test_report::finish(status);
    // JUSTIFIED: a cancelled turn never yielded, so its cleanup can never
    // run; the OS reclaims what it still holds.
    std::process::exit(status);
}

/// The deadline arrived but nothing can apply it.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn exit_without_cut(reason: &str) -> ! {
    write_report(
        &format!("shutdown deadline reached; {reason}"),
        None,
        &census(),
    );
    exit_unfinished();
}

// ---------------------------------------------------------------------------
// The end loop
// ---------------------------------------------------------------------------

/// The process root finished: run until the program's work is done, or cut by
/// a shutdown deadline, or until a stall leaves nothing more to cancel.
///
/// Periodic handlers keep ticking, listeners keep accepting and supervisors
/// keep restarting while work remains, exactly as before the root finished: a
/// restart under way finishes, and a stop held behind it then applies (spec
/// 5.3). A stall cancels what nothing can wake; the turns it cancelled then
/// unwind and the work behind them goes on, so the stop order starts from a
/// program that settled.
pub(crate) fn finish_root() {
    lock().root_finished_ns = Some(now_ns());
    loop {
        let edge = EdgeSample::take();
        if !crate::driver::active() {
            cut_if_due();
        }
        let admission = {
            let mut state = lock();
            while state.stage == Stage::Cutting || state.admission == Admission::Notifying {
                state = PROGRAM.changed.wait_or_recover(state);
            }
            state.admission
        };
        if lock().cut {
            return;
        }
        if !crate::platform::executor::program_work_remains() {
            // A concurrent Close can turn parked observers into runnable work
            // across the census. Sample that work after all wakes publish.
            if lock().admission != admission {
                continue;
            }
            if admission == Admission::Open && observers().has_waiters() {
                request(Origin::Program, None);
                continue;
            }
            return;
        }
        // Nothing more can move: the stop order goes on from what is left.
        if wait_for_edge(edge, unarmed_deadline(), || {
            crate::platform::executor::program_work_remains()
        }) == Recovery::Stuck
        {
            return;
        }
    }
}

/// Wait on the process thread, after `main` returned, until the program
/// moves: the driver runs it, and a thread sleeps until an edge raised since
/// `edge` was sampled, or `until`. Where nothing can move while `still` holds,
/// this is the idle point: the stall ladder takes its next rung. `Stuck` when
/// no rung changed anything.
pub(crate) fn wait_for_edge(
    edge: EdgeSample,
    until: Option<Instant>,
    still: impl Fn() -> bool,
) -> Recovery {
    if crate::driver::active() {
        drop(edge);
        return match crate::driver::advance_program(still) {
            crate::driver::Advance::Recheck => Recovery::Changed,
            crate::driver::Advance::Stuck => Recovery::Stuck,
        };
    }
    let stuck = || still() && stuck_while(main_is_still);
    if stuck() {
        drop(edge);
        return recover_stall(stuck);
    }
    edge.wait(until);
    Recovery::Changed
}

/// When a deadline that no timer could be armed for comes due.
fn unarmed_deadline() -> Option<Instant> {
    let state = lock();
    let deadline = state.deadline.filter(|_| state.deadline_timer.is_none())?;
    Some(Instant::now() + Duration::from_nanos(deadline.at_ns.saturating_sub(now_ns())))
}

/// `main` waits on work that nothing can wake, on the threaded runtime: the
/// program has stalled, and its recovery cancels `main`. The driver finds this
/// when it has nothing to run.
fn recover_if_main_stuck() {
    if crate::driver::active() || PROGRAM.main_wait.load(Ordering::SeqCst).is_multiple_of(2) {
        return;
    }
    // While a Close or a cut is under way it decides nothing: its end raises
    // an edge.
    let waiting = || {
        let state = lock();
        match state.main {
            MainTask::Live(main)
                if matches!(state.stage, Stage::Running | Stage::Ended)
                    && state.admission != Admission::Notifying =>
            {
                main.wait()
            }
            _ => None,
        }
    };
    let stuck = || stuck_while(waiting);
    while stuck() {
        if recover_stall(stuck) == Recovery::Stuck {
            // `main` still waits after its cancellation and no rung is left
            // to move it, so it can never return.
            exit_stalled();
        }
    }
}

/// Whether nothing can wake the threaded program while `main` stays where
/// `still` finds it, before and after the scan: a `main` that woke, or parked
/// again, between the looks may have made work the scan missed.
fn stuck_while(still: impl Fn() -> Option<u64>) -> bool {
    while waking_parked() {
        std::thread::yield_now();
    }
    still().is_some_and(|before| {
        !crate::platform::executor::program_can_progress() && still() == Some(before)
    })
}

/// Whether `main` can wake nothing: it has not started or has ended, it waits
/// at a suspension, or it is the caller, waiting on the program's end. The
/// park it waits in, or zero. While a Close wakes what waits for it nothing is
/// still; the Close raises an edge when it is through.
fn main_is_still() -> Option<u64> {
    let state = lock();
    if state.admission == Admission::Notifying {
        return None;
    }
    if crate::coro_root::current_context_is_process_root() {
        return Some(0);
    }
    match state.main {
        MainTask::Live(main) => main.wait(),
        MainTask::Unreachable | MainTask::Cancelled | MainTask::Returned => Some(0),
    }
}

/// The program's work ended: actors may stop in order. Stop follows Close
/// (spec 5.9.4), also when nothing requested the end: a stop hook may still
/// wait for the shutdown.
pub(crate) fn settle() {
    crate::profiler::record();
    let timer = {
        let mut state = lock();
        while state.stage == Stage::Cutting {
            state = PROGRAM.changed.wait_or_recover(state);
        }
        state.stage = Stage::Stopping;
        PROGRAM.due_at_ns.store(NO_DEADLINE, Ordering::SeqCst);
        state.deadline_timer.take()
    };
    if let Some(handle) = timer {
        remove_deadline_timer(handle);
    }
    crate::supervisor::cut_restarts().carry_out();
    if lock().admission == Admission::Open {
        // First: a `#[background]` actor that waits for the shutdown would run
        // on once it has come, and could still end the program its own way.
        ProgramStop::end_background();
        request(Origin::Program, None);
    }
    crate::platform::executor::publish_shutdown_phase(Phase::Stopping);
}

/// Whether the program's actors are being stopped in order: a `#[background]`
/// actor's turns are then the stop's own work.
pub(crate) fn is_stopping() -> bool {
    lock().stage == Stage::Stopping
}

/// Serializes the stall ladder. On worker threads the last worker to park and
/// the process thread can each find the same stall; the first takes a rung,
/// and each later one reads the stall again under this lock before it acts.
static STALL: Mutex<()> = Mutex::new(());

/// What one call of [`recover_stall`] did.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Recovery {
    /// A rung changed something, or the program can move again.
    Changed,
    /// Nothing in the end-of-life table can move.
    Stuck,
}

/// Whether the program waits for a shutdown request from outside. Once `main`
/// has returned it makes that request itself when nothing else can move it.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn awaits_external_request() -> bool {
    lock().root_finished_ns.is_none() && observer::code_waits_for_close()
}

/// Nothing but the shutdown can still move a program whose `main` has returned:
/// request it. Whoever waits for that, itself or through a call or a stop, goes
/// on.
fn request_awaited_close() -> bool {
    let open = {
        let state = lock();
        state.root_finished_ns.is_some() && state.admission == Admission::Open
    };
    let awaited = open && observer::code_waits_for_close();
    if awaited {
        request(Origin::Program, None);
    }
    awaited
}

/// Nothing can wake what remains (HEW-SPEC-2026 §5.9.5): take the stall
/// ladder's next rung. Each returns after the first that changes anything; the
/// next idle point calls again. Where code waits for a shutdown that nothing
/// has requested, requesting it comes first and is no stall.
///
/// 1. Report the stall, once for the program, and cancel `main` when it waits
///    and every handler turn nothing can wake.
/// 2. Cut every stop hook that waits.
/// 3. Leave behind every cut end whose cleanup still waits: its waiters wake
///    and the stop goes on to the next actor, but it is never freed.
///
/// After a termination signal, a program left waiting only for standard input
/// takes the same steps with no report and no failure: the signal ended it.
///
/// `stuck` is read again under the ladder's lock: a rung that another idle
/// point took since the caller looked may already have let the program move.
pub(crate) fn recover_stall(stuck: impl Fn() -> bool) -> Recovery {
    let _stall = STALL.lock_or_recover();
    if !stuck() {
        return Recovery::Changed;
    }
    if request_awaited_close() {
        return Recovery::Changed;
    }
    let main = main_waits_while_running();
    if main && crate::actor_native::wait_graph::join::report_cycle(true) {
        return Recovery::Changed;
    }
    // Reported first: ending the stage gives up the restarts it names.
    if !stdin_released() {
        write_stall_report();
    }
    // Taken before `main` runs its cleanup: what that starts has not stalled.
    let stalled = stalled_turns();
    let restarts = end_running_stage();
    if main {
        cancel_main();
    }
    let cancelled = cancel_turns(stalled) | main;
    if let Some(restarts) = restarts {
        restarts.carry_out();
    }
    if cancelled || cut_waiting_hooks() || leave_waiting_cleanups() {
        return Recovery::Changed;
    }
    Recovery::Stuck
}

/// Whether a stall was reported: the program then exits 1.
pub(crate) fn stall_reported() -> bool {
    lock().stall_reported
}

/// End the process after a stall that no rung could move: the report is
/// written, and the status records the unfinished work.
pub(crate) fn exit_stalled() -> ! {
    exit_unfinished();
}

/// Whether `main` waits for something while the program still runs.
fn main_waits_while_running() -> bool {
    let state = lock();
    state.stage == Stage::Running && matches!(state.main, MainTask::Live(main) if main.is_waiting())
}

/// A stall ends what was running, and the restarts with it, once.
fn end_running_stage() -> Option<crate::supervisor::CutRestarts> {
    {
        let mut state = lock();
        if state.stage != Stage::Running {
            return None;
        }
        state.stage = Stage::Ended;
    }
    Some(crate::supervisor::cut_restarts())
}

/// Write the stall report, once for the program. The caller holds [`STALL`].
fn write_stall_report() {
    if std::mem::replace(&mut lock().stall_reported, true) {
        return;
    }
    crate::profiler::record();
    let main = main_activity(&lock());
    let work = census();
    // When only `main` is stuck, the heading names it rather than no actors.
    let waiting = if work.is_empty() && main.is_some() {
        "main waits".to_owned()
    } else {
        actors_verb(work.len(), "waits", "wait")
    };
    let clock = if crate::driver::a_timer_cannot_come_due() {
        "; time does not pass in a generator"
    } else {
        ""
    };
    write_report(
        &format!("program cannot finish: {waiting} on work that cannot arrive{clock}"),
        main,
        &work,
    );
    crate::exit_status::record_unfinished_work();
    #[cfg(feature = "stall-dump")]
    crate::stall_dump::write();
}

/// Rung 1: cancel every handler turn parked where nothing can wake it,
/// keeping its actor: the turn unwinds, the messages queued behind it are
/// discarded and the actor serves later ones and stops in order with its
/// hooks. Returns whether one was newly cancelled. The caller holds [`STALL`].
fn cancel_turns(turns: Vec<crate::lifetime::live_actors::ActorIncarnation>) -> bool {
    let mut cancelled = false;
    for live in turns {
        let Some(pin) = crate::lifetime::live_actors::pin_incarnation(live) else {
            continue;
        };
        // SAFETY: the identity pin retains this exact allocation for the
        // request.
        cancelled |= unsafe { crate::actor::request_turn_cancel(pin.as_ptr()) };
    }
    cancelled
}

/// The actors whose turn waits on what cannot arrive.
fn stalled_turns() -> Vec<crate::lifetime::live_actors::ActorIncarnation> {
    let mut stalled = crate::lifetime::live_actors::snapshot_live_incarnations();
    stalled.retain(|live| {
        crate::lifetime::live_actors::pin_incarnation(*live).is_some_and(|pin| {
            let actor = pin.actor();
            !actor.is_background()
                && crate::actor::handler_turn_is_parked(actor)
                && suspended_turn_holds_work(actor)
        })
    });
    stalled
}

/// Rung 2: every graceful end still under way waits on what cannot arrive, a
/// stop hook or the turns queued before it; cut each one. Returns whether one
/// was. The caller holds [`STALL`].
fn cut_waiting_hooks() -> bool {
    let mut cut = false;
    for live in crate::lifetime::live_actors::snapshot_live_incarnations() {
        let Some(pin) = crate::lifetime::live_actors::pin_incarnation(live) else {
            continue;
        };
        let graceful = pin.actor().native_completion().is_some_and(|completion| {
            !completion.is_finished()
                && completion.cause() == Some(crate::actor_native::EndCause::Stop)
        });
        if graceful {
            // SAFETY: the identity pin retains this exact allocation.
            unsafe { crate::actor::begin_end(pin.as_ptr(), crate::actor_native::EndCause::Stall) };
            cut = true;
        }
    }
    cut
}

/// Rung 3: every end still under way after its cut waits on cleanup that
/// cannot finish; leave each one behind. Its waiters wake, it is never freed
/// and the run exits 1. Returns whether one was left. The caller holds
/// [`STALL`].
fn leave_waiting_cleanups() -> bool {
    let mut left = false;
    for live in crate::lifetime::live_actors::snapshot_live_incarnations() {
        let Some(pin) = crate::lifetime::live_actors::pin_incarnation(live) else {
            continue;
        };
        if let Some(completion) = pin.actor().native_completion() {
            if completion.cause().is_some() && !completion.is_settled() {
                completion.leave();
                left = true;
            }
        }
        // A crash still waiting for this actor's turn is never published now.
        if let Some(native) = &pin.actor().native {
            if native.has_refused() {
                left |= native.tell_refused();
            }
        }
    }
    left
}

/// The turns, and the `main`, a cut waits for to reach a safepoint.
struct Watched {
    turns: Vec<WatchedTurn>,
    /// A running `main` reached a suspension or observed its cancellation.
    main_yielded: bool,
}

/// A turn that was running when a deadline arrived.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct WatchedTurn {
    actor: u64,
    /// It is all its actor holds, so it may end by itself.
    may_return: bool,
    outcome: Option<TurnOutcome>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum TurnOutcome {
    /// It reached a suspension or safepoint and is cancelled.
    Cut,
    /// It returned before it reached either. It was not cut.
    Returned,
}

impl Watched {
    const fn new() -> Self {
        Self {
            turns: Vec::new(),
            main_yielded: false,
        }
    }

    /// Watch what runs as the cut begins.
    fn begin(main: Option<&str>, work: &Census) {
        *PROGRAM.watched.lock_or_recover() = Self {
            main_yielded: main != Some(RUNNING),
            turns: work
                .actors
                .iter()
                .filter(|line| line.running)
                .map(|line| WatchedTurn {
                    actor: line.id,
                    may_return: line.may_return(),
                    outcome: None,
                })
                .collect(),
        };
        PROGRAM.watching.store(true, Ordering::SeqCst);
    }

    /// Stop watching and take what was decided.
    fn end() -> Self {
        PROGRAM.watching.store(false, Ordering::SeqCst);
        std::mem::replace(&mut PROGRAM.watched.lock_or_recover(), Self::new())
    }

    /// A running turn reached a safepoint: the cut cancels it here, unless it
    /// is decided already.
    fn cut_at_safepoint(&mut self, actor: u64) -> bool {
        let turn = self
            .turns
            .iter_mut()
            .find(|turn| turn.actor == actor && turn.outcome.is_none());
        if let Some(turn) = turn {
            turn.outcome = Some(TurnOutcome::Cut);
            true
        } else {
            false
        }
    }

    /// Whether each undecided turn, and an undecided `main`, runs a deferred
    /// action now.
    fn only_deferred_actions_run(&self) -> bool {
        let main_defers = || match lock().main {
            // SAFETY: the registration ends on the thread it names.
            MainTask::Live(main) => unsafe { main.poll.runs_deferred_action() },
            _ => false,
        };
        if !self.main_yielded && !main_defers() {
            return false;
        }
        let deferring = crate::platform::executor::turns_in_deferred_actions();
        self.turns
            .iter()
            .filter(|turn| turn.outcome.is_none())
            .all(|turn| deferring.contains(&turn.actor))
    }

    fn is_settled(&self) -> bool {
        self.main_yielded && self.turns.iter().all(|turn| turn.outcome.is_some())
    }
}

/// At a safepoint: a cut that watches the running turn cancels it here.
pub(crate) fn reach_safepoint() {
    if MAIN_ENDS_NEXT.load(Ordering::Relaxed) && crate::coro_root::runs_in_process_root_body() {
        end_main_if_asked();
    }
    if !PROGRAM.watching.load(Ordering::Acquire) {
        return;
    }
    let actor = crate::actor::hew_actor_self();
    // SAFETY: the running turn pins its actor.
    let Some(id) = (unsafe { actor.as_ref() }).map(|actor| actor.id) else {
        return;
    };
    if PROGRAM.watched.lock_or_recover().cut_at_safepoint(id) {
        // SAFETY: as above. The turn observes the request at this safepoint.
        unsafe { crate::actor::hew_actor_terminate(actor) };
        changed();
    }
}

/// A turn or task ended or suspended: a cut that watches it decides it now.
/// In a program that declares a `#[background]` type, where a worker may never
/// park, each of these in the foreground is an edge of its own.
pub(crate) fn turn_left(background: bool) {
    if PROGRAM.watching.load(Ordering::Acquire)
        || (!background && crate::actor_names::has_background())
    {
        idle_edge();
    }
}

/// `main` reached a suspension, or a safepoint that cancelled it.
pub(crate) fn main_yielded() {
    if PROGRAM.watching.load(Ordering::Acquire) {
        PROGRAM.watched.lock_or_recover().main_yielded = true;
        changed();
    }
}

/// Cancel what still holds the program: `main` at its next suspension or
/// safepoint, and every actor with work (terminate semantics: queue discarded,
/// `#[on(stop)]` skipped, resources still closed). One report, and a failed
/// run. What does not yield within the acknowledgement grace ends the process
/// without its cleanup.
///
/// A turn, or a `main`, that returns before it reaches a suspension or
/// safepoint simply returns: it was not cut. Returns whether anything was.
fn cut() -> bool {
    let (main, within) = {
        let state = lock();
        let within = state
            .deadline
            .map_or(Duration::ZERO, |deadline| deadline.within);
        (main_activity(&state), within)
    };
    PROGRAM.deadline_passed.store(true, Ordering::SeqCst);
    let mut work = census();
    if main.is_none() && work.is_empty() {
        // The census reads one actor at a time, so work can have moved past it.
        return end_background_stops() && !foreground_work_remains();
    }
    // After the census, which names the restarts this gives up, and before
    // anything ends: a role that ends now is not brought back.
    let restarts = crate::supervisor::cut_restarts();
    crate::profiler::record();
    // On the driver one thread runs every turn and `main`: a cut takes its
    // turn between them, so none is undecided.
    let watches = !crate::driver::active();
    if watches {
        Watched::begin(main, &work);
    }
    // `main` first: it must not wake on the loss of an actor it waits for.
    if main.is_some() {
        cancel_main();
    }
    for line in &work.actors {
        if !(watches && line.may_return()) {
            terminate(line.id);
        }
    }
    // Last: nothing cut above may go on because such a stop has ended.
    let background = end_background_stops();
    restarts.carry_out();
    let mut main_unresponsive = false;
    let mut unresponsive = Vec::new();
    if watches {
        await_outcomes();
        let decided = Watched::end();
        main_unresponsive = !decided.main_yielded;
        let outcome = |id| decided.turns.iter().find(|turn| turn.actor == id)?.outcome;
        work.actors
            .retain(|line| outcome(line.id) != Some(TurnOutcome::Returned));
        unresponsive = work
            .actors
            .iter()
            .filter(|line| line.running && outcome(line.id).is_none())
            .cloned()
            .collect();
    }
    let main = main.filter(|_| main_unresponsive || !main_returned());
    if main.is_none() && work.is_empty() {
        if background && !foreground_work_remains() {
            return true;
        }
        crate::supervisor::resume_restarts();
        return false;
    }
    write_report(
        &format!(
            "shutdown deadline ({}) reached; cancelled {}",
            literal_duration(within),
            actors(work.len())
        ),
        main,
        &work,
    );
    crate::exit_status::record_unfinished_work();
    if main_unresponsive || !unresponsive.is_empty() {
        exit_unresponsive(main_unresponsive, &unresponsive);
    }
    true
}

/// Terminate each `#[background]` actor that is ending, in its `#[on(stop)]` or
/// `#[on(crash)]` hook. Such an actor is no work, so the census leaves it out,
/// but a stop waits for it: of its supervisor, or of a start that was
/// cancelled. A stop that comes later finds that [`ends_background_at_once`].
///
/// Returns whether there was one. If nothing else remained, that is a cut
/// without a report: the program goes on to stop, and its exit status stays.
fn end_background_stops() -> bool {
    // Pairs with the fence after a stop records its cause: either the stop sees
    // the flag, or this sees the stop.
    std::sync::atomic::fence(Ordering::SeqCst);
    let mut any = false;
    for live in crate::lifetime::live_actors::unfinished_in_reverse_spawn_order(
        crate::lifetime::live_actors::StopSelection::Background,
    ) {
        let Some(pin) = crate::lifetime::live_actors::pin_incarnation(live) else {
            continue;
        };
        if pin
            .actor()
            .native_completion()
            .is_some_and(|completion| completion.cause().is_some())
        {
            // SAFETY: the identity pin keeps this exact allocation live.
            unsafe { crate::actor::hew_actor_terminate(pin.as_ptr()) };
            any = true;
        }
    }
    any
}

/// Whether a stop of a `#[background]` actor terminates it, because a shutdown
/// deadline has passed (spec 5.9.3). The caller has recorded the stop.
pub(crate) fn ends_background_at_once() -> bool {
    std::sync::atomic::fence(Ordering::SeqCst);
    PROGRAM.deadline_passed.load(Ordering::SeqCst)
}

/// Whether `main` returned or faulted on its own.
fn main_returned() -> bool {
    lock().main == MainTask::Returned
}

fn terminate(actor: u64) {
    if let Some(pin) = crate::lifetime::live_actors::pin_actor_by_id(actor) {
        // SAFETY: the identity pin keeps this exact allocation live for the
        // request.
        unsafe { crate::actor::hew_actor_terminate(pin.as_ptr()) };
    }
}

/// Report what never yielded and end the process without its cleanup.
fn exit_unresponsive(main: bool, turns: &[ActorWork]) -> ! {
    let mut out = String::new();
    if main {
        out.push_str("hew: main did not yield after cancellation; exiting without its cleanup\n");
    }
    for line in turns {
        let handler = line
            .handler
            .as_ref()
            .map_or_else(String::new, |handler| format!(" (handler {handler})"));
        let _ = writeln!(
            out,
            "hew: {}#{} did not yield after cancellation{handler}; exiting without its cleanup",
            line.type_name,
            crate::pid::hew_pid_serial(line.id)
        );
    }
    crate::output::write(crate::output::Stream::Err, out.as_bytes());
    exit_unfinished();
}

/// How often a cut that waits looks for turns inside a deferred action.
const CLEANUP_LOOK: Duration = Duration::from_millis(20);

/// Wait until every turn that was running and a running `main` either
/// returned or was cancelled, or until one had the acknowledgement grace to
/// itself. Time inside a deferred action does not count: the action runs to
/// its end, and reaches no safepoint before that.
fn await_outcomes() {
    let mut until = Instant::now() + CANCELLATION_GRACE;
    loop {
        let edge = EdgeSample::take();
        {
            let mut watched = PROGRAM.watched.lock_or_recover();
            decide_outcomes(&mut watched.turns);
            watched.main_yielded |= main_activity(&lock()).is_none();
            if watched.is_settled() {
                return;
            }
            if watched.only_deferred_actions_run() {
                until = Instant::now() + CANCELLATION_GRACE;
            }
        }
        let now = Instant::now();
        if now >= until {
            return;
        }
        edge.wait(Some(until.min(now + CLEANUP_LOOK)));
    }
}

/// Decide the watched turns that no longer run: one that suspended, or whose
/// actor found more work, is cancelled; one whose actor went idle returned.
fn decide_outcomes(turns: &mut [WatchedTurn]) {
    for turn in turns.iter_mut().filter(|turn| turn.outcome.is_none()) {
        let Some(pin) = crate::lifetime::live_actors::pin_actor_by_id(turn.actor) else {
            turn.outcome = Some(turn.ended());
            continue;
        };
        let state = pin.actor().actor_state.load(Ordering::Acquire);
        // A turn parked at a poll has yielded, as a runnable one has, and
        // one that waits in an ordinary function is suspended.
        let parked = pin
            .actor()
            .native
            .as_ref()
            .is_some_and(|native| native.turn.yielded())
            || crate::turn_wait::turn_waiting(pin.actor());
        if state == HewActorState::Suspended as i32
            || state == HewActorState::Runnable as i32
            || parked
            || (turn.may_return && queued_messages(pin.actor()) > 0)
        {
            // SAFETY: the identity pin keeps this exact allocation live for
            // the request.
            unsafe { crate::actor::hew_actor_terminate(pin.as_ptr()) };
            turn.outcome = Some(TurnOutcome::Cut);
        } else if state != HewActorState::Running as i32 {
            turn.outcome = Some(turn.ended());
        }
    }
}

impl WatchedTurn {
    /// How a turn whose actor no longer runs it ended.
    fn ended(self) -> TurnOutcome {
        if self.may_return {
            TurnOutcome::Returned
        } else {
            TurnOutcome::Cut
        }
    }
}

// ---------------------------------------------------------------------------
// Reports
// ---------------------------------------------------------------------------

/// The activity of a turn, or a `main`, parked at a suspension whose wait has
/// no name of its own.
const SUSPENDED: &str = "suspended";
/// The activity of a `main` that runs, or is ready to.
const RUNNING: &str = "running";

/// What an actor's turn is doing.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) enum Activity {
    /// A worker runs it, at a known place.
    Running(Option<String>),
    /// It waits for its turn to run.
    Runnable,
    /// It waits for something, a stop hook included.
    Suspended(Option<Wait>),
    /// The actor's end is under way.
    Stopping,
}

impl Activity {
    fn text(&self) -> String {
        match self {
            Self::Running(Some(place)) => format!("running on {place}"),
            Self::Running(None) => RUNNING.to_owned(),
            Self::Runnable => "runnable".to_owned(),
            Self::Suspended(Some(wait)) => wait.text(),
            Self::Suspended(None) => SUSPENDED.to_owned(),
            Self::Stopping => "stopping".to_owned(),
        }
    }
}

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
    /// The handler of its turn that runs or is suspended.
    pub(crate) handler: Option<String>,
    pub(crate) activity: Option<Activity>,
    /// A worker runs its turn now.
    pub(crate) running: bool,
    pub(crate) queued: i64,
    pub(crate) timer_pending: bool,
}

/// What holds the program open besides `main`.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub(crate) struct Census {
    /// Every live actor that holds work, sorted by id.
    pub(crate) actors: Vec<ActorWork>,
    /// The role path of each crashed child whose restart is armed.
    pub(crate) restarts: Vec<String>,
}

impl Census {
    /// How many actors hold the program, a child to be restarted included.
    pub(crate) fn len(&self) -> usize {
        self.actors.len() + self.restarts.len()
    }

    pub(crate) fn is_empty(&self) -> bool {
        self.len() == 0
    }
}

impl ActorWork {
    /// A running turn is all it holds, so it may end by itself at any moment.
    fn may_return(&self) -> bool {
        self.running && self.queued == 0 && !self.timer_pending
    }

    /// `Type#id[ handler name]: activity[, N queued][, timer pending]`.
    fn line(&self) -> String {
        let mut line = format!("{}#{}", self.type_name, crate::pid::hew_pid_serial(self.id));
        if let Some(handler) = &self.handler {
            let _ = write!(line, " handler {handler}");
        }
        let mut parts = Vec::new();
        if let Some(activity) = &self.activity {
            parts.push(activity.text());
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

/// Write one report: its heading, `main`'s line when it has not returned, and
/// one line per actor. The heading's count is the number of actor lines, and
/// the report is one write, so a reader that has the heading knows how many
/// lines complete it.
fn write_report(heading: &str, main: Option<&str>, work: &Census) {
    crate::output::write(
        crate::output::Stream::Err,
        render_report(heading, main, work).as_bytes(),
    );
}

fn render_report(heading: &str, main: Option<&str>, work: &Census) -> String {
    let mut out = format!("hew: {heading}\n");
    if let Some(activity) = main {
        let _ = writeln!(out, "hew:   main: {activity}");
    }
    for line in &work.actors {
        let _ = writeln!(out, "hew:   {}", line.line());
    }
    for role in &work.restarts {
        let _ = writeln!(out, "hew:   {role}: restart pending");
    }
    out
}

/// Everything besides `main` that holds the program. Empty without a runtime.
pub(crate) fn census() -> Census {
    let running = crate::platform::executor::running_turns();
    let mut actors: Vec<ActorWork> = crate::lifetime::live_actors::snapshot_live_incarnations()
        .into_iter()
        .filter_map(|live| {
            let pin = crate::lifetime::live_actors::pin_incarnation(live)?;
            let actor = pin.actor();
            describe(actor, Some(&running))
        })
        .collect();
    actors.sort_by_key(|line| line.id);
    Census {
        actors,
        restarts: crate::exit_status::armed_restart_roles(),
    }
}

/// Grows whenever an actor that is not `#[background]` is scheduled, in a
/// program that declares a `#[background]` type. [`foreground_work_remains`]
/// samples it around its scan.
static FOREGROUND_MOVES: crate::util::ShardedCounter = crate::util::ShardedCounter::new();

/// The scheduler queued `actor`: count it if it is foreground work.
#[cfg(not(target_arch = "wasm32"))]
#[inline]
pub(crate) fn count_foreground_move(actor: &crate::actor::HewActor) {
    if crate::actor_names::has_background() && !actor.is_background() {
        FOREGROUND_MOVES.fetch_add(1, Ordering::Release);
    }
}

/// Whether work remains outside `#[background]` actors, in a program that
/// declares one (HEW-SPEC-2026 §5.9.1): an actor that holds work as the
/// census counts it or whose end is yet to be published, an armed restart of
/// such a child, a producer between admission and its handoff, or what a
/// supervisor tree decided and nothing has carried out yet.
///
/// Actors are read one at a time while turns move between them. Every wake
/// of a foreground actor counts a move before it can leave its waker idle, so
/// a scan that found nothing holds only if no move happened while it looked. A
/// restart moves between its tree and a turn, which every change of a tree
/// counts.
pub(crate) fn foreground_work_remains() -> bool {
    foreground_work(false)
}

/// A claimed turn finishes normally. Once the root has returned, periodic
/// turns and their queued successors cannot keep starting each other.
pub(crate) fn periodic_work_remains() -> bool {
    if lock().root_finished_ns.is_none()
        || crate::lifetime::local_handles::current_supervisor_teardowns_in_flight()
    {
        return true;
    }
    foreground_work(true)
}

fn foreground_work(exclude_periodic: bool) -> bool {
    use crate::actor_native::wait_graph::DispatchKind;

    let moves = || {
        (
            FOREGROUND_MOVES.load(Ordering::Acquire),
            crate::supervisor::orders_issued(true),
        )
    };
    let opening = moves();
    std::sync::atomic::fence(Ordering::SeqCst);
    let held = crate::exit_status::has_foreground_armed_restarts()
        || crate::supervisor::orders_under_way(true)
        || {
            #[cfg(test)]
            crate::supervisor::order_hooks::hit(
                crate::supervisor::order_hooks::Point::TurnsSought,
                0,
            );
            false
        }
        || crate::lifetime::live_actors::snapshot_live_incarnations()
            .into_iter()
            .any(|live| {
                crate::lifetime::live_actors::pin_incarnation(live).is_some_and(|pin| {
                    let actor = pin.actor();
                    let work = describe(actor, None);
                    #[cfg(test)]
                    crate::supervisor::order_hooks::hit(
                        crate::supervisor::order_hooks::Point::TurnSought,
                        usize::try_from(actor.id).unwrap_or(0),
                    );
                    // Read after the turn, which can become the end meanwhile.
                    if !actor.is_background() && is_winding_up(actor) {
                        return true;
                    }
                    let Some(work) = work else {
                        return false;
                    };
                    if !exclude_periodic
                        || work.timer_pending
                        || matches!(work.activity, Some(Activity::Stopping))
                    {
                        return true;
                    }
                    // A runnable actor may be resuming an ordinary handler
                    // even when its mailbox contains nothing but ticks.
                    match actor.turn().dispatch() {
                        DispatchKind::Ordinary | DispatchKind::Replied => return true,
                        DispatchKind::Idle
                            if work.queued == 0
                                || !matches!(work.activity, Some(Activity::Runnable)) =>
                        {
                            return true;
                        }
                        DispatchKind::Idle | DispatchKind::Periodic => {}
                    }
                    work.queued > 0 && work.queued != crate::timer_periodic::queued_ticks(actor)
                })
            });
    // A producer hands its message over before its admission ends, so a read
    // after the scan sees either the admission or the move it made.
    #[cfg(not(target_arch = "wasm32"))]
    let held = held || !crate::shutdown::external_work_is_idle();
    std::sync::atomic::fence(Ordering::SeqCst);
    held || moves() != opening
}

/// Whether `actor` is on its way to its end, which is yet to be published: from
/// the moment its turn fails or a stop is asked of it. Its worker may still
/// have cleanup and a hook to run, and the observers and the supervisor to
/// tell, though no turn of its own shows. A turn that waits decides for itself,
/// as [`describe`] has it.
fn is_winding_up(actor: &crate::actor::HewActor) -> bool {
    let Some(completion) = actor.native_completion() else {
        return false;
    };
    // Read the state first: cleanup hands the actor back to the scheduler, and
    // its state then no longer tells, but the completion already does.
    let state = actor.actor_state.load(Ordering::SeqCst);
    let over = [
        HewActorState::Crashing,
        HewActorState::Crashed,
        HewActorState::Stopped,
    ]
    .iter()
    .any(|ending| state == *ending as i32);
    let waits = state == HewActorState::Suspended as i32 || crate::turn_wait::turn_waiting(actor);
    let ending = over
        || ((completion.cause().is_some() || completion.cleanup_in_progress())
            && (!waits || suspended_turn_holds_work(actor)));
    ending && !completion.is_settled()
}

/// Describe one actor if it holds work: a turn queued, running or suspended,
/// queued messages, a live task, or a pending one-shot timer. A suspended turn
/// whose ask was cancelled no longer holds the program, as the scheduler's drain
/// rule has it. Nothing a `#[background]` actor does holds it.
fn describe(actor: &crate::actor::HewActor, running: Option<&[RunningTurn]>) -> Option<ActorWork> {
    if actor.is_background() {
        return None;
    }
    let turn = turn_activity(actor, running, suspended_turn_holds_work);
    let queued = queued_messages(actor);
    let timer_pending =
        crate::timer_periodic::has_pending_one_shot_for(std::ptr::from_ref(actor).cast_mut());
    let task = turn.is_none() && holds_live_task(actor);
    if turn.is_none() && !task && queued <= 0 && !timer_pending {
        return None;
    }
    let type_name = crate::actor_names::type_of(actor)
        .unwrap_or_else(|| crate::actor_names::UNNAMED.to_owned());
    let handler = turn
        .as_ref()
        .and_then(|activity| turn_handler(actor, activity, running.unwrap_or_default()));
    // The registry holds `Type.handler`; the line already names the type.
    let handler = handler.map(|name| {
        name.strip_prefix(&type_name)
            .and_then(|rest| rest.strip_prefix('.'))
            .map_or_else(|| name.clone(), str::to_owned)
    });
    let activity = turn.or_else(|| task.then_some(Activity::Suspended(Some(Wait::Task))));
    Some(ActorWork {
        id: actor.id,
        type_name,
        handler,
        running: matches!(activity, Some(Activity::Running(_))),
        activity,
        queued: queued.max(0),
        timer_pending,
    })
}

/// Whether `actor` has a live task that does more than wait for the shutdown
/// while no turn of its own is at work: a generator the actor holds started it
/// in an earlier turn, or the turn itself only waits for the shutdown. The
/// tasks of an actor under construction belong to its pending spawn or restart.
fn holds_live_task(actor: &crate::actor::HewActor) -> bool {
    let state = actor.actor_state.load(Ordering::Acquire);
    let rests = state == HewActorState::Idle as i32
        || state == HewActorState::Suspended as i32
        || (state == HewActorState::Running as i32 && crate::turn_wait::turn_waiting(actor));
    if !rests {
        return false;
    }
    let tasks = actor.turn().live_tasks();
    !tasks.is_empty() && observer::any_works(&tasks)
}

/// What `actor`'s turn is doing, if it has one. A suspended turn counts only
/// where `counts_wait` holds.
pub(crate) fn turn_activity(
    actor: &crate::actor::HewActor,
    running: Option<&[RunningTurn]>,
    counts_wait: impl Fn(&crate::actor::HewActor) -> bool,
) -> Option<Activity> {
    // Reports describe handler work. The foreground drain (no worker
    // snapshot) still accounts for the activation until its worker leaves.
    // Read the dispatch first: its reset follows the exit from Running.
    let replied = running.is_some()
        && matches!(
            actor.turn().dispatch(),
            crate::actor_native::wait_graph::DispatchKind::Replied
        );
    let state = actor.actor_state.load(Ordering::Acquire);
    // A turn parked at a poll has yielded and waits to run again; one that
    // waits in an ordinary function is suspended, as a coroutine would be.
    let yielded = actor
        .native
        .as_ref()
        .is_some_and(|native| native.turn.yielded());
    let waiting = crate::turn_wait::turn_waiting(actor);
    let is_running = state == HewActorState::Running as i32 && !yielded && !waiting && !replied;
    let turn = running
        .unwrap_or_default()
        .iter()
        .find(|turn| is_running && turn.actor_id == actor.id);
    // A runtime-driven turn waits only inside a child's construction, which
    // the report names as its pending restart.
    let suspended = (state == HewActorState::Suspended as i32
        || (waiting && actor.native.is_some()))
        && counts_wait(actor);
    if is_running {
        Some(Activity::Running(turn.map(|turn| turn.place.clone())))
    } else if state == HewActorState::Runnable as i32 || yielded {
        Some(Activity::Runnable)
    } else if suspended {
        Some(Activity::Suspended(
            actor.native.as_ref().and_then(|native| native.turn.wait()),
        ))
    } else if state == HewActorState::Stopping as i32 {
        Some(Activity::Stopping)
    } else {
        None
    }
}

/// The `Type.handler` that the turn doing `activity` runs.
pub(crate) fn turn_handler(
    actor: &crate::actor::HewActor,
    activity: &Activity,
    running: &[RunningTurn],
) -> Option<String> {
    match activity {
        Activity::Suspended(_) => {
            let dispatch = actor.dispatch.map_or(0, |dispatch| dispatch as usize);
            let native = actor.native.as_ref()?;
            crate::actor_names::handler_name(dispatch, native.turn.message())
        }
        Activity::Running(_) => running
            .iter()
            .find(|turn| turn.actor_id == actor.id)
            .and_then(|turn| turn.handler.clone()),
        Activity::Runnable | Activity::Stopping => None,
    }
}

fn queued_messages(actor: &crate::actor::HewActor) -> i64 {
    let mailbox = actor.mailbox.cast::<crate::mailbox::HewMailbox>();
    // SAFETY: the caller's pin keeps the actor, and so its mailbox, live.
    unsafe { mailbox.as_ref() }.map_or(0, |mailbox| mailbox.count.load(Ordering::Acquire))
}

/// Whether what `actor`'s waiting turn waits for holds the program. A turn that
/// only waits for the shutdown does not, unless the actor was told to end at
/// once: that wakes the turn whatever it waits for, and its end is yet to come.
pub(crate) fn suspended_turn_holds_work(actor: &crate::actor::HewActor) -> bool {
    let cut = actor
        .native_completion()
        .and_then(|completion| completion.cause())
        .is_some_and(|cause| cause.end() == crate::internal::types::ActorEndReason::Terminated);
    if !cut && observer_only_turn(actor) {
        return false;
    }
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

/// What holds the program open. Printed on SIGQUIT, SIGINFO and
/// Ctrl-Break, where the program carries on, and when a deterministic run
/// spends its step budget. Exactly the counted actor lines follow the heading.
pub(crate) fn write_held_open_report() {
    let finished = lock().root_finished_ns;
    let work = census();
    write_report(&held_open_heading(finished, work.len()), None, &work);
}

fn held_open_heading(root_finished_ns: Option<u64>, held: usize) -> String {
    match root_finished_ns {
        Some(finished) => format!(
            "main returned {} ago; held open by {}",
            elapsed_duration(Duration::from_nanos(now_ns().saturating_sub(finished))),
            actors(held)
        ),
        None => format!(
            "main is running; {} work",
            actors_verb(held, "holds", "hold")
        ),
    }
}

/// The held-open report of a program that started no actor runtime. A signal
/// handler writes it, so it is a constant.
#[cfg(unix)]
pub(crate) const NO_RUNTIME_REPORT: &str = "hew: main is running; 0 actors hold work\n";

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
pub(crate) mod tests {
    use super::*;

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
        let mut line = sink(61);
        assert_eq!(line.line(), "Sink#4: 61 queued");
        line.activity = Some(Activity::Suspended(None));
        line.timer_pending = true;
        assert_eq!(line.line(), "Sink#4: suspended, 61 queued, timer pending");
        line.handler = Some("flush".to_owned());
        line.activity = Some(Activity::Suspended(Some(Wait::Sleep {
            left: Duration::from_secs(58 * 60 + 59),
        })));
        line.timer_pending = false;
        assert_eq!(
            line.line(),
            "Sink#4 handler flush: sleeping, wakes in 58m, 61 queued"
        );
        line.activity = Some(Activity::Suspended(Some(Wait::Reply)));
        assert_eq!(
            line.line(),
            "Sink#4 handler flush: waiting for a reply, 61 queued"
        );
        line.handler = Some("write".to_owned());
        line.activity = Some(Activity::Running(Some("worker 1".to_owned())));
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

    /// A deadline that has arrived, claimed by the test's cut.
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn claim_for_test() {
        let mut state = lock();
        state.deadline = Some(Deadline {
            at_ns: 0,
            within: Duration::ZERO,
        });
        state.stage = Stage::Cutting;
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn a_signal_whose_deadline_already_cuts_leaves_the_report_to_the_cut() {
        let _runtime = crate::runtime_test_guard();
        reset();
        lock().main = MainTask::Unreachable;
        assert!(announce_signal_stop(), "a running main is announced");
        claim_for_test();
        assert!(!announce_signal_stop(), "the cut writes its own report");
        reset();
    }

    #[cfg(not(target_arch = "wasm32"))]
    fn await_flag(flag: &AtomicBool) {
        while !flag.load(Ordering::Acquire) {
            std::thread::yield_now();
        }
    }

    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn await_main_parked() {
        while PROGRAM.main_wait.load(Ordering::Acquire).is_multiple_of(2) {
            std::thread::yield_now();
        }
    }

    /// A deadline that finds `main` parked cancels it and fails the run. The
    /// root's own ending then goes straight to Stop: a second cut would
    /// terminate what its cleanup started.
    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn a_cut_cancels_a_parked_main_once() {
        let _runtime = crate::runtime_test_guard();
        crate::exit_status::reset_process_exit_status();
        // SAFETY: the token is owned here until released below.
        let token =
            unsafe { crate::cancel_token::hew_cancel_token_new_child(std::ptr::null_mut()) };
        let (readiness, waker) = Readiness::new();
        // SAFETY: the token is live, and the latch outlives the root.
        let main =
            unsafe { MainRoot::enter(token, &readiness) }.expect("the outermost root is main");
        assert!(
            // SAFETY: as above.
            unsafe { MainRoot::enter(token, &readiness) }.is_none(),
            "a nested root is part of main"
        );
        // SAFETY: the token stays live through both reads.
        let requested = || unsafe { crate::cancel_token::hew_cancel_token_is_requested(token) };
        assert_eq!(requested(), 0);
        claim_for_test();
        std::thread::scope(|scope| {
            scope.spawn(|| {
                await_main_parked();
                run_cut();
                waker.wake();
            });
            main.park(&readiness);
        });
        assert_ne!(requested(), 0, "the parked root is cancelled");
        assert!(crate::exit_status::unfinished_work());
        assert!(is_ending(), "its cancellation is how the run ends");

        main.finish(true);
        assert_eq!(lock().main, MainTask::Cancelled);
        finish_root();
        crate::exit_status::reset_process_exit_status();
        reset();
        // SAFETY: the creator reference is consumed once.
        unsafe { hew_cancel_token_release(token) };
    }

    /// Close wakes an accept loop whose actor then replies to `main`. A signal
    /// has cancelled a waiting `main` by then, so the reply finds it ended.
    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn a_signal_ends_a_waiting_main_before_close_wakes_anything() {
        let _runtime = crate::runtime_test_guard();
        // SAFETY: the token is owned here until released below.
        let token =
            unsafe { crate::cancel_token::hew_cancel_token_new_child(std::ptr::null_mut()) };
        let (readiness, waker) = Readiness::new();
        // SAFETY: the token is live, and the latch outlives the root.
        let main =
            unsafe { MainRoot::enter(token, &readiness) }.expect("the outermost root is main");
        let ended_at_close = std::sync::Arc::new(Mutex::new(None));
        let seen = std::sync::Arc::clone(&ended_at_close);
        let address = token as usize;
        let observer = CloseObserver::new(move || {
            let token = address as *mut HewCancellationToken;
            // SAFETY: the token is released only after the observer is dropped.
            let ended = unsafe { crate::cancel_token::hew_cancel_token_is_requested(token) } != 0;
            *seen.lock_or_recover() = Some(ended);
        });
        // Nothing here can wake `main` but the thread below, which no idle
        // check knows: without this, one would report `main` as stuck.
        let moving = WakingParkedGuard::enter();
        std::thread::scope(|scope| {
            scope.spawn(|| {
                await_main_parked();
                close(Origin::Signal, true);
                waker.wake();
                drop(moving);
            });
            main.park(&readiness);
        });
        assert_eq!(*ended_at_close.lock_or_recover(), Some(true));

        main.finish(true);
        drop(observer);
        finish_root();
        crate::exit_status::reset_process_exit_status();
        reset();
        // SAFETY: the creator reference is consumed once.
        unsafe { hew_cancel_token_release(token) };
    }

    /// What reaches a `main` between its check for cancellation and the poll
    /// of the operation it waits on.
    #[derive(Clone, Copy, PartialEq, Debug)]
    pub(crate) enum BeforePoll {
        Nothing,
        /// A termination signal, which finds `main` running.
        Signal,
        /// The same, in a `main` that decides for itself when to end.
        SignalToMainThatTakesPart,
        /// The same, while `main` runs a deferred block.
        SignalInCleanup,
        /// A deadline of an enclosing scope.
        Deadline,
    }

    /// Run `poll` as the body of a `main` that `event` has just reached. It
    /// gets the cancellation token of `main`.
    pub(crate) fn poll_in_main<R>(
        event: BeforePoll,
        poll: impl FnOnce(*mut HewCancellationToken) -> R,
    ) -> R {
        // SAFETY: the token is owned here until released below.
        let token =
            unsafe { crate::cancel_token::hew_cancel_token_new_child(std::ptr::null_mut()) };
        let (readiness, _waker) = Readiness::new();
        let result = crate::coro_root::as_process_root_for_test(|| {
            // SAFETY: the context of the root was just installed.
            unsafe { (*crate::execution_context::current_context()).cancel_token = token };
            // SAFETY: the token is live, and the latch outlives the root.
            let main =
                unsafe { MainRoot::enter(token, &readiness) }.expect("the outermost root is main");
            if event == BeforePoll::SignalToMainThatTakesPart {
                note_main_takes_part();
            }
            let cleanup = i32::from(event == BeforePoll::SignalInCleanup);
            crate::turn_poll::suppress(cleanup);
            match event {
                BeforePoll::Nothing => {}
                // SAFETY: the token is live.
                BeforePoll::Deadline => unsafe {
                    crate::cancel_token::hew_cancel_token_cancel(
                        token,
                        crate::fault::HEW_FAULT_DEADLINE,
                    );
                },
                _ => signal_ends_main(),
            }
            // SAFETY: the token is live.
            let cancelled =
                unsafe { crate::cancel_token::hew_cancel_token_is_requested(token) } != 0;
            assert_eq!(
                cancelled,
                event == BeforePoll::Deadline,
                "a signal leaves a running main to its next wait"
            );
            let result = poll(token);
            crate::turn_poll::suppress(-cleanup);
            main.finish(false);
            result
        });
        finish_root();
        reset();
        // SAFETY: the creator reference is consumed once.
        unsafe { hew_cancel_token_release(token) };
        result
    }

    /// The stop can finish what `main` waits on before `main` has seen that
    /// the signal ended it. The wait then ends `main`; it does not resume it.
    #[test]
    fn a_result_that_is_ready_after_the_signal_does_not_resume_main() {
        let _runtime = crate::runtime_test_guard();
        reset();
        let (_readiness, waker) = Readiness::new();
        for (event, resumes) in [
            (BeforePoll::Nothing, true),
            (BeforePoll::Signal, false),
            (BeforePoll::SignalToMainThatTakesPart, true),
            (BeforePoll::SignalInCleanup, true),
            (BeforePoll::Deadline, true),
        ] {
            poll_in_main(event, |token| {
                use crate::coro_sleep as sleep;
                // SAFETY: the operation is owned here, and the token is live.
                unsafe {
                    let operation = sleep::hew_coro_sleep_new(0, waker.descriptor());
                    let complete = crate::coro_state::CoroStatus::Complete as i32;
                    assert_eq!(sleep::timer_status(operation), complete);
                    assert_eq!(
                        sleep::hew_coro_sleep_status(operation) == complete,
                        resumes,
                        "{event:?}"
                    );
                    sleep::hew_coro_sleep_free(operation);
                    let cancelled = crate::cancel_token::hew_cancel_token_is_requested(token) != 0;
                    assert_eq!(cancelled, !resumes || event == BeforePoll::Deadline);
                }
            });
        }
    }

    /// A wake reaches `main`'s latch before `main` leaves its park. An idle
    /// point between the two reads the wake, and does not find `main` stuck.
    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn a_main_whose_wake_has_fired_is_not_stuck_before_it_leaves_its_park() {
        let _runtime = crate::runtime_test_guard();
        crate::exit_status::reset_process_exit_status();
        // SAFETY: the token is owned here until released below.
        let token =
            unsafe { crate::cancel_token::hew_cancel_token_new_child(std::ptr::null_mut()) };
        let (readiness, waker) = Readiness::new();
        // SAFETY: the token is live, and the latch outlives the root.
        let main =
            unsafe { MainRoot::enter(token, &readiness) }.expect("the outermost root is main");
        // `main` is in its park, and nothing else in the program can run.
        let parked = PROGRAM.main_wait.fetch_add(1, Ordering::SeqCst) + 1;
        assert!(stuck_while(main_is_still), "a parked main with no wake");

        // The waker fires. `main` has not run yet.
        waker.wake();
        assert!(!stuck_while(main_is_still), "its wake is on the way");

        readiness.wait_then(|| PROGRAM.main_wait.store(parked + 1, Ordering::SeqCst));
        main.finish(false);
        finish_root();
        reset();
        // SAFETY: the creator reference is consumed once.
        unsafe { hew_cancel_token_release(token) };
    }

    /// A `main` that returns before it observes its cancellation simply
    /// returns, and the deadline that passed is not a failed run.
    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn a_main_that_returns_before_it_yields_was_not_cut() {
        let _runtime = crate::runtime_test_guard();
        crate::exit_status::reset_process_exit_status();
        // SAFETY: the token is owned here until released below.
        let token =
            unsafe { crate::cancel_token::hew_cancel_token_new_child(std::ptr::null_mut()) };
        let (readiness, _waker) = Readiness::new();
        // SAFETY: the token is live, and the latch outlives the root.
        let main =
            unsafe { MainRoot::enter(token, &readiness) }.expect("the outermost root is main");
        claim_for_test();
        std::thread::scope(|scope| {
            let cutting = scope.spawn(run_cut);
            // The cut waits for `main`, which is running, to yield or return.
            // SAFETY: the token stays live through the scope.
            while unsafe { crate::cancel_token::hew_cancel_token_is_requested(token) } == 0 {
                std::thread::yield_now();
            }
            main.finish(false);
            cutting.join().expect("the cut returns with main");
        });
        assert!(!crate::exit_status::unfinished_work());
        assert_eq!(lock().stage, Stage::Running, "nothing was cut");
        finish_root();
        reset();
        // SAFETY: the creator reference is consumed once.
        unsafe { hew_cancel_token_release(token) };
    }

    /// A running turn is cut only where it can observe it: at a safepoint it
    /// is terminated there, and one that returns first was never cut.
    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn a_running_turn_is_cut_at_its_safepoint_or_not_at_all() {
        for reaches_safepoint in [true, false] {
            let _runtime = crate::runtime_test_guard();
            crate::exit_status::reset_process_exit_status();
            let actor =
                crate::test_actor::TrackedTestActor::install(crate::test_actor::stub_actor());
            actor
                .actor_state
                .store(HewActorState::Running as i32, Ordering::Release);
            lock().root_finished_ns = Some(0);
            claim_for_test();
            std::thread::scope(|scope| {
                let cutting = scope.spawn(run_cut);
                await_flag(&PROGRAM.watching);
                if reaches_safepoint {
                    let _turn = crate::execution_context::TestExecutionContext::install(
                        crate::execution_context::HewExecutionContext {
                            actor: actor.ptr(),
                            actor_id: actor.id,
                            ..Default::default()
                        },
                    );
                    reach_safepoint();
                } else {
                    actor
                        .actor_state
                        .store(HewActorState::Idle as i32, Ordering::Release);
                }
                cutting.join().expect("the cut decides the turn");
            });
            assert_eq!(crate::exit_status::unfinished_work(), reaches_safepoint);
            let cut = if reaches_safepoint {
                Stage::Ended
            } else {
                Stage::Running
            };
            assert_eq!(lock().stage, cut);
            crate::exit_status::reset_process_exit_status();
            reset();
        }
    }

    /// A program with no runtime leaves only once a cut in flight has failed
    /// the run, and refuses every later one.
    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn leaving_waits_for_the_cut_in_flight() {
        let _runtime = crate::runtime_test_guard();
        claim_for_test();
        std::thread::scope(|scope| {
            let leaving = scope.spawn(leave);
            lock().stage = Stage::Ended;
            PROGRAM.changed.notify_all();
            leaving.join().expect("the cut has ended");
        });
        assert!(is_closed());
        assert!(!cut_if_due(), "no deadline applies from here on");
        reset();
    }

    fn sink(queued: i64) -> ActorWork {
        ActorWork {
            id: 4,
            type_name: "Sink".to_owned(),
            handler: None,
            activity: None,
            running: false,
            queued,
            timer_pending: false,
        }
    }

    fn held<const N: usize>(actors: [ActorWork; N]) -> Census {
        Census {
            actors: actors.into(),
            restarts: Vec::new(),
        }
    }

    /// A crashed child whose restart is armed holds the program like an actor.
    #[test]
    fn an_armed_restart_is_named_and_counted() {
        let work = Census {
            actors: vec![sink(1)],
            restarts: vec!["App#2/sink".to_owned()],
        };
        assert_eq!(
            render_report(&held_open_heading(None, work.len()), None, &work),
            "hew: main is running; 2 actors hold work\n\
             hew:   Sink#4: 1 queued\n\
             hew:   App#2/sink: restart pending\n"
        );
    }

    /// The held-open heading counts the lines that complete its report.
    #[test]
    fn a_report_is_its_heading_and_one_line_for_each_actor_it_counts() {
        let work = held([sink(1), sink(2)]);
        let report = render_report(&held_open_heading(None, work.len()), None, &work);
        assert_eq!(
            report,
            "hew: main is running; 2 actors hold work\n\
             hew:   Sink#4: 1 queued\n\
             hew:   Sink#4: 2 queued\n"
        );
    }

    #[test]
    fn main_is_listed_first_and_not_counted() {
        assert_eq!(
            render_report(
                "shutdown deadline (2s) reached; cancelled 1 actor",
                Some(SUSPENDED),
                &held([sink(3)])
            ),
            "hew: shutdown deadline (2s) reached; cancelled 1 actor\n\
             hew:   main: suspended\n\
             hew:   Sink#4: 3 queued\n"
        );
    }

    /// The signal handler's constant is the report of a program with no actors.
    #[cfg(unix)]
    #[test]
    fn a_program_without_a_runtime_reports_like_any_other() {
        assert_eq!(
            NO_RUNTIME_REPORT,
            render_report(&held_open_heading(None, 0), None, &Census::default())
        );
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

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn waking_parked_guard_keeps_progress_alive_and_delays_stuck_check() {
        let _test_guard = crate::runtime_test_guard();
        let wake_guard = WakingParkedGuard::enter();
        assert!(waking_parked());
        assert!(crate::shutdown::can_progress());

        let released = std::sync::atomic::AtomicBool::new(false);
        let stuck = std::thread::scope(|scope| {
            scope.spawn(|| {
                let _held = wake_guard;
                std::thread::sleep(Duration::from_millis(20));
                released.store(true, Ordering::Release);
            });
            stuck_while(|| {
                assert!(
                    released.load(Ordering::Acquire),
                    "stuck_while evaluated while parked waiters were still being woken",
                );
                None
            })
        });
        assert!(!stuck);
        assert!(!waking_parked());
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn work_that_parks_after_a_turn_ended_looks_again_at_the_idle_point() {
        struct Looks(AtomicUsize);
        impl EdgeWaiter for Looks {
            fn wake(self: std::sync::Arc<Self>) {
                self.0.fetch_add(1, Ordering::SeqCst);
            }
        }
        let _test_guard = crate::runtime_test_guard();
        let _scheduler = crate::scheduler::RealSchedulerForTest::install();
        // Stamps from an earlier test's driver do not order with this one's.
        LOOKED_AGAIN.store(0, Ordering::SeqCst);
        let waiter = std::sync::Arc::new(Looks(AtomicUsize::new(0)));

        // The waiter looks and finds that it must wait.
        let edge = EdgeSample::take();
        // A turn changes what it waits for and ends. The program is not
        // watched and a worker is still awake, so the turn's end raises no
        // edge: the last worker to park is left to find the change.
        crate::activation::ACTIVATIONS_COMPLETED.fetch_add(1, Ordering::Relaxed);
        // Only then does the waiter park.
        park_until_edge(waiter.clone(), edge);

        // The idle point: every worker has parked.
        wake_stale_parked();
        assert_eq!(
            waiter.0.load(Ordering::SeqCst),
            1,
            "the look came before the turn ended, so the waiter looks again"
        );
        wake_parked(false);
    }
}
