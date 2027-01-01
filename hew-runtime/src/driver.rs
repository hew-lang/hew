//! The single-thread process driver.
//!
//! wasm32 always runs on it: the target has no worker thread, so the thread
//! that waits is the thread that makes progress. Native programs select it with
//! `HEW_DETERMINISTIC` (the test runner sets it for every test that is not
//! `#[real_time]`); otherwise they run on the work-stealing scheduler.
//!
//! On the driver every participant runs on the process thread:
//!
//! - an actor with work, for one turn (one message or one resumption);
//! - a task continuation, for one resumption;
//! - a parked root or hosting boundary, when its readiness latch is set.
//!
//! A participant that becomes ready joins the back of one ready list; the list
//! order is the ticket order. `fifo` always takes the front, `random` takes
//! `splitmix64(seed) % len`, so a seed names the same schedule on every target.
//! Under a deterministic configuration the clock is virtual: it starts at 0,
//! advances a millisecond per spent compute budget, and jumps to the earliest
//! pending timer when nothing is ready. Nothing ready,
//! no timer pending and no host operation in flight is a deadlock, reported at once.
//!
//! `lag=MS` models a host that is slow to run ready work: at seeded points the
//! clock jumps to the next timer while participants still wait, up to `MS`
//! milliseconds in all. It reaches the orders only a loaded host shows on the
//! threaded runtime, such as a deadline passing before its request dispatches,
//! and a seed names the same run every time.

use std::collections::VecDeque;
use std::ptr;
use std::sync::atomic::{AtomicPtr, AtomicU64, Ordering};
use std::sync::{Arc, Mutex, OnceLock};
use std::time::Duration;

use crate::activation::{activate_queued_actor, SchedulerQueueEntry};
use crate::lifetime::local_handles::HewLocalPidId;
use crate::timer_wheel::{hew_timer_wheel_new, HewTimerWheel};
#[cfg(target_arch = "wasm32")]
use crate::timer_wheel::{hew_timer_wheel_next_deadline_ms, timer_wheel_cursor_ms};
use crate::util::MutexExt;
use crate::wake::blocking::Readiness;

/// How the driver picks the next ready participant.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Schedule {
    /// The lowest ticket: the order participants became ready.
    Fifo,
    /// A seeded uniform pick over the ready list.
    Random,
}

/// The driver configuration a process runs under.
#[derive(Debug, Clone, Copy)]
struct Config {
    schedule: Schedule,
    seed: u64,
    /// Picks allowed before the run fails with a step-budget report.
    step_budget: u64,
    /// Whether time is the driver's virtual clock or the host clock.
    virtual_clock: bool,
    /// Virtual milliseconds the clock may run ahead of ready work, in all.
    lag_ms: u64,
    /// End the program when it reaches for the host.
    refuse_host: bool,
}

/// Default step budget for a deterministic run (§5.9 rule 9).
const DEFAULT_STEP_BUDGET: u64 = 10_000_000;

/// Exit status of a run the driver stopped: a deadlock, a spent step budget or
/// an operation on the host.
pub const DRIVER_FAILURE_EXIT: i32 = 3;

fn parse_number(text: &str) -> Option<u64> {
    text.strip_prefix("0x")
        .or_else(|| text.strip_prefix("0X"))
        .map_or_else(
            || text.parse().ok(),
            |hex| u64::from_str_radix(hex, 16).ok(),
        )
}

/// Parse `HEW_DETERMINISTIC=schedule=random,seed=0x..,budget=N,lag=MS,host=refuse`.
/// Every field is optional; an empty value selects `fifo`, seed 0, the default
/// budget and no lag, and lets the program reach the host.
fn parse_config(text: &str) -> Result<Config, String> {
    let mut config = Config {
        schedule: Schedule::Fifo,
        seed: 0,
        step_budget: DEFAULT_STEP_BUDGET,
        virtual_clock: true,
        lag_ms: 0,
        refuse_host: false,
    };
    for field in text.split(',').map(str::trim).filter(|f| !f.is_empty()) {
        let (key, value) = field
            .split_once('=')
            .ok_or_else(|| format!("`{field}` is not `key=value`"))?;
        match key {
            "schedule" => {
                config.schedule = match value {
                    "fifo" => Schedule::Fifo,
                    "random" => Schedule::Random,
                    _ => return Err(format!("unknown schedule `{value}`")),
                }
            }
            "seed" => {
                config.seed = parse_number(value).ok_or_else(|| format!("bad seed `{value}`"))?;
            }
            "budget" => {
                config.step_budget =
                    parse_number(value).ok_or_else(|| format!("bad budget `{value}`"))?;
            }
            "lag" => {
                config.lag_ms = parse_number(value).ok_or_else(|| format!("bad lag `{value}`"))?;
            }
            "host" => {
                config.refuse_host = match value {
                    "refuse" => true,
                    "allow" => false,
                    _ => return Err(format!("unknown host access `{value}`")),
                }
            }
            _ => return Err(format!("unknown field `{key}`")),
        }
    }
    Ok(config)
}

static CONFIG: OnceLock<Option<Config>> = OnceLock::new();

fn config() -> Option<&'static Config> {
    CONFIG
        .get_or_init(|| {
            let requested = std::env::var("HEW_DETERMINISTIC").ok();
            let config = match requested.as_deref().map(parse_config) {
                Some(Ok(config)) => Some(config),
                Some(Err(reason)) => {
                    eprintln!("hew: HEW_DETERMINISTIC: {reason}");
                    std::process::exit(DRIVER_FAILURE_EXIT);
                }
                // wasm32 has no worker thread: the driver is the only runtime,
                // on the host clock unless a deterministic run was requested.
                None if cfg!(target_arch = "wasm32") => Some(Config {
                    schedule: Schedule::Fifo,
                    seed: 0,
                    step_budget: u64::MAX,
                    virtual_clock: false,
                    lag_ms: 0,
                    refuse_host: false,
                }),
                None => None,
            };
            if config.is_some_and(|c| c.virtual_clock) {
                crate::deterministic::hew_simtime_enable(0);
            }
            config
        })
        .as_ref()
}

/// Whether this process runs on the single-thread driver.
pub(crate) fn active() -> bool {
    config().is_some()
}

/// Snapshot the deterministic driver's replay coordinates at test exit.
pub(crate) fn report_state() -> Option<(&'static str, u64, u64, u64)> {
    let config = config().filter(|config| config.virtual_clock)?;
    let schedule = match config.schedule {
        Schedule::Fifo => "fifo",
        Schedule::Random => "random",
    };
    Some((
        schedule,
        config.seed,
        STEPS.load(Ordering::Relaxed),
        crate::deterministic::simtime_now().unwrap_or(0),
    ))
}

/// Initialize the clock mode before a program's first time read, which may
/// precede its first scheduler step.
pub fn initialize_clock() {
    let _configured = config();
}

/// Return whether this process has the deterministic test driver and virtual
/// clock. `std.testing` uses this to reject controls under `#[real_time]`.
#[no_mangle]
pub extern "C" fn hew_test_driver_active() -> bool {
    config().is_some_and(|config| config.virtual_clock)
}

/// Return the seed selected for the deterministic process entry.
/// `std.testing` checks the driver mode before calling this entry.
#[no_mangle]
pub extern "C" fn hew_test_seed() -> u64 {
    config().map_or(0, |config| config.seed)
}

/// Run ready work to quiescence without advancing the virtual clock.
/// `std.testing` checks the driver mode before calling this entry.
#[no_mangle]
pub extern "C" fn hew_test_settle() {
    if hew_test_driver_active() {
        run_to_quiescence();
    }
}

fn active_config() -> &'static Config {
    config().expect("driver entry outside a driver run")
}

// ---------------------------------------------------------------------------
// Timer wheel
// ---------------------------------------------------------------------------

static WHEEL: AtomicPtr<HewTimerWheel> = AtomicPtr::new(ptr::null_mut());

/// The process-wide timer wheel, created on first use.
///
/// Nothing ticks it in the background: [`step`] is the only cursor advance, so
/// a timer fires exactly when the driver next looks.
pub(crate) fn global_wheel() -> *mut HewTimerWheel {
    let existing = WHEEL.load(Ordering::Acquire);
    if !existing.is_null() {
        return existing;
    }
    // Resolve the clock before the wheel reads it for its starting cursor.
    let _ = config();
    // SAFETY: allocation only; the wheel is never freed for the process life.
    let created = unsafe { hew_timer_wheel_new() };
    match WHEEL.compare_exchange(
        ptr::null_mut(),
        created,
        Ordering::AcqRel,
        Ordering::Acquire,
    ) {
        Ok(_) => created,
        Err(winner) => winner,
    }
}

/// Start the process runtime. The wasm32 driver has no scheduler to start, so
/// this only materializes the wheel the driver ticks.
///
/// # Safety
/// No preconditions.
#[cfg(target_arch = "wasm32")]
#[no_mangle]
pub unsafe extern "C" fn hew_sched_init() -> i32 {
    let _ = global_wheel();
    0
}

// ---------------------------------------------------------------------------
// Ready list
// ---------------------------------------------------------------------------

/// One entry of the ready list.
enum Participant {
    /// An actor with work; the entry owns one scheduler queue reference.
    Actor(*mut crate::actor::HewActor),
    /// A task continuation or inbound call ready to resume.
    Task(Arc<dyn crate::wake::scheduled::ReadyWork>),
    /// A parked root or hosting boundary whose readiness latch is set.
    Root(Arc<Readiness>),
    /// A program-end event that must run on the process thread.
    #[cfg(not(target_arch = "wasm32"))]
    ProgramEnd(ProgramEvent),
    /// A turn that parked at a poll, by its ticket in [`PARKED`], and the
    /// `#[background]` actor it belongs to, if one.
    Parked {
        ticket: u64,
        background: Option<HewLocalPidId>,
    },
}

/// Program-end work another thread hands the driver.
#[cfg(not(target_arch = "wasm32"))]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum ProgramEvent {
    /// A termination signal with no subscriber reached the dispatcher thread.
    Signal,
}

// SAFETY: the ready list is the only holder of the actor queue reference while
// the entry is queued, and it hands it to exactly one activation.
unsafe impl Send for Participant {}

impl Participant {
    /// Whether the entry is the program's own work: anything but a
    /// `#[background]` actor's turn.
    fn is_foreground(&self) -> bool {
        self.background().is_none()
    }

    /// The `#[background]` actor whose turn the entry is, if one.
    fn background(&self) -> Option<HewLocalPidId> {
        match self {
            // SAFETY: the entry's queue reference keeps the actor live.
            Self::Actor(actor) => background_token(unsafe { &**actor }),
            Self::Parked { background, .. } => *background,
            _ => None,
        }
    }
}

struct SplitMix64(u64);

impl SplitMix64 {
    const GOLDEN: u64 = 0x9e37_79b9_7f4a_7c15;

    fn new(seed: u64) -> Self {
        Self(seed.wrapping_add(Self::GOLDEN))
    }

    fn next_u32(&mut self) -> u32 {
        self.0 = self.0.wrapping_add(Self::GOLDEN);
        let mut z = self.0;
        z = (z ^ (z >> 30)).wrapping_mul(0xbf58_476d_1ce4_e5b9);
        z = (z ^ (z >> 27)).wrapping_mul(0x94d0_49bb_1331_11eb);
        z ^= z >> 31;
        u32::try_from(z >> 32).expect("the high 32 bits fit")
    }

    fn next_index(&mut self, len: usize) -> usize {
        self.next_u32() as usize % len
    }
}

/// How far the clock may still run ahead of ready work, and when it does.
///
/// It draws from its own sequence, so a seed picks the same participants at
/// each step with or without lag until the first jump.
struct Lag {
    prng: SplitMix64,
    /// One pick in `period` is preceded by a jump. The seed chooses it, so some
    /// runs lag early and others deep into the program.
    period: usize,
    left_ms: u64,
}

impl Lag {
    fn new(config: &Config) -> Self {
        let mut prng = SplitMix64::new(!config.seed);
        let period = 4 << prng.next_index(8);
        Self {
            prng,
            period,
            left_ms: config.lag_ms,
        }
    }

    /// Whether the clock jumps `distance_ms` ahead before the next pick.
    fn take(&mut self, distance_ms: u64) -> bool {
        let jumps = distance_ms <= self.left_ms && self.prng.next_index(self.period) == 0;
        if jumps {
            self.left_ms -= distance_ms;
        }
        jumps
    }
}

static LAG: Mutex<Option<Lag>> = Mutex::new(None);

struct ReadyList {
    entries: VecDeque<Participant>,
    random: Option<SplitMix64>,
    /// Entries that are the program's own work, kept with `entries`.
    foreground: usize,
}

impl ReadyList {
    fn push(&mut self, participant: Participant) {
        self.foreground += usize::from(participant.is_foreground());
        self.entries.push_back(participant);
    }

    fn remove(&mut self, index: usize) -> Option<Participant> {
        let participant = self.entries.remove(index)?;
        self.foreground -= usize::from(participant.is_foreground());
        Some(participant)
    }
}

static READY: Mutex<ReadyList> = Mutex::new(ReadyList {
    entries: VecDeque::new(),
    random: None,
    foreground: 0,
});

/// Picks taken so far.
static STEPS: AtomicU64 = AtomicU64::new(0);

/// The pick count when the virtual clock last moved.
static CLOCK_MOVED_AT: AtomicU64 = AtomicU64::new(0);

fn publish(participant: Participant) {
    READY.lock_or_recover().push(participant);
    crate::platform::clock::notify_driver_host_published();
}

/// Accept a runnable actor from [`crate::resume`].
pub(crate) fn publish_queue_entry(mut entry: SchedulerQueueEntry) {
    publish(Participant::Actor(entry.actor));
    // Disarm last: it clears the entry's pointer, which is what keeps `Drop`
    // from releasing the reference the ready list now owns.
    entry.disarm();
}

/// Accept retained work whose readiness has been published.
pub(crate) fn publish_work(task: Arc<dyn crate::wake::scheduled::ReadyWork>) {
    publish(Participant::Task(task));
}

/// Accept a woken parked turn back onto the ready list.
pub(crate) fn publish_parked(ticket: u64, background: Option<HewLocalPidId>) {
    publish(Participant::Parked { ticket, background });
}

/// Accept a set readiness latch; its waiter resumes when the entry is picked.
pub(crate) fn publish_root(readiness: Arc<Readiness>) {
    publish(Participant::Root(readiness));
}

/// Hand a program-end event to the process thread.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn publish_program_event(event: ProgramEvent) {
    publish(Participant::ProgramEnd(event));
}

/// Drop program-end events not yet run; runtime cleanup has begun.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn discard_program_events() {
    let mut ready = READY.lock_or_recover();
    ready
        .entries
        .retain(|entry| !matches!(entry, Participant::ProgramEnd(_)));
    ready.foreground = ready
        .entries
        .iter()
        .filter(|entry| entry.is_foreground())
        .count();
}

/// Whether the program's own work waits to run: a participant other than a
/// `#[background]` actor's turn.
fn has_queued_foreground_work() -> bool {
    READY.lock_or_recover().foreground != 0
}

/// Whether none of the program's own work waits to run.
pub(crate) fn is_quiet() -> bool {
    !has_queued_foreground_work()
}

/// Picks taken so far: the driver's progress stamp.
pub(crate) fn steps() -> u64 {
    STEPS.load(Ordering::Relaxed)
}

/// `#[background]` turns never hold the virtual clock (HEW-SPEC-2026 §5.9.1):
/// once only they are ready and a turn has run since the clock last moved, it
/// moves on to the next timer as though nothing were ready. Once the program
/// stops in order, their ends are the stop's own work and hold it as any turn
/// does, and so does an end that other work waits for earlier. A host clock
/// moves on its own, and a timer that comes due goes ahead of the next turn.
fn background_holds_clock() -> bool {
    active_config().virtual_clock
        && STEPS.load(Ordering::Relaxed) != CLOCK_MOVED_AT.load(Ordering::Relaxed)
        && has_queued_work()
        && !has_queued_foreground_work()
        && !crate::program_end::is_stopping()
        && !an_awaited_end_is_ready()
}

/// Whether a `#[background]` actor is ready to go on with its end, and the stop
/// of its supervisor or the restart of an ordinary child waits for that.
///
/// The turn such an actor was in when its stop was asked for is no part of its
/// end: it may never finish, and then a timer, the `stop:` bound, cuts it. A
/// turn that was cut ends as soon as it runs.
fn an_awaited_end_is_ready() -> bool {
    let ready: Vec<_> = {
        let ready = READY.lock_or_recover();
        let turns = ready.entries.iter().filter_map(|entry| {
            let in_turn = matches!(entry, Participant::Parked { .. });
            Some((entry.background()?, in_turn))
        });
        turns.collect()
    };
    ready.into_iter().any(|(token, in_turn)| {
        let pin = crate::lifetime::live_actors::pin_actor(token);
        pin.is_some_and(|pin| {
            let actor = pin.actor();
            let ends = actor.native_completion().is_some_and(|completion| {
                completion.cleanup_in_progress()
                    || completion.cause().is_some_and(|cause| {
                        cause != crate::actor_native::EndCause::Stop || !in_turn
                    })
            });
            ends && crate::supervisor::work_awaits_end(actor)
        })
    })
}

fn background_token(actor: &crate::actor::HewActor) -> Option<HewLocalPidId> {
    actor.is_background().then_some(actor.local_pid_id)
}

/// Whether any participant is waiting to run.
pub(crate) fn has_queued_work() -> bool {
    queue_depth() != 0
}

/// The number of ready participants in the process driver.
pub(crate) fn queue_depth() -> u64 {
    if !active() {
        return 0;
    }
    READY.lock_or_recover().entries.len() as u64
}

/// Whether something would go ahead of a participant that yields: another one
/// is ready, or a shutdown deadline is due.
pub(crate) fn would_preempt() -> bool {
    has_queued_work() || (active() && crate::program_end::deadline_due())
}

/// Whether the root whose latch is at `readiness` waits for its turn to run.
pub(crate) fn root_is_ready(readiness: *const Readiness) -> bool {
    active()
        && READY.lock_or_recover().entries.iter().any(
            |entry| matches!(entry, Participant::Root(ready) if Arc::as_ptr(ready) == readiness),
        )
}

fn host_work_in_flight() -> bool {
    crate::platform::clock::host_driver_work_in_flight()
}

/// Take the next participant under the configured schedule.
fn pick() -> Option<Participant> {
    let config = active_config();
    let mut ready = READY.lock_or_recover();
    let len = ready.entries.len();
    if len == 0 {
        return None;
    }
    let index = match config.schedule {
        Schedule::Fifo => 0,
        Schedule::Random => ready
            .random
            .get_or_insert_with(|| SplitMix64::new(config.seed))
            .next_index(len),
    };
    let participant = ready.remove(index);
    drop(ready);
    let steps = STEPS.fetch_add(1, Ordering::Relaxed) + 1;
    if steps > config.step_budget {
        // A run that never ends on its own: say what keeps it going, and end
        // unfinished.
        crate::program_end::write_held_open_report();
        crate::program_end::exit_stalled();
    }
    participant
}

/// Run the next participant. A shutdown deadline that is due goes ahead of them
/// all, after the timers due with it. Returns whether anything ran.
fn run_next() -> bool {
    if !active_config().virtual_clock {
        // The host clock moved while the last turn ran: a timer that came
        // due goes ahead of the next one, so a busy participant cannot starve
        // it.
        fire_due_timers();
    }
    lag_behind_clock();
    if crate::program_end::deadline_due() {
        fire_due_timers();
        if crate::program_end::cut_if_due() {
            return true;
        }
    }
    let Some(participant) = pick() else {
        return false;
    };
    run_participant(participant);
    #[cfg(target_arch = "wasm32")]
    if STEPS
        .load(Ordering::Relaxed)
        .is_multiple_of(HOST_POLL_STEPS)
        && crate::async_io::library::has_pump()
    {
        crate::async_io::library::wait_for_host(Duration::ZERO);
    }
    true
}

/// How many turns a busy program takes before it lets its host deliver
/// messages.
#[cfg(target_arch = "wasm32")]
const HOST_POLL_STEPS: u64 = 1024;

thread_local! {
    /// Turns parked at a poll, by ticket. They hold frames on this thread's
    /// pooled stacks, so they never leave it; the ready list names them.
    #[cfg_attr(
        not(hew_stack_switch),
        allow(
            clippy::zero_sized_map_values,
            reason = "no turn parks without a stack switch, so the map stays empty"
        )
    )]
    static PARKED: std::cell::RefCell<std::collections::BTreeMap<u64, crate::fiber::ParkedTurn<'static>>> =
        const { std::cell::RefCell::new(std::collections::BTreeMap::new()) };
}

fn run_participant(participant: Participant) {
    let (turn, background) = match participant {
        Participant::Actor(actor) => {
            // SAFETY: the entry's queue reference keeps the actor live.
            let background = background_token(unsafe { &*actor });
            (
                run_on_its_own(|| {
                    crate::fiber::run_turn(move |base| activate_queued_actor(actor, Some(base)))
                }),
                background,
            )
        }
        Participant::Task(task) => (
            run_on_its_own(|| crate::fiber::run_turn(move |base| task.poll_at_base(base))),
            None,
        ),
        Participant::Parked { ticket, background } => {
            let parked = PARKED.with(|parked| parked.borrow_mut().remove(&ticket));
            let Some(parked) = parked else {
                return;
            };
            (run_on_its_own(|| parked.resume()), background)
        }
        Participant::Root(readiness) => return readiness.picked(),
        #[cfg(not(target_arch = "wasm32"))]
        Participant::ProgramEnd(ProgramEvent::Signal) => {
            return crate::shutdown_signal::request_now()
        }
    };
    let crate::fiber::Turn::Parked(parked) = turn else {
        return;
    };
    parked.trim_stack();
    let ticket = crate::turn_poll::next_ticket();
    PARKED.with(|turns| turns.borrow_mut().insert(ticket, parked));
    // A turn that waits joins the ready list when its wait is woken.
    if let Some(signal) = crate::turn_poll::take_wait_park() {
        if signal.arm(crate::turn_poll::Deliver::Driver { ticket, background }) {
            return;
        }
    }
    // A turn that parked at a poll takes its place at the back of the ready
    // list, where one that yielded at a resumable safepoint would.
    publish(Participant::Parked { ticket, background });
}

/// Run or resume a turn on the thread as it stands between turns, though the
/// driver may be stepping from within a root's wait: what the turn leaves on
/// the thread, or parks with, is its own.
fn run_on_its_own(
    turn: impl FnOnce() -> crate::fiber::Turn<'static>,
) -> crate::fiber::Turn<'static> {
    crate::turn_poll::between_turns(|| {
        let turn = turn();
        crate::turn_poll::settle();
        turn
    })
}

fn now_ms() -> u64 {
    // SAFETY: no preconditions.
    unsafe { crate::clock::hew_now_ms() }
}

/// Fire every timer due at the current clock. Returns how many fired.
fn fire_due_timers() -> i32 {
    // SAFETY: `global_wheel` returns the live process-owned wheel.
    unsafe { crate::timer_wheel::hew_timer_wheel_tick(global_wheel()) }
}

/// A spent compute budget advances deterministic time and services due timers.
/// It never runs another participant inside the current activation.
pub(crate) fn safepoint_tick() {
    let Some(config) = config() else {
        return;
    };
    if config.virtual_clock {
        let next = now_ms().saturating_add(1);
        let _ = crate::deterministic::hew_simtime_set_ms(i64::try_from(next).unwrap_or(i64::MAX));
    }
    fire_due_timers();
}

/// The earliest pending timer, or none when no pending timer can wake the
/// program, or the clock cannot move: a generator's clock reads zero
/// throughout, so none of its timers can come due.
fn next_timer() -> Option<crate::timer_deadline::Deadline> {
    if crate::generator::enabled() {
        return None;
    }
    pending_timer()
}

/// Whether the program set a timer that a generator's clock never reaches.
pub(crate) fn a_timer_cannot_come_due() -> bool {
    crate::generator::enabled() && pending_timer().is_some()
}

fn pending_timer() -> Option<crate::timer_deadline::Deadline> {
    // SAFETY: the live process-owned wheel; the query takes its own lock.
    let next = unsafe { crate::timer_wheel::timer_wheel_next_deadline(global_wheel()) };
    // SAFETY: as above.
    next.filter(|_| unsafe { crate::program_end::has_waking_timer(global_wheel()) })
}

/// Move the clock to the earliest pending timer and fire what is due there.
/// Return false if no timer can come due within the host wait budget.
/// Moving a virtual clock consumes no host wait time.
fn advance_to_next_timer(max_wait: Duration) -> bool {
    let Some(deadline) = next_timer() else {
        return false;
    };
    if active_config().virtual_clock {
        // The simulation/guest clock protocol deliberately uses milliseconds.
        // Round only at that host boundary, never inside the timer wheel.
        CLOCK_MOVED_AT.store(STEPS.load(Ordering::Relaxed), Ordering::Relaxed);
        let deadline_ms = deadline.ceil_millis().unwrap_or(u64::MAX);
        if deadline_ms > now_ms() {
            let _ = crate::deterministic::hew_simtime_set_ms(
                i64::try_from(deadline_ms).unwrap_or(i64::MAX),
            );
        }
    } else {
        let delay = deadline.remaining(crate::timer_wheel::now_for_wheel());
        if delay > max_wait {
            return false;
        }
        #[cfg(target_arch = "wasm32")]
        if crate::async_io::library::has_pump() {
            // Peers outside the program see its delays, so they take real time.
            crate::async_io::library::wait_for_host(delay);
            fire_due_timers();
            return true;
        }
        std::thread::sleep(delay);
    }
    fire_due_timers();
    true
}

/// Under `lag`, let the next timer come due while the program's work waits.
fn lag_behind_clock() {
    let config = active_config();
    if config.lag_ms == 0 || !has_queued_foreground_work() {
        return;
    }
    let Some(due_ms) = next_timer().and_then(crate::timer_deadline::Deadline::ceil_millis) else {
        return;
    };
    let jumps = LAG
        .lock_or_recover()
        .get_or_insert_with(|| Lag::new(config))
        .take(due_ms.saturating_sub(now_ms()));
    if jumps {
        advance_to_next_timer(Duration::MAX);
    }
}

/// What one step of the program's end loop did.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Advance {
    /// Work progressed, the wait ended, a source can still wake it, or the
    /// stall ladder changed something.
    Recheck,
    /// Nothing is ready, no timer can come due, no host operation is in
    /// flight, and no rung of the stall ladder could change anything.
    Stuck,
}

/// Advance a program whose root has finished by one step.
///
/// Runs ready work and due timers without moving the clock, so the end loop
/// sees the program done before any later timer fires. Otherwise moves the
/// clock to the next timer, periodic ones and a shutdown deadline included.
/// The caller found its wait unfinished, so `#[background]` turns that alone
/// are ready do not hold the clock.
pub(crate) fn advance_program(still_waiting: impl Fn() -> bool) -> Advance {
    if background_holds_clock() && advance_to_next_timer(Duration::MAX) {
        return Advance::Recheck;
    }
    let ran = run_to_quiescence();
    if ran || advance_to_next_timer(Duration::MAX) {
        return Advance::Recheck;
    }
    if await_host(Duration::MAX) {
        return Advance::Recheck;
    }
    // A host completion publishes its wake before retiring its registration.
    // It may have finished the last wait since the caller sampled it. Conversely
    // a wake can land during this new sample: read its sources before the queue.
    if !still_waiting() || !idle() {
        return Advance::Recheck;
    }
    // The idle point: parked work looks again, then the stall ladder.
    if crate::program_end::wake_stale_parked() {
        return Advance::Recheck;
    }
    match crate::program_end::recover_stall(|| still_waiting() && idle()) {
        crate::program_end::Recovery::Changed => Advance::Recheck,
        crate::program_end::Recovery::Stuck => Advance::Stuck,
    }
}

/// Nothing is ready, no timer is pending and no host operation is in flight.
fn idle() -> bool {
    !host_work_in_flight() && next_timer().is_none() && !has_queued_work()
}

/// Wait for the host operations in flight. Returns whether the driver may have
/// something to run: an operation publishes its wake before it stops counting,
/// so a wake that landed since the queue was found empty is in it now.
fn await_host(max_wait: Duration) -> bool {
    if host_work_in_flight() {
        wait_for_host(max_wait);
        return true;
    }
    has_queued_work()
}

/// End a run under `host=refuse` that reaches for the host: its peers, clock
/// and signals follow no schedule. `hew test` and `hew run --deterministic` ask
/// for this, and refuse such a program before it runs.
pub(crate) fn refuse_host(operation: &str) {
    if config().is_some_and(|config| config.refuse_host) {
        // In turn with what the program printed before.
        crate::output::report(&format!(
            "error[E_DETERMINISTIC_HOST_OPERATION]: a deterministic run cannot {operation}; \
             mark the test `#[real_time]`, or run the program without `--deterministic`\n"
        ));
        crate::output::flush();
        std::process::exit(DRIVER_FAILURE_EXIT);
    }
}

/// Report a run the driver cannot continue and end the process.
fn fail(reason: &str) -> ! {
    let config = active_config();
    let schedule = match config.schedule {
        Schedule::Fifo => "fifo",
        Schedule::Random => "random",
    };
    let lag = match config.lag_ms {
        0 => String::new(),
        ms => format!(", lag {ms} ms"),
    };
    eprintln!(
        "hew: {reason} after {} steps at virtual time {} ms (schedule {schedule}, seed {:#x}{lag})",
        STEPS.load(Ordering::Relaxed),
        now_ms(),
        config.seed,
    );
    std::process::exit(DRIVER_FAILURE_EXIT);
}

/// Make one step of normal driver progress, bounding only the time spent
/// waiting on the host. A bounded caller such as an actor drain must be able
/// to return an incomplete result without invoking process stall recovery.
pub(crate) fn advance_wait(max_wait: Duration) -> bool {
    (background_holds_clock() && advance_to_next_timer(max_wait))
        || run_next()
        || fire_due_timers() > 0
        || advance_to_next_timer(max_wait)
        || await_host(max_wait)
}

/// Advance the process one step while a participant waits.
///
/// Runs one ready participant; with none ready, fires the timers due now; with
/// none due, moves the clock to the next timer. `#[background]` turns that
/// alone are ready do not hold the clock. A host operation in flight is
/// waited for. With nothing left that could make progress the waiter can never
/// resume: this is the driver's idle point, where parked work looks again and
/// the stall ladder takes its next rung. When no rung changes anything the run
/// ends: unfinished after a stall report, or as a deadlock of the runtime's
/// own when there was nothing to report.
pub(crate) fn step() {
    if advance_wait(Duration::MAX) {
        return;
    }
    if crate::program_end::wake_stale_parked() {
        return;
    }
    if crate::program_end::recover_stall(idle) == crate::program_end::Recovery::Changed {
        return;
    }
    if crate::program_end::stall_reported() {
        crate::program_end::exit_stalled();
    }
    fail("deadlock: nothing is runnable and no timer can come due");
}

fn wait_for_host(max_wait: Duration) {
    let ready = READY.lock_or_recover();
    if ready.entries.is_empty() {
        // Bounded so a reactor completion that publishes nothing is
        // re-examined promptly. A guest's host waits for the message itself.
        let max_wait = if cfg!(target_arch = "wasm32") {
            max_wait
        } else {
            max_wait.min(Duration::from_millis(10))
        };
        crate::platform::clock::wait_driver_for_host(ready, max_wait);
    }
}

/// Run every ready participant and every timer due now, without moving the
/// clock, until neither has anything left.
///
/// A periodic handler re-arms its timer, so the wheel is never permanently
/// empty while one is live; quiescence is therefore "nothing ready and no timer
/// due now". A `#[background]` actor's turns may never drain the ready list:
/// once only they remain ready, after at least one participant has run, the
/// program has nothing more of its own to run now. Returns whether anything
/// ran.
pub(crate) fn run_to_quiescence() -> bool {
    let background = crate::actor_names::has_background();
    let mut progressed = false;
    loop {
        if background && progressed && !has_queued_foreground_work() {
            if fire_due_timers() == 0 {
                return true;
            }
            continue;
        }
        if run_next() {
            progressed = true;
            continue;
        }
        if fire_due_timers() == 0 {
            if !has_queued_work() {
                return progressed;
            }
        } else {
            progressed = true;
        }
    }
}

/// Run at most one ready guest participant without blocking or advancing time.
/// Component callbacks use this same driver while external service calls wait.
#[cfg(target_arch = "wasm32")]
#[no_mangle]
pub extern "C" fn hew_guest_step() -> bool {
    let fired = fire_due_timers();
    run_next() || fired != 0
}

/// Delay until the existing guest driver's next timer, or -1 with none pending.
/// The embedding host waits for this delay or new ingress before driving again.
#[cfg(target_arch = "wasm32")]
#[no_mangle]
pub extern "C" fn hew_guest_next_timer_ms() -> i64 {
    if has_queued_work() {
        return 0;
    }
    let wheel = global_wheel();
    // SAFETY: the process-owned wheel is live; both queries take its lock.
    let (remaining, cursor) = unsafe {
        (
            hew_timer_wheel_next_deadline_ms(wheel),
            timer_wheel_cursor_ms(wheel),
        )
    };
    if remaining < 0 {
        return -1;
    }
    let delay = cursor
        .saturating_add(remaining.cast_unsigned())
        .saturating_sub(now_ms());
    i64::try_from(delay).unwrap_or(i64::MAX)
}

#[cfg(target_arch = "wasm32")]
static GUEST_INGRESS_OPEN: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(true);

#[cfg(target_arch = "wasm32")]
pub(crate) fn guest_ingress_open() -> bool {
    GUEST_INGRESS_OPEN.load(Ordering::Acquire)
}

/// Fence autonomous periodic admission without destroying the retained guest.
/// The host must first fence its own ingress and finish all admitted root calls,
/// including their release. Continue stepping until `hew_guest_is_drained`.
#[cfg(target_arch = "wasm32")]
#[no_mangle]
pub extern "C" fn hew_guest_begin_drain() {
    GUEST_INGRESS_OPEN.store(false, Ordering::Release);
}

/// Whether all admitted guest work has finished, including suspended actor
/// turns, child tasks, delayed messages and queued cleanup. This does not run
/// user code or freeze a continuation. Root-call ownership remains with the
/// host, which must finish those calls before asking for this observation.
#[cfg(target_arch = "wasm32")]
#[no_mangle]
pub extern "C" fn hew_guest_is_drained() -> bool {
    !guest_ingress_open()
        && !has_queued_work()
        && !crate::task_scope::checked::TaskExecution::has_live_tasks()
        && !crate::lifetime::live_actors::has_active_guest_actor()
        && !crate::timer_periodic::has_pending_one_shots()
        && !crate::supervisor::roots::has_pending_guest_work(true)
}

/// Restore autonomous admission after a retained snapshot or aborted attempt.
#[cfg(target_arch = "wasm32")]
#[no_mangle]
pub extern "C" fn hew_guest_resume() {
    GUEST_INGRESS_OPEN.store(true, Ordering::Release);
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A host event can retire the last wait or publish a wake after the
    /// driver's empty poll, before the program's end loop decides to stop.
    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn a_stall_requires_work_still_waiting_without_a_wake() {
        const NAME: &str = "driver::tests::a_stall_requires_work_still_waiting_without_a_wake";
        if std::env::var_os("HEW_TEST_DRIVER_STALL").is_none() {
            let status = std::process::Command::new(std::env::current_exe().unwrap())
                .args(["--exact", NAME, "--nocapture"])
                .env("HEW_DETERMINISTIC", "")
                .env("HEW_TEST_DRIVER_STALL", "1")
                .status()
                .unwrap();
            assert!(status.success());
            return;
        }
        let _runtime = crate::runtime_test_guard();
        let permit = crate::shutdown::admit_external_work().expect("open admission");
        assert!(crate::shutdown::work_remains());
        assert_eq!(
            advance_program(crate::shutdown::work_remains),
            Advance::Recheck,
            "an admitted host producer can still publish a wake"
        );
        drop(permit);
        assert_eq!(
            advance_program(crate::shutdown::work_remains),
            Advance::Recheck
        );

        let (ready, _waker) = Readiness::new();
        let ready = std::cell::Cell::new(Some(ready));
        assert_eq!(
            advance_program(|| {
                if let Some(ready) = ready.take() {
                    publish_root(ready);
                }
                true
            }),
            Advance::Recheck
        );
        assert!(run_to_quiescence(), "the published wake must run");
        assert_eq!(advance_program(|| true), Advance::Stuck);
    }

    #[test]
    fn a_seed_draws_a_fixed_sequence() {
        let mut prng = SplitMix64::new(42);
        let drawn: Vec<u32> = (0..3).map(|_| prng.next_u32()).collect();
        assert_eq!(drawn, [686_809_907, 1_196_582_743, 1_478_287_871]);
    }

    #[test]
    fn config_parses_every_field() {
        let config = parse_config("schedule=random,seed=0x2a,budget=7,lag=9").expect("valid");
        assert_eq!(config.schedule, Schedule::Random);
        assert_eq!(config.seed, 42);
        assert_eq!(config.step_budget, 7);
        assert_eq!(config.lag_ms, 9);
        let default = parse_config("").expect("empty is valid");
        assert_eq!(default.schedule, Schedule::Fifo);
        assert_eq!(default.lag_ms, 0);
        assert!(parse_config("schedule=chaos").is_err());
        assert!(parse_config("seed").is_err());
    }

    #[cfg(all(hew_stack_switch, target_os = "linux", not(hew_asan)))]
    #[test]
    fn driver_trims_parked_turn_stack_immediately() {
        #[inline(never)]
        #[expect(
            clippy::large_stack_arrays,
            reason = "test intentionally dirties 64 KiB of fiber stack pages before parking"
        )]
        fn dirty_deep_stack() -> usize {
            let mut scratch = std::hint::black_box([0x5A_u8; 64 * 1024]);
            for (idx, byte) in scratch.iter_mut().enumerate() {
                *byte = u8::try_from(idx & 0xff).expect("masked to u8");
            }
            let lowest = (&raw const scratch[0]) as usize;
            std::hint::black_box(scratch[0]);
            std::hint::black_box(lowest)
        }

        struct ParkOnWaitTask {
            signal: Arc<crate::turn_poll::WaitSignal>,
            lowest: std::sync::atomic::AtomicUsize,
            resumed: std::sync::atomic::AtomicBool,
        }

        impl crate::wake::scheduled::ReadyWork for ParkOnWaitTask {
            fn poll(self: Arc<Self>) {
                let lowest = dirty_deep_stack();
                self.lowest.store(lowest, Ordering::SeqCst);
                assert!(crate::turn_poll::test_park_on_wait(&self.signal));
                self.resumed.store(true, Ordering::SeqCst);
            }
        }

        std::thread::spawn(|| {
            let signal = crate::turn_poll::test_wait_signal();
            let task = Arc::new(ParkOnWaitTask {
                signal: Arc::clone(&signal),
                lowest: std::sync::atomic::AtomicUsize::new(0),
                resumed: std::sync::atomic::AtomicBool::new(false),
            });
            run_participant(Participant::Task(
                Arc::clone(&task) as Arc<dyn crate::wake::scheduled::ReadyWork>
            ));

            let dirtied = task.lowest.load(Ordering::SeqCst);
            assert_ne!(dirtied, 0);
            // SAFETY: `sysconf(_SC_PAGESIZE)` has no preconditions.
            let page = usize::try_from(unsafe { libc::sysconf(libc::_SC_PAGESIZE) })
                .ok()
                .filter(|&n| n > 0)
                .unwrap_or(4096);
            let page_addr = dirtied & !(page - 1);
            let mut resident: libc::c_uchar = 1;
            // SAFETY: `page_addr` lies inside the parked turn's live stack mapping.
            let rc =
                unsafe { libc::mincore(page_addr as *mut libc::c_void, page, &raw mut resident) };
            assert_eq!(rc, 0, "mincore should succeed on the parked fiber stack");
            assert_eq!(
                resident & 1,
                0,
                "single-thread driver must trim every parked turn immediately"
            );

            // Clean up the parked turn on this thread without touching global READY.
            let parked = PARKED.with(|turns| {
                let mut turns = turns.borrow_mut();
                assert_eq!(turns.len(), 1);
                let ticket = *turns.keys().next().unwrap();
                turns.remove(&ticket).unwrap()
            });
            assert!(matches!(parked.resume(), crate::fiber::Turn::Finished));
            assert!(task.resumed.load(Ordering::SeqCst));
        })
        .join()
        .unwrap();
    }
}
