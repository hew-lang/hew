//! M:N work-stealing scheduler for the Hew actor runtime.
//!
//! Manages a pool of OS worker threads that cooperatively execute actors.
//! Each worker owns a local Chase-Lev deque; when idle, workers steal from
//! peers (random victim selection) or the shared global injector queue.
//!
//! # C ABI
//!
//! - [`hew_sched_init`] — create and start the scheduler.
//! - [`hew_sched_shutdown`] — signal shutdown, join workers.
//!
//! # Internal API
//!
//! - [`sched_enqueue`] — submit an actor for scheduling.
//! - [`sched_try_wake`] — wake a parked worker thread.

use std::ffi::c_int;
#[cfg(test)]
use std::ffi::c_void;
use std::sync::atomic::{AtomicBool, AtomicU64, AtomicU8, AtomicUsize, Ordering};
// `AtomicPtr` is used only by test-only code: the `SCHED_TEST_DRAIN_PTR`
// handshake and the in-module `HewActor` test literals.
#[cfg(test)]
use std::sync::atomic::AtomicPtr;
use std::sync::{Condvar, Mutex};
use std::thread::{self, JoinHandle};
use std::time::{Duration, Instant};

use rand::RngExt;

#[cfg(test)]
use crate::actor::HEW_MSG_BUDGET;
use crate::actor::{self, HewActor};
use crate::deque::{GlobalQueue, WorkDeque, WorkStealer};
use crate::deterministic::hew_deterministic_set_seed;
#[cfg(test)]
use crate::internal::types::HewActorState;
use crate::lifetime::poison_safe::PoisonSafe;
use crate::set_last_error;
use crate::util::{CondvarExt, MutexExt};

#[path = "scheduler_spin.rs"]
pub(crate) mod spin;
#[path = "scheduler_wake.rs"]
mod wake_handshake;

// ── Constants ───────────────────────────────────────────────────────────

#[cfg(test)]
const PARK_TIMEOUT: Duration = Duration::from_millis(10);

// ── Observability counters ──────────────────────────────────────────────

pub(crate) static TASKS_SPAWNED: crate::util::ShardedCounter = crate::util::ShardedCounter::new();
pub(crate) static STEALS_TOTAL: crate::util::ShardedCounter = crate::util::ShardedCounter::new();

const WORKERS_LIVE: u8 = 0;
const WORKERS_JOINING: u8 = 1;
const WORKERS_PENDING: u8 = 2;
const WORKERS_JOINED: u8 = 3;

/// Fires after a worker's last ordinary queue probe and before it acquires its
/// parker mutex. Tests enqueue and wake in this exact gap to pin the scheduler
/// lost-wakeup interleaving deterministically.
#[cfg(test)]
static WORKER_PRE_PARK_HOOK: PoisonSafe<Option<fn()>> = PoisonSafe::new(None);

/// Fires inside [`drain_is_idle`] after its opening claim-epoch read, where a
/// test moves work as a worker would mid-scan.
#[cfg(test)]
static DRAIN_SCAN_HOOK: PoisonSafe<Option<fn()>> = PoisonSafe::new(None);

#[cfg(test)]
struct WorkerShutdownGate {
    worker_id: usize,
    entered: std::sync::Arc<std::sync::Barrier>,
    release: std::sync::Arc<std::sync::Barrier>,
}

#[cfg(test)]
static WORKER_SHUTDOWN_GATE: PoisonSafe<Option<WorkerShutdownGate>> = PoisonSafe::new(None);

/// Rendezvous after a scheduler queue reference is retained but before the raw
/// pointer is published to the global injector.
#[cfg(test)]
pub(crate) type SchedulerQueueHandoffHook = (
    u64,
    std::sync::Arc<std::sync::Barrier>,
    std::sync::Arc<std::sync::Barrier>,
);

#[cfg(test)]
static SCHED_ENQUEUE_PRE_PUBLISH_HOOK: PoisonSafe<Option<SchedulerQueueHandoffHook>> =
    PoisonSafe::new(None);

#[cfg(test)]
pub(crate) struct SchedulerQueueHandoffHookGuard {
    hook: &'static PoisonSafe<Option<SchedulerQueueHandoffHook>>,
}

#[cfg(test)]
impl SchedulerQueueHandoffHookGuard {
    fn install_on(
        hook: &'static PoisonSafe<Option<SchedulerQueueHandoffHook>>,
        actor_id: u64,
    ) -> (
        Self,
        std::sync::Arc<std::sync::Barrier>,
        std::sync::Arc<std::sync::Barrier>,
    ) {
        let entered = std::sync::Arc::new(std::sync::Barrier::new(2));
        let release = std::sync::Arc::new(std::sync::Barrier::new(2));
        hook.access(|slot| {
            assert!(
                slot.is_none(),
                "scheduler queue handoff hook already installed"
            );
            *slot = Some((actor_id, entered.clone(), release.clone()));
        });
        (Self { hook }, entered, release)
    }

    pub(crate) fn install_enqueue_pre_publish(
        actor_id: u64,
    ) -> (
        Self,
        std::sync::Arc<std::sync::Barrier>,
        std::sync::Arc<std::sync::Barrier>,
    ) {
        Self::install_on(&SCHED_ENQUEUE_PRE_PUBLISH_HOOK, actor_id)
    }

    pub(crate) fn install_activate_pre_claim(
        actor_id: u64,
    ) -> (
        Self,
        std::sync::Arc<std::sync::Barrier>,
        std::sync::Arc<std::sync::Barrier>,
    ) {
        Self::install_on(&ACTIVATE_PRE_CLAIM_HOOK, actor_id)
    }

    pub(crate) fn install_activate_claim_busy(
        actor_id: u64,
    ) -> (
        Self,
        std::sync::Arc<std::sync::Barrier>,
        std::sync::Arc<std::sync::Barrier>,
    ) {
        Self::install_on(&ACTIVATE_CLAIM_BUSY_HOOK, actor_id)
    }
}

#[cfg(test)]
impl Drop for SchedulerQueueHandoffHookGuard {
    fn drop(&mut self) {
        self.hook.access(|slot| *slot = None);
    }
}

/// Deterministic trap/activation-drop rendezvous immediately before the
/// activation takes the terminal-reclaim lock.
#[cfg(test)]
pub(crate) type ActivationHook = (
    u64,
    std::sync::Arc<std::sync::Barrier>,
    std::sync::Arc<std::sync::Barrier>,
);

#[cfg(test)]
pub(crate) struct ActivationHookGuard(
    &'static crate::lifetime::poison_safe::PoisonSafe<Option<ActivationHook>>,
);

#[cfg(test)]
impl ActivationHookGuard {
    /// Hold `actor_id`'s activation just before it takes the terminal-reclaim
    /// lock.
    pub(crate) fn install_pre_terminal_lock(
        actor_id: u64,
    ) -> (
        Self,
        std::sync::Arc<std::sync::Barrier>,
        std::sync::Arc<std::sync::Barrier>,
    ) {
        Self::install(&ACTIVATION_PRE_TERMINAL_LOCK_HOOK, actor_id)
    }

    /// Hold `actor_id`'s activation after it clears `dispatch_active`, before
    /// it releases the terminal-reclaim lock.
    pub(crate) fn install_released(
        actor_id: u64,
    ) -> (
        Self,
        std::sync::Arc<std::sync::Barrier>,
        std::sync::Arc<std::sync::Barrier>,
    ) {
        Self::install(&crate::activation::ACTIVATION_RELEASED_HOOK, actor_id)
    }

    fn install(
        slot: &'static crate::lifetime::poison_safe::PoisonSafe<Option<ActivationHook>>,
        actor_id: u64,
    ) -> (
        Self,
        std::sync::Arc<std::sync::Barrier>,
        std::sync::Arc<std::sync::Barrier>,
    ) {
        let entered = std::sync::Arc::new(std::sync::Barrier::new(2));
        let release = std::sync::Arc::new(std::sync::Barrier::new(2));
        slot.access(|hook| {
            assert!(hook.is_none(), "activation hook already installed");
            *hook = Some((actor_id, entered.clone(), release.clone()));
        });
        (Self(slot), entered, release)
    }
}

#[cfg(test)]
impl Drop for ActivationHookGuard {
    fn drop(&mut self) {
        self.0.access(|hook| *hook = None);
    }
}

#[cfg(any(test, debug_assertions))]
pub fn inject_null_lock_seat_once_for_test() {
    crate::activation::INJECT_NULL_LOCK_SEAT_ONCE.store(true, Ordering::Release);
}

// ── Reply-channel readers (ctx-backed) ──────────────────────────────────
//
// The reply channel for the currently-dispatched message lives on
// [`HewExecutionContext::reply_channel`], and the "consumed" bit in
// [`HewExecutionContext::flags`] under [`HEW_CTX_FLAG_REPLY_CHANNEL_CONSUMED`].
// Nested dispatch restores the outer reply channel via the `prev_context`
// chain. The readers live in [`crate::execution_context`] so native and WASM
// share one definition.
pub use crate::execution_context::hew_get_reply_channel;

// ── Global scheduler instance ───────────────────────────────────────────

use crate::runtime::{self, RuntimeInner};

/// Test-only drain handshake for [`NoWorkerSchedulerForTest`].
///
/// `SCHED_TEST_DRAIN_PTR` holds the transient, worker-less default runtime
/// currently installed by the guard (or null when none is installed).
/// `SCHED_TEST_DRAIN_COUNT` is the number of worker threads currently executing
/// the body of [`worker_loop`] while bound to that transient.
///
/// A late-starting worker from a prior `hew_sched_init` can cache the transient
/// pointer during the install window; the guard's `Drop` must not free the
/// transient while such a worker is mid-iteration. Workers register in the
/// counter (and re-check the default-runtime pointer) before touching any
/// scheduler field; `Drop` spins until the counter reaches zero before freeing.
/// Both statics live for the lifetime of the process and are never freed, so the
/// handshake itself is memory-safe even as the transient runtime is torn down.
/// In non-test builds none of this is compiled, so the production hot path is
/// unaffected.
#[cfg(test)]
static SCHED_TEST_DRAIN_PTR: AtomicPtr<RuntimeInner> = AtomicPtr::new(std::ptr::null_mut());

#[cfg(test)]
static SCHED_TEST_DRAIN_COUNT: std::sync::atomic::AtomicUsize =
    std::sync::atomic::AtomicUsize::new(0);

/// Scope guard that decrements [`SCHED_TEST_DRAIN_COUNT`] when a worker leaves
/// the loop body, covering every exit path (`continue`, `break`, and panic).
#[cfg(test)]
struct SchedDrainGuard;

#[cfg(test)]
impl Drop for SchedDrainGuard {
    fn drop(&mut self) {
        SCHED_TEST_DRAIN_COUNT.fetch_sub(1, Ordering::SeqCst);
    }
}

/// Scoped borrow of the default runtime's [`Scheduler`].
///
/// Mirrors [`runtime::RuntimeRef`]: zero atomic RMWs when the calling thread
/// already entered a runtime, and holds [`runtime::DefaultRuntimeGuard`] on
/// off-dispatch threads so `take_default()` cannot free `Scheduler` while it is
/// borrowed.
struct SchedulerRef(runtime::RuntimeRef);

impl std::ops::Deref for SchedulerRef {
    type Target = Scheduler;

    #[inline]
    fn deref(&self) -> &Scheduler {
        &self.0.scheduler
    }
}

/// Borrow the default runtime's scheduler, if initialized.
fn get_scheduler() -> Option<SchedulerRef> {
    runtime::rt_current_opt().map(SchedulerRef)
}

/// Per-worker state that other threads read, on the worker's own cache line.
///
/// `epoch` versions the worker's pop-to-activation claim: it is odd while the
/// worker holds the claim and grows on every claim and release. A worker
/// claims before it looks for work and releases after the activation returns,
/// so anything that leaves a queue does so inside a claim. A popped actor is
/// on no queue and not yet in `crate::activation::ACTIVE_ACTIVATIONS`; the
/// odd epoch is what keeps shutdown from reading that gap as idle.
///
/// `lifo` holds the actor the worker's current turn woke last; an earlier
/// wake moves to the back of the worker's deque. It runs next on this worker
/// without a wake, which keeps a 1:1 handoff on one core. A
/// turn that then blocks (a foreign call the runtime cannot see into) would
/// strand it, and the actors it woke earlier in the worker's deque. A worker
/// whose epoch has not moved for a whole [`STALL_INTERVAL`] has stalled, and
/// its peers take its run queue: the slot watcher and busy workers' fairness
/// ticks (see [`StallWatch`]). Owner and stealer both take the slot occupant
/// with one atomic exchange, so exactly one of them runs it.
#[cfg_attr(target_arch = "aarch64", repr(align(128)))]
#[cfg_attr(not(target_arch = "aarch64"), repr(align(64)))]
struct WorkerShared {
    epoch: AtomicU64,
    lifo: std::sync::atomic::AtomicPtr<HewActor>,
    /// Turns this worker parked on a wait that has since been woken.
    inbox: std::sync::Arc<crate::turn_poll::WorkerInbox>,
}

impl WorkerShared {
    fn new() -> Self {
        Self {
            epoch: AtomicU64::new(0),
            lifo: std::sync::atomic::AtomicPtr::new(std::ptr::null_mut()),
            inbox: std::sync::Arc::default(),
        }
    }
}

/// RAII claim over the pop-to-activation handoff. See [`WorkerShared`].
struct ActivationClaim<'a>(&'a AtomicU64);

impl<'a> ActivationClaim<'a> {
    /// Claim `epoch`, which only the calling worker writes. The `SeqCst`
    /// store orders the claim before the queue reads that follow it.
    #[inline]
    fn new(epoch: &'a AtomicU64) -> Self {
        epoch.store(epoch.load(Ordering::Relaxed) + 1, Ordering::SeqCst);
        Self(epoch)
    }
}

impl Drop for ActivationClaim<'_> {
    #[inline]
    fn drop(&mut self) {
        self.0
            .store(self.0.load(Ordering::Relaxed) + 1, Ordering::Release);
    }
}

/// The sum of every worker's claim epoch, or `None` while any worker holds
/// its claim. Epochs only grow, so an unchanged sum means no worker claimed.
fn settled_claim_epochs(sched: &Scheduler) -> Option<u64> {
    let mut sum = 0u64;
    for worker in &sched.workers {
        let epoch = worker.epoch.load(Ordering::SeqCst);
        if epoch % 2 == 1 {
            return None;
        }
        sum = sum.wrapping_add(epoch);
    }
    Some(sum)
}

/// Whether a worker is awake: running a turn, looking for one, about to park,
/// notified and not yet out of its wait, or waiting out a watch interval. Each
/// runs again with nothing else happening; the last one to park raises an
/// idle edge.
pub(crate) fn worker_awake() -> bool {
    get_scheduler().is_some_and(|sched| !all_asleep(&sched))
}

/// Whether every worker sleeps until something wakes it. A notified worker
/// still counts itself parked until it leaves its wait, and so does the slot
/// watcher through the interval it waits out; either will run regardless. So
/// will a worker that counts itself parked and has yet to look at its inbox a
/// last time, when a woken turn waits there. The inboxes are read before the
/// parked flags: a worker clears its flag before it empties its inbox, so one
/// that took a turn in between shows here as awake.
fn all_asleep(sched: &Scheduler) -> bool {
    usize::try_from(sched.parked_workers.load(Ordering::SeqCst)) == Ok(sched.worker_count)
        && sched.watcher.load(Ordering::SeqCst) != WATCH_HELD
        && sched.workers.iter().all(|worker| !worker.inbox.has_woken())
        && sched
            .parkers
            .iter()
            .all(|parker| parker.parked.load(Ordering::SeqCst))
}

/// Whether another activation or continuation can use a yielded worker.
pub(crate) fn has_runnable_work() -> bool {
    let bound = CURRENT_WORKER.with(std::cell::Cell::get);
    if !bound.local.is_null() {
        // SAFETY: the binding names the scheduler that runs this worker loop.
        let sched = unsafe { &*bound.sched };
        if !sched.workers[bound.id]
            .lifo
            .load(Ordering::Relaxed)
            .is_null()
            || sched.workers[bound.id].inbox.has_woken()
        {
            return true;
        }
    }
    get_scheduler().is_some_and(|sched| {
        !sched.global_queue.is_empty()
            || crate::driver::has_queued_work()
            || sched.pending_tasks.load(Ordering::Acquire) != 0
            || sched.stealers.iter().any(|stealer| !stealer.is_empty())
    })
}

/// Return `true` when the native scheduler has no observable work left to drain.
///
/// This is used by graceful shutdown to stop waiting once the runtime is
/// already idle, rather than always sleeping until the full wall-clock drain
/// timeout expires. Idle means no queued work and no dispatch in flight,
/// including the pop-to-activation handoff.
///
/// The answer is one consistent snapshot. Workers move work only inside a
/// claim, so claim epochs that are even and unchanged across the scan prove
/// no worker moved any during it. Threads off the pool only feed queues, so
/// the scan reads their sources before the queues they feed.
pub(crate) fn drain_is_idle() -> bool {
    let Some(sched) = get_scheduler() else {
        return true;
    };
    let Some(opening) = settled_claim_epochs(&sched) else {
        return false;
    };
    #[cfg(test)]
    if let Some(hook) = DRAIN_SCAN_HOOK.access(|hook| *hook) {
        hook();
    }
    let idle = crate::shutdown::external_work_is_idle()
        && !crate::lifetime::live_actors::has_drain_blocking_suspended_actor()
        && !crate::task_scope::checked::TaskExecution::has_live_tasks()
        // The single-thread driver activates outside any claim; on its one
        // thread this count is exact. Under workers it only repeats the claim.
        && crate::activation::ACTIVE_ACTIVATIONS.load(Ordering::Acquire) == 0
        && sched.global_queue.is_empty()
        && sched.pending_tasks.load(Ordering::Acquire) == 0
        && !crate::driver::has_queued_work()
        && sched.stealers.iter().all(WorkStealer::is_empty)
        && sched
            .workers
            .iter()
            .all(|worker| worker.lifo.load(Ordering::SeqCst).is_null());
    idle && settled_claim_epochs(&sched) == Some(opening)
}

/// The scheduler owns the shared global queue, per-worker stealers,
/// shutdown flag, and condvar for worker parking.
///
/// Worker thread handles are stored behind a `PoisonSafe` so they can be
/// `take`-n during shutdown (`JoinHandle` is `Send` but not `Sync`).
pub(crate) struct Scheduler {
    // native-only: worker_handles are OS JoinHandles; no WASM scheduler thread model
    worker_handles: PoisonSafe<Vec<Option<JoinHandle<()>>>>,
    worker_join_state: AtomicU8,
    shutdown_finalized: AtomicBool,
    global_queue: GlobalQueue,
    /// Ready tasks, polled FIFO by any worker.
    task_queue: crossbeam_deque::Injector<std::sync::Arc<dyn crate::wake::scheduled::ReadyWork>>,
    /// Approximate count of queued tasks in `task_queue` so workers skip
    /// touching the injector's head/tail when no tasks are pending.
    pending_tasks: crate::util::CachePadded<AtomicUsize>,
    stealers: Vec<WorkStealer>,
    /// Per-worker state other threads read, indexed by worker id.
    workers: Vec<WorkerShared>,
    /// Whether a parked worker watches the LIFO slots for an owner that stopped
    /// moving: [`WATCH_NONE`], [`WATCH_REQUESTED`] or [`WATCH_HELD`].
    watcher: crate::util::CachePadded<AtomicU8>,
    shutdown: AtomicBool,
    /// Number of workers that published their parker state before the final
    /// under-lock queue probe. Keeps the busy enqueue path from scanning every
    /// parker when no worker can be waiting.
    parked_workers: crate::util::CachePadded<AtomicU64>,
    /// Bitmask of parked worker IDs (for worker IDs `< 64`), enabling O(1)
    /// parked-worker selection without scanning busy peers' parker cache lines.
    parked_mask: crate::util::CachePadded<AtomicU64>,
    /// Per-worker parking primitives. Each worker parks on its own
    /// `Mutex/Condvar` to avoid contention on a single global lock.
    parkers: Vec<Parker>,
    worker_count: usize,
    /// Upper bound on spin iterations before a worker or synchronous waiter
    /// parks; zero disables spinning (see [`spin`]).
    spin_limit: u32,
    /// Workers currently spinning for work. A notifier skips waking a parked
    /// worker while one spins: the spinner either takes the work or stops
    /// spinning before its final under-lock probe, which then observes it.
    spinning_workers: crate::util::CachePadded<AtomicU64>,
}

impl Scheduler {
    /// A scheduler with one worker per parker, stealing from `stealers`.
    fn new(parkers: Vec<Parker>, stealers: Vec<WorkStealer>, spin_limit: u32) -> Self {
        let worker_count = parkers.len();
        Self {
            worker_handles: PoisonSafe::new(Vec::new()),
            worker_join_state: AtomicU8::new(WORKERS_LIVE),
            shutdown_finalized: AtomicBool::new(false),
            // SAFETY: the queue stores only scheduler-owned actor pointers.
            global_queue: unsafe { GlobalQueue::new() },
            task_queue: crossbeam_deque::Injector::new(),
            pending_tasks: crate::util::CachePadded(AtomicUsize::new(0)),
            stealers,
            workers: (0..worker_count).map(|_| WorkerShared::new()).collect(),
            watcher: crate::util::CachePadded(AtomicU8::new(WATCH_NONE)),
            shutdown: AtomicBool::new(false),
            parked_workers: crate::util::CachePadded(AtomicU64::new(0)),
            parked_mask: crate::util::CachePadded(AtomicU64::new(0)),
            parkers,
            worker_count,
            spin_limit,
            spinning_workers: crate::util::CachePadded(AtomicU64::new(0)),
        }
    }
}

#[cfg(test)]
impl Scheduler {
    /// Whether this scheduler owns real worker threads (non-empty `stealers`),
    /// as opposed to a worker-less placeholder. The runtime test guard uses
    /// this to refuse freeing a runtime that was upgraded to a real scheduler
    /// under a reused box address (see `runtime::runtime_ptr_is_worker_backed`).
    /// Mirrors the placeholder discriminator in `init_real_scheduler_for_test`.
    pub(crate) fn is_worker_backed(&self) -> bool {
        !self.stealers.is_empty()
    }

    #[cfg(test)]
    pub(crate) fn set_shutdown_for_test(&self) {
        self.shutdown.store(true, Ordering::Release);
    }
}

/// Per-worker parking primitive, cache-line-aligned (128B on aarch64/Apple
/// Silicon, 64B elsewhere) to prevent false sharing between adjacent workers.
#[cfg_attr(target_arch = "aarch64", repr(align(128)))]
#[cfg_attr(not(target_arch = "aarch64"), repr(align(64)))]
struct Parker {
    mutex: Mutex<()>,
    cond: Condvar,
    /// Published under `mutex` before the final queue probe and cleared under
    /// the same mutex after wake/timeout or a refused park.
    parked: AtomicBool,
    /// Number of work-path notifications issued to this parker. Tests use this
    /// to distinguish a real notification from a permitted spurious wake.
    #[cfg(test)]
    work_notifications: AtomicU64,
}

impl Parker {
    fn new() -> Self {
        Self {
            mutex: Mutex::new(()),
            cond: Condvar::new(),
            parked: AtomicBool::new(false),
            #[cfg(test)]
            work_notifications: AtomicU64::new(0),
        }
    }

    /// Notify one waiter while participating in the waiter's mutex protocol.
    ///
    /// The worker probes queues again while holding this mutex. A notifier that
    /// wins the mutex first publishes its queue write before that probe; a
    /// notifier that arrives second cannot notify until `Condvar::wait_timeout`
    /// has atomically registered the waiter and released the mutex.
    fn notify_one(&self) {
        let guard = self.mutex.lock_or_recover();
        self.parked.store(false, Ordering::SeqCst);
        drop(guard);
        self.cond.notify_one();
    }

    /// Notify this parker only if its worker is still registered as parked.
    ///
    /// The optimistic atomic read avoids taking unrelated parker mutexes while
    /// scanning. The under-lock recheck claims the wake by clearing `parked`
    /// before releasing the mutex and notifying, preventing duplicate wakes and
    /// lock-held-across-notify futex bounces.
    fn notify_one_if_parked(&self) -> bool {
        if !crate::turn_wake_handshake::should_notify_parker(&self.parked) {
            return false;
        }
        let guard = self.mutex.lock_or_recover();
        if !self.parked.load(Ordering::SeqCst) {
            return false;
        }
        self.parked.store(false, Ordering::SeqCst);
        #[cfg(test)]
        self.work_notifications.fetch_add(1, Ordering::Relaxed);
        drop(guard);
        self.cond.notify_one();
        true
    }

    #[cfg(test)]
    fn notify_all(&self) {
        let guard = self.mutex.lock_or_recover();
        self.parked.store(false, Ordering::SeqCst);
        drop(guard);
        self.cond.notify_all();
    }
}

// SAFETY: All fields are either `Sync` (`AtomicBool`, `Mutex`, `Condvar`,
// `GlobalQueue`, `Vec<WorkStealer>`, `Vec<Parker>`) or wrapped in a
// `PoisonSafe` (`JoinHandle`).
unsafe impl Sync for Scheduler {}

// ── Xorshift64 PRNG for victim selection ────────────────────────────────

fn randomized_scheduler_seed() -> u64 {
    let seed = rand::rng().random::<u64>();
    if seed == 0 {
        1
    } else {
        seed
    }
}

/// Minimal xorshift64 PRNG — one per worker thread.
struct Xorshift64(u64);

impl Xorshift64 {
    fn new(seed: u64) -> Self {
        Self(if seed == 0 { 1 } else { seed })
    }

    fn next_u64(&mut self) -> u64 {
        let mut x = self.0;
        x ^= x << 13;
        x ^= x >> 7;
        x ^= x << 17;
        self.0 = x;
        x
    }
}

// ── C ABI ───────────────────────────────────────────────────────────────

/// Re-open the per-generation admission gates a previous generation's shutdown
/// closed at drain start (periodic timers, listener accepts).
pub(crate) fn reopen_admission_gates() {
    crate::timer_periodic::reset_periodic_admission();
    crate::reactor::reset_listener_admission();
}

/// Worker count for the next scheduler a test installs; zero defers to the
/// environment. See [`RealSchedulerForTest::install_with_workers`].
#[cfg(test)]
static TEST_WORKER_COUNT: AtomicUsize = AtomicUsize::new(0);

/// Resolve the number of scheduler workers from the environment or host.
fn configured_scheduler_worker_count() -> usize {
    #[cfg(test)]
    {
        let workers = TEST_WORKER_COUNT.load(Ordering::SeqCst);
        if workers != 0 {
            return workers;
        }
    }
    let default_count = thread::available_parallelism().map_or(4, std::num::NonZeroUsize::get);

    match std::env::var("HEW_WORKERS") {
        Ok(val) => match val.parse::<usize>() {
            Ok(n) if n > 0 => n,
            _ => {
                eprintln!("warning: HEW_WORKERS={val} is invalid, using default");
                default_count
            }
        },
        Err(_) => default_count,
    }
    .clamp(1, crate::actor::HEW_MAX_WORKERS)
}

fn initialize_scheduler_seed() {
    match std::env::var("HEW_SEED") {
        Ok(seed_str) => {
            if let Ok(seed) = seed_str.parse::<u64>() {
                hew_deterministic_set_seed(seed);
            } else {
                eprintln!(
                    "hew-runtime: HEW_SEED='{seed_str}' not parseable as u64; using randomized seed"
                );
                hew_deterministic_set_seed(randomized_scheduler_seed());
            }
        }
        Err(_) => hew_deterministic_set_seed(randomized_scheduler_seed()),
    }
}

/// Initialize and start the M:N scheduler.
///
/// Spawns one worker thread per available CPU core (falls back to 4).
/// Calling this more than once is a harmless no-op (returns 0).
///
/// Returns 0 on success. On failure the process exits with code 1 after
/// printing a diagnostic — scheduler init failure is unrecoverable.
#[no_mangle]
pub extern "C" fn hew_sched_init() -> c_int {
    // The single-thread driver runs every participant on the process thread:
    // the runtime is installed with no worker to spawn.
    let worker_count = if crate::driver::active() {
        0
    } else {
        configured_scheduler_worker_count()
    };

    initialize_scheduler_seed();

    // Phase 1: Create all deques and collect stealers BEFORE spawning
    // threads. Workers steal from each other's deques, so every deque
    // must exist before any worker runs.
    let mut deques = Vec::with_capacity(worker_count);
    let mut stealers = Vec::with_capacity(worker_count);

    for _ in 0..worker_count {
        // SAFETY: Pointers pushed into these deques will be valid
        // `*mut HewActor` managed by the actor lifecycle.
        let (deque, stealer) = unsafe { WorkDeque::new() };
        deques.push(deque);
        stealers.push(stealer);
    }

    let parkers: Vec<Parker> = (0..worker_count).map(|_| Parker::new()).collect();
    let spin_limit = spin::configured_spin_limit(
        worker_count,
        thread::available_parallelism().map_or(1, std::num::NonZeroUsize::get),
    );
    let scheduler = Scheduler::new(parkers, stealers, spin_limit);

    // Install via CAS; second calls are harmless no-ops.
    // NOTE: The runtime is visible to concurrent callers from this point,
    // but workers are not yet spawned. A concurrent `hew_sched_init` will
    // return 0 (no-op) even if this thread later fails to spawn workers and
    // tears down. This is acceptable because init is expected to run once
    // from the main thread before any actor work begins.
    if !runtime::install_default(Box::new(RuntimeInner::new(scheduler))) {
        // Another thread beat us — `install_default` already dropped ours.
        return 0;
    }
    crate::exit_status::reset_process_exit_status();
    reopen_admission_gates();

    // Ignore SIGPIPE process-wide, before ANY background thread is spawned or
    // any socket I/O runs. A broken-pipe write on the main thread (where a
    // networked program runs its synchronous top-level `ask` / send) or on any
    // reactor / SWIM / accept / reader thread would otherwise be KILLED by the
    // default SIGPIPE disposition, before the fallible send path could convert
    // the EPIPE into a typed fail-closed error. This is the compiled program's
    // runtime only; the `hew` CLI is a separate process that resets SIGPIPE to
    // SIG_DFL and never calls this. See `signal::ignore_sigpipe`.
    crate::signal::ignore_sigpipe();

    // Rust runs the global panic hook before `catch_unwind`. Typed Hew actor
    // failures are language control flow caught by the dispatch boundary, not
    // host panics; suppress only that exact payload/context pair while chaining
    // the pre-existing hook for every other panic.
    #[cfg(not(target_arch = "wasm32"))]
    crate::actor::install_hew_panic_hook();

    crate::signal::init_crash_handling();

    crate::observe::register_reset_hooks();

    // SIGTERM/SIGINT without a `shutdown_signal()` subscriber start graceful
    // shutdown.
    if let Err(error) = crate::shutdown_signal::install_runtime_handlers() {
        set_last_error(format!("hew_sched_init: {error}"));
        eprintln!("hew: scheduler init failed — {error}");
        let _ = runtime::take_default();
        std::process::exit(1);
    }

    // Phase 2: Spawn worker threads.
    // If ANY worker fails to spawn, treat it as an initialization failure:
    // clean up already-spawned workers and tear down the scheduler.
    let mut handles: Vec<Option<JoinHandle<()>>> = Vec::with_capacity(worker_count);
    let mut spawn_err: Option<std::io::Error> = None;

    // The runtime we just installed owns these workers; thread its pointer into
    // each spawn closure so the worker `enter()`s it (TLS) at loop entry. `rt_default`
    // resolves the pointer this thread published via `install_default` above — a
    // null here would mean a concurrent `take_default` raced cleanup against init,
    // which `hew_sched_init`'s once-from-main-thread contract forbids; bail loudly
    // rather than spawn an unbound worker.
    let Some(rt) = runtime::rt_default().map(|r| WorkerRuntimePtr(std::ptr::from_ref(&*r))) else {
        eprintln!("hew: scheduler init failed — default runtime lost after install");
        std::process::exit(1);
    };

    for (id, deque) in deques.into_iter().enumerate() {
        match thread::Builder::new()
            .name(format!("hew-worker-{id}"))
            .stack_size(WORKER_STACK_BYTES)
            .spawn(move || worker_loop(id, rt, &deque))
        {
            Ok(handle) => handles.push(Some(handle)),
            Err(e) => {
                spawn_err = Some(e);
                break;
            }
        }
    }

    if let Some(e) = spawn_err {
        let spawned = handles.len();
        set_last_error(format!(
            "hew_sched_init: failed to spawn worker {spawned}: {e}"
        ));
        eprintln!(
            "hew: scheduler init failed — could not spawn worker {spawned}/{worker_count}: {e}"
        );
        teardown_after_spawn_failure(handles);
        std::process::exit(1);
    }

    let Some(sched) = get_scheduler() else {
        eprintln!("hew: scheduler init failed — global pointer lost after CAS");
        std::process::exit(1);
    };
    sched.worker_handles.access(|lock| *lock = handles);

    // Register subsystem reset hooks for JIT session lifecycle. Tracing and
    // edges first, so they are cleared before the type names they refer to.
    crate::tracing::register_trace_reset_hook();
    crate::edges::register_reset_hook();
    crate::actor_names::register_reset_hook();

    // Start the profiler if HEW_PPROF is set.
    crate::profiler::maybe_start();
    // Start the OTel exporter if HEW_OTEL_ENDPOINT is set.
    crate::otel::maybe_start();

    0
}

/// Signal, wake, and join scheduler workers, optionally detaching the owning
/// default runtime from its slot for caller-controlled final drop.
///
/// When `handles` is `None`, the worker-handle list is swapped out of the
/// scheduler mutex before joining so no lock is held across the
/// bounded finish polling and completed-thread `join()` calls.
///
/// When `take_scheduler` is true, the default `RuntimeInner` is detached from
/// its slot and returned to the caller, who drops it last (dropping the
/// scheduler — deques, parkers, stealers — as the final teardown step). The
/// scheduler is owned by the runtime, so detaching the runtime is what frees
/// the scheduler.
/// How long worker teardown waits for ALL workers to exit. A worker that does
/// not return is in foreign code or a blocking syscall, which the cancellation
/// grace already bounds: foreign code has one bound, not two.
const WORKER_JOIN_GRACE: Duration = crate::program_end::CANCELLATION_GRACE;

/// Poll interval while waiting for a worker to finish.
const WORKER_JOIN_POLL_INTERVAL: Duration = Duration::from_millis(2);

struct WorkerTeardown {
    runtime: Option<Box<RuntimeInner>>,
    all_joined: bool,
}

fn join_worker_handles(mut handles: Vec<Option<JoinHandle<()>>>) -> (Vec<JoinHandle<()>>, usize) {
    let current_id = thread::current().id();
    let deadline = Instant::now() + WORKER_JOIN_GRACE;
    let mut pending = Vec::new();
    let mut timed_out = 0;
    for handle in &mut handles {
        let Some(h) = handle.take() else { continue };
        if h.thread().id() == current_id {
            pending.push(h);
            continue;
        }
        loop {
            if h.is_finished() {
                crate::util::report_join_panic("scheduler worker thread", h.join());
                break;
            }
            let remaining = deadline.saturating_duration_since(Instant::now());
            if remaining.is_zero() {
                pending.push(h);
                timed_out += 1;
                break;
            }
            thread::sleep(WORKER_JOIN_POLL_INTERVAL.min(remaining));
        }
    }
    (pending, timed_out)
}

fn teardown_workers(
    scheduler: *const Scheduler,
    handles: Option<Vec<Option<JoinHandle<()>>>>,
    take_scheduler: bool,
) -> WorkerTeardown {
    // Take a raw pointer (not `&'static Scheduler`): a reference argument is
    // strongly protected for the whole call, and the `take_scheduler` branch
    // below `Box::from_raw`-frees this same allocation. Freeing strongly-protected
    // memory is Stacked-Borrows UB, so the pre-free shutdown work uses only
    // short-lived references whose protectors end before the free.
    // SAFETY: caller guarantees the pointer is valid for this call; the borrow
    // is dropped before any free below.
    let sched = unsafe { &*scheduler };
    sched.shutdown.store(true, Ordering::Release);
    for parker in &sched.parkers {
        parker.notify_one();
    }
    // Parked teardowns run on this thread to their next wait, where each one
    // that cannot finish without a worker hands its tree back.
    crate::program_end::idle_edge();

    loop {
        match sched.worker_join_state.load(Ordering::Acquire) {
            WORKERS_JOINED => {
                return WorkerTeardown {
                    runtime: take_scheduler.then(runtime::take_default).flatten(),
                    all_joined: true,
                };
            }
            WORKERS_JOINING => {
                return WorkerTeardown {
                    runtime: None,
                    all_joined: false,
                };
            }
            state @ (WORKERS_LIVE | WORKERS_PENDING) => {
                if sched
                    .worker_join_state
                    .compare_exchange(state, WORKERS_JOINING, Ordering::AcqRel, Ordering::Acquire)
                    .is_ok()
                {
                    break;
                }
            }
            state => panic!("invalid scheduler worker join state {state}"),
        }
    }

    let handles = handles.unwrap_or_else(|| sched.worker_handles.access(std::mem::take));
    let (pending, timed_out) = join_worker_handles(handles);
    if !pending.is_empty() {
        let pending_count = pending.len();
        sched
            .worker_handles
            .access(|stored| stored.extend(pending.into_iter().map(Some)));
        sched
            .worker_join_state
            .store(WORKERS_PENDING, Ordering::Release);
        set_last_error(format!(
            "scheduler shutdown: {pending_count} worker thread(s) remain joinable"
        ));
        if timed_out > 0 {
            eprintln!(
                "hew: scheduler shutdown timed out joining {timed_out} worker thread(s) after \
                 {WORKER_JOIN_GRACE:?}; preserving their handles for a later cleanup"
            );
        }
        return WorkerTeardown {
            runtime: None,
            all_joined: false,
        };
    }

    // No worker can consume the global injector now. Retire its allocation
    // references before actor cleanup; otherwise a terminal actor abandoned at
    // shutdown would correctly refuse to free forever.
    release_abandoned_global_queue_refs(sched);
    sched
        .worker_join_state
        .store(WORKERS_JOINED, Ordering::Release);
    std::sync::atomic::fence(Ordering::SeqCst);
    finish_queued_work(sched);

    WorkerTeardown {
        runtime: take_scheduler.then(runtime::take_default).flatten(),
        all_joined: true,
    }
}

fn finalize_scheduler_shutdown(sched: &Scheduler) {
    if sched
        .shutdown_finalized
        .compare_exchange(false, true, Ordering::AcqRel, Ordering::Acquire)
        .is_err()
    {
        return;
    }

    // Write profile files on exit before session_reset clears the dispatch-type
    // registry used to label actors in the profile.
    crate::profiler::maybe_write_on_exit();
    crate::session::session_reset();
}

/// Clean up after a worker spawn failure during initialization.
///
/// Signals shutdown, joins all successfully-spawned workers, then detaches and
/// drops the default runtime (freeing its scheduler). If a worker misses the
/// bounded join deadline, the installed runtime retains its handle until process
/// exit rather than freeing memory that worker may still access.
fn teardown_after_spawn_failure(handles: Vec<Option<JoinHandle<()>>>) {
    crate::shutdown_signal::disarm_runtime_handlers();
    if !crate::shutdown::finish_for_cleanup() {
        eprintln!("hew: shutdown work remains active after scheduler initialization failed");
        std::process::exit(1);
    }
    let Some(sched_ptr) = get_scheduler().map(|sched| std::ptr::from_ref(&*sched)) else {
        eprintln!(
            "hew: scheduler spawn-failure teardown lost the installed runtime; \
             terminating without detaching spawned workers"
        );
        std::process::exit(1);
    };
    drop(teardown_workers(sched_ptr, Some(handles), true).runtime);
}

/// Gracefully shut down the scheduler.
///
/// Sets the shutdown flag, wakes all parked workers, then joins every worker
/// thread subject to a bounded overall deadline (the cancellation grace). A
/// worker that has not exited by the deadline remains scheduler-owned and is
/// retried by later shutdown or cleanup calls. Safe to call if the scheduler was
/// never initialized.
pub extern "C" fn hew_sched_shutdown() {
    let Some(sched) = get_scheduler() else {
        return;
    };

    // Quiesce before joining workers. Two things must finish first, and both
    // need a live worker to do it:
    //
    //   1. Work already queued at the moment shutdown was requested — including
    //      the fire-and-forget handler that CRASHES an actor. Joining over it
    //      makes "did the crash happen at all?" depend on scheduling.
    //   2. The supervisor decision that crash queues. A supervised crash opens a
    //      process exit-status record only its supervisor's dispatch can settle,
    //      so joining with that dispatch queued makes the exit status a race.
    //
    // Together these make the immediate (supervisor-program) shutdown path
    // report the same exit status as the graceful one for the same program.
    // A crash's publication guard is dropped by its own frame and a ruling is
    // a supervisor turn, so both are edges the wait sleeps on.
    quiesce_before_worker_teardown();

    if !sched.shutdown.load(Ordering::Acquire) && !crate::shutdown::stop_remaining_actors() {
        return;
    }

    if teardown_workers(std::ptr::from_ref(&*sched), None, false).all_joined {
        finalize_scheduler_shutdown(&sched);
    }
}

/// Wait until `settled` holds. The one wait loop every termination path
/// runs; what each waits FOR is the only thing that differs. The driver steps
/// until nothing it could run would change the answer; threads sleep on idle
/// edges.
fn quiesce_until(settled: impl Fn() -> bool) {
    if crate::driver::active() {
        while !settled()
            && crate::driver::advance_program(|| !settled()) == crate::driver::Advance::Recheck
        {
        }
        return;
    }
    loop {
        let edge = crate::program_end::EdgeSample::take();
        if settled() {
            return;
        }
        edge.wait(None);
    }
}

/// Wait for queued work to run and for every crash it raised to be published
/// and ruled on.
fn quiesce_before_worker_teardown() {
    quiesce_until(|| drain_is_idle() && !crate::exit_status::has_unsettled_faults());
}

/// Whether the calling thread is the scheduler's only worker, so no other
/// thread can run a turn while it waits.
fn caller_is_the_only_worker() -> bool {
    let bound = CURRENT_WORKER.with(std::cell::Cell::get);
    // SAFETY: a bound worker's scheduler outlives its `worker_loop` frame,
    // which is on this thread's stack.
    !bound.sched.is_null() && unsafe { (*bound.sched).worker_count } == 1
}

/// Wait for the exit-status authority to stop moving.
///
/// The precondition for RESOLVING an exit code, and the one every termination
/// path shares: a crash still publishing its fault, or a record still awaiting
/// its supervisor's ruling, has no answer yet, so a sample taken there reports
/// whichever answer the threads happened to reach first.
///
/// Deliberately NOT the teardown wait above. `exit()` can be called from inside
/// an actor's own dispatch, where the scheduler is by definition not idle. What
/// has to settle before an exit code is read is the STATUS, not the queue. A
/// caller that is the only worker holds the thread a ruling would run on, so
/// it reads the status as it stands: an open record counts as a failure.
pub(crate) fn quiesce_before_exit_status_read() {
    if caller_is_the_only_worker() {
        return;
    }
    flush_current_worker_lifo_slot();
    quiesce_until(|| !crate::exit_status::has_unsettled_faults());
}

/// Spin a synchronous waiter outside the worker pool within its adaptive
/// budget until `ready` holds. Returns `false` when the waiter should block:
/// no scheduler, spinning disabled, a spent budget, or a runtime shutting down.
pub(crate) fn spin_waiter(budget: &mut spin::SpinBudget, ready: impl FnMut() -> bool) -> bool {
    let Some(sched) = get_scheduler() else {
        return false;
    };
    let rounds = budget.rounds(sched.spin_limit);
    if rounds == 0 || sched.shutdown.load(Ordering::Acquire) {
        return false;
    }
    match spin::spin_until(rounds, ready, || sched.shutdown.load(Ordering::Acquire)) {
        spin::SpinOutcome::Ready { spent } => {
            budget.hit(spent, sched.spin_limit);
            true
        }
        spin::SpinOutcome::Exhausted => {
            budget.miss();
            false
        }
        spin::SpinOutcome::Stopped => false,
    }
}

/// Whether a newly queued actor can make progress before runtime cleanup.
/// Worker-less test runtimes and a scheduler already shutting down need their
/// existing synchronous terminal path during supervisor reclamation.
pub(crate) fn actor_progress_available() -> bool {
    crate::driver::active()
        || get_scheduler().is_some_and(|sched| {
            !sched.stealers.is_empty() && !sched.shutdown.load(Ordering::Acquire)
        })
}

/// Clean up all remaining runtime resources after shutdown.
///
/// Normally called after [`hew_sched_shutdown`]. It first retries any worker
/// handles that missed shutdown's bounded join deadline and returns without
/// touching runtime-owned resources unless every worker is joined. Once
/// quiescent, it frees actors not explicitly freed by user code, clears the name
/// registry, and drops the scheduler itself.
///
/// In compiled native Hew programs this is called automatically from the shared
/// `main` return tail after graceful drain or immediate supervisor-safe worker
/// shutdown. It is a no-op if the scheduler was never initialized.
///
/// C ABI contract: cleanup waits for C ABI calls in flight on other threads to
/// return. A supervisor pin or lease never outlives the call that took it, so
/// the thread that runs cleanup holds none, and each release is the edge the
/// wait sleeps on; there is no deadline.
pub extern "C" fn hew_runtime_cleanup() {
    crate::shutdown_signal::disarm_runtime_handlers();
    if !crate::shutdown::finish_for_cleanup() {
        set_last_error("runtime cleanup: shutdown work remains active");
        return;
    }
    let mut need_shutdown = false;
    {
        let Some(sched) = get_scheduler() else {
            return;
        };
        if !sched.shutdown.load(Ordering::Acquire) {
            need_shutdown = true;
        }
    }
    if need_shutdown {
        hew_sched_shutdown();
    }
    let sched_ptr = {
        let Some(sched) = get_scheduler() else {
            return;
        };
        if !sched.shutdown.load(Ordering::Acquire) {
            return;
        }
        std::ptr::from_ref(&*sched)
    };
    if !teardown_workers(sched_ptr, None, false).all_joined {
        set_last_error("runtime cleanup: scheduler workers remain joinable");
        return;
    }
    if let Some(sched) = get_scheduler() {
        finalize_scheduler_shutdown(&sched);
    }

    // Release any activation still parked at a suspend point FIRST, while the
    // machinery its continuation frame unwinds through is still alive. A frame
    // parked on `sleep` cancels its await registration through the global
    // periodic timer wheel, which `hew_periodic_shutdown` below frees; doing
    // this after that call dereferences freed memory. Workers are joined before
    // this function runs (see the doc comment above), so nothing can resume an
    // activation while the frames are destroyed. Without this, a parked actor
    // stays non-quiescent and `cleanup_all_actors` leaks it fail-closed.
    crate::actor::retire_parked_activations();

    // Stop the active-mode I/O reactor BEFORE any actors are freed. The reactor
    // thread delivers socket data into actor mailboxes; joining it here ensures
    // no in-flight readiness event can target an actor that cleanup_all_actors
    // is about to free (cleanup-all-exits / reactor shutdown ordering).
    crate::reactor::reactor_shutdown();

    if let Some(rt) = crate::runtime::rt_default() {
        rt.monitors.drain_remote_observations_for_shutdown();
    }

    // Close the shared publication gate before supervisor reclamation, then
    // close destructor-owner admission, retire every direct supervisor route,
    // and wait for already-pinned handle operations. A pin is a scoped guard
    // inside one C ABI call, so this thread holds none and each release is an
    // edge: cleanup waits for C ABI calls in flight on other threads to
    // return. Existing destructor owners then drain before cleanup can touch
    // roots, actors, or runtime storage.
    crate::lifetime::local_handles::begin_current_shutdown();
    crate::lifetime::local_handles::close_current_supervisor_teardown_admission();
    crate::lifetime::local_handles::close_current_supervisors_for_cleanup();
    crate::lifetime::local_handles::wait_for_current_supervisor_teardowns();

    // Free any registered top-level supervisors — this drops their child
    // specs (names + init_state) via the InternalChildSpec Drop impl.
    // Workers are already joined so we cannot send stop messages; we just
    // drop the struct.
    // SAFETY: All workers have been joined by hew_sched_shutdown.
    if !unsafe { crate::shutdown::free_registered_supervisors() } {
        // A supervisor without an access control stays registered; its tree
        // points into this runtime, so do not sweep actors under it.
        return;
    }

    // Stop the periodic ticker thread and free the process wheel, now that
    // supervisor reclamation has cancelled the restart timers and stop bounds
    // armed on it, and before any actor a timer names is freed.
    // SAFETY: shutdown_ticker joins the thread, so no concurrent ticks after this.
    unsafe { crate::timer_periodic::hew_periodic_shutdown() };

    // Stop and drain the runtime's blocking pool (joining all non-detached pool
    // threads) before freeing actors and detaching `RuntimeInner`, so any
    // non-detached job finishing `OwnedWaker::wake` sees live actors and
    // scheduler state. Detached abandonable threads still guard their brief
    // scheduler/runtime borrows via `DefaultRuntimeGuard`.
    if let Some(rt) = crate::runtime::rt_default() {
        crate::blocking_pool::stop_for_runtime(&rt);
    }

    // SAFETY: All workers have been joined by hew_sched_shutdown.
    unsafe { actor::cleanup_all_actors() };

    crate::lifetime::local_handles::assert_current_supervisors_empty();

    crate::registry::hew_registry_clear();

    // Cleanup itself can print, including from a live session's last close.
    // An embedding host may exit immediately after releasing the runtime.
    // Once all producers have stopped, wait for the independent output thread.
    crate::output::flush();

    // FINAL step: detach the runtime from its slot and drop it. Workers are
    // already joined (above) and the runtime-owned sweep is complete, so nothing
    // can still reference it. Dropping it frees the scheduler (deques, parkers,
    // stealers, global queue) and the now-empty live-actor registry.
    drop(runtime::take_default());

    // Every actor this runtime intended to reclaim has now been reclaimed, so
    // this is the one point where the actor-box balance is a statement about
    // the whole program. Disarmed by default; `HEW_ACTOR_LEAK_CHECK=1` turns an
    // imbalance into a diagnostic and a distinct exit status, which is what
    // makes a leaked actor visible to a caller that can only see exit status.
    crate::actor_balance::verdict_after_runtime_cleanup();
    crate::reactor::io_leak_verdict_after_runtime_cleanup();
}

/// Run the canonical runtime cleanup chain from a compiled native `main` return.
///
/// Graceful shutdown deliberately leaves workers live when its bounded drain
/// does not converge; process return is then the only safe teardown because
/// joining or freeing runtime-owned memory could hang or race an active handler.
/// Supervisor programs take an immediate scheduler-shutdown path instead, so
/// their workers are joined and this entry proceeds into [`hew_runtime_cleanup`].
///
/// This guard keeps the codegen cleanup tail shared across both shells without
/// weakening the existing timed-out shutdown policy.
pub extern "C" fn hew_runtime_cleanup_after_main() {
    let is_shut = get_scheduler().is_some_and(|sched| sched.shutdown.load(Ordering::Acquire));
    if !is_shut {
        return;
    }
    hew_runtime_cleanup();
}

// ── Internal API ────────────────────────────────────────────────────────

#[cfg(test)]
use crate::activation::{
    activate_actor, enqueue_resume_pinned, park_suspended_activation, release_parked_ask_channel,
    run_activation_hook, run_scheduler_queue_handoff_hook, ActivationOwnership,
    ACTIVATE_CLAIM_BUSY_HOOK, ACTIVATE_POST_CAS_HOOK, ACTIVATE_PRE_CLAIM_HOOK,
    ACTIVATE_PRE_REENQUEUE_HOOK, ACTIVATION_PRE_TERMINAL_LOCK_HOOK, ENQUEUE_RESUME_CAS_FAIL_HOOK,
};
#[cfg(test)]
pub(crate) use crate::activation::{activate_actor_for_test, release_scheduler_queue_ref_for_test};
#[cfg(test)]
use crate::mailbox::{self, hew_mailbox_has_messages, hew_msg_node_free, HewMailbox};

#[cfg(test)]
pub(crate) use crate::activation::release_scheduler_queue_ref;
#[cfg(all(feature = "profiler", not(target_arch = "wasm32")))]
pub(crate) use crate::activation::ACTIVATIONS_COMPLETED as TASKS_COMPLETED;
#[cfg(any(test, all(feature = "profiler", not(target_arch = "wasm32"))))]
pub(crate) use crate::activation::ACTIVE_ACTIVATIONS as ACTIVE_WORKERS;
pub(crate) use crate::activation::{
    abandon_queued_turn, activate_queued_actor, SchedulerQueueEntry,
};
/// Submit an actor to the global queue and wake a worker.
///
/// # Panics
///
/// Panics if the scheduler has not been initialized.
/// Activation counters, reported here as the scheduler's worker and task
/// metrics. Activation owns them because it is what increments them.
pub(crate) use crate::mailbox::{MESSAGES_RECEIVED, MESSAGES_SENT};

/// Push an owned queue entry onto the work-stealing queue and wake a worker.
pub(crate) fn publish_queue_entry(entry: SchedulerQueueEntry) {
    let Some(sched) = get_scheduler() else {
        return;
    };
    sched_enqueue_owned_inner(&sched, entry);
}

/// Push a running actor's own requeue onto the global FIFO and wake a worker.
///
/// The LIFO slot belongs to the peer the actor woke during its turn. Taking it
/// would evict that peer and run the requeuing actor again at once. The global
/// tail puts a yielding actor behind every runnable actor, including the
/// off-worker wakes that this worker's deque never sees.
pub(crate) fn publish_requeue_entry(mut entry: SchedulerQueueEntry) {
    let Some(sched) = get_scheduler() else {
        return;
    };
    let actor = entry.actor;
    #[cfg(test)]
    run_scheduler_queue_handoff_hook(&SCHED_ENQUEUE_PRE_PUBLISH_HOOK, actor);
    TASKS_SPAWNED.fetch_add(1, Ordering::Relaxed);
    // SAFETY: the queue entry holds a reference to the actor it schedules.
    crate::program_end::count_foreground_move(unsafe { &*actor });
    sched.global_queue.push(actor.cast::<()>());
    entry.disarm();
    wake_one_worker(&sched);
}

#[cfg(test)]
pub(crate) fn sched_enqueue(actor: *mut HewActor) {
    if actor.is_null() {
        return;
    }
    let Some(sched) = get_scheduler() else {
        return;
    };
    // SAFETY: test callers hold a live actor while transferring that lifetime
    // to the scheduler queue entry.
    let entry = unsafe { SchedulerQueueEntry::retain(actor) };
    sched_enqueue_owned_inner(&sched, entry);
}

/// Publish ready work on the same worker pool as actor activations.
pub(crate) fn enqueue_work(task: std::sync::Arc<dyn crate::wake::scheduled::ReadyWork>) {
    let Some(sched) = get_scheduler() else {
        return;
    };
    sched.pending_tasks.fetch_add(1, Ordering::SeqCst);
    sched.task_queue.push(task);
    sched_try_wake();
    // Pairs with the fence after the workers are joined: that thread sees this
    // task, or this one sees that no worker is left to take it.
    std::sync::atomic::fence(Ordering::SeqCst);
    if sched.worker_join_state.load(Ordering::Relaxed) == WORKERS_JOINED {
        finish_queued_work(&sched);
    }
}

/// Poll what the workers left queued and the program's end still waits for.
/// The rest is dropped with the scheduler. No worker is left.
fn finish_queued_work(sched: &Scheduler) {
    let mut dropped_later = Vec::new();
    while let Some(task) = pop_task(sched) {
        if task.outlives_workers() {
            task.poll();
        } else {
            dropped_later.push(task);
        }
    }
    for task in dropped_later {
        sched.pending_tasks.fetch_add(1, Ordering::SeqCst);
        sched.task_queue.push(task);
    }
}

/// Maximum consecutive LIFO-slot activations before the oldest entry of the
/// worker's deque, or of the global queue when the deque is empty, gets a turn
/// (mirrors Go's `runnext` / Tokio's `lifo_slot`).
const MAX_LIFO_POLLS: u32 = 31;

/// Worker iterations between forced polls of the task and global queues.
/// The LIFO slot and the local deque are served first, so without this tick
/// an off-worker wake (reactor, timer, blocking pool, main thread) waits for
/// all local work to drain. Prime, as in Go's `schedtick % 61`, so the poll
/// does not phase-lock with a periodic workload.
const GLOBAL_QUEUE_INTERVAL: u32 = 61;

/// Maximum untrimmed shallow parked turns kept per worker on its waiting ring
/// or ready list before additional parked stacks release their unused pages.
/// Each untrimmed turn stays within 16 KiB of its stack top (32 × 16 KiB =
/// 512 KiB per worker for Hew code; runtime and C frames do not check the
/// stack-limit slot, though a turn parked with `sp` below the shallow limit
/// trims at once).
const MAX_UNTRIMMED_PARKED_TURNS: usize = 16;

/// How long a worker's claim stands still before its peers treat it as stalled
/// and take its run queue. It bounds the delay a blocking turn adds to the
/// actors it woke; the parked watcher runs only while a slot is occupied or a
/// peer is inside a claim.
const STALL_INTERVAL: Duration = Duration::from_millis(1);

/// [`Scheduler::watcher`] states.
const WATCH_NONE: u8 = 0;
/// A slot store found no watcher and woke a parked worker to become one.
const WATCH_REQUESTED: u8 = 1;
/// A parked worker holds the role and parks with a timeout.
const WATCH_HELD: u8 = 2;

/// The worker this thread runs as, bound for its `worker_loop` frame.
#[derive(Clone, Copy)]
struct WorkerBinding {
    sched: *const Scheduler,
    local: *const WorkDeque,
    id: usize,
}

impl WorkerBinding {
    const UNBOUND: Self = Self {
        sched: std::ptr::null(),
        local: std::ptr::null(),
        id: 0,
    };
}

std::thread_local! {
    static CURRENT_WORKER: std::cell::Cell<WorkerBinding> =
        const { std::cell::Cell::new(WorkerBinding::UNBOUND) };
}

/// Publish the actor in this worker's LIFO slot to its stealable deque and
/// wake a peer. Called before a worker blocks in a wait the runtime knows
/// about, so the woken actor runs at once rather than after a watch interval.
pub(crate) fn flush_current_worker_lifo_slot() {
    let bound = CURRENT_WORKER.with(std::cell::Cell::get);
    if bound.local.is_null() {
        return;
    }
    // SAFETY: `CurrentWorkerDequeGuard` keeps the scheduler and deque bound
    // for the lifetime of this worker thread's `worker_loop` stack frame.
    let (sched, local) = unsafe { (&*bound.sched, &*bound.local) };
    let actor = sched.workers[bound.id]
        .lifo
        .swap(std::ptr::null_mut(), Ordering::Acquire);
    if actor.is_null() {
        return;
    }
    local.push(actor.cast::<()>());
    wake_one_worker(sched);
}

struct CurrentWorkerDequeGuard {
    prev: WorkerBinding,
}

impl CurrentWorkerDequeGuard {
    fn enter(sched: &Scheduler, id: usize, local: &WorkDeque) -> Self {
        let prev = CURRENT_WORKER.with(|slot| {
            slot.replace(WorkerBinding {
                sched: std::ptr::from_ref(sched),
                local: std::ptr::from_ref(local),
                id,
            })
        });
        Self { prev }
    }
}

impl Drop for CurrentWorkerDequeGuard {
    fn drop(&mut self) {
        CURRENT_WORKER.with(|slot| slot.set(self.prev));
    }
}

fn sched_enqueue_owned_inner(sched: &Scheduler, mut entry: SchedulerQueueEntry) {
    let actor = entry.actor;
    #[cfg(test)]
    run_scheduler_queue_handoff_hook(&SCHED_ENQUEUE_PRE_PUBLISH_HOOK, actor);
    TASKS_SPAWNED.fetch_add(1, Ordering::Relaxed);
    // SAFETY: the queue entry holds a reference to the actor it schedules.
    crate::program_end::count_foreground_move(unsafe { &*actor });
    let bound = CURRENT_WORKER.with(std::cell::Cell::get);
    if !std::ptr::eq(bound.sched, sched) || bound.local.is_null() {
        sched.global_queue.push(actor.cast::<()>());
        entry.disarm();
        wake_one_worker(sched);
        return;
    }
    let prev = sched.workers[bound.id].lifo.swap(actor, Ordering::SeqCst);
    entry.disarm();
    if prev.is_null() {
        // The first actor this turn wakes runs next here, with no wake: a 1:1
        // handoff stays on this core. A watcher covers a turn that blocks.
        request_slot_watch(sched);
    } else {
        // A second wake means two actors are runnable: the earlier one moves
        // to the stealable deque and a peer is woken for it.
        // SAFETY: `CurrentWorkerDequeGuard` keeps `local` bound for the
        // lifetime of this worker thread's `worker_loop` stack frame.
        unsafe { (&*bound.local).push(prev.cast::<()>()) };
        wake_one_worker(sched);
    }
}

/// Ask for a slot watcher when no worker holds or awaits the role, waking a
/// parked worker to take it. The slot store before this is `SeqCst`, and so is
/// a watcher's release before it reads the slots again: one sees the other.
fn request_slot_watch(sched: &Scheduler) {
    if sched.worker_count > 1
        && sched.watcher.load(Ordering::SeqCst) == WATCH_NONE
        && sched
            .watcher
            .compare_exchange(
                WATCH_NONE,
                WATCH_REQUESTED,
                Ordering::SeqCst,
                Ordering::Relaxed,
            )
            .is_ok()
    {
        wake_one_worker(sched);
    }
}

/// Exact counterfactual for the pre-publish queue-reference regression.
#[cfg(test)]
pub(crate) unsafe fn sched_enqueue_omitting_queue_ref_for_test(actor: *mut HewActor) {
    let sched = get_scheduler().expect("scheduler not initialized");
    if actor.is_null() {
        return;
    }
    run_scheduler_queue_handoff_hook(&SCHED_ENQUEUE_PRE_PUBLISH_HOOK, actor);
    TASKS_SPAWNED.fetch_add(1, Ordering::Relaxed);
    sched.global_queue.push(actor.cast::<()>());
    sched_try_wake();
}

/// Release the scheduler references a thread other than a worker published
/// after the workers joined, such as a retired actor's final hand-off.
///
/// Called by actor cleanup once every such thread has stopped.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn release_late_global_queue_refs() {
    if let Some(sched) = get_scheduler() {
        release_abandoned_global_queue_refs(&sched);
    }
}

/// Give up every turn still queued in the global injector.
///
/// Called only after worker joins. Batch-steal may move extra entries into the
/// temporary local deque, so both the returned entry and the whole batch are
/// consumed on every iteration.
fn release_abandoned_global_queue_refs(sched: &Scheduler) {
    // SAFETY: this temporary deque stores only scheduler-owned actor pointers.
    let (local, _stealer) = unsafe { WorkDeque::new() };
    while let Some(ptr) = sched.global_queue.steal_batch_and_pop(&local) {
        // SAFETY: removing the entry transfers its one queue reference here.
        unsafe { abandon_queued_turn(ptr.cast::<HewActor>()) };
        while let Some(extra) = local.pop() {
            // SAFETY: as above, for an entry moved into the temporary deque.
            unsafe { abandon_queued_turn(extra.cast::<HewActor>()) };
        }
    }
}

/// Wake one parked worker.
///
/// Uses a round-robin counter to distribute wake-ups across workers,
/// avoiding always waking the same worker.
pub fn sched_try_wake() {
    if let Some(sched) = get_scheduler() {
        wake_one_worker(&sched);
    }
}

/// Wake one worker when every worker sleeps, so that it parks again as the
/// last one and looks at the program anew.
pub(crate) fn wake_a_parked_worker() {
    if let Some(sched) = get_scheduler() {
        if sched.worker_count != 0 && all_asleep(&sched) {
            let _ = notify_parked_worker_inner(&sched, 0);
        }
    }
}

fn wake_one_worker(sched: &Scheduler) {
    std::thread_local! {
        static WAKE_COUNTER: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    }
    if sched.worker_count == 0 {
        return;
    }
    // The caller just published work. A spinner that takes it while more
    // remains wakes a peer itself (`wake_peer_if_work_remains`).
    if !wake_handshake::needs_wake(&sched.spinning_workers, &sched.parked_workers) {
        return;
    }
    let start = WAKE_COUNTER.with(|counter| {
        let next = counter.get().wrapping_add(1);
        counter.set(next);
        next % sched.worker_count
    });
    if notify_parked_worker_inner(sched, start).is_some() {
        crate::observe::record_scheduler_unpark();
    }
}

/// Notify exactly one published parker, scanning from `start`.
///
/// Returns the selected worker id for deterministic scheduler tests.
#[cfg(test)]
fn notify_parked_worker(sched: &Scheduler, start: usize) -> Option<usize> {
    if !wake_handshake::needs_wake(&sched.spinning_workers, &sched.parked_workers) {
        return None;
    }
    notify_parked_worker_inner(sched, start)
}

fn notify_parked_worker_inner(sched: &Scheduler, start: usize) -> Option<usize> {
    // O(1) parked-worker selection via `parked_mask` when `worker_count <= 64`,
    // preserving round-robin order from `start` without touching busy workers'
    // parker cache lines.
    if sched.worker_count <= 64 {
        let mut mask = sched.parked_mask.load(Ordering::Acquire);
        while mask != 0 {
            #[expect(
                clippy::cast_possible_truncation,
                reason = "start < worker_count <= 64 fits in u32"
            )]
            let rotated = mask.rotate_right(start as u32);
            let offset = rotated.trailing_zeros() as usize;
            let idx = (start + offset) % 64;
            if idx < sched.worker_count && sched.parkers[idx].notify_one_if_parked() {
                sched
                    .parked_mask
                    .fetch_and(!(1u64 << idx), Ordering::Release);
                return Some(idx);
            }
            mask &= !(1u64 << idx);
        }
    }

    // The mask is a hint. The clear above runs after the parker's mutex is
    // released, so it can land on a worker that already ran and parked again,
    // and a worker woken through its inbox keeps its bit until it runs. A
    // mask that names nobody parked therefore proves nothing: ask each parker.
    // This is also the path for more than 64 workers.
    for offset in 0..sched.worker_count {
        let idx = (start + offset) % sched.worker_count;
        if sched.parkers[idx].notify_one_if_parked() {
            if idx < 64 {
                sched
                    .parked_mask
                    .fetch_and(!(1u64 << idx), Ordering::Release);
            }
            return Some(idx);
        }
    }

    // Every waiter counted by the initial hint returned or timed out during the
    // scan. Those workers are already re-probing queues, so no notification is
    // required.
    None
}

// ── Worker loop ─────────────────────────────────────────────────────────

/// `Send` carrier for the owning-runtime pointer threaded into a worker's
/// spawn closure.
///
/// A bare `*const RuntimeInner` is `!Send`, so it cannot cross the
/// `thread::spawn` boundary on its own. The pointer references the
/// `RuntimeInner` this worker is bound to (the one `hew_sched_init` just
/// installed); it is valid until `teardown_workers` joins this worker, which
/// `hew_runtime_cleanup` guarantees happens *before* `take_default` frees the
/// runtime — the same valid-until-join contract that already governs the
/// scheduler borrow (`get_scheduler()` below). No Arc or refcount is taken;
/// ownership of the runtime stays with the default slot.
#[derive(Clone, Copy)]
struct WorkerRuntimePtr(*const RuntimeInner);

// SAFETY: the pointer is only dereferenced on the worker thread (via `enter()`
// at worker entry) and the `RuntimeInner` it names outlives the worker by the
// join-before-free contract documented above. Crossing the spawn boundary is
// the sole reason for this wrapper.
unsafe impl Send for WorkerRuntimePtr {}

/// Releases actor lifetime references left in a worker's LIFO slot and owner
/// deque when the loop exits for shutdown or unwinding.
struct LocalQueueRefDrain<'a> {
    slot: &'a std::sync::atomic::AtomicPtr<HewActor>,
    local: &'a WorkDeque,
}

impl Drop for LocalQueueRefDrain<'_> {
    fn drop(&mut self) {
        let lifo = self.slot.swap(std::ptr::null_mut(), Ordering::Acquire);
        if !lifo.is_null() {
            // SAFETY: taking from the LIFO slot transfers the entry's queue reference.
            unsafe { abandon_queued_turn(lifo) };
        }
        while let Some(ptr) = self.local.pop() {
            // SAFETY: popping transfers the entry's queue reference.
            unsafe { abandon_queued_turn(ptr.cast::<HewActor>()) };
        }
    }
}

/// Workers run actor handlers, so their stacks hold the 10,000-call depth
/// floor at O0 like the main thread's (HEW-SPEC-2026 §2.2). The size reserves
/// address space; pages are committed only as they are used.
const WORKER_STACK_BYTES: usize = crate::stack_limit::HEW_STACK_BYTES;

/// Main loop executed by each worker thread.
///
/// `rt` is the [`RuntimeInner`] that owns this worker. The worker `enter()`s it
/// for the loop's entire lifetime so every in-dispatch `rt_current()` read
/// (the live-actor registry, name registry, shutdown phase, timers, node slot)
/// resolves through the per-thread [`crate::runtime::CURRENT_RUNTIME`] slot
/// rather than the default-slot fallback. In single-runtime the entered runtime
/// equals the default, so behaviour is preserved; the value is the TLS path
/// being live and tsan-clean.
fn worker_loop(id: usize, rt: WorkerRuntimePtr, local: &WorkDeque) {
    // Bind this thread to its owning runtime for the loop's lifetime. The guard
    // restores the previous (null) CURRENT_RUNTIME on every exit edge — normal
    // return or panic unwinding out of the loop — preserving
    // lifecycle-symmetry. The pointer is valid until this worker is joined (see
    // WorkerRuntimePtr); `enter()` takes no ownership.
    //
    // SAFETY: `rt.0` is the non-null `RuntimeInner` this worker was spawned
    // against, valid until join by the WorkerRuntimePtr contract — so it
    // outlives this guard (held for the loop body) and every `rt_current()`
    // deref taken through it, satisfying `enter`'s lifetime obligation.
    let _rt_guard = unsafe { runtime::enter(&*rt.0) };
    let sched_ref = get_scheduler().expect("worker runtime has a scheduler");
    let sched: &Scheduler = &sched_ref;
    // Workers stop promptly when shutdown is published. Any pointers still in
    // their owner deque retain actor allocations, so release those references
    // when this loop exits (including unwinding).
    let _local_queue_ref_drain = LocalQueueRefDrain {
        slot: &sched.workers[id].lifo,
        local,
    };
    let _worker_deque_guard = CurrentWorkerDequeGuard::enter(sched, id, local);
    // A late-starting worker must not join a replacement default runtime. The
    // per-iteration test check detects replacement and exits before taking
    // work from, or parking on, a transient test scheduler.
    // See NoWorkerSchedulerForTest::Drop for the matching spin-until-zero drain.
    #[cfg(test)]
    let rt_raw: *mut RuntimeInner = rt.0.cast_mut();
    let mut rng = Xorshift64::new(crate::deterministic::effective_worker_seed(id as u64));
    crate::observe::set_current_worker_shard(id);

    // Install per-worker signal stack, recovery context, and block async signals.
    #[expect(
        clippy::cast_possible_truncation,
        reason = "worker count is bounded by HEW_MAX_WORKERS (256), well within u32 range"
    )]
    crate::signal::init_worker_recovery(id as u32);

    let mut pick = PickState::new(sched);
    let mut spin_budget = spin::SpinBudget::new(sched.spin_limit);
    // Set when this worker ran out of work; cleared by the next item it takes.
    let mut leaving_idle = false;
    // Iterations a spin took to see work; the search that follows scores the
    // spin, since a peer may take the work first.
    let mut spun: Option<u32> = None;
    // Turns that parked at a poll, oldest first. They resume only here: their
    // frames hold this thread's state. A worker alternates between them and
    // newly taken work, so neither can starve the other.
    let mut parked = ParkedTurns::new(sched, id);
    loop {
        // Test-only drain handshake; compiled out of production.
        #[cfg(test)]
        let _drain = {
            // Fast path: if the default-runtime pointer no longer matches the
            // one this worker bound to (NoWorkerSchedulerForTest::install/Drop
            // swapped it), exit before touching any scheduler field.
            if runtime::default_runtime_ptr(Ordering::Relaxed) != rt_raw {
                break;
            }
            // If we are bound to the installed transient runtime, register in
            // the process-static drain counter so the guard's Drop defers the
            // free until we leave the loop body. The statics are never freed, so
            // this registration is memory-safe even though `sched` may belong to
            // the transient about to be torn down.
            if SCHED_TEST_DRAIN_PTR.load(Ordering::SeqCst) == rt_raw {
                SCHED_TEST_DRAIN_COUNT.fetch_add(1, Ordering::SeqCst);
                // Re-read the runtime pointer *after* the increment. This SeqCst
                // load pairs with the SeqCst swap + counter load in Drop: if Drop
                // already swapped the transient out, back out (decrement) and
                // exit before dereferencing `sched`. The total-order guarantee
                // makes it impossible for both this load to miss the swap and
                // Drop's spin to miss our increment, so a worker still inside
                // the body is always reflected in the counter Drop waits on.
                if runtime::default_runtime_ptr(Ordering::SeqCst) != rt_raw {
                    SCHED_TEST_DRAIN_COUNT.fetch_sub(1, Ordering::SeqCst);
                    break;
                }
                Some(SchedDrainGuard)
            } else {
                None
            }
        };
        // The shutdown read sits AFTER the test-only drain guard above so that
        // every scheduler-field access, this one included, is inside the
        // guarded region; a read between iterations would let
        // NoWorkerSchedulerForTest::Drop free the transient underneath it.
        if sched.shutdown.load(Ordering::Acquire) {
            #[cfg(test)]
            if let Some((entered, release)) = WORKER_SHUTDOWN_GATE.access(|gate| {
                gate.as_ref()
                    .filter(|gate| gate.worker_id == id)
                    .map(|gate| {
                        (
                            std::sync::Arc::clone(&gate.entered),
                            std::sync::Arc::clone(&gate.release),
                        )
                    })
            }) {
                entered.wait();
                release.wait();
            }
            break;
        }
        // No Hew frame is live between jobs, so a stack-overflow unwind from
        // the previous job has finished and the soft limit applies again.
        crate::stack_limit::rearm();
        // A turn woken through this worker's inbox is work just as a
        // queued task is. Account for either before it can block again.
        let mut taking_work = |watch: &mut StallWatch| {
            release_slot_watch(sched, id, watch);
            if let Some(spent) = spun.take() {
                spin_budget.hit(spent, sched.spin_limit);
            }
            // A notifier may have skipped a peer wake while we spun.
            if std::mem::take(&mut leaving_idle) {
                wake_peer_if_work_remains(sched);
            }
        };
        parked.take_woken();
        if std::mem::take(&mut parked.resume_next)
            && parked.resume_one(|| taking_work(&mut pick.watch))
        {
            continue;
        }
        // Claim the pop-to-activation handoff BEFORE looking for work, so no
        // observer can see an actor that has left a queue but has not yet
        // entered an activation. Dropped on every exit from this block,
        // including the `continue`s.
        {
            let _handoff = ActivationClaim::new(&sched.workers[id].epoch);
            if let Some(work) = next_work(sched, id, local, &mut rng, &mut pick) {
                taking_work(&mut pick.watch);
                // Hew code runs on a pooled stack, the substrate a turn
                // needs to park without returning through its callers.
                parked.settle(crate::fiber::run_turn(move |base| match work {
                    Work::Task(task) => task.poll_at_base(base),
                    Work::Actor(actor) => activate_queued_actor(actor, Some(base)),
                }));
                parked.resume_next = !parked.turns.is_empty();
                continue;
            }
        }
        // With nothing new to take, a parked turn runs before the worker idles.
        if parked.resume_one(|| taking_work(&mut pick.watch)) {
            continue;
        }

        // 4. Spin briefly for work that typically arrives within a futex
        // round trip, then park on the per-worker condvar until notified.
        // Queue state is probed once more under the same mutex wake notifiers
        // acquire, closing the final-probe -> wait-registration lost-wakeup
        // window. Observe shutdown through the single worker exit above,
        // including its teardown rendezvous, even when it arrived during
        // spinning or parking.
        if spun.take().is_some() {
            spin_budget.miss();
        }
        leaving_idle = sched.spin_limit != 0;
        let spin_inbox = (!parked.waiting.is_empty()).then_some(&*parked.inbox);
        match spin_for_work(sched, local, spin_inbox, &mut spin_budget) {
            spin::SpinOutcome::Ready { spent } => spun = Some(spent),
            spin::SpinOutcome::Stopped => {}
            spin::SpinOutcome::Exhausted => {
                parked.park_idle(sched, id, local, &mut pick.watch);
            }
        }
    }
}

/// The turns a worker has parked, and whether the next one resumes before
/// the worker takes new work. A turn parked at a poll is ready to resume at
/// once; one parked on a wait is ready once its wait is woken.
struct ParkedTurns {
    turns: std::collections::VecDeque<crate::fiber::ParkedTurn<'static>>,
    #[cfg_attr(
        not(hew_stack_switch),
        allow(
            clippy::zero_sized_map_values,
            reason = "no turn parks without a stack switch, so the map stays empty"
        )
    )]
    waiting: std::collections::HashMap<u64, crate::fiber::ParkedTurn<'static>>,
    /// FIFO of live waiting tickets whose unused stack pages have not yet been
    /// trimmed (at most [`MAX_UNTRIMMED_PARKED_TURNS`] entries).
    untrimmed: std::collections::VecDeque<u64>,
    inbox: std::sync::Arc<crate::turn_poll::WorkerInbox>,
    woken_buf: Vec<u64>,
    resume_next: bool,
}

impl ParkedTurns {
    /// The parked turns of worker `id`, whose inbox opens for wakes.
    #[cfg_attr(
        not(hew_stack_switch),
        allow(
            clippy::zero_sized_map_values,
            reason = "no turn parks without a stack switch, so the map stays empty"
        )
    )]
    fn new(sched: &Scheduler, id: usize) -> Self {
        let inbox = std::sync::Arc::clone(&sched.workers[id].inbox);
        let parker = std::ptr::from_ref(&sched.parkers[id]) as usize;
        inbox.open(std::sync::Arc::new(move || {
            // SAFETY: the inbox notifies only while open, before the scheduler drops.
            // `turn_wake_handshake` orders `pending` before `parked`, so no wake is lost.
            let _ = unsafe { &*(parker as *const Parker) }.notify_one_if_parked();
        }));
        Self {
            turns: std::collections::VecDeque::new(),
            waiting: std::collections::HashMap::new(),
            untrimmed: std::collections::VecDeque::new(),
            inbox,
            woken_buf: Vec::new(),
            resume_next: false,
        }
    }

    /// Trim every remaining untrimmed waiting turn before the worker parks.
    fn trim_all_untrimmed(&mut self) {
        while let Some(ticket) = self.untrimmed.pop_front() {
            if let Some(turn) = self.waiting.get(&ticket) {
                turn.trim_stack();
            }
        }
    }

    /// Release any remaining deferred stacks and park the idle worker.
    fn park_idle(
        &mut self,
        sched: &Scheduler,
        id: usize,
        local: &WorkDeque,
        watch: &mut StallWatch,
    ) {
        self.trim_all_untrimmed();
        let _ = park_worker(sched, id, local, true, watch);
    }

    /// Keep a turn that parked; the thread forgets the poll state of one that
    /// finished. A turn that waits is armed to come back through the inbox.
    fn settle(&mut self, turn: crate::fiber::Turn<'static>) {
        crate::turn_poll::settle();
        let crate::fiber::Turn::Parked(turn) = turn else {
            return;
        };
        let deep = turn.exceeded_shallow_limit();
        if deep {
            turn.trim_stack();
        }
        if let Some(signal) = crate::turn_poll::take_wait_park() {
            let ticket = crate::turn_poll::next_ticket();
            let inbox = std::sync::Arc::clone(&self.inbox);
            if signal.arm(crate::turn_poll::Deliver::Worker { inbox, ticket }) {
                self.waiting.insert(ticket, turn);
                if !deep {
                    if self.untrimmed.len() >= MAX_UNTRIMMED_PARKED_TURNS {
                        if let Some(old_ticket) = self.untrimmed.pop_front() {
                            if let Some(old_turn) = self.waiting.get(&old_ticket) {
                                old_turn.trim_stack();
                            }
                        }
                    }
                    self.untrimmed.push_back(ticket);
                }
                return;
            }
        }
        if !deep && self.turns.len() >= MAX_UNTRIMMED_PARKED_TURNS {
            turn.trim_stack();
        }
        crate::turn_poll::note_parked(1);
        self.turns.push_back(turn);
    }

    /// Make the turns whose waits were woken ready to resume.
    fn take_woken(&mut self) {
        // Tickets are armed only in `settle` and inserted into `waiting` before
        // `settle` returns; an empty map guarantees no delivery can be pending.
        if self.waiting.is_empty() {
            return;
        }
        self.inbox.take_woken_into(&mut self.woken_buf);
        for ticket in self.woken_buf.drain(..) {
            if let Some(turn) = self.waiting.remove(&ticket) {
                let was_untrimmed = self
                    .untrimmed
                    .iter()
                    .position(|&t| t == ticket)
                    .and_then(|pos| self.untrimmed.remove(pos))
                    .is_some();
                if was_untrimmed && self.turns.len() >= MAX_UNTRIMMED_PARKED_TURNS {
                    turn.trim_stack();
                }
                crate::turn_poll::note_parked(1);
                self.turns.push_back(turn);
                self.resume_next = true;
            }
        }
    }

    /// Resume the oldest parked turn that is ready, if there is one.
    fn resume_one(&mut self, taking_work: impl FnOnce()) -> bool {
        let Some(turn) = self.turns.pop_front() else {
            return false;
        };
        taking_work();
        crate::turn_poll::note_parked(-1);
        let turn = turn.resume();
        self.settle(turn);
        true
    }
}

impl Drop for ParkedTurns {
    /// A worker that stops keeps its parked turns' stacks; it trims unused
    /// pages from every turn it leaves behind, stops counting them as waiting,
    /// and takes no more wakes.
    fn drop(&mut self) {
        self.inbox.close();
        for turn in &self.turns {
            turn.trim_stack();
        }
        self.trim_all_untrimmed();
        let count = isize::try_from(self.turns.len()).unwrap_or(isize::MAX);
        crate::turn_poll::note_parked(-count);
    }
}

/// Runnable work a worker took from a queue.
enum Work {
    Task(std::sync::Arc<dyn crate::wake::scheduled::ReadyWork>),
    Actor(*mut HewActor),
}

/// Per-worker counters that bound how long one source of work can defer the
/// others.
struct PickState {
    prefer_task: bool,
    lifo_polls: u32,
    tick: u32,
    watch: StallWatch,
}

impl PickState {
    fn new(sched: &Scheduler) -> Self {
        Self {
            prefer_task: true,
            lifo_polls: 0,
            tick: 0,
            watch: StallWatch::new(sched),
        }
    }
}

/// One worker's part in finding stalled peers. See [`WorkerShared`].
///
/// A parked worker's final probe sees every peer deque, but not the LIFO
/// slots, so a parked worker watches the slots as the slot watcher. A worker
/// that always has its own work never searches its peers, so it also looks
/// at its fairness tick once an interval has passed; otherwise a stalled
/// worker's run queue waits out the stall while every other worker has work
/// and none parks.
///
/// An interval begins only after a look that found no work to take. Parks and
/// wakes leave it running, so a worker woken for other work more often than
/// once an interval still looks once the interval has passed. A peer that
/// stood still since an older interval began has stalled for longer still.
struct StallWatch {
    /// This worker holds [`WATCH_HELD`].
    holding: bool,
    /// A watch interval elapsed: look for a peer that stood still.
    due: bool,
    /// Every worker's claim epoch when the interval began.
    seen: Vec<u64>,
    /// When the interval began.
    began: Instant,
}

impl StallWatch {
    fn new(sched: &Scheduler) -> Self {
        let mut watch = Self {
            holding: false,
            due: false,
            seen: vec![0; sched.worker_count],
            began: Instant::now(),
        };
        watch.begin_interval(sched);
        watch
    }

    fn begin_interval(&mut self, sched: &Scheduler) {
        self.began = Instant::now();
        for (seen, worker) in self.seen.iter_mut().zip(&sched.workers) {
            *seen = worker.epoch.load(Ordering::SeqCst);
        }
    }

    /// When a parked watcher looks next.
    fn deadline(&self) -> Instant {
        self.began + STALL_INTERVAL
    }

    /// Take work from a peer that stood still since the interval began. The
    /// interval stays open while there is work to take, so the next look
    /// takes more from a peer that is still stalled; a look that finds none
    /// begins the next interval.
    fn look(&mut self, sched: &Scheduler, id: usize, local: &WorkDeque) -> Option<*mut HewActor> {
        let taken = take_stalled_work(sched, id, local, self);
        if taken.is_none() {
            self.begin_interval(sched);
        }
        taken
    }

    /// From a busy worker's fairness tick: look once a whole interval has
    /// passed since the interval began.
    fn look_while_busy(
        &mut self,
        sched: &Scheduler,
        id: usize,
        local: &WorkDeque,
    ) -> Option<*mut HewActor> {
        if sched.worker_count < 2 || self.began.elapsed() < STALL_INTERVAL {
            return None;
        }
        self.look(sched, id, local)
    }
}

/// Whether a peer of worker `id` holds an actor in its LIFO slot.
fn peer_slot_occupied(sched: &Scheduler, id: usize) -> bool {
    sched
        .workers
        .iter()
        .enumerate()
        .any(|(peer, worker)| peer != id && !worker.lifo.load(Ordering::SeqCst).is_null())
}

/// Whether a peer of worker `id` is inside a claim, and so may store a slot.
fn peer_claimed(sched: &Scheduler, id: usize) -> bool {
    sched
        .workers
        .iter()
        .enumerate()
        .any(|(peer, worker)| peer != id && worker.epoch.load(Ordering::SeqCst) % 2 == 1)
}

/// Decide, at worker `id`'s park, whether it parks as the slot watcher.
///
/// The holder keeps the role while a peer slot is occupied or a peer is inside
/// a claim. A parking worker takes it for an occupied slot, or for a pending
/// request while the requesting peer is still inside its claim; a request with
/// nothing to watch is settled so the next slot store asks again.
fn keep_or_take_slot_watch(sched: &Scheduler, id: usize, watch: &mut StallWatch) -> bool {
    if sched.worker_count < 2 {
        return false;
    }
    if watch.holding {
        if peer_slot_occupied(sched, id) || peer_claimed(sched, id) {
            return true;
        }
        // Give the role up. A slot stored while it was held asked no one, so
        // the slots are read again below.
        watch.holding = false;
        sched.watcher.store(WATCH_NONE, Ordering::SeqCst);
    }
    let mut state = sched.watcher.load(Ordering::SeqCst);
    if state == WATCH_HELD {
        return false;
    }
    let worth_watching =
        peer_slot_occupied(sched, id) || (state == WATCH_REQUESTED && peer_claimed(sched, id));
    if !worth_watching {
        if state == WATCH_NONE
            || sched
                .watcher
                .compare_exchange(
                    WATCH_REQUESTED,
                    WATCH_NONE,
                    Ordering::SeqCst,
                    Ordering::SeqCst,
                )
                .is_err()
            || !peer_slot_occupied(sched, id)
        {
            return false;
        }
        // A slot stored before the request was settled saw it pending and
        // asked no one: watch it.
        state = WATCH_NONE;
    }
    while state != WATCH_HELD {
        match sched
            .watcher
            .compare_exchange(state, WATCH_HELD, Ordering::SeqCst, Ordering::SeqCst)
        {
            Ok(_) => {
                watch.holding = true;
                return true;
            }
            Err(actual) => state = actual,
        }
    }
    false
}

/// Give up the watcher role when worker `id` takes work to run. A slot stored
/// while the role was held asked no one, so a request is made for it.
fn release_slot_watch(sched: &Scheduler, id: usize, watch: &mut StallWatch) {
    if !std::mem::take(&mut watch.holding) {
        return;
    }
    sched.watcher.store(WATCH_NONE, Ordering::SeqCst);
    if peer_slot_occupied(sched, id) {
        request_slot_watch(sched);
    }
}

/// Take the run queue of every peer whose claim epoch has not moved since the
/// watch interval began: its turn has run for the whole interval, perhaps
/// blocked in a foreign call, and the actors it woke would wait for it. The
/// slot occupant and a batch of the peer's deque move to worker `id`; one of
/// them is returned to run and the rest join `local`, `id`'s own deque.
fn take_stalled_work(
    sched: &Scheduler,
    id: usize,
    local: &WorkDeque,
    watch: &StallWatch,
) -> Option<*mut HewActor> {
    let mut first = None;
    let mut keep = |actor: *mut HewActor| {
        STEALS_TOTAL.fetch_add(1, Ordering::Relaxed);
        if first.is_none() {
            first = Some(actor);
        } else {
            local.push(actor.cast::<()>());
        }
    };
    for (peer, worker) in sched.workers.iter().enumerate() {
        if peer == id || worker.epoch.load(Ordering::SeqCst) != watch.seen[peer] {
            continue;
        }
        let occupant = worker.lifo.load(Ordering::SeqCst);
        if !occupant.is_null()
            && worker
                .lifo
                .compare_exchange(
                    occupant,
                    std::ptr::null_mut(),
                    Ordering::Acquire,
                    Ordering::Relaxed,
                )
                .is_ok()
        {
            keep(occupant);
        }
        if let Some(queued) = sched.stealers[peer].steal_batch_and_pop(local) {
            keep(queued.cast::<HewActor>());
        }
    }
    first
}

/// Take the next runnable item for worker `id`.
///
/// Every [`GLOBAL_QUEUE_INTERVAL`] picks, the oldest global-queue actor, or a
/// task when that queue is empty, goes first; a LIFO-slot occupant stays put,
/// and the next enqueue evicts it to the back of the worker's deque. Otherwise
/// the LIFO slot runs up to [`MAX_LIFO_POLLS`] times in a row; then, if other
/// work is queued, its occupant joins the global FIFO and [`find_work`] takes
/// the oldest queued entry. After a watch interval, a stalled peer's run queue
/// goes before all of it: at once for the slot watcher, at the next tick for a
/// busy worker.
fn next_work(
    sched: &Scheduler,
    id: usize,
    local: &WorkDeque,
    rng: &mut Xorshift64,
    pick: &mut PickState,
) -> Option<Work> {
    if std::mem::take(&mut pick.watch.due) {
        if let Some(actor) = pick.watch.look(sched, id, local) {
            return Some(Work::Actor(actor));
        }
    }
    pick.tick = pick.tick.wrapping_add(1);
    if pick.tick.is_multiple_of(GLOBAL_QUEUE_INTERVAL) {
        if let Some(actor) = pick.watch.look_while_busy(sched, id, local) {
            return Some(Work::Actor(actor));
        }
        // The global queue goes first: tasks also run from `find_work`, which
        // alternates them with actors, but the global queue has no other turn
        // while local work persists.
        if let Some(actor) = sched.global_queue.steal() {
            return Some(Work::Actor(actor.cast::<HewActor>()));
        }
        if let Some(task) = pop_task(sched) {
            return Some(Work::Task(task));
        }
    }
    let slot = &sched.workers[id].lifo;
    let lifo_actor = if slot.load(Ordering::Relaxed).is_null() {
        std::ptr::null_mut()
    } else {
        slot.swap(std::ptr::null_mut(), Ordering::Acquire)
    };
    if !lifo_actor.is_null() {
        let others_wait = pick.lifo_polls >= MAX_LIFO_POLLS
            && (!local.is_empty()
                || !sched.global_queue.is_empty()
                || sched.pending_tasks.load(Ordering::Acquire) != 0);
        if !others_wait {
            // Under the cap, or at the cap with nothing else queued here: a
            // new window starts rather than moving the occupant for nothing.
            pick.lifo_polls = pick.lifo_polls % MAX_LIFO_POLLS + 1;
            return Some(Work::Actor(lifo_actor));
        }
        // Cap reached with other work queued: send the occupant to the global
        // tail, behind this worker's deque and the global queue alike, which
        // `find_work` serves oldest first.
        sched.global_queue.push(lifo_actor.cast::<()>());
        wake_one_worker(sched);
    }
    pick.lifo_polls = 0;
    find_work(sched, id, local, rng, &mut pick.prefer_task)
}

/// Take the next runnable item, alternating task and actor priority.
fn find_work(
    sched: &Scheduler,
    id: usize,
    local: &WorkDeque,
    rng: &mut Xorshift64,
    prefer_task: &mut bool,
) -> Option<Work> {
    // Bound task/actor priority to one activation so a self-waking
    // task cannot starve an actor needed for its progress or cancellation.
    if *prefer_task {
        let task = pop_task(sched);
        if let Some(task) = task {
            *prefer_task = false;
            return Some(Work::Task(task));
        }
    }
    *prefer_task = true;

    // 1. Pop the oldest entry of the local deque.
    if let Some(ptr) = local.pop() {
        return Some(Work::Actor(ptr.cast::<HewActor>()));
    }

    // 2. Try global queue (batch steal into local deque) before scanning peers.
    if let Some(ptr) = sched.global_queue.steal_batch_and_pop(local) {
        return Some(Work::Actor(ptr.cast::<HewActor>()));
    }

    // 3. Steal from a random peer.
    if let Some(actor) = try_steal_from_peers(sched, id, rng) {
        return Some(Work::Actor(actor));
    }
    let task = pop_task(sched);
    if let Some(task) = task {
        *prefer_task = false;
        return Some(Work::Task(task));
    }
    None
}

fn pop_task(sched: &Scheduler) -> Option<std::sync::Arc<dyn crate::wake::scheduled::ReadyWork>> {
    if sched.pending_tasks.load(Ordering::Acquire) == 0 {
        return None;
    }
    loop {
        match sched.task_queue.steal() {
            crossbeam_deque::Steal::Success(task) => {
                sched.pending_tasks.fetch_sub(1, Ordering::Release);
                return Some(task);
            }
            crossbeam_deque::Steal::Empty => return None,
            crossbeam_deque::Steal::Retry => {}
        }
    }
}

/// Advisory probe for runnable work, cheap enough to repeat while spinning.
fn work_visible(sched: &Scheduler, local: &WorkDeque) -> bool {
    !local.is_empty()
        || !sched.global_queue.is_empty()
        || sched.pending_tasks.load(Ordering::Acquire) != 0
        || sched.stealers.iter().any(|stealer| !stealer.is_empty())
}

/// Wake one parked peer when runnable work remains beyond what this worker
/// took. Every peer deque is visible through `stealers`, including this
/// worker's own after a global batch steal.
fn wake_peer_if_work_remains(sched: &Scheduler) {
    if !sched.global_queue.is_empty()
        || sched.stealers.iter().any(|stealer| !stealer.is_empty())
        || sched.pending_tasks.load(Ordering::Acquire) != 0
    {
        wake_one_worker(sched);
    }
}

/// Spin within the worker's adaptive budget until work becomes visible.
///
/// `Ready` asks the caller to search again and score the spin by whether the
/// search finds work; `Stopped` reports published shutdown; `Exhausted` means
/// park, either after a wasted spin or because this worker may not spin now.
/// At most half the workers spin at once so an idle burst does not occupy
/// every core.
fn spin_for_work(
    sched: &Scheduler,
    local: &WorkDeque,
    inbox: Option<&crate::turn_poll::WorkerInbox>,
    budget: &mut spin::SpinBudget,
) -> spin::SpinOutcome {
    let rounds = budget.rounds(sched.spin_limit);
    if rounds == 0 {
        return spin::SpinOutcome::Exhausted;
    }
    let max_spinners = (sched.worker_count / 2).max(1) as u64;
    if !wake_handshake::enter_spinning(&sched.spinning_workers, max_spinners) {
        return spin::SpinOutcome::Exhausted;
    }
    let outcome = spin::spin_until(
        rounds,
        || {
            inbox.is_some_and(crate::turn_poll::WorkerInbox::has_woken)
                || work_visible(sched, local)
        },
        || sched.shutdown.load(Ordering::Acquire),
    );
    // Leave the spinning set before the search or the park's final probe, so
    // a notifier that skipped its wake for this spinner is observed by one of
    // them.
    wake_handshake::leave_spinning(&sched.spinning_workers);
    if outcome == spin::SpinOutcome::Exhausted {
        budget.miss();
    }
    outcome
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum WorkerParkOutcome {
    Shutdown,
    WorkAvailable,
    Notified,
    /// A watch interval ended with no notification; `watch.due` is set.
    Watched,
    #[cfg(test)]
    TimedOut,
}

/// Park worker `id`, synchronizing queue publication with wait registration.
///
/// A worker that holds or takes the slot watcher role parks until its watch
/// interval runs out; every other park waits for a notification.
///
/// `probe_queues` exists solely for the deterministic counterfactual test. The
/// production caller always passes `true`, which constant-folds the branch.
fn park_worker(
    sched: &Scheduler,
    id: usize,
    local: &WorkDeque,
    probe_queues: bool,
    watch: &mut StallWatch,
) -> WorkerParkOutcome {
    #[cfg(test)]
    if let Some(hook) = WORKER_PRE_PARK_HOOK.access(|hook| *hook) {
        hook();
    }

    let parker = &sched.parkers[id];
    let mask_bit = if id < 64 { 1u64 << id } else { 0 };
    let mut guard = parker.mutex.lock_or_recover();
    crate::turn_wake_handshake::mark_parked(&parker.parked);
    if mask_bit != 0 {
        sched.parked_mask.fetch_or(mask_bit, Ordering::SeqCst);
    }
    // A push the probe below misses is followed by a read that sees this
    // worker parked.
    wake_handshake::enter_parked(&sched.parked_workers);

    if sched.shutdown.load(Ordering::Acquire) {
        parker.parked.store(false, Ordering::SeqCst);
        if mask_bit != 0 {
            sched.parked_mask.fetch_and(!mask_bit, Ordering::Release);
        }
        wake_handshake::leave_parked(&sched.parked_workers);
        return WorkerParkOutcome::Shutdown;
    }
    if probe_queues
        && (!local.is_empty()
            || sched.workers[id].inbox.has_woken()
            || !sched.global_queue.is_empty()
            || sched.pending_tasks.load(Ordering::SeqCst) != 0
            || sched.stealers.iter().any(|stealer| !stealer.is_empty()))
    {
        parker.parked.store(false, Ordering::SeqCst);
        if mask_bit != 0 {
            sched.parked_mask.fetch_and(!mask_bit, Ordering::Release);
        }
        wake_handshake::leave_parked(&sched.parked_workers);
        return WorkerParkOutcome::WorkAvailable;
    }

    crate::observe::record_scheduler_park();
    #[cfg(test)]
    if !probe_queues {
        let (_guard, result) = parker.cond.wait_timeout_or_recover(guard, PARK_TIMEOUT);
        parker.parked.store(false, Ordering::SeqCst);
        if mask_bit != 0 {
            sched.parked_mask.fetch_and(!mask_bit, Ordering::Release);
        }
        wake_handshake::leave_parked(&sched.parked_workers);
        return if result.timed_out() {
            WorkerParkOutcome::TimedOut
        } else {
            WorkerParkOutcome::Notified
        };
    }
    if keep_or_take_slot_watch(sched, id, watch) {
        let deadline = watch.deadline();
        while parker.parked.load(Ordering::Acquire) {
            let remaining = deadline.saturating_duration_since(Instant::now());
            if remaining.is_zero() {
                break;
            }
            guard = parker.cond.wait_timeout_or_recover(guard, remaining).0;
        }
        // A notifier clears `parked` under this mutex; still set means the
        // interval ran out.
        let notified = !parker.parked.load(Ordering::Acquire);
        parker.parked.store(false, Ordering::SeqCst);
        if mask_bit != 0 {
            sched.parked_mask.fetch_and(!mask_bit, Ordering::Release);
        }
        drop(guard);
        wake_handshake::leave_parked(&sched.parked_workers);
        if notified {
            return WorkerParkOutcome::Notified;
        }
        watch.due = true;
        return WorkerParkOutcome::Watched;
    }
    if all_asleep(sched) {
        // The last busy worker parks: the program may have gone idle. A
        // watcher decides this when it gives up its role at a later park. A
        // notifier clears `parked` under the mutex, which the wait below reads
        // before it sleeps.
        drop(guard);
        crate::program_end::all_idle();
        guard = parker.mutex.lock_or_recover();
        // A stall found there cancels parked turns, and this worker's own
        // wakes go to its slot unannounced: it runs them rather than sleep.
        if !sched.workers[id].lifo.load(Ordering::SeqCst).is_null() || work_visible(sched, local) {
            parker.parked.store(false, Ordering::SeqCst);
            if mask_bit != 0 {
                sched.parked_mask.fetch_and(!mask_bit, Ordering::Release);
            }
            drop(guard);
            wake_handshake::leave_parked(&sched.parked_workers);
            return WorkerParkOutcome::WorkAvailable;
        }
    }
    while parker.parked.load(Ordering::Acquire) {
        guard = parker.cond.wait_or_recover(guard);
    }
    if mask_bit != 0 {
        sched.parked_mask.fetch_and(!mask_bit, Ordering::Release);
    }
    drop(guard);
    wake_handshake::leave_parked(&sched.parked_workers);
    WorkerParkOutcome::Notified
}

/// Try to steal an actor from a random peer worker's deque.
fn try_steal_from_peers(
    sched: &Scheduler,
    self_id: usize,
    rng: &mut Xorshift64,
) -> Option<*mut HewActor> {
    let n = sched.worker_count;
    if n <= 1 {
        return None;
    }

    #[expect(
        clippy::cast_possible_truncation,
        reason = "worker count is bounded by HEW_MAX_WORKERS (256), well within usize range"
    )]
    let start = (rng.next_u64() % n as u64) as usize;
    for i in 0..n {
        let victim = (start + i) % n;
        if victim == self_id {
            continue;
        }
        if let Some(ptr) = sched.stealers[victim].steal() {
            STEALS_TOTAL.fetch_add(1, Ordering::Relaxed);
            return Some(ptr.cast::<HewActor>());
        }
    }

    None
}

// ── Actor activation ────────────────────────────────────────────────────

/// Execute the production activation-ownership release seam for a test actor
/// whose state is already terminal.
///
/// # Safety
///
/// `actor` must remain live through the call and no real scheduler activation
/// may own it concurrently.
#[cfg(test)]
pub(crate) unsafe fn release_terminal_activation_ownership_for_test(actor: *mut HewActor) {
    // SAFETY: caller supplies an exclusively test-owned live actor.
    let a = unsafe { &*actor };
    let guard = ActivationOwnership::claim(a).unwrap_or_else(|| {
        assert!(
            a.dispatch_active.load(Ordering::Acquire),
            "test activation ownership is neither claimable nor already held"
        );
        ActivationOwnership {
            actor: a,
            _code: a
                .native
                .as_ref()
                .and_then(|native| native.cleanup.code.clone()),
        }
    });
    drop(guard);
}

/// Model a faulty activation release that snapshots terminal state before
/// the trap rendezvous and does not recheck under the terminal-reclaim lock.
///
/// # Safety
///
/// `actor` must remain live through the call and no real scheduler activation
/// may own it concurrently.
#[cfg(test)]
pub(crate) unsafe fn release_activation_ownership_omitting_terminal_recheck_for_test(
    actor: *mut HewActor,
) {
    // SAFETY: caller supplies an exclusively test-owned live actor.
    let a = unsafe { &*actor };
    a.dispatch_active.store(true, Ordering::Release);
    let terminal_state = a.actor_state.load(Ordering::Acquire);
    run_activation_hook(&ACTIVATION_PRE_TERMINAL_LOCK_HOOK, a);
    if terminal_state == HewActorState::Stopped as i32
        || terminal_state == HewActorState::Crashed as i32
    {
        // SAFETY: the synthetic activation still owns the mailbox consumer.
        unsafe {
            mailbox::mailbox_reclaim_queued_terminal(a.mailbox.cast::<HewMailbox>());
        }
    }
    a.dispatch_active.store(false, Ordering::Release);
}

/// Model a faulty dequeue decision that discards a queue entry whenever
/// the activation marker was busy, without recognizing the self-reenqueue
/// handoff.
///
/// Returns `true` when the entry was discarded.
///
/// # Safety
///
/// `actor` must be live and this call must own exactly one scheduler queue
/// reference.
#[cfg(test)]
unsafe fn discard_dequeued_if_busy_omitting_handoff_retry_for_test(actor: *mut HewActor) -> bool {
    // SAFETY: caller guarantees a live actor through the queue reference.
    let a = unsafe { &*actor };
    let discarded = a
        .dispatch_active
        .compare_exchange(false, true, Ordering::AcqRel, Ordering::Acquire)
        .is_err();
    if !discarded {
        // This helper models only the old dequeue decision, not a full
        // activation. Undo a successful synthetic claim directly so a failed
        // test precondition cannot enter the production Drop rendezvous.
        a.dispatch_active.store(false, Ordering::Release);
    }
    // SAFETY: caller transferred exactly one queue reference to this call.
    unsafe { release_scheduler_queue_ref(actor) };
    discarded
}

/// Remove one queued entry for `actor` from a worker-less test scheduler.
///
/// Some mailbox-level tests consume a node directly instead of running the
/// scheduler activation that owns its wake entry. Explicit queue references
/// make that shortcut visible, so those fixtures must discard the matching
/// entry before manually terminalizing/freeing the actor.
#[cfg(test)]
pub(crate) fn discard_queued_actor_for_test(actor: *mut HewActor) -> bool {
    let Some(sched) = get_scheduler() else {
        return false;
    };
    // SAFETY: runtime-touching tests hold `SchedTestLock`; their placeholder
    // scheduler has no workers, so this temporary owner deque is exclusive.
    let (local, _stealer) = unsafe { WorkDeque::new() };
    let mut entries = Vec::new();
    while let Some(ptr) = sched.global_queue.steal_batch_and_pop(&local) {
        entries.push(ptr.cast::<HewActor>());
        while let Some(extra) = local.pop() {
            entries.push(extra.cast::<HewActor>());
        }
    }

    let mut removed = false;
    for queued in entries {
        if !removed && queued == actor {
            // SAFETY: removal transfers this entry's one lifetime reference.
            unsafe { release_scheduler_queue_ref(queued) };
            removed = true;
        } else {
            sched.global_queue.push(queued.cast::<()>());
        }
    }
    removed
}

/// Serializes every test that reads or writes the module-level `SCHEDULER`
/// pointer or the `crate::activation::ACTIVE_ACTIVATIONS` counter. When `cargo test` runs these in
/// parallel those globals race, producing intermittent SIGSEGV / SIGABRT.
/// Both the in-module scheduler tests and the cross-module
/// [`NoWorkerSchedulerForTest`] guard acquire this single lock, so any test
/// (in any module) that installs a scheduler is mutually serialized.
#[cfg(test)]
pub(crate) static SCHED_TEST_MUTEX: std::sync::Mutex<()> = std::sync::Mutex::new(());

#[cfg(test)]
thread_local! {
    /// Re-entrancy depth for [`SCHED_TEST_MUTEX`]. The std `Mutex` is not
    /// re-entrant, so a test that nests two runtime-installing guards on the
    /// same thread (e.g. `runtime_test_guard()` then
    /// `NoWorkerSchedulerForTest::install()`) must take the lock exactly once.
    static SCHED_TEST_LOCK_DEPTH: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

/// Re-entrant lock guard over [`SCHED_TEST_MUTEX`].
///
/// Acquired by every runtime-installing test guard so they share one
/// serialization point on the process-global default-runtime slot. The
/// outermost acquisition on a thread holds the real `MutexGuard`; nested
/// acquisitions hold `None` and only bump the depth counter, so re-acquiring on
/// the same thread does not deadlock.
#[cfg(test)]
pub(crate) struct SchedTestLock {
    _guard: Option<std::sync::MutexGuard<'static, ()>>,
}

#[cfg(test)]
impl SchedTestLock {
    /// Acquire the re-entrant scheduler-test lock.
    pub(crate) fn acquire() -> Self {
        let held = SCHED_TEST_LOCK_DEPTH.with(|depth| {
            let current = depth.get();
            depth.set(current + 1);
            current > 0
        });
        if held {
            Self { _guard: None }
        } else {
            let guard = SCHED_TEST_MUTEX
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            Self {
                _guard: Some(guard),
            }
        }
    }

    /// True when this thread already holds the lock (a runtime is installed by
    /// an outer guard).
    pub(crate) fn is_held() -> bool {
        SCHED_TEST_LOCK_DEPTH.with(|depth| depth.get() > 0)
    }
}

#[cfg(test)]
impl Drop for SchedTestLock {
    fn drop(&mut self) {
        SCHED_TEST_LOCK_DEPTH.with(|depth| {
            depth.set(depth.get().saturating_sub(1));
        });
    }
}

/// Build a worker-less [`Scheduler`] (single global queue, no worker threads)
/// for test fixtures that need a runtime installed but must not have anything
/// drain the queue.
///
/// Shared by the in-module free-path tests, [`NoWorkerSchedulerForTest`], and
/// the crate-wide runtime test guard (`crate::runtime_test_guard`), which
/// installs a default `RuntimeInner` so `rt_current` has a runtime to read.
#[cfg(test)]
pub(crate) fn worker_less_scheduler() -> Scheduler {
    Scheduler::new(vec![Parker::new()], Vec::new(), 0)
}

/// Install a real, worker-backed scheduler for a test that needs worker threads
/// (remote dispatch/ask, native crash recovery, drain).
///
/// A test holding `runtime_test_guard()` for serialization has a worker-less
/// placeholder runtime installed so registry probes resolve `rt_current()`. A
/// plain [`hew_sched_init`] would CAS-no-op against that placeholder and never
/// spawn workers. Detach and free the placeholder first — it owns no worker
/// threads, so this cannot strand a running worker — then init the real
/// scheduler. A real, worker-backed scheduler already shared from an earlier
/// test (non-empty `stealers`) is left installed so its running workers are
/// never freed underneath them. `stealers` is module-private, so this helper
/// (not the calling test) makes the placeholder-vs-real decision.
#[cfg(test)]
pub(crate) fn init_real_scheduler_for_test() {
    let is_placeholder = get_scheduler().is_none_or(|s| s.stealers.is_empty());
    if is_placeholder {
        // Detach the placeholder (so `hew_sched_init` installs a fresh runtime
        // rather than CAS-no-opping), install the worker-backed runtime, then
        // move the placeholder's distributed-node state onto it before dropping
        // it, so a test may start a node before calling this helper.
        let placeholder = runtime::take_default();
        assert_eq!(hew_sched_init(), 0, "scheduler init");
        if let Some(placeholder) = placeholder {
            runtime::rt_current()
                .node
                .test_transfer_from(&placeholder.node);
        }
    } else {
        assert_eq!(hew_sched_init(), 0, "scheduler init");
    }
}

/// A worker-backed scheduler for one test, shut down and cleaned up on drop so
/// its workers neither outlive the test nor leave a runtime installed for the
/// next test in the same process.
#[cfg(test)]
pub(crate) struct RealSchedulerForTest {
    // Dropped after `Drop::drop` finishes `hew_sched_shutdown()` and
    // `hew_runtime_cleanup()`, keeping teardown under the re-entrant lock even
    // if a caller did not construct `runtime_test_guard()` first.
    _sched_lock: SchedTestLock,
}

#[cfg(test)]
impl RealSchedulerForTest {
    pub(crate) fn install() -> Self {
        let sched_lock = SchedTestLock::acquire();
        init_real_scheduler_for_test();
        Self {
            _sched_lock: sched_lock,
        }
    }

    /// Install a scheduler with exactly `workers` workers, first tearing
    /// down a worker-backed scheduler an earlier test left installed.
    pub(crate) fn install_with_workers(workers: usize) -> Self {
        let sched_lock = SchedTestLock::acquire();
        if get_scheduler().is_some_and(|s| s.is_worker_backed()) {
            hew_sched_shutdown();
            hew_runtime_cleanup();
        }
        TEST_WORKER_COUNT.store(workers, Ordering::SeqCst);
        init_real_scheduler_for_test();
        TEST_WORKER_COUNT.store(0, Ordering::SeqCst);
        Self {
            _sched_lock: sched_lock,
        }
    }
}

#[cfg(test)]
impl Drop for RealSchedulerForTest {
    fn drop(&mut self) {
        // A failed assertion can leave actors whose teardown never settles,
        // and the shutdown below would wait on them for ever. End the test
        // process instead, so the failure is reported as one. Nextest and
        // `--nocapture` show the panic message; plain `cargo test` captures
        // it and shows only the abort.
        if std::thread::panicking() {
            std::process::abort();
        }
        hew_sched_shutdown();
        hew_runtime_cleanup();
    }
}

/// Box `sched` inside a default `RuntimeInner` and install it in the runtime
/// slot, returning the raw `RuntimeInner` pointer the test owns.
///
/// Tests must hold [`SCHED_TEST_MUTEX`] across install + teardown so the slot
/// is not raced. Teardown detaches via [`take_default_runtime_for_test`].
#[cfg(test)]
pub(crate) fn install_scheduler_for_test(sched: Scheduler) -> *mut RuntimeInner {
    assert!(runtime::install_default(Box::new(RuntimeInner::new(sched))));
    runtime::default_runtime_ptr(Ordering::SeqCst)
}

/// Detach and drop the default runtime installed by a test (no-op if absent).
#[cfg(test)]
fn take_default_runtime_for_test() {
    let ptr = runtime::swap_default(std::ptr::null_mut());
    if !ptr.is_null() {
        // SAFETY: installed by `install_scheduler_for_test` via Box::into_raw;
        // the test holds SCHED_TEST_MUTEX so no other thread can free it, and
        // any worker spawned by the test has been joined before teardown.
        unsafe { runtime::free_runtime_for_test(ptr) };
    }
}

/// Guard that installs a worker-less scheduler for the duration of a test and
/// removes + frees it on drop.
///
/// A worker-less scheduler lets a test call [`sched_enqueue`] (which requires an
/// initialized scheduler) while guaranteeing that **nothing drains the queue** —
/// so an enqueued actor pointer stays observable for assertions. Used by the
/// free-path UAF tests (both the reactor-detach and non-reactor link/monitor
/// wake windows) to prove a freed actor is never left queued.
///
/// # Drop quiescence
///
/// Worker threads from a prior [`hew_sched_init`] may start executing
/// `worker_loop` during the install window (after the global `SCHEDULER`
/// pointer is swapped) and cache the test-only scheduler pointer.  The
/// `Drop` impl sets `shutdown = true` on the installed scheduler, notifies its
/// parkers, then performs a deterministic, load-independent drain: it spins
/// until the process-static `SCHED_TEST_DRAIN_COUNT` (incremented by each
/// worker on loop-body entry, decremented on every exit path) reaches zero,
/// and only then frees the scheduler.  Together with the pointer re-check in
/// `worker_loop`, this closes the test-only heap-use-after-free window without
/// touching the production hot path.
#[cfg(test)]
pub(crate) struct NoWorkerSchedulerForTest {
    previous: *mut RuntimeInner,
    // Held for the guard's lifetime so the installed runtime cannot race the
    // module-level scheduler tests (or another worker-less install) on the
    // default-runtime pointer. Re-entrant: if an outer runtime test guard
    // already holds SCHED_TEST_MUTEX, this is a no-op depth bump (no deadlock).
    // Dropped after the runtime is restored.
    _sched_lock: SchedTestLock,
}

/// Let go of every reference the installed worker-less scheduler's queue still
/// holds, before a test guard frees that scheduler. An actor that has ended is
/// freed by whoever takes it off the queue.
#[cfg(test)]
pub(crate) fn release_queue_for_test() {
    while let Some(actor) = take_global_queue_entry() {
        // SAFETY: the entry came off the queue once, with its reference.
        unsafe { release_scheduler_queue_ref(actor) };
    }
}

/// Pop one actor pointer from the installed scheduler's global queue.
#[cfg(test)]
fn take_global_queue_entry() -> Option<*mut HewActor> {
    let sched = get_scheduler()?;
    // SAFETY: single-threaded test deque used only to receive the pop.
    let (local, _stealer) = unsafe { crate::deque::WorkDeque::new() };
    let first = sched
        .global_queue
        .steal_batch_and_pop(&local)
        .map(<*mut ()>::cast::<HewActor>);
    // The batch may have moved further entries into `local`.
    while let Some(extra) = local.pop() {
        sched.global_queue.push(extra);
    }
    first
}

#[cfg(test)]
impl NoWorkerSchedulerForTest {
    /// Install a runtime whose scheduler has a single global queue and no
    /// worker threads.
    pub(crate) fn install() -> Self {
        let sched_lock = SchedTestLock::acquire();
        // SAFETY: single-threaded test setup; the scheduler owns its queue state
        // and lives until this guard is dropped.
        let rt_ptr = Box::into_raw(Box::new(RuntimeInner::new(worker_less_scheduler())));
        // Publish the transient pointer *before* the runtime swap so any worker
        // that subsequently observes the default runtime == rt_ptr also sees a
        // matching SCHED_TEST_DRAIN_PTR and registers in the drain counter.
        SCHED_TEST_DRAIN_PTR.store(rt_ptr, Ordering::SeqCst);
        let previous = runtime::swap_default(rt_ptr);
        // A fresh runtime starts with a fresh program, as a stored one does.
        crate::program_end::reset();
        Self {
            previous,
            _sched_lock: sched_lock,
        }
    }

    #[expect(clippy::unused_self, reason = "the guard retains this scheduler")]
    pub(crate) fn pop_global(&self) -> Option<*mut HewActor> {
        let first = take_global_queue_entry();
        if let Some(actor) = first {
            // Test callers receive a raw pointer they already keep live; the
            // removed scheduler entry's ownership ends at this dequeue.
            // SAFETY: `first` came from exactly one scheduler queue entry.
            unsafe { release_scheduler_queue_ref(actor) };
        }
        first
    }

    /// Pop one queue entry and transfer its lifetime reference to the caller.
    #[allow(
        clippy::unused_self,
        reason = "receiver ties the call to the installed-scheduler guard lifetime"
    )]
    pub(crate) fn take_global_with_queue_ref(&self) -> Option<*mut HewActor> {
        take_global_queue_entry()
    }

    /// Pop an entry created by the explicit no-reference counterfactual.
    #[expect(clippy::unused_self, reason = "the guard retains this scheduler")]
    pub(crate) fn pop_global_without_queue_ref(&self) -> Option<*mut HewActor> {
        take_global_queue_entry()
    }

    /// Poll one scheduler task, including admission work woken by a dequeue.
    #[expect(clippy::unused_self, reason = "the guard retains this scheduler")]
    pub(crate) fn poll_one_task(&self) -> bool {
        let Some(task) = get_scheduler().and_then(|scheduler| pop_task(&scheduler)) else {
            return false;
        };
        task.poll();
        true
    }

    /// Pop one queue entry and drive the real dequeue-before-claim activation.
    #[expect(clippy::unused_self, reason = "the guard retains this scheduler")]
    pub(crate) fn activate_one_global(&self) -> bool {
        let Some(actor) = take_global_queue_entry() else {
            return false;
        };
        activate_queued_actor(actor, None);
        true
    }
}

#[cfg(test)]
impl Drop for NoWorkerSchedulerForTest {
    fn drop(&mut self) {
        release_queue_for_test();
        let ptr = runtime::swap_default(self.previous);
        if !ptr.is_null() {
            // SAFETY: `ptr` was allocated by `install` via Box::into_raw and has
            // not been freed yet (Drop runs once, under SCHED_TEST_MUTEX).
            let installed = unsafe { &*ptr };
            // Tell any worker bound to this transient to stop, and wake parked
            // ones so they re-check promptly.
            installed.scheduler.shutdown.store(true, Ordering::Release);
            for parker in &installed.scheduler.parkers {
                parker.notify_all();
            }
            // Deterministic drain: spin until every worker that entered the loop body bound to this
            // transient has left it (counter == 0). The SeqCst swap above pairs
            // with each worker's post-increment runtime-pointer re-read, so any
            // worker still inside the body is already counted here. After the
            // swap no new worker can enter (they fail the pointer check at the
            // loop top), so the counter only decreases — the spin is bounded by
            // the longest single in-flight loop-body iteration, independent of
            // system load. A hard timeout converts a genuine hang (a worker wedged forever in
            // the loop body) into a loud panic instead of a silent deadlock.
            let spin_start = std::time::Instant::now();
            while SCHED_TEST_DRAIN_COUNT.load(Ordering::SeqCst) != 0 {
                assert!(
                    spin_start.elapsed() < Duration::from_secs(30),
                    "NoWorkerSchedulerForTest::drop: worker drain did not reach \
                     zero within 30s — a worker thread is stuck in worker_loop \
                     holding a reference to the transient scheduler \
                     (SCHED_TEST_DRAIN_COUNT={})",
                    SCHED_TEST_DRAIN_COUNT.load(Ordering::Relaxed),
                );
                std::thread::yield_now();
            }
            // No worker references the transient now; stop tracking it so a
            // future install starts from a clean slate, then free.
            SCHED_TEST_DRAIN_PTR.store(std::ptr::null_mut(), Ordering::SeqCst);
            // SAFETY: `ptr` was allocated by `install` via Box::into_raw and is
            // now unreferenced by any worker (the drain above observed zero).
            unsafe { runtime::free_runtime_for_test(ptr) };
        }
    }
}

// ── Metrics query API ───────────────────────────────────────────────────

/// Return the total number of work-steals from peer deques since startup or last reset.
pub extern "C" fn hew_sched_metrics_steals() -> u64 {
    STEALS_TOTAL.load(Ordering::Relaxed)
}

/// Return the number of workers currently processing actors.
pub extern "C" fn hew_sched_metrics_active_workers() -> u64 {
    crate::activation::ACTIVE_ACTIVATIONS.load(Ordering::Relaxed)
}

/// Reset scheduler interval counters to zero.
///
/// Safe while workers are dispatching.  Live gauges (including
/// `active_workers`) and observe dispatch-ticket/barrier state deliberately
/// retain their values: resetting either while a worker owns it can underflow a
/// later decrement or make the worker close a ticket that no longer exists.
pub extern "C" fn hew_sched_metrics_reset() {
    TASKS_SPAWNED.store(0, Ordering::Relaxed);
    crate::activation::ACTIVATIONS_COMPLETED.store(0, Ordering::Relaxed);
    STEALS_TOTAL.store(0, Ordering::Relaxed);
    MESSAGES_SENT.store(0, Ordering::Relaxed);
    MESSAGES_RECEIVED.store(0, Ordering::Relaxed);
    crate::observe::reset_live_safe_counters();
}

/// Return the total number of worker threads.
#[must_use]
pub extern "C" fn hew_sched_metrics_worker_count() -> u64 {
    get_scheduler().map_or(0, |s| s.worker_count as u64)
}

/// Return the aggregate approximate depth across the global queue, per-worker
/// queues and LIFO slots.
#[must_use]
pub extern "C" fn hew_sched_metrics_queue_depth() -> u64 {
    scheduler_queue_depth()
}

#[must_use]
pub(crate) fn scheduler_queue_depth() -> u64 {
    if crate::driver::active() {
        return crate::driver::queue_depth();
    }
    get_scheduler().map_or(0, |s| {
        let local_depth: usize = s.stealers.iter().map(crate::deque::WorkStealer::len).sum();
        let slot_depth = s
            .workers
            .iter()
            .filter(|worker| !worker.lifo.load(Ordering::Relaxed).is_null())
            .count();
        (s.global_queue.len() + local_depth + slot_depth) as u64
    })
}

// ── Tests ───────────────────────────────────────────────────────────────

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_actor::{stub_actor, TrackedTestActor};
    use std::ptr;
    use std::sync::atomic::AtomicI32;
    use std::sync::Arc;

    const EVENT_TIMEOUT: Duration = Duration::from_secs(10);

    // Some scheduler transitions publish an atomic or move a join handle without
    // notifying a test thread. Observe that state directly under a hang watchdog.
    fn wait_for(what: &str, ready: impl Fn() -> bool) {
        let deadline = Instant::now() + EVENT_TIMEOUT;
        while !ready() {
            assert!(Instant::now() < deadline, "timed out waiting for {what}");
            thread::yield_now();
        }
    }

    fn gated_worker() -> (std::sync::mpsc::Sender<()>, JoinHandle<()>) {
        let (release, gate) = std::sync::mpsc::channel();
        let worker = thread::spawn(move || gate.recv_timeout(EVENT_TIMEOUT * 3).unwrap());
        (release, worker)
    }

    fn wait_for_scheduler_shutdown() {
        let sched = get_scheduler().expect("worker must have an installed scheduler");
        let parker = &sched.parkers[0];
        let (_guard, _timeout) = parker
            .cond
            .wait_timeout_while(parker.mutex.lock_or_recover(), EVENT_TIMEOUT, |()| {
                !sched.shutdown.load(Ordering::Acquire)
            })
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        assert!(
            sched.shutdown.load(Ordering::Acquire),
            "shutdown was never signalled"
        );
    }

    struct WorkerShutdownGateGuard;

    impl WorkerShutdownGateGuard {
        fn install(worker_id: usize) -> (Self, Arc<std::sync::Barrier>, Arc<std::sync::Barrier>) {
            let entered = Arc::new(std::sync::Barrier::new(2));
            let release = Arc::new(std::sync::Barrier::new(2));
            WORKER_SHUTDOWN_GATE.access(|gate| {
                assert!(gate.is_none(), "worker shutdown gate already installed");
                *gate = Some(WorkerShutdownGate {
                    worker_id,
                    entered: Arc::clone(&entered),
                    release: Arc::clone(&release),
                });
            });
            (Self, entered, release)
        }
    }

    impl Drop for WorkerShutdownGateGuard {
        fn drop(&mut self) {
            WORKER_SHUTDOWN_GATE.access(|gate| *gate = None);
        }
    }

    /// Stop a supervisor on one thread while another cleans the runtime up,
    /// with the teardown queued for workers that are leaving (`joined` false)
    /// or gone (`joined` true). Cleanup waits for the teardown either way. Once
    /// they are gone, the teardown frees the supervisor's own actor on the
    /// stopping thread, here after cleanup has listed it.
    fn check_teardown_queued_as_the_workers_leave(joined: bool) {
        use crate::supervisor::order_hooks::{self as order, Point};
        let _rt = crate::runtime_test_guard();
        let _hooks = order::Reset::install();
        let _scheduler = RealSchedulerForTest::install_with_workers(1);
        // SAFETY: it has no roles, and this test ends it.
        let sup = unsafe { crate::supervisor::test_tree::spawn_tree(0, 1, &[]) };
        // SAFETY: the supervisor is live.
        let token = unsafe { crate::supervisor::hew_supervisor_direct_id(sup) };
        let gate = (!joined).then(|| WorkerShutdownGateGuard::install(0));

        order::hold(Point::TeardownQueueing, sup as usize);
        if joined {
            order::hold(Point::TurnsRetiring, 0);
        }
        let stop = std::thread::spawn(move || crate::supervisor::hew_supervisor_stop_native(token));
        order::wait_held(Point::TeardownQueueing);
        let cleanup = std::thread::spawn(|| hew_runtime_cleanup());
        if let Some((_, entered, _)) = &gate {
            entered.wait();
        } else {
            order::wait_held(Point::TurnsRetiring);
        }
        order::release(Point::TeardownQueueing);
        stop.join().expect("the stop returns");
        if let Some((_, _, release)) = &gate {
            release.wait();
        } else {
            order::release(Point::TurnsRetiring);
        }

        wait_until("the end of cleanup", || cleanup.is_finished());
        cleanup.join().expect("cleanup finishes");
        assert_eq!(
            crate::lifetime::local_handles::current_supervisor_counts_for_test(),
            (0, 0)
        );
    }

    fn wait_until(what: &str, done: impl Fn() -> bool) {
        let deadline = Instant::now() + Duration::from_secs(20);
        while !done() {
            assert!(Instant::now() < deadline, "no {what} within 20 s");
            thread::sleep(Duration::from_millis(1));
        }
    }

    #[test]
    fn a_teardown_queued_while_the_workers_leave_ends() {
        check_teardown_queued_as_the_workers_leave(false);
    }

    #[test]
    fn a_teardown_queued_after_the_workers_left_ends() {
        check_teardown_queued_as_the_workers_leave(true);
    }

    // `SCHED_TEST_MUTEX` is defined at module scope (see above) so the
    // cross-module `NoWorkerSchedulerForTest` guard serializes against these
    // tests too; `use super::*` brings it into scope here.

    // Bounded worker join.
    //
    // `join_worker_handles` exercises the bounded join loop without touching
    // global scheduler state.

    /// CONTROL: a worker that exits normally is still JOINED, not abandoned,
    /// and teardown returns promptly rather than burning the timeout.
    #[test]
    fn teardown_joins_workers_that_exit() {
        let done = Arc::new(AtomicBool::new(false));
        let flag = Arc::clone(&done);
        let h = thread::spawn(move || {
            flag.store(true, Ordering::SeqCst);
        });

        let (pending, timed_out) = join_worker_handles(vec![Some(h)]);

        assert!(pending.is_empty());
        assert_eq!(timed_out, 0);
        // Joined means the worker's write is visible on return.
        assert!(
            done.load(Ordering::SeqCst),
            "a normally-exiting worker must be joined, not abandoned"
        );
    }

    /// A worker that never returns must NOT hang teardown: its handle is returned
    /// once the deadline expires.
    #[test]
    fn teardown_preserves_a_worker_that_misses_the_deadline() {
        let (release, h) = gated_worker();

        let start = Instant::now();
        let (pending, timed_out) = join_worker_handles(vec![Some(h)]);
        let elapsed = start.elapsed();

        assert!(
            elapsed >= WORKER_JOIN_GRACE,
            "teardown must actually wait out the deadline, took {elapsed:?}"
        );

        // Let the retained thread go and consume its join authority.
        release.send(()).unwrap();
        assert_eq!(timed_out, 1);
        assert_eq!(pending.len(), 1);
        for handle in pending {
            handle.join().expect("released synthetic worker must exit");
        }
    }

    /// The deadline is shared across the whole set, not applied per handle:
    /// three stuck workers must not cost 3x the timeout.
    #[test]
    fn teardown_deadline_is_shared_across_workers() {
        let (releases, handles): (Vec<_>, Vec<_>) = (0..3)
            .map(|_| {
                let (release, worker) = gated_worker();
                (release, Some(worker))
            })
            .unzip();

        let start = Instant::now();
        let (pending, timed_out) = join_worker_handles(handles);
        let elapsed = start.elapsed();

        assert!(
            elapsed < WORKER_JOIN_GRACE * 2,
            "3 stuck workers must share one deadline, not multiply it: took {elapsed:?}"
        );

        for release in releases {
            release.send(()).unwrap();
        }
        assert_eq!(timed_out, 3);
        assert_eq!(pending.len(), 3);
        for handle in pending {
            handle.join().expect("released synthetic worker must exit");
        }
    }

    struct ActivatePreReenqueueHookGuard;

    impl ActivatePreReenqueueHookGuard {
        fn install(hook: fn(*mut HewActor)) -> Self {
            ACTIVATE_PRE_REENQUEUE_HOOK.access(|h| {
                assert!(h.replace(hook).is_none(), "test hook already installed");
            });
            Self
        }
    }

    impl Drop for ActivatePreReenqueueHookGuard {
        fn drop(&mut self) {
            ACTIVATE_PRE_REENQUEUE_HOOK.access(|h| *h = None);
        }
    }

    struct ActivatePostCasHookGuard;

    impl ActivatePostCasHookGuard {
        fn install(hook: fn(*mut HewActor)) -> Self {
            ACTIVATE_POST_CAS_HOOK.access(|h| {
                assert!(h.replace(hook).is_none(), "test hook already installed");
            });
            Self
        }
    }

    struct EnqueueResumeCasFailHookGuard;

    impl EnqueueResumeCasFailHookGuard {
        fn install(hook: fn(*mut HewActor)) -> Self {
            ENQUEUE_RESUME_CAS_FAIL_HOOK.access(|h| {
                assert!(h.replace(hook).is_none(), "test hook already installed");
            });
            Self
        }
    }

    impl Drop for EnqueueResumeCasFailHookGuard {
        fn drop(&mut self) {
            ENQUEUE_RESUME_CAS_FAIL_HOOK.access(|h| *h = None);
        }
    }

    impl Drop for ActivatePostCasHookGuard {
        fn drop(&mut self) {
            ACTIVATE_POST_CAS_HOOK.access(|h| *h = None);
        }
    }

    struct WorkerPreParkHookGuard;

    impl WorkerPreParkHookGuard {
        fn install(hook: fn()) -> Self {
            WORKER_PRE_PARK_HOOK.access(|h| {
                assert!(h.replace(hook).is_none(), "test hook already installed");
            });
            Self
        }
    }

    impl Drop for WorkerPreParkHookGuard {
        fn drop(&mut self) {
            WORKER_PRE_PARK_HOOK.access(|h| *h = None);
        }
    }

    static BLOCKED_SENDER_REINCARNATION: AtomicPtr<HewActor> = AtomicPtr::new(ptr::null_mut());

    fn reincarnate_blocked_sender_at_same_address() {
        let actor_ptr = BLOCKED_SENDER_REINCARNATION.swap(ptr::null_mut(), Ordering::AcqRel);
        assert!(
            !actor_ptr.is_null(),
            "blocked sender reincarnation target must be installed"
        );
        // SAFETY: the hook runs on the test thread, which owns this allocation
        // exclusively while the mailbox resolves the removed waiter.
        let _ = unsafe { crate::test_actor::reincarnate_parked_in_place(actor_ptr) };
    }

    #[test]
    fn activate_transitions_runnable_to_idle() {
        let _g = SCHED_TEST_MUTEX
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let actor = stub_actor();
        let ptr: *mut HewActor = (&raw const actor).cast_mut();

        activate_actor(ptr);

        assert_eq!(
            actor.actor_state.load(Ordering::Acquire),
            HewActorState::Idle as i32
        );
    }

    #[test]
    fn a_late_worker_observes_its_own_runtime_shutdown() {
        let foreign = NoWorkerSchedulerForTest::install();
        let own_runtime = Box::into_raw(Box::new(RuntimeInner::new(worker_less_scheduler())));
        // SAFETY: this test owns the detached runtime until the worker joins.
        unsafe {
            (*own_runtime)
                .scheduler
                .shutdown
                .store(true, Ordering::Release);
        };
        let rt = WorkerRuntimePtr(own_runtime);
        let (finished, completion) = std::sync::mpsc::channel();
        let worker = thread::spawn(move || {
            // SAFETY: the new local deque starts empty and belongs to this worker.
            let (local, _stealer) = unsafe { WorkDeque::new() };
            worker_loop(0, rt, &local);
            finished.send(()).expect("test receives worker completion");
        });
        let stopped = completion.recv_timeout(Duration::from_secs(10));
        // Also release a regressed worker that followed the foreign scheduler,
        // so a failed assertion cannot leave a worker or runtime behind.
        {
            let foreign_scheduler = get_scheduler().expect("foreign scheduler installed");
            foreign_scheduler.shutdown.store(true, Ordering::Release);
            for parker in &foreign_scheduler.parkers {
                parker.notify_all();
            }
        }
        worker.join().expect("late worker exits");
        // SAFETY: the detached runtime's only worker has joined.
        unsafe { runtime::free_runtime_for_test(own_runtime) };
        drop(foreign);
        assert!(stopped.is_ok(), "the worker must follow its owning runtime");
    }

    /// A queue publication and wake in the worker's final-probe ->
    /// wait-registration gap must not be lost. The hook pins that exact gap:
    /// it enqueues first, then `sched_try_wake` observes that no worker has
    /// published a park yet. The fixed final probe sees the work and never
    /// enters the condvar wait; omitting only that probe enters the wait with the
    /// work still stranded. A condvar may wake spuriously, so the hook records
    /// its own work-path notification delta synchronously rather than requiring
    /// an exact timeout result or attributing concurrent tests' notifications
    /// to this enqueue.
    #[test]
    fn pre_park_enqueue_and_wake_cannot_be_lost() {
        static PRE_PARK_ACTOR: AtomicPtr<HewActor> = AtomicPtr::new(ptr::null_mut());

        fn enqueue_in_final_probe_gap() {
            let sched = get_scheduler().expect("test scheduler installed");
            let notifications_before = sched.parkers[0].work_notifications.load(Ordering::Relaxed);
            sched_enqueue(PRE_PARK_ACTOR.load(Ordering::Acquire));
            assert_eq!(
                sched.parkers[0].work_notifications.load(Ordering::Relaxed),
                notifications_before,
                "this pre-publication wake must not issue a real parker notification"
            );
        }

        let sched_guard = NoWorkerSchedulerForTest::install();
        let actor = stub_actor();
        let actor_ptr = (&raw const actor).cast_mut();
        PRE_PARK_ACTOR.store(actor_ptr, Ordering::Release);
        let _hook = WorkerPreParkHookGuard::install(enqueue_in_final_probe_gap);
        // SAFETY: the local deque stores no pointers in this test.
        let (local, _stealer) = unsafe { WorkDeque::new() };
        let sched = get_scheduler().expect("test scheduler installed");

        assert_eq!(
            park_worker(&sched, 0, &local, true, &mut StallWatch::new(&sched)),
            WorkerParkOutcome::WorkAvailable,
            "the mutex-synchronized final probe must observe runnable work without waiting"
        );
        assert_eq!(
            sched_guard.pop_global(),
            Some(actor_ptr),
            "the fixed path must leave the exact enqueued work for the next worker-loop probe"
        );

        let counterfactual = park_worker(&sched, 0, &local, false, &mut StallWatch::new(&sched));
        assert!(
            matches!(
                counterfactual,
                WorkerParkOutcome::TimedOut | WorkerParkOutcome::Notified
            ),
            "counterfactual omission must enter the condvar wait instead of observing work; \
             got {counterfactual:?}"
        );
        assert_eq!(
            sched_guard.pop_global(),
            Some(actor_ptr),
            "the counterfactual wait must leave the runnable work stranded until the late probe"
        );
        PRE_PARK_ACTOR.store(ptr::null_mut(), Ordering::Release);
    }

    /// Busy-target strand: round-robin may start at a worker that is
    /// running user code while a peer is already parked. The old direct-index
    /// notify had no waiter and left the peer asleep until the old park timeout.
    ///
    /// Published parker state makes the selection deterministic: starting at
    /// busy worker 1 skips it and notifies exactly parked worker 0. Returning
    /// one id (rather than broadcasting) pins the no-thundering-herd contract.
    #[test]
    fn wake_scan_skips_busy_target_for_parked_peer() {
        let sched = Scheduler::new(vec![Parker::new(), Parker::new()], Vec::new(), 0);
        sched.parkers[0].parked.store(true, Ordering::SeqCst);
        sched.parked_workers.store(1, Ordering::SeqCst);

        assert!(
            !sched.parkers[1].notify_one_if_parked(),
            "counterfactual direct round-robin target has no waiter and drops the wake"
        );
        assert_eq!(
            notify_parked_worker(&sched, 1),
            Some(0),
            "wake scan must skip the busy start worker and select exactly the parked peer"
        );
    }

    #[test]
    fn a_worker_spin_sees_its_own_woken_stack_turn() {
        let _sched_lock = SchedTestLock::acquire();
        // SAFETY: only this thread owns the deque and no actor is pushed.
        let (local, stealer) = unsafe { WorkDeque::new() };
        let limit = spin::DEFAULT_SPIN_LIMIT;
        let sched = Scheduler::new(vec![Parker::new()], vec![stealer], limit);
        let inbox = &sched.workers[0].inbox;
        inbox.open(Arc::new(|| {}));
        let mut budget = spin::SpinBudget::new(limit);
        inbox.deliver(1);
        assert_eq!(
            spin_for_work(&sched, &local, Some(inbox), &mut budget),
            spin::SpinOutcome::Ready { spent: 0 }
        );
        assert_eq!(inbox.take_woken(), [1]);
        assert_eq!(
            spin_for_work(&sched, &local, Some(inbox), &mut budget),
            spin::SpinOutcome::Exhausted
        );
        inbox.close();
    }

    #[cfg(hew_stack_switch)]
    #[test]
    fn parked_turns_waiting_gating_handles_transitions_early_wake_and_cancellation() {
        let _sched_lock = SchedTestLock::acquire();
        // SAFETY: only this thread owns the deque and no actor is pushed.
        let (local, stealer) = unsafe { WorkDeque::new() };
        let limit = spin::DEFAULT_SPIN_LIMIT;
        let sched = Scheduler::new(vec![Parker::new()], vec![stealer], limit);
        let mut parked = ParkedTurns::new(&sched, 0);
        let mut budget = spin::SpinBudget::new(limit);

        // 1. Empty waiting map: take_woken is a no-op and None inbox skips polling.
        assert!(parked.waiting.is_empty());
        parked.take_woken();
        assert!(parked.turns.is_empty());
        assert!(!parked.resume_next);
        assert_eq!(
            spin_for_work(&sched, &local, None, &mut budget),
            spin::SpinOutcome::Exhausted
        );

        // 2. Empty -> waiting -> woken -> empty transition.
        let signal = crate::turn_poll::test_wait_signal();
        let wait_signal = Arc::clone(&signal);
        let completed = Arc::new(AtomicBool::new(false));
        let done = Arc::clone(&completed);
        let turn = crate::fiber::run_turn(move |_| {
            assert!(crate::turn_poll::test_park_on_wait(&wait_signal));
            done.store(true, Ordering::SeqCst);
        });
        parked.settle(turn);
        assert_eq!(parked.waiting.len(), 1);
        assert!(parked.turns.is_empty());
        assert_eq!(
            spin_for_work(&sched, &local, Some(&parked.inbox), &mut budget),
            spin::SpinOutcome::Exhausted
        );
        signal.wake();
        assert_eq!(
            spin_for_work(&sched, &local, Some(&parked.inbox), &mut budget),
            spin::SpinOutcome::Ready { spent: 0 }
        );
        parked.take_woken();
        assert!(parked.waiting.is_empty());
        assert!(parked.resume_next);
        assert_eq!(parked.turns.len(), 1);
        assert!(parked.resume_one(|| {}));
        assert!(completed.load(Ordering::SeqCst));
        assert!(parked.turns.is_empty());

        // 3. Delivery between arm() and waiting.insert(): inbox already has the
        // ticket when the turn lands in `waiting`, and take_woken drains it cleanly.
        let completed_raced = Arc::new(AtomicBool::new(false));
        let done_raced = Arc::clone(&completed_raced);
        let crate::fiber::Turn::Parked(raced_turn) = crate::fiber::run_turn(move |_| {
            assert!(crate::fiber::park());
            done_raced.store(true, Ordering::SeqCst);
        }) else {
            panic!("turn should park");
        };
        let raced_ticket = crate::turn_poll::next_ticket();
        parked.inbox.deliver(raced_ticket);
        parked.waiting.insert(raced_ticket, raced_turn);
        assert_eq!(
            spin_for_work(&sched, &local, Some(&parked.inbox), &mut budget),
            spin::SpinOutcome::Ready { spent: 0 }
        );
        parked.take_woken();
        assert!(parked.waiting.is_empty());
        assert!(parked.resume_one(|| {}));
        assert!(completed_raced.load(Ordering::SeqCst));

        // 4a. Wake/cancellation before parking skips the park completely.
        let pre_signal = crate::turn_poll::test_wait_signal();
        pre_signal.wake();
        let pre_wait = Arc::clone(&pre_signal);
        let pre_done = Arc::new(AtomicBool::new(false));
        let pre_flag = Arc::clone(&pre_done);
        let pre_turn = crate::fiber::run_turn(move |_| {
            assert!(!crate::turn_poll::test_park_on_wait(&pre_wait));
            pre_flag.store(true, Ordering::SeqCst);
        });
        parked.settle(pre_turn);
        assert!(pre_done.load(Ordering::SeqCst));
        assert!(parked.waiting.is_empty());
        assert!(parked.turns.is_empty());

        // 4b. Wake while Parking (before settle calls arm): arm returns false,
        // `waiting` stays empty, and the turn queues directly in `turns`.
        let mid_signal = crate::turn_poll::test_wait_signal();
        let mid_wait = Arc::clone(&mid_signal);
        let mid_done = Arc::new(AtomicBool::new(false));
        let mid_flag = Arc::clone(&mid_done);
        let mid_turn = crate::fiber::run_turn(move |_| {
            assert!(crate::turn_poll::test_park_on_wait(&mid_wait));
            mid_flag.store(true, Ordering::SeqCst);
        });
        mid_signal.wake();
        parked.settle(mid_turn);
        assert!(parked.waiting.is_empty());
        assert_eq!(parked.turns.len(), 1);
        assert!(parked.resume_one(|| {}));
        assert!(mid_done.load(Ordering::SeqCst));
    }

    #[cfg(hew_stack_switch)]
    #[inline(never)]
    #[expect(
        clippy::large_stack_arrays,
        reason = "test intentionally dirties 64 KiB of fiber stack pages before parking"
    )]
    fn dirty_deep_fiber_pages(seed: u8) -> usize {
        let mut scratch = std::hint::black_box([seed; 64 * 1024]);
        for (idx, byte) in scratch.iter_mut().enumerate() {
            let offset = u8::try_from(idx & 0xff).expect("masked to u8");
            *byte = seed.wrapping_add(offset);
        }
        let lowest = (&raw const scratch[0]) as usize;
        std::hint::black_box(scratch[0]);
        std::hint::black_box(lowest)
    }

    #[cfg(all(hew_stack_switch, target_os = "linux", not(hew_asan)))]
    fn count_resident_pages(addrs: &[usize]) -> usize {
        // SAFETY: `sysconf(_SC_PAGESIZE)` has no preconditions.
        let page = usize::try_from(unsafe { libc::sysconf(libc::_SC_PAGESIZE) })
            .ok()
            .filter(|&n| n > 0)
            .unwrap_or(4096);
        addrs
            .iter()
            .filter(|&&addr| {
                let page_addr = addr & !(page - 1);
                let mut resident: libc::c_uchar = 0;
                // SAFETY: `page_addr` lies inside a parked turn's live stack mapping.
                let rc = unsafe {
                    libc::mincore(page_addr as *mut libc::c_void, page, &raw mut resident)
                };
                assert_eq!(rc, 0, "mincore should succeed on a parked fiber stack");
                (resident & 1) != 0
            })
            .count()
    }

    #[cfg(hew_stack_switch)]
    #[test]
    fn parked_turns_waiting_ring_bounds_untrimmed_pages_and_preserves_resumed_turns() {
        let _sched_lock = SchedTestLock::acquire();
        // SAFETY: only this thread owns the deque and no actor is pushed.
        let (local, stealer) = unsafe { WorkDeque::new() };
        let sched = Scheduler::new(vec![Parker::new()], vec![stealer], spin::DEFAULT_SPIN_LIMIT);
        let mut parked = ParkedTurns::new(&sched, 0);
        let mut waiting: Vec<(Arc<crate::turn_poll::WaitSignal>, usize)> = Vec::new();
        let mut completed: Vec<Arc<AtomicBool>> = Vec::new();

        let park_one = |parked: &mut ParkedTurns,
                        waiting: &mut Vec<(Arc<crate::turn_poll::WaitSignal>, usize)>,
                        completed: &mut Vec<Arc<AtomicBool>>,
                        tag: u64| {
            let signal = crate::turn_poll::test_wait_signal();
            let wait_signal = Arc::clone(&signal);
            let done = Arc::new(AtomicBool::new(false));
            let flag = Arc::clone(&done);
            let lowest_slot = Arc::new(std::sync::atomic::AtomicUsize::new(0));
            let lowest_out = Arc::clone(&lowest_slot);
            let seed = u8::try_from(tag & 0xff).expect("masked to u8");
            let turn = crate::fiber::run_turn(move |_| {
                let live = std::hint::black_box([tag ^ 0xA5A5_5A5A_1234_5678; 32]);
                lowest_out.store(dirty_deep_fiber_pages(seed), Ordering::SeqCst);
                assert!(crate::turn_poll::test_park_on_wait(&wait_signal));
                assert!(live.iter().all(|&v| v == (tag ^ 0xA5A5_5A5A_1234_5678)));
                flag.store(true, Ordering::SeqCst);
            });
            parked.settle(turn);
            let addr = lowest_slot.load(Ordering::SeqCst);
            assert_ne!(addr, 0);
            waiting.push((signal, addr));
            completed.push(done);
        };

        // Park 40 waiting turns; at most MAX_UNTRIMMED_PARKED_TURNS (16) may
        // still hold resident deep pages.
        for i in 0..(MAX_UNTRIMMED_PARKED_TURNS + 24) {
            park_one(&mut parked, &mut waiting, &mut completed, i as u64 + 1);
        }
        #[cfg(all(target_os = "linux", not(hew_asan)))]
        {
            let addrs: Vec<usize> = waiting.iter().map(|&(_, a)| a).collect();
            let resident = count_resident_pages(&addrs);
            assert!(
                resident <= MAX_UNTRIMMED_PARKED_TURNS,
                "at most {MAX_UNTRIMMED_PARKED_TURNS} waiting turns may hold untrimmed pages; found {resident}"
            );
        }

        // Wake and finish 4 turns from the middle, then park 4 more; the bound
        // must still hold without leaking tickets from the ring.
        for (signal, _) in waiting.drain(2..6) {
            signal.wake();
        }
        parked.take_woken();
        while parked.resume_one(|| {}) {}
        for i in 0..4_u64 {
            park_one(&mut parked, &mut waiting, &mut completed, 1000 + i);
        }
        #[cfg(all(target_os = "linux", not(hew_asan)))]
        {
            let addrs: Vec<usize> = waiting.iter().map(|&(_, a)| a).collect();
            let resident = count_resident_pages(&addrs);
            assert!(
                resident <= MAX_UNTRIMMED_PARKED_TURNS,
                "bound must hold after wakes and replacements; found {resident}"
            );
        }

        // A worker about to sleep gives back every waiting turn's pages. The
        // wake it finds then keeps it from sleeping.
        waiting[0].0.wake();
        parked.park_idle(&sched, 0, &local, &mut StallWatch::new(&sched));
        #[cfg(all(target_os = "linux", not(hew_asan)))]
        {
            let addrs: Vec<usize> = waiting.iter().map(|&(_, a)| a).collect();
            assert_eq!(
                count_resident_pages(&addrs),
                0,
                "idle flush must leave zero waiting turns with untrimmed deep pages"
            );
        }

        // Every turn resumes with intact live locals and completes.
        for (signal, _) in waiting {
            signal.wake();
        }
        parked.take_woken();
        while parked.resume_one(|| {}) {}
        assert!(parked.waiting.is_empty());
        assert!(completed.iter().all(|f| f.load(Ordering::SeqCst)));
    }

    #[cfg(hew_stack_switch)]
    #[test]
    fn parked_turns_ready_list_bounds_untrimmed_pages_and_preserves_resumed_turns() {
        const READY_TURNS: usize = 256;
        let _sched_lock = SchedTestLock::acquire();
        // SAFETY: only this thread owns the deque and no actor is pushed.
        let (_local, stealer) = unsafe { WorkDeque::new() };
        let sched = Scheduler::new(vec![Parker::new()], vec![stealer], spin::DEFAULT_SPIN_LIMIT);
        let mut parked = ParkedTurns::new(&sched, 0);
        let mut dirtied_addrs = Vec::with_capacity(READY_TURNS);
        let mut completed = Vec::with_capacity(READY_TURNS);

        for i in 0..READY_TURNS {
            let tag = (i as u64) + 1;
            let seed = u8::try_from(tag & 0xff).expect("masked to u8");
            let done = Arc::new(AtomicBool::new(false));
            let flag = Arc::clone(&done);
            let lowest_slot = Arc::new(std::sync::atomic::AtomicUsize::new(0));
            let lowest_out = Arc::clone(&lowest_slot);
            let turn = crate::fiber::run_turn(move |_| {
                let live = std::hint::black_box([tag ^ 0x5A5A_A5A5_8765_4321; 32]);
                lowest_out.store(dirty_deep_fiber_pages(seed), Ordering::SeqCst);
                assert!(crate::fiber::park());
                assert!(live.iter().all(|&v| v == (tag ^ 0x5A5A_A5A5_8765_4321)));
                flag.store(true, Ordering::SeqCst);
            });
            parked.settle(turn);
            let addr = lowest_slot.load(Ordering::SeqCst);
            assert_ne!(addr, 0);
            dirtied_addrs.push(addr);
            completed.push(done);
        }

        assert_eq!(parked.turns.len(), READY_TURNS);
        #[cfg(all(target_os = "linux", not(hew_asan)))]
        {
            let resident = count_resident_pages(&dirtied_addrs);
            assert!(
                resident <= MAX_UNTRIMMED_PARKED_TURNS,
                "at most {MAX_UNTRIMMED_PARKED_TURNS} ready turns may hold untrimmed pages; found {resident}"
            );
        }

        let mut resumed = 0;
        while parked.resume_one(|| {}) {
            resumed += 1;
        }
        assert_eq!(resumed, READY_TURNS);
        assert!(completed.iter().all(|f| f.load(Ordering::SeqCst)));
    }

    #[cfg(hew_stack_switch)]
    #[test]
    fn parked_turns_take_woken_enforces_ready_list_trim_limit() {
        std::thread::spawn(|| {
            let _sched_lock = SchedTestLock::acquire();
            // SAFETY: only this thread owns the deque and no actor is pushed.
            let (_local, stealer) = unsafe { WorkDeque::new() };
            let sched =
                Scheduler::new(vec![Parker::new()], vec![stealer], spin::DEFAULT_SPIN_LIMIT);
            let mut parked = ParkedTurns::new(&sched, 0);
            let mut completed = Vec::new();

            // Fill the ready list up to MAX_UNTRIMMED_PARKED_TURNS first.
            for _ in 0..MAX_UNTRIMMED_PARKED_TURNS {
                let done = Arc::new(AtomicBool::new(false));
                let flag = Arc::clone(&done);
                let turn = crate::fiber::run_turn(move |_| {
                    assert!(crate::fiber::park());
                    flag.store(true, Ordering::SeqCst);
                });
                parked.settle(turn);
                completed.push(done);
            }
            assert_eq!(parked.turns.len(), MAX_UNTRIMMED_PARKED_TURNS);

            // Park MAX_UNTRIMMED_PARKED_TURNS waiting turns whose stacks stay
            // untrimmed on the waiting ring.
            let mut signals = Vec::new();
            let mut addrs = Vec::new();
            for i in 0..MAX_UNTRIMMED_PARKED_TURNS {
                let signal = crate::turn_poll::test_wait_signal();
                let wait_signal = Arc::clone(&signal);
                let done = Arc::new(AtomicBool::new(false));
                let flag = Arc::clone(&done);
                let lowest_slot = Arc::new(std::sync::atomic::AtomicUsize::new(0));
                let lowest_out = Arc::clone(&lowest_slot);
                let seed = u8::try_from((i + 1) & 0xff).expect("masked to u8");
                let turn = crate::fiber::run_turn(move |_| {
                    lowest_out.store(dirty_deep_fiber_pages(seed), Ordering::SeqCst);
                    assert!(crate::turn_poll::test_park_on_wait(&wait_signal));
                    flag.store(true, Ordering::SeqCst);
                });
                parked.settle(turn);
                addrs.push(lowest_slot.load(Ordering::SeqCst));
                signals.push(signal);
                completed.push(done);
            }
            #[cfg(all(target_os = "linux", not(hew_asan)))]
            assert_eq!(
                count_resident_pages(&addrs),
                MAX_UNTRIMMED_PARKED_TURNS,
                "waiting turns within the ring cap should hold resident pages before waking"
            );

            // Waking them onto an already-full ready list must trim every one.
            for signal in signals {
                signal.wake();
            }
            parked.take_woken();
            assert_eq!(parked.turns.len(), 2 * MAX_UNTRIMMED_PARKED_TURNS);
            #[cfg(all(target_os = "linux", not(hew_asan)))]
            assert_eq!(
                count_resident_pages(&addrs),
                0,
                "take_woken must trim woken turns when the ready list already holds {MAX_UNTRIMMED_PARKED_TURNS}"
            );

            while parked.resume_one(|| {}) {}
            assert!(completed.iter().all(|f| f.load(Ordering::SeqCst)));
        })
        .join()
        .unwrap();
    }

    #[cfg(hew_stack_switch)]
    #[test]
    fn parked_turns_stale_tickets_leave_ring_on_wake() {
        std::thread::spawn(|| {
            let _sched_lock = SchedTestLock::acquire();
            // SAFETY: only this thread owns the deque and no actor is pushed.
            let (_local, stealer) = unsafe { WorkDeque::new() };
            let sched =
                Scheduler::new(vec![Parker::new()], vec![stealer], spin::DEFAULT_SPIN_LIMIT);
            let mut parked = ParkedTurns::new(&sched, 0);
            let mut waiting: Vec<(Arc<crate::turn_poll::WaitSignal>, usize)> = Vec::new();
            let mut completed = Vec::new();

            let park_one = |parked: &mut ParkedTurns,
                            waiting: &mut Vec<(Arc<crate::turn_poll::WaitSignal>, usize)>,
                            completed: &mut Vec<Arc<AtomicBool>>,
                            seed: u8| {
                let signal = crate::turn_poll::test_wait_signal();
                let wait_signal = Arc::clone(&signal);
                let done = Arc::new(AtomicBool::new(false));
                let flag = Arc::clone(&done);
                let lowest_slot = Arc::new(std::sync::atomic::AtomicUsize::new(0));
                let lowest_out = Arc::clone(&lowest_slot);
                let turn = crate::fiber::run_turn(move |_| {
                    lowest_out.store(dirty_deep_fiber_pages(seed), Ordering::SeqCst);
                    assert!(crate::turn_poll::test_park_on_wait(&wait_signal));
                    flag.store(true, Ordering::SeqCst);
                });
                parked.settle(turn);
                waiting.push((signal, lowest_slot.load(Ordering::SeqCst)));
                completed.push(done);
            };

            let half = MAX_UNTRIMMED_PARKED_TURNS / 2;
            for i in 0..MAX_UNTRIMMED_PARKED_TURNS {
                park_one(
                    &mut parked,
                    &mut waiting,
                    &mut completed,
                    u8::try_from((i + 1) & 0xff).expect("masked to u8"),
                );
            }
            assert_eq!(parked.untrimmed.len(), MAX_UNTRIMMED_PARKED_TURNS);

            // Wake and finish the newer half; their tickets must leave the ring.
            for (signal, _) in waiting.drain(half..) {
                signal.wake();
            }
            parked.take_woken();
            while parked.resume_one(|| {}) {}
            assert_eq!(
                parked.untrimmed.len(),
                half,
                "woken tickets must be removed from the untrimmed ring"
            );
            assert!(
                parked
                    .untrimmed
                    .iter()
                    .all(|t| parked.waiting.contains_key(t)),
                "no stale tickets may remain in the untrimmed ring"
            );

            // Parking `half` replacements fills the ring back to 16 without
            // prematurely evicting and trimming the surviving older half.
            for i in 0..half {
                park_one(
                    &mut parked,
                    &mut waiting,
                    &mut completed,
                    u8::try_from((100 + i) & 0xff).expect("masked to u8"),
                );
            }
            assert_eq!(parked.untrimmed.len(), MAX_UNTRIMMED_PARKED_TURNS);
            #[cfg(all(target_os = "linux", not(hew_asan)))]
            {
                let addrs: Vec<usize> = waiting.iter().map(|&(_, a)| a).collect();
                assert_eq!(
                    count_resident_pages(&addrs),
                    MAX_UNTRIMMED_PARKED_TURNS,
                    "live waiting turns must not be prematurely evicted by stale ring entries"
                );
            }

            for (signal, _) in waiting {
                signal.wake();
            }
            parked.take_woken();
            while parked.resume_one(|| {}) {}
            assert!(parked.waiting.is_empty());
            assert!(parked.untrimmed.is_empty());
            assert!(completed.iter().all(|f| f.load(Ordering::SeqCst)));
        })
        .join()
        .unwrap();
    }

    #[cfg(hew_stack_switch)]
    #[test]
    fn parked_turns_dirty_pooled_stack_reused_by_shallow_turn_trims_on_park() {
        std::thread::spawn(|| {
            let _sched_lock = SchedTestLock::acquire();
            // SAFETY: only this thread owns the deque and no actor is pushed.
            let (_local, stealer) = unsafe { WorkDeque::new() };
            let sched =
                Scheduler::new(vec![Parker::new()], vec![stealer], spin::DEFAULT_SPIN_LIMIT);
            let mut parked = ParkedTurns::new(&sched, 0);

            // 1. A deep turn runs, crosses the shallow limit and finishes
            // without parking, returning its dirty stack to the local pool.
            let mut first_bounds = None;
            let mut first_lowest = 0usize;
            let mut real_soft = 0usize;
            let turn1 = crate::fiber::run_turn(|_| {
                let bounds = crate::signal::stack::current();
                first_bounds = Some(bounds);
                let lowest = dirty_deep_fiber_pages(0x5A);
                first_lowest = lowest;
                assert_eq!(crate::stack_limit::trip_thread_slot(lowest), 0);
                real_soft = crate::stack_limit::thread_slot_value();
                assert!(real_soft < bounds.high - 16 * 1024);
            });
            assert!(matches!(turn1, crate::fiber::Turn::Finished));
            let first_bounds = first_bounds.expect("turn1 ran on a pooled stack");
            #[cfg(all(target_os = "linux", not(hew_asan)))]
            assert_eq!(
                count_resident_pages(&[first_lowest]),
                1,
                "dirty stack returned to the local pool still holds its deep page"
            );

            // 2. A completely shallow turn reuses that dirty stack from the
            // pool and parks. Because the flag lives on the stack, settle()
            // must trim it immediately instead of putting it on the ring.
            let sig2 = crate::turn_poll::test_wait_signal();
            let wait2 = Arc::clone(&sig2);
            let done2 = Arc::new(AtomicBool::new(false));
            let flag2 = Arc::clone(&done2);
            let turn2_bounds = Arc::new(std::sync::Mutex::new(None));
            let turn2_bounds_out = Arc::clone(&turn2_bounds);
            let turn2_slot = Arc::new(std::sync::atomic::AtomicUsize::new(0));
            let turn2_slot_out = Arc::clone(&turn2_slot);
            let turn2 = crate::fiber::run_turn(move |_| {
                *turn2_bounds_out.lock().unwrap() = Some(crate::signal::stack::current());
                turn2_slot_out.store(crate::stack_limit::thread_slot_value(), Ordering::SeqCst);
                assert!(crate::turn_poll::test_park_on_wait(&wait2));
                flag2.store(true, Ordering::SeqCst);
            });
            parked.settle(turn2);
            assert_eq!(
                *turn2_bounds.lock().unwrap(),
                Some(first_bounds),
                "turn2 must reuse turn1's dirty pooled stack"
            );
            assert_eq!(
                turn2_slot.load(Ordering::SeqCst),
                real_soft,
                "reusing a dirty stack starts with the real soft limit"
            );
            assert!(
                parked.untrimmed.is_empty(),
                "a dirty pooled stack reused by a shallow turn must trim immediately"
            );
            #[cfg(all(target_os = "linux", not(hew_asan)))]
            assert_eq!(
                count_resident_pages(&[first_lowest]),
                0,
                "dirty pages from turn1 must be discarded when turn2 parks"
            );

            sig2.wake();
            parked.take_woken();
            assert!(parked.resume_one(|| {}));
            assert!(done2.load(Ordering::SeqCst));

            // 3. After the trim cleared the stack's flag, a subsequent shallow
            // turn reuses the clean stack with the shallow watermark armed and
            // defers trimming on the ring.
            let sig3 = crate::turn_poll::test_wait_signal();
            let wait3 = Arc::clone(&sig3);
            let turn3_bounds = Arc::new(std::sync::Mutex::new(None));
            let turn3_bounds_out = Arc::clone(&turn3_bounds);
            let turn3_slot = Arc::new(std::sync::atomic::AtomicUsize::new(0));
            let turn3_slot_out = Arc::clone(&turn3_slot);
            let turn3 = crate::fiber::run_turn(move |_| {
                *turn3_bounds_out.lock().unwrap() = Some(crate::signal::stack::current());
                turn3_slot_out.store(crate::stack_limit::thread_slot_value(), Ordering::SeqCst);
                assert!(crate::turn_poll::test_park_on_wait(&wait3));
            });
            parked.settle(turn3);
            assert_eq!(*turn3_bounds.lock().unwrap(), Some(first_bounds));
            #[cfg(not(hew_asan))]
            {
                assert_eq!(
                    turn3_slot.load(Ordering::SeqCst),
                    first_bounds.high - 16 * 1024,
                    "trimmed stack must re-arm the shallow watermark"
                );
                assert_eq!(
                    parked.untrimmed.len(),
                    1,
                    "clean shallow turn must defer trimming on the ring"
                );
            }
            sig3.wake();
            parked.take_woken();
            assert!(parked.resume_one(|| {}));
        })
        .join()
        .unwrap();
    }

    #[cfg(all(hew_stack_switch, target_os = "linux", not(hew_asan)))]
    #[test]
    fn parked_turns_drop_trims_waiting_and_ready_turns() {
        std::thread::spawn(|| {
            let _sched_lock = SchedTestLock::acquire();
            // SAFETY: only this thread owns the deque and no actor is pushed.
            let (_local, stealer) = unsafe { WorkDeque::new() };
            let sched =
                Scheduler::new(vec![Parker::new()], vec![stealer], spin::DEFAULT_SPIN_LIMIT);
            let mut parked = ParkedTurns::new(&sched, 0);
            let mut addrs = Vec::new();
            let mut signals = Vec::new();

            for i in 0..2_u8 {
                let signal = crate::turn_poll::test_wait_signal();
                let wait_signal = Arc::clone(&signal);
                let lowest_slot = Arc::new(std::sync::atomic::AtomicUsize::new(0));
                let lowest_out = Arc::clone(&lowest_slot);
                let turn = crate::fiber::run_turn(move |_| {
                    lowest_out.store(dirty_deep_fiber_pages(i + 1), Ordering::SeqCst);
                    assert!(crate::turn_poll::test_park_on_wait(&wait_signal));
                });
                parked.settle(turn);
                addrs.push(lowest_slot.load(Ordering::SeqCst));
                signals.push(signal);
            }
            for i in 0..2_u8 {
                let lowest_slot = Arc::new(std::sync::atomic::AtomicUsize::new(0));
                let lowest_out = Arc::clone(&lowest_slot);
                let turn = crate::fiber::run_turn(move |_| {
                    lowest_out.store(dirty_deep_fiber_pages(i + 10), Ordering::SeqCst);
                    assert!(crate::fiber::park());
                });
                parked.settle(turn);
                addrs.push(lowest_slot.load(Ordering::SeqCst));
            }

            assert_eq!(count_resident_pages(&addrs), 4);
            drop(parked);
            assert_eq!(
                count_resident_pages(&addrs),
                0,
                "ParkedTurns::drop must trim every waiting and ready turn it leaves behind"
            );
            drop(signals);
        })
        .join()
        .unwrap();
    }

    /// A notifier skips the wake while a worker spins, so the spinner must
    /// take responsibility for the work: either it finds it while spinning, or
    /// its park's final probe (made after it leaves the spinning set) does.
    /// Once a worker takes work while more remains, it passes the skipped wake
    /// on to a parked peer.
    #[test]
    fn wake_skipped_for_a_spinner_is_observed_and_passed_on() {
        // Serialize with tests that install the global pre-park hook or read
        // the process-wide wake counter.
        let _sched_lock = SchedTestLock::acquire();
        // SAFETY: stealer handles only; nothing is pushed to these deques.
        let (local, own_stealer) = unsafe { WorkDeque::new() };
        // SAFETY: as above.
        let (_peer, peer_stealer) = unsafe { WorkDeque::new() };
        let sched = Scheduler::new(
            vec![Parker::new(), Parker::new()],
            vec![own_stealer, peer_stealer],
            spin::DEFAULT_SPIN_LIMIT,
        );
        sched.parkers[1].parked.store(true, Ordering::SeqCst);
        sched.parked_workers.store(1, Ordering::SeqCst);
        sched.spinning_workers.store(1, Ordering::SeqCst);
        let sentinel = ptr::NonNull::<()>::dangling().as_ptr();

        // Worker 0 spins; work arrives and the notifier skips waking peer 1.
        sched.global_queue.push(sentinel);
        assert_eq!(notify_parked_worker(&sched, 1), None);
        assert_eq!(
            sched.parkers[1].work_notifications.load(Ordering::Relaxed),
            0
        );

        // The spinner's budget runs out just as the work lands: it leaves the
        // spinning set and parks, and the final probe observes the work.
        sched.spinning_workers.fetch_sub(1, Ordering::SeqCst);
        assert_eq!(
            park_worker(&sched, 0, &local, true, &mut StallWatch::new(&sched)),
            WorkerParkOutcome::WorkAvailable,
            "the work whose wake was skipped must be seen by the final probe"
        );

        // Worker 0 takes one item while another remains: it wakes the parked peer.
        sched.global_queue.push(sentinel);
        wake_peer_if_work_remains(&sched);
        assert_eq!(
            sched.parkers[1].work_notifications.load(Ordering::Relaxed),
            1
        );

        // With nothing left to run, no peer is woken.
        while sched.global_queue.steal_batch_and_pop(&local).is_some() {}
        while local.pop().is_some() {}
        wake_peer_if_work_remains(&sched);
        assert_eq!(
            sched.parkers[1].work_notifications.load(Ordering::Relaxed),
            1
        );
    }

    /// Spinning is bounded per park, so an idle runtime costs no CPU. After a
    /// burst, every worker parks. While nothing is enqueued no wake is issued,
    /// and each worker finishes at most a park already under way and the one
    /// wake in flight when the burst ended (`parked_workers` counts a worker
    /// from just before its final probe until it runs again): every spin ends
    /// in a park, and nothing cycles.
    #[test]
    fn idle_runtime_stops_spinning_once_workers_park() {
        struct Ping(std::sync::Arc<std::sync::atomic::AtomicUsize>);
        impl crate::wake::scheduled::ReadyWork for Ping {
            fn poll(self: std::sync::Arc<Self>) {
                self.0.fetch_add(1, Ordering::SeqCst);
            }
        }
        let _rt = crate::runtime_test_guard();
        let _scheduler = RealSchedulerForTest::install();
        let sched = get_scheduler().expect("real scheduler installed");
        let polled = std::sync::Arc::new(std::sync::atomic::AtomicUsize::new(0));
        let episodes_before = spin::spin_episodes_total();
        for _ in 0..256 {
            enqueue_work(std::sync::Arc::new(Ping(std::sync::Arc::clone(&polled))));
        }
        wait_for("the burst to run", || polled.load(Ordering::SeqCst) == 256);
        let workers = sched.worker_count as u64;
        wait_for("every worker to park", || {
            sched.parkers.iter().all(|parker| {
                let _guard = parker.mutex.lock_or_recover();
                parker.parked.load(Ordering::SeqCst)
            }) && sched.parked_workers.load(Ordering::SeqCst) == workers
        });
        let episodes = spin::spin_episodes_total();
        if sched.spin_limit != 0 {
            assert!(
                episodes > episodes_before,
                "workers running out of work spin before parking"
            );
        }
        let parks = crate::observe::scheduler_parks_total();
        let wakes = crate::observe::scheduler_unparks_total();

        // Wake one worker with no work queued. Its next completed park is an
        // observable idle cycle. The scheduler must issue no work notifications
        // and each worker must finish its bounded spin before parking.
        let idle_worker = &sched.parkers[0];
        idle_worker.notify_one();
        wait_for("the idle worker to park again", || {
            crate::observe::scheduler_parks_total() > parks
                && idle_worker.parked.load(Ordering::SeqCst)
                && sched.parked_workers.load(Ordering::SeqCst) == workers
        });
        let spun = spin::spin_episodes_total() - episodes;
        let parked = crate::observe::scheduler_parks_total() - parks;
        assert_eq!(sched.parked_workers.load(Ordering::SeqCst), workers);
        assert_eq!(
            crate::observe::scheduler_unparks_total(),
            wakes,
            "an idle runtime issues no wakes"
        );
        assert!(
            spun <= parked && parked <= 2 * workers,
            "idle workers spun {spun} times and parked {parked} times; each may finish \
             only its in-flight park and wake, and every spin must end in a park"
        );

        // Every worker left the spinning set before parking, so a wake for new
        // work is not skipped on a stale spinner count.
        assert_eq!(sched.spinning_workers.load(Ordering::SeqCst), 0);
        enqueue_work(std::sync::Arc::new(Ping(std::sync::Arc::clone(&polled))));
        wait_for("a parked worker to wake for new work", || {
            polled.load(Ordering::SeqCst) == 257
        });
    }

    #[test]
    fn activate_skips_non_sleeping_actors() {
        for state in [HewActorState::Stopped, HewActorState::Idle] {
            let actor = stub_actor();
            actor.actor_state.store(state as i32, Ordering::Release);
            let ptr: *mut HewActor = (&raw const actor).cast_mut();

            activate_actor(ptr);

            assert_eq!(actor.actor_state.load(Ordering::Acquire), state as i32);
        }
    }

    /// What [`first_pick_of`] waits for.
    #[derive(Clone, Copy, PartialEq, Eq)]
    enum Wanted {
        GlobalActor,
        Task,
    }

    /// Drive `next_work` as a worker whose 1:1 handoff refills the LIFO slot
    /// before every pick and whose owner deque never runs dry. One actor waits
    /// on the global queue; `task_always_ready` and `global_always_ready`
    /// refill the task queue and the global queue after each pick. Returns the
    /// pick that first took the wanted item, or `None` after `limit` picks.
    fn first_pick_of(
        wanted: Wanted,
        task_always_ready: bool,
        global_always_ready: bool,
        limit: u32,
    ) -> Option<u32> {
        struct ReadyTask;
        impl crate::wake::scheduled::ReadyWork for ReadyTask {
            fn poll(self: std::sync::Arc<Self>) {}
        }

        let _sched = NoWorkerSchedulerForTest::install();
        let sched = get_scheduler().expect("worker-less scheduler installed");
        // SAFETY: the test thread owns this deque and stands in for its worker.
        let (local, _stealer) = unsafe { crate::deque::WorkDeque::new() };
        let _worker = CurrentWorkerDequeGuard::enter(&sched, 0, &local);
        let mut rng = Xorshift64::new(1);
        let mut pick = PickState::new(&sched);

        // Picks only move these pointers between queues; nothing activates
        // them, so they carry no queue references.
        let handoff = stub_actor();
        let backlog = stub_actor();
        let woken = stub_actor();
        let handoff_ptr: *mut HewActor = (&raw const handoff).cast_mut();
        let backlog_ptr: *mut HewActor = (&raw const backlog).cast_mut();
        let woken_ptr: *mut HewActor = (&raw const woken).cast_mut();

        local.push(backlog_ptr.cast());
        sched.global_queue.push(woken_ptr.cast());
        if task_always_ready {
            enqueue_work(std::sync::Arc::new(ReadyTask));
        }
        let mut found = None;
        for n in 1..=limit {
            sched.workers[0].lifo.store(handoff_ptr, Ordering::SeqCst);
            let taken = match next_work(&sched, 0, &local, &mut rng, &mut pick) {
                Some(Work::Actor(actor)) if actor == woken_ptr => Wanted::GlobalActor,
                Some(Work::Actor(actor)) => {
                    if actor == backlog_ptr {
                        local.push(actor.cast());
                    } else {
                        assert_eq!(actor, handoff_ptr);
                    }
                    continue;
                }
                Some(Work::Task(_)) => Wanted::Task,
                None => panic!("local work is always available"),
            };
            if taken == wanted {
                found = Some(n);
                break;
            }
            match taken {
                Wanted::GlobalActor if global_always_ready => {
                    sched.global_queue.push(woken_ptr.cast());
                }
                Wanted::Task if task_always_ready => {
                    enqueue_work(std::sync::Arc::new(ReadyTask));
                }
                _ => {}
            }
        }

        sched.workers[0]
            .lifo
            .store(ptr::null_mut(), Ordering::SeqCst);
        while local.pop().is_some() {}
        while sched.global_queue.steal().is_some() {}
        while pop_task(&sched).is_some() {}
        found
    }

    /// A global-queue actor is picked within `GLOBAL_QUEUE_INTERVAL` picks
    /// even while a 1:1 handoff keeps the LIFO slot full and the owner deque
    /// never runs dry. Without the tick it waits for all local work to drain.
    #[test]
    fn global_queue_is_picked_while_local_work_persists() {
        assert!(
            first_pick_of(Wanted::GlobalActor, false, false, GLOBAL_QUEUE_INTERVAL).is_some(),
            "the global queue must be polled while local work persists"
        );
    }

    /// A task that is ready at every pick does not take the global queue's
    /// turn at the tick, so the global actor still runs within one interval.
    #[test]
    fn global_queue_is_picked_while_a_task_is_always_ready() {
        assert!(
            first_pick_of(Wanted::GlobalActor, true, false, GLOBAL_QUEUE_INTERVAL).is_some(),
            "a task ready at every tick must not starve the global queue"
        );
    }

    /// The reverse: a global queue that never empties takes every tick, and
    /// a ready task still runs within one interval through the slot cap.
    #[test]
    fn task_runs_while_the_global_queue_never_empties() {
        assert!(
            first_pick_of(Wanted::Task, true, true, GLOBAL_QUEUE_INTERVAL).is_some(),
            "a global queue that never empties must not starve ready tasks"
        );
    }

    /// The owner serves its deque oldest first. Each pick here follows a turn
    /// that woke two actors: one takes the LIFO slot and the other joins the
    /// deque. An actor queued before that stream runs at the first slot cap;
    /// a newest-first deque hands back the latest wake every time instead.
    #[test]
    fn oldest_local_actor_runs_while_newer_wakes_keep_arriving() {
        let _sched = NoWorkerSchedulerForTest::install();
        let sched = get_scheduler().expect("worker-less scheduler installed");
        // SAFETY: the test thread owns this deque and stands in for its worker.
        let (local, _stealer) = unsafe { crate::deque::WorkDeque::new() };
        let _worker = CurrentWorkerDequeGuard::enter(&sched, 0, &local);
        let mut rng = Xorshift64::new(1);
        let mut pick = PickState::new(&sched);

        // Picks only move these pointers between queues; nothing activates
        // them, so they carry no queue references.
        let handoff = stub_actor();
        let victim = stub_actor();
        let chatter = stub_actor();
        let handoff_ptr: *mut HewActor = (&raw const handoff).cast_mut();
        let victim_ptr: *mut HewActor = (&raw const victim).cast_mut();
        let chatter_ptr: *mut HewActor = (&raw const chatter).cast_mut();

        local.push(victim_ptr.cast());
        let mut found = None;
        for n in 1..=4 * GLOBAL_QUEUE_INTERVAL {
            sched.workers[0].lifo.store(handoff_ptr, Ordering::SeqCst);
            local.push(chatter_ptr.cast());
            match next_work(&sched, 0, &local, &mut rng, &mut pick) {
                Some(Work::Actor(actor)) if actor == victim_ptr => {
                    found = Some(n);
                    break;
                }
                Some(Work::Actor(_)) => {}
                Some(Work::Task(_)) => panic!("no task was queued"),
                None => panic!("local work is always available"),
            }
        }

        sched.workers[0]
            .lifo
            .store(ptr::null_mut(), Ordering::SeqCst);
        while local.pop().is_some() {}
        while sched.global_queue.steal().is_some() {}
        assert_eq!(
            found,
            Some(MAX_LIFO_POLLS + 1),
            "the oldest local actor runs at the first slot cap"
        );
    }

    /// A two-worker scheduler with no threads; the test drives both workers.
    fn two_worker_scheduler() -> (Scheduler, WorkDeque, WorkDeque) {
        // SAFETY: the test owns both deques and stores only stack actors in them.
        let (local0, stealer0) = unsafe { WorkDeque::new() };
        // SAFETY: as above.
        let (local1, stealer1) = unsafe { WorkDeque::new() };
        let sched = Scheduler::new(
            vec![Parker::new(), Parker::new()],
            vec![stealer0, stealer1],
            0,
        );
        (sched, local0, local1)
    }

    /// Mark worker `id` parked as `park_worker` publishes it, so a wake
    /// notifies it.
    fn publish_parked(sched: &Scheduler, id: usize) {
        sched.parkers[id].parked.store(true, Ordering::SeqCst);
        sched.parked_mask.fetch_or(1 << id, Ordering::SeqCst);
        sched.parked_workers.store(1, Ordering::SeqCst);
    }

    /// A worker can park again before the notifier that woke it clears its
    /// mask bit, which leaves it asleep with the bit clear. Another worker's
    /// stale bit must not then hide it from the next wake.
    #[test]
    fn a_parked_worker_is_woken_after_a_late_clear_dropped_its_mask_bit() {
        let (sched, _local0, _local1) = two_worker_scheduler();
        // Worker 0 parked again; the late clear took its bit.
        sched.parkers[0].parked.store(true, Ordering::SeqCst);
        sched.parked_workers.store(1, Ordering::SeqCst);
        // Worker 1 was woken through its inbox and has not yet run.
        sched.parked_mask.fetch_or(1 << 1, Ordering::SeqCst);
        assert_eq!(notify_parked_worker(&sched, 1), Some(0));
        assert!(!sched.parkers[0].parked.load(Ordering::SeqCst));
    }

    /// A peer's run queue, its LIFO-slot occupant and its deque, is taken
    /// only when the peer's claim stood still for the whole interval, and
    /// exactly one of owner and taker gets each actor.
    #[test]
    fn stalled_peer_forfeits_its_run_queue_exactly_once() {
        let (sched, local0, local1) = two_worker_scheduler();
        let woken = stub_actor();
        let queued = stub_actor();
        let woken_ptr: *mut HewActor = (&raw const woken).cast_mut();
        let queued_ptr: *mut HewActor = (&raw const queued).cast_mut();
        let mut watch = StallWatch::new(&sched);

        // Worker 0's turn woke both; it starts a new turn within the
        // interval, so neither is stranded.
        let claim = ActivationClaim::new(&sched.workers[0].epoch);
        local0.push(queued_ptr.cast());
        sched.workers[0].lifo.store(woken_ptr, Ordering::SeqCst);
        watch.begin_interval(&sched);
        drop(claim);
        let claim = ActivationClaim::new(&sched.workers[0].epoch);
        assert_eq!(take_stalled_work(&sched, 1, &local1, &watch), None);
        assert_eq!(sched.workers[0].lifo.load(Ordering::SeqCst), woken_ptr);
        assert!(!local0.is_empty() && local1.is_empty());

        // The owner takes its own work first: nothing is left to steal.
        watch.begin_interval(&sched);
        let mut rng = Xorshift64::new(1);
        let mut owner_pick = PickState::new(&sched);
        for expected in [woken_ptr, queued_ptr] {
            assert!(matches!(
                next_work(&sched, 0, &local0, &mut rng, &mut owner_pick),
                Some(Work::Actor(actor)) if actor == expected
            ));
        }
        assert_eq!(take_stalled_work(&sched, 1, &local1, &watch), None);

        // A whole interval inside one turn: the taker gets both, once, and
        // the owner then finds its slot and deque empty.
        local0.push(queued_ptr.cast());
        sched.workers[0].lifo.store(woken_ptr, Ordering::SeqCst);
        watch.begin_interval(&sched);
        assert_eq!(
            take_stalled_work(&sched, 1, &local1, &watch),
            Some(woken_ptr)
        );
        assert_eq!(local1.pop().map(<*mut ()>::cast), Some(queued_ptr));
        assert_eq!(take_stalled_work(&sched, 1, &local1, &watch), None);
        assert!(sched.workers[0].lifo.load(Ordering::SeqCst).is_null());
        assert!(local0.is_empty() && local1.is_empty());
        drop(claim);
    }

    /// How a busy worker keeps busy without ever searching its peers.
    #[derive(Clone, Copy)]
    enum Busy {
        /// Each turn wakes a partner into the LIFO slot.
        Handoff,
        /// Its own deque never runs dry.
        Backlog,
    }

    /// Drive worker 1 busy in `busy` while worker 0's turn has stood still
    /// for a watch interval, with one actor in its slot and three in its
    /// deque. Returns the stranded actors and those worker 1 took from it.
    fn stalled_queue_taken_while(busy: Busy) -> (Vec<*mut HewActor>, Vec<*mut HewActor>) {
        let (sched, local0, local1) = two_worker_scheduler();
        let own = stub_actor();
        let occupant = stub_actor();
        let queued = [stub_actor(), stub_actor(), stub_actor()];
        let own_ptr: *mut HewActor = (&raw const own).cast_mut();
        let occupant_ptr: *mut HewActor = (&raw const occupant).cast_mut();
        let mut stranded: Vec<*mut HewActor> = queued
            .iter()
            .map(|actor| ptr::from_ref(actor).cast_mut())
            .collect();

        // Worker 0's turn woke four actors and then blocked: the last one
        // holds its slot, the earlier ones wait in its deque.
        let claim = ActivationClaim::new(&sched.workers[0].epoch);
        for &actor in &stranded {
            local0.push(actor.cast());
        }
        sched.workers[0].lifo.store(occupant_ptr, Ordering::SeqCst);
        stranded.push(occupant_ptr);

        let mut rng = Xorshift64::new(1);
        let mut pick = PickState::new(&sched);
        pick.watch.begin_interval(&sched);
        // The interval has run out: start it in the past rather than wait.
        pick.watch.began = Instant::now()
            .checked_sub(STALL_INTERVAL * 2)
            .expect("the monotonic clock reaches back two intervals");
        if matches!(busy, Busy::Backlog) {
            local1.push(own_ptr.cast());
        }
        let mut taken = Vec::new();
        for _ in 0..GLOBAL_QUEUE_INTERVAL * 4 {
            if matches!(busy, Busy::Handoff) {
                sched.workers[1].lifo.store(own_ptr, Ordering::SeqCst);
            }
            match next_work(&sched, 1, &local1, &mut rng, &mut pick) {
                Some(Work::Actor(actor)) if actor == own_ptr => {
                    if matches!(busy, Busy::Backlog) {
                        local1.push(actor.cast());
                    }
                }
                Some(Work::Actor(actor)) => taken.push(actor),
                Some(Work::Task(_)) => panic!("no task was queued"),
                None => panic!("worker 1 always has its own work"),
            }
            if taken.len() == stranded.len() {
                break;
            }
        }
        sched.workers[1]
            .lifo
            .store(ptr::null_mut(), Ordering::SeqCst);
        while sched.global_queue.steal().is_some() {}
        while local1.pop().is_some() {}
        assert!(sched.workers[0].lifo.load(Ordering::SeqCst).is_null());
        assert!(local0.is_empty());
        drop(claim);
        stranded.sort_unstable();
        taken.sort_unstable();
        (stranded, taken)
    }

    /// A worker that never parks or searches its peers, because a 1:1
    /// handoff refills its LIFO slot at every pick, takes a stalled peer's
    /// whole run queue at its fairness ticks.
    #[test]
    fn handoff_worker_takes_a_stalled_peers_run_queue_at_its_tick() {
        let (stranded, taken) = stalled_queue_taken_while(Busy::Handoff);
        assert_eq!(taken, stranded, "the stalled peer's slot and deque run");
    }

    /// The same for a worker whose own deque never runs dry.
    #[test]
    fn backlogged_worker_takes_a_stalled_peers_run_queue_at_its_tick() {
        let (stranded, taken) = stalled_queue_taken_while(Busy::Backlog);
        assert_eq!(taken, stranded, "the stalled peer's slot and deque run");
    }

    /// A slot store that finds no watcher wakes exactly one parked worker to
    /// become one; a pending request or a held watch does not wake again,
    /// and neither suppresses the wake for an actor moved to the deque.
    #[test]
    fn first_slot_store_wakes_one_parked_worker_to_watch() {
        let _sched_lock = SchedTestLock::acquire();
        let (sched, local0, _local1) = two_worker_scheduler();
        let _worker = CurrentWorkerDequeGuard::enter(&sched, 0, &local0);
        let first = stub_actor();
        let second = stub_actor();
        let first_ptr: *mut HewActor = (&raw const first).cast_mut();
        let second_ptr: *mut HewActor = (&raw const second).cast_mut();
        let enqueue = |actor: *mut HewActor| {
            // SAFETY: the stack actors outlive every queue reference here.
            sched_enqueue_owned_inner(&sched, unsafe { SchedulerQueueEntry::retain(actor) });
        };
        let take_slot = || {
            let actor = sched.workers[0]
                .lifo
                .swap(ptr::null_mut(), Ordering::SeqCst);
            assert!(!actor.is_null());
            // SAFETY: taking the occupant transfers its queue reference.
            unsafe { release_scheduler_queue_ref(actor) };
        };
        let notifications = || sched.parkers[1].work_notifications.load(Ordering::Relaxed);

        publish_parked(&sched, 1);
        enqueue(first_ptr);
        assert_eq!(notifications(), 1, "no watcher: the store wakes one worker");
        assert_eq!(sched.watcher.load(Ordering::SeqCst), WATCH_REQUESTED);

        take_slot();
        publish_parked(&sched, 1);
        enqueue(first_ptr);
        assert_eq!(notifications(), 1, "a pending request does not wake again");

        take_slot();
        sched.watcher.store(WATCH_HELD, Ordering::SeqCst);
        enqueue(first_ptr);
        assert_eq!(notifications(), 1, "a held watch covers the slot");

        enqueue(second_ptr);
        assert_eq!(
            notifications(),
            2,
            "the actor moved to the stealable deque still wakes a peer"
        );
        take_slot();
        let moved = local0
            .pop()
            .expect("the earlier occupant moved to the deque");
        assert_eq!(moved.cast::<HewActor>(), first_ptr);
        // SAFETY: popping transfers the entry's queue reference.
        unsafe { release_scheduler_queue_ref(moved.cast()) };
        assert_eq!(first.send_pin_count.load(Ordering::Acquire), 0);
        assert_eq!(second.send_pin_count.load(Ordering::Acquire), 0);
    }

    /// A worker that parks while a peer's slot is occupied parks for one
    /// watch interval, then takes the occupant whose owner stood still.
    #[test]
    fn parking_worker_watches_and_takes_a_stranded_peer_slot() {
        let _sched_lock = SchedTestLock::acquire();
        let (sched, _local0, local1) = two_worker_scheduler();
        let woken = stub_actor();
        let woken_ptr: *mut HewActor = (&raw const woken).cast_mut();
        let claim = ActivationClaim::new(&sched.workers[0].epoch);
        sched.workers[0].lifo.store(woken_ptr, Ordering::SeqCst);

        let mut pick = PickState::new(&sched);
        assert_eq!(
            park_worker(&sched, 1, &local1, true, &mut pick.watch),
            WorkerParkOutcome::Watched
        );
        assert!(pick.watch.holding);
        assert_eq!(sched.watcher.load(Ordering::SeqCst), WATCH_HELD);
        assert_eq!(sched.parked_workers.load(Ordering::SeqCst), 0);

        let mut rng = Xorshift64::new(1);
        assert!(matches!(
            next_work(&sched, 1, &local1, &mut rng, &mut pick),
            Some(Work::Actor(actor)) if actor == woken_ptr
        ));
        release_slot_watch(&sched, 1, &mut pick.watch);
        assert_eq!(sched.watcher.load(Ordering::SeqCst), WATCH_NONE);
        drop(claim);
    }

    /// A park does not begin a new watch interval. A watcher woken for other
    /// work more often than once an interval would otherwise never look, and
    /// the actor in a stalled peer's slot would wait out the stall.
    #[test]
    fn parking_again_keeps_the_watch_interval_running() {
        let _sched_lock = SchedTestLock::acquire();
        let (sched, _local0, local1) = two_worker_scheduler();
        let woken = stub_actor();
        let woken_ptr: *mut HewActor = (&raw const woken).cast_mut();
        let claim = ActivationClaim::new(&sched.workers[0].epoch);
        sched.workers[0].lifo.store(woken_ptr, Ordering::SeqCst);

        // Worker 1 has watched for two intervals, woken each time for other
        // work, and now parks again.
        let mut pick = PickState::new(&sched);
        pick.watch.began = Instant::now()
            .checked_sub(STALL_INTERVAL * 2)
            .expect("the monotonic clock reaches back two intervals");
        let parked = AtomicBool::new(false);
        let outcome = std::thread::scope(|scope| {
            // Another wake arrives as soon as worker 1 waits: the notifier
            // takes the parker mutex only once the waiter has released it.
            scope.spawn(|| {
                while !parked.load(Ordering::SeqCst) {
                    if sched.parkers[1].parked.load(Ordering::SeqCst) {
                        sched.parkers[1].notify_one_if_parked();
                        return;
                    }
                    std::hint::spin_loop();
                }
            });
            let outcome = park_worker(&sched, 1, &local1, true, &mut pick.watch);
            parked.store(true, Ordering::SeqCst);
            outcome
        });
        assert_eq!(
            outcome,
            WorkerParkOutcome::Watched,
            "an interval that has already run out is due at once"
        );
        let mut rng = Xorshift64::new(1);
        assert!(matches!(
            next_work(&sched, 1, &local1, &mut rng, &mut pick),
            Some(Work::Actor(actor)) if actor == woken_ptr
        ));
        release_slot_watch(&sched, 1, &mut pick.watch);
        drop(claim);
    }

    /// A woken worker counts itself parked until it leaves its wait, yet it
    /// runs again with nothing else happening. A stall check that took it for
    /// asleep reported a stop still finishing under load as one that nothing
    /// could finish.
    #[test]
    fn a_woken_worker_still_in_its_wait_can_progress() {
        let _rt = crate::runtime_test_guard();
        let _scheduler = RealSchedulerForTest::install_with_workers(2);
        let sched = get_scheduler().expect("real scheduler installed");
        let deadline = Instant::now() + Duration::from_secs(10);
        while !all_asleep(&sched) {
            assert!(Instant::now() < deadline, "the idle workers park");
            thread::sleep(Duration::from_millis(1));
        }
        assert!(!worker_awake());

        // Wake worker 0 as a notifier does, and hold its mutex so that it
        // cannot leave the wait.
        let parker = &sched.parkers[0];
        let held = parker.mutex.lock_or_recover();
        parker.parked.store(false, Ordering::SeqCst);
        parker.cond.notify_one();
        assert_eq!(
            sched.parked_workers.load(Ordering::SeqCst),
            2,
            "the woken worker has yet to leave its wait"
        );
        assert!(worker_awake());
        assert!(crate::shutdown::can_progress());
        drop(held);
    }

    /// The slot watcher counts itself parked through the interval it waits
    /// out, and runs again when the interval ends: the scheduler is not
    /// asleep while it holds the role.
    #[test]
    fn a_held_slot_watch_keeps_the_scheduler_awake() {
        let (sched, _local0, _local1) = two_worker_scheduler();
        for id in 0..2 {
            sched.parkers[id].parked.store(true, Ordering::SeqCst);
        }
        sched.parked_workers.store(2, Ordering::SeqCst);
        assert!(all_asleep(&sched));
        sched.watcher.store(WATCH_HELD, Ordering::SeqCst);
        assert!(!all_asleep(&sched));
    }

    /// A worker counts itself parked before it looks at its inbox a last time.
    /// A turn woken just before that runs with nothing else happening, so a
    /// peer that parks meanwhile has not found a program that cannot finish.
    #[test]
    fn a_woken_turn_in_a_parking_workers_inbox_keeps_the_scheduler_awake() {
        let (sched, _local0, _local1) = two_worker_scheduler();
        let inbox = &sched.workers[1].inbox;
        inbox.open(Arc::new(|| {}));
        inbox.deliver(7);
        for id in 0..2 {
            sched.parkers[id].parked.store(true, Ordering::SeqCst);
        }
        sched.parked_workers.store(2, Ordering::SeqCst);
        assert!(!all_asleep(&sched));
        assert_eq!(inbox.take_woken(), [7]);
        assert!(all_asleep(&sched));
    }

    /// With nothing to watch a parker does not take the role, and it settles
    /// a request so the next slot store asks again; a request whose peer is
    /// still inside its claim is taken.
    #[test]
    fn slot_watch_is_taken_only_while_there_is_something_to_watch() {
        let (sched, _local0, _local1) = two_worker_scheduler();
        let mut watch = StallWatch::new(&sched);
        assert!(!keep_or_take_slot_watch(&sched, 1, &mut watch));
        assert_eq!(sched.watcher.load(Ordering::SeqCst), WATCH_NONE);

        sched.watcher.store(WATCH_REQUESTED, Ordering::SeqCst);
        assert!(!keep_or_take_slot_watch(&sched, 1, &mut watch));
        assert_eq!(sched.watcher.load(Ordering::SeqCst), WATCH_NONE);

        let claim = ActivationClaim::new(&sched.workers[0].epoch);
        sched.watcher.store(WATCH_REQUESTED, Ordering::SeqCst);
        assert!(keep_or_take_slot_watch(&sched, 1, &mut watch));
        assert!(watch.holding);
        assert_eq!(sched.watcher.load(Ordering::SeqCst), WATCH_HELD);

        // The holder keeps the role while the peer is inside a claim, and
        // gives it up once nothing is left to watch.
        assert!(keep_or_take_slot_watch(&sched, 1, &mut watch));
        drop(claim);
        assert!(!keep_or_take_slot_watch(&sched, 1, &mut watch));
        assert!(!watch.holding);
        assert_eq!(sched.watcher.load(Ordering::SeqCst), WATCH_NONE);
    }

    /// End to end on real workers: an actor wakes a peer and then blocks
    /// outside the runtime until that peer has run, as a turn blocked in an
    /// unmarked foreign call would. The woken peer sits in the blocked
    /// worker's LIFO slot; only the slot watcher can run it.
    #[test]
    fn turn_blocked_outside_the_runtime_does_not_strand_the_actor_it_woke() {
        static PEER: AtomicPtr<HewActor> = AtomicPtr::new(ptr::null_mut());
        static PEER_RAN: (Mutex<bool>, Condvar) = (Mutex::new(false), Condvar::new());
        static BLOCKER_DONE: (Mutex<Option<bool>>, Condvar) = (Mutex::new(None), Condvar::new());
        const GUARD: Duration = Duration::from_secs(10);

        unsafe extern "C-unwind" fn wake_peer_then_block(
            _ctx: *mut crate::execution_context::HewExecutionContext,
            _state: *mut c_void,
            _msg_type: i32,
            _data: *mut c_void,
            _size: usize,
            _borrow_mode: i32,
        ) -> *mut c_void {
            sched_enqueue(PEER.load(Ordering::Acquire));
            let (ran, changed) = &PEER_RAN;
            let (guard, wait) = changed
                .wait_timeout_while(ran.lock_or_recover(), GUARD, |ran| !*ran)
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            drop(guard);
            let (done, finished) = &BLOCKER_DONE;
            *done.lock_or_recover() = Some(!wait.timed_out());
            finished.notify_all();
            ptr::null_mut()
        }

        unsafe extern "C-unwind" fn record_run(
            _ctx: *mut crate::execution_context::HewExecutionContext,
            _state: *mut c_void,
            _msg_type: i32,
            _data: *mut c_void,
            _size: usize,
            _borrow_mode: i32,
        ) -> *mut c_void {
            let (ran, changed) = &PEER_RAN;
            *ran.lock_or_recover() = true;
            changed.notify_all();
            ptr::null_mut()
        }

        struct MailboxGuard(*mut mailbox::HewMailbox);
        impl Drop for MailboxGuard {
            fn drop(&mut self) {
                // SAFETY: owned exclusively after `_scheduler` joins workers.
                unsafe { mailbox::hew_mailbox_free(self.0) };
            }
        }
        let new_mailbox = || {
            // SAFETY: fresh mailbox, freed by its guard after the workers join.
            let mailbox = unsafe { mailbox::hew_mailbox_new() };
            assert!(!mailbox.is_null());
            // SAFETY: `mailbox` is live and the empty payload has no ownership.
            let sent = unsafe { mailbox::hew_mailbox_send(mailbox, 1, ptr::null_mut(), 0) };
            assert_eq!(sent, 0);
            MailboxGuard(mailbox)
        };

        let _rt = crate::runtime_test_guard();
        *PEER_RAN.0.lock_or_recover() = false;
        *BLOCKER_DONE.0.lock_or_recover() = None;
        let blocker_mailbox = new_mailbox();
        let peer_mailbox = new_mailbox();
        // Declared before `_scheduler` so the workers join before the actors
        // and their mailboxes leave scope, even during a panic unwind.
        let mut peer = stub_actor();
        peer.id = 0x51A7_0002;
        peer.dispatch = Some(record_run);
        peer.mailbox = peer_mailbox.0.cast();
        peer.actor_state
            .store(HewActorState::Runnable as i32, Ordering::Release);
        let mut blocker = stub_actor();
        blocker.id = 0x51A7_0001;
        blocker.dispatch = Some(wake_peer_then_block);
        blocker.mailbox = blocker_mailbox.0.cast();
        blocker
            .actor_state
            .store(HewActorState::Runnable as i32, Ordering::Release);
        PEER.store((&raw mut peer).cast(), Ordering::Release);

        let scheduler = RealSchedulerForTest::install();
        if get_scheduler()
            .expect("real scheduler installed")
            .worker_count
            < 2
        {
            // One worker has no peer to run the woken actor.
            PEER.store(ptr::null_mut(), Ordering::Release);
            drop(scheduler);
            return;
        }
        sched_enqueue((&raw mut blocker).cast());

        let (done, finished) = &BLOCKER_DONE;
        let (outcome, _) = finished
            .wait_timeout_while(done.lock_or_recover(), GUARD * 2, |done| done.is_none())
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let saw_peer = *outcome;
        drop(outcome);
        drop(scheduler);
        PEER.store(ptr::null_mut(), Ordering::Release);
        assert_eq!(
            saw_peer,
            Some(true),
            "the actor woken by a blocked turn must run on another worker"
        );
    }

    /// End to end on two real workers with no idle one to watch: a turn wakes
    /// two actors and then blocks outside the runtime until both have run,
    /// while the other worker runs a 1:1 send handoff that refills its LIFO
    /// slot at every pick. The first woken actor waits in the blocked
    /// worker's deque and the second in its slot; only the busy worker's
    /// fairness tick can take them.
    mod blocked_turn_beside_a_busy_worker {
        use super::*;

        const GUARD: Duration = Duration::from_secs(10);
        const UNBOUND: usize = usize::MAX;
        static BLOCKER: AtomicPtr<HewActor> = AtomicPtr::new(ptr::null_mut());
        static WOKEN: [AtomicPtr<HewActor>; 2] = [
            AtomicPtr::new(ptr::null_mut()),
            AtomicPtr::new(ptr::null_mut()),
        ];
        static HANDOFF: [AtomicPtr<HewActor>; 2] = [
            AtomicPtr::new(ptr::null_mut()),
            AtomicPtr::new(ptr::null_mut()),
        ];
        static STOP: AtomicBool = AtomicBool::new(false);
        static HANDOFF_TURNS: AtomicU64 = AtomicU64::new(0);
        static PROGRESS: (Mutex<Option<Progress>>, Condvar) = (Mutex::new(None), Condvar::new());

        #[derive(Default)]
        struct Progress {
            blocker_worker: Option<usize>,
            handoff_running: bool,
            /// The worker each woken actor ran on.
            woken_ran_on: Vec<usize>,
            /// Handoff turns while the woken actors waited.
            handoff_turns_meanwhile: u64,
            blocker_done: Option<bool>,
        }

        fn current_worker() -> usize {
            let bound = CURRENT_WORKER.with(std::cell::Cell::get);
            if bound.local.is_null() {
                UNBOUND
            } else {
                bound.id
            }
        }

        fn update(change: impl FnOnce(&mut Progress)) {
            let (progress, changed) = &PROGRESS;
            change(
                progress
                    .lock_or_recover()
                    .get_or_insert_with(Progress::default),
            );
            changed.notify_all();
        }

        /// Wait until `ready` holds; `false` if `limit` ran out first.
        fn wait_for(limit: Duration, ready: impl Fn(&Progress) -> bool) -> bool {
            let (progress, changed) = &PROGRESS;
            let (_guard, wait) = changed
                .wait_timeout_while(progress.lock_or_recover(), limit, |progress| {
                    !progress.as_ref().is_some_and(&ready)
                })
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            !wait.timed_out()
        }

        fn send(actor: &AtomicPtr<HewActor>) {
            // SAFETY: every actor here outlives the workers, which join
            // before the actors leave scope.
            unsafe { actor::hew_actor_send(actor.load(Ordering::Acquire), 1, ptr::null_mut(), 0) };
        }

        unsafe extern "C-unwind" fn wake_two_then_block(
            _ctx: *mut crate::execution_context::HewExecutionContext,
            _state: *mut c_void,
            _msg_type: i32,
            _data: *mut c_void,
            _size: usize,
            _borrow_mode: i32,
        ) -> *mut c_void {
            update(|progress| progress.blocker_worker = Some(current_worker()));
            if wait_for(GUARD, |progress| progress.handoff_running) {
                let turns = HANDOFF_TURNS.load(Ordering::SeqCst);
                // The first wake takes this worker's LIFO slot; the second
                // takes it over and moves the first to the deque.
                send(&WOKEN[0]);
                send(&WOKEN[1]);
                let ran = wait_for(GUARD, |progress| progress.woken_ran_on.len() == 2);
                let turns = HANDOFF_TURNS.load(Ordering::SeqCst) - turns;
                update(|progress| {
                    progress.handoff_turns_meanwhile = turns;
                    progress.blocker_done = Some(ran);
                });
            } else {
                update(|progress| progress.blocker_done = Some(false));
            }
            ptr::null_mut()
        }

        unsafe extern "C-unwind" fn record_run(
            _ctx: *mut crate::execution_context::HewExecutionContext,
            _state: *mut c_void,
            _msg_type: i32,
            _data: *mut c_void,
            _size: usize,
            _borrow_mode: i32,
        ) -> *mut c_void {
            update(|progress| progress.woken_ran_on.push(current_worker()));
            ptr::null_mut()
        }

        /// Each turn of one handoff actor sends to the other.
        unsafe extern "C-unwind" fn hand_off(
            _ctx: *mut crate::execution_context::HewExecutionContext,
            _state: *mut c_void,
            _msg_type: i32,
            _data: *mut c_void,
            _size: usize,
            _borrow_mode: i32,
        ) -> *mut c_void {
            if HANDOFF_TURNS.fetch_add(1, Ordering::SeqCst) == 0 {
                update(|progress| progress.handoff_running = true);
            }
            let me = actor::hew_actor_self();
            let to = if me == HANDOFF[0].load(Ordering::Acquire) {
                &HANDOFF[1]
            } else {
                &HANDOFF[0]
            };
            if !STOP.load(Ordering::SeqCst) {
                send(to);
            }
            ptr::null_mut()
        }

        struct MailboxGuard(*mut mailbox::HewMailbox);

        impl Drop for MailboxGuard {
            fn drop(&mut self) {
                // SAFETY: owned exclusively after the scheduler joins workers.
                unsafe { mailbox::hew_mailbox_free(self.0) };
            }
        }

        fn idle_actor(
            id: u64,
            dispatch: crate::internal::types::HewDispatchFn,
        ) -> (HewActor, MailboxGuard) {
            // SAFETY: fresh mailbox, freed by its guard after the workers join.
            let mailbox = MailboxGuard(unsafe { mailbox::hew_mailbox_new() });
            assert!(!mailbox.0.is_null());
            let mut actor = stub_actor();
            actor.id = id;
            actor.dispatch = Some(dispatch);
            actor.mailbox = mailbox.0.cast();
            actor
                .actor_state
                .store(HewActorState::Idle as i32, Ordering::Release);
            (actor, mailbox)
        }

        #[test]
        fn busy_worker_runs_the_queue_of_a_turn_blocked_outside_the_runtime() {
            let _rt = crate::runtime_test_guard();
            *PROGRESS.0.lock_or_recover() = Some(Progress::default());
            STOP.store(false, Ordering::SeqCst);
            HANDOFF_TURNS.store(0, Ordering::SeqCst);
            // Declared before the scheduler so the workers join before the
            // actors and their mailboxes leave scope, even during an unwind.
            let mut blocker = idle_actor(0x51A7_0011, wake_two_then_block);
            let mut woken = [
                idle_actor(0x51A7_0012, record_run),
                idle_actor(0x51A7_0013, record_run),
            ];
            let mut handoff = [
                idle_actor(0x51A7_0014, hand_off),
                idle_actor(0x51A7_0015, hand_off),
            ];
            BLOCKER.store((&raw mut blocker.0).cast(), Ordering::Release);
            for (slot, (actor, _)) in WOKEN.iter().zip(&mut woken) {
                slot.store(ptr::from_mut(actor), Ordering::Release);
            }
            for (slot, (actor, _)) in HANDOFF.iter().zip(&mut handoff) {
                slot.store(ptr::from_mut(actor), Ordering::Release);
            }

            let scheduler = RealSchedulerForTest::install_with_workers(2);
            assert_eq!(
                get_scheduler().map(|sched| sched.worker_count),
                Some(2),
                "the test needs exactly one worker besides the blocked one"
            );
            // Publish the stubs as a spawn does, so held-pointer sends pin them.
            for actor in WOKEN.iter().chain(&HANDOFF).chain([&BLOCKER]) {
                // SAFETY: each stub is fully initialized and not yet tracked.
                assert!(unsafe {
                    crate::lifetime::live_actors::track_test_actor(actor.load(Ordering::Acquire))
                });
            }
            send(&BLOCKER);
            let blocker_running = wait_for(GUARD, |progress| progress.blocker_worker.is_some());
            // The blocked worker cannot run the handoff, so the other one does.
            send(&HANDOFF[0]);
            // The blocker gives up after its own guards, so this outlasts them.
            let finished =
                blocker_running && wait_for(GUARD * 3, |progress| progress.blocker_done.is_some());
            STOP.store(true, Ordering::SeqCst);
            let progress = PROGRESS
                .0
                .lock_or_recover()
                .take()
                .expect("progress recorded");
            // Untrack before cleanup, which would otherwise free the stubs.
            for actor in WOKEN.iter().chain(&HANDOFF).chain([&BLOCKER]) {
                assert!(crate::lifetime::live_actors::untrack_actor(
                    actor.load(Ordering::Acquire)
                ));
            }
            drop(scheduler);
            for actor in WOKEN.iter().chain(&HANDOFF).chain([&BLOCKER]) {
                actor.store(ptr::null_mut(), Ordering::Release);
            }

            assert!(finished, "the blocked turn finished within its guard");
            assert_eq!(
                progress.blocker_done,
                Some(true),
                "the actors a blocked turn woke must run on the busy worker"
            );
            let blocker_worker = progress.blocker_worker.expect("the blocker ran");
            assert!(
                progress
                    .woken_ran_on
                    .iter()
                    .all(|&worker| worker != blocker_worker && worker != UNBOUND),
                "both woken actors ran on the other worker: {:?} vs {blocker_worker}",
                progress.woken_ran_on
            );
            assert!(
                progress.handoff_turns_meanwhile > 0,
                "the other worker stayed busy with its handoff"
            );
        }
    }

    /// `enqueue_resume` on a `Suspended` actor CASes it to `Runnable` and
    /// pushes it onto the global queue — the wake edge for a parked
    /// continuation, structurally the dual of the `Sleeping → Runnable`
    /// sleeper-drain re-enqueue.
    #[test]
    fn enqueue_resume_wakes_suspended_actor() {
        let sched = NoWorkerSchedulerForTest::install();
        let actor = TrackedTestActor::install(stub_actor());
        actor
            .actor_state
            .store(HewActorState::Suspended as i32, Ordering::Release);
        // Park a (non-null sentinel) handle so the wake edge sees a published
        // slot rather than the FG3 mid-park window. A bare sentinel is fine:
        // enqueue_resume only reads the slot for null-ness, it never resumes.
        actor.suspended_cont.store(
            ptr::null_mut::<u8>().wrapping_add(1).cast(),
            Ordering::Release,
        );
        actor.cont_tag.store(
            crate::internal::types::ContTag::Parked as i32,
            Ordering::Release,
        );
        let actor_ptr = actor.ptr();

        // SAFETY: actor is live (tracked) for this scope; sentinel handle is
        // never resumed.
        unsafe { enqueue_resume_pinned(actor_ptr, ptr::null_mut()) };

        assert_eq!(
            actor.actor_state.load(Ordering::Acquire),
            HewActorState::Runnable as i32,
            "enqueue_resume must CAS Suspended -> Runnable"
        );
        assert_eq!(
            sched.pop_global(),
            Some(actor_ptr),
            "the woken actor must be enqueued exactly once"
        );
    }

    /// `enqueue_resume` must not dereference or wake a caller actor that has
    /// already been freed (untracked from `LIVE_ACTORS`). A `Suspended` caller
    /// parked on a reply channel is torn down first, then the callee's
    /// orphan-retire reply path fires `enqueue_resume` on the stale pointer;
    /// the registry-liveness guard must drop the wake.
    #[test]
    fn enqueue_resume_drops_wake_for_freed_caller() {
        let sched = NoWorkerSchedulerForTest::install();
        let actor = TrackedTestActor::install(stub_actor());
        // The caller is parked: Suspended with a published (sentinel) handle.
        actor
            .actor_state
            .store(HewActorState::Suspended as i32, Ordering::Release);
        actor.suspended_cont.store(
            ptr::null_mut::<u8>().wrapping_add(1).cast(),
            Ordering::Release,
        );
        actor.cont_tag.store(
            crate::internal::types::ContTag::Parked as i32,
            Ordering::Release,
        );
        let actor_ptr = actor.ptr();

        // Teardown ordering: the caller is freed (untracked) BEFORE the late
        // reply fires. The box still exists in this test (so a buggy deref would
        // read live-but-logically-dead memory rather than crash), but the actor
        // is no longer tracked — exactly the production window where
        // `cleanup_all_actors` already drained the registry.
        actor.untrack();

        // SAFETY: `actor_ptr` is a stale (untracked) pointer; `enqueue_resume`
        // must reject it via the registry check rather than dereference it.
        unsafe { enqueue_resume_pinned(actor_ptr, ptr::null_mut()) };

        assert_eq!(
            actor.actor_state.load(Ordering::Acquire),
            HewActorState::Suspended as i32,
            "a freed (untracked) caller must NOT be CAS'd to Runnable"
        );
        assert_eq!(
            sched.pop_global(),
            None,
            "a wake targeting a freed caller must enqueue nothing"
        );
        assert!(
            !crate::coro_exec::take_pending_wake(&actor),
            "a freed caller must not record a pending wake either"
        );
    }

    /// The positive control for the block-send admission wake: a producer that
    /// parked on a full bounded mailbox is resumed when the consumer frees a
    /// slot. Its refusal sibling below reincarnates before the wake, so only
    /// this test shows the wake edge firing at all.
    #[test]
    fn blocked_sender_wake_resumes_the_registering_incarnation() {
        let _guard = crate::runtime_test_guard();
        let sched = NoWorkerSchedulerForTest::install();
        let sender = crate::test_actor::TrackedTestActor::install_parked();

        // SAFETY: this test exclusively owns the bounded mailbox and slot.
        let mailbox = unsafe {
            crate::mailbox::hew_mailbox_new_with_policy(
                1,
                crate::internal::types::HewOverflowPolicy::Block,
            )
        };
        assert!(!mailbox.is_null());
        assert_eq!(
            // SAFETY: mailbox and payload are valid for the complete copying call.
            unsafe { crate::mailbox::hew_mailbox_send(mailbox, 1, ptr::null_mut(), 0) },
            0
        );
        let slot = crate::read_slot::hew_read_slot_new();
        let (rc, _id) =
            // SAFETY: sender, mailbox, and slot remain live until the waiter is resolved.
            unsafe {
                crate::mailbox::mailbox_await_send(
                    mailbox,
                    2,
                    ptr::null_mut(),
                    0,
                    sender.ptr(),
                    slot,
                )
            };
        assert_eq!(
            rc,
            crate::mailbox::MAILBOX_AWAIT_SEND_SUSPEND,
            "a full bounded Block mailbox must park the producer"
        );

        // Freeing the queue slot admits the waiter and resolves its wake.
        // SAFETY: this test is the mailbox's sole consumer.
        let first = unsafe { crate::mailbox::hew_mailbox_try_recv(mailbox) };
        assert!(!first.is_null());
        // SAFETY: dequeue transferred ownership of the first node.
        unsafe { crate::mailbox::hew_msg_node_free(first) };

        assert_eq!(
            // SAFETY: the test holds the creator ref on the slot.
            unsafe { crate::read_slot::hew_read_slot_status(slot) },
            crate::read_slot::ReadStatus::Data as i32,
            "admission must deposit capacity readiness before waking"
        );
        crate::test_actor::assert_woken(&sched, &sender, "blocked-sender");

        // SAFETY: this test is still the mailbox's sole consumer.
        let second = unsafe { crate::mailbox::hew_mailbox_try_recv(mailbox) };
        assert!(!second.is_null(), "the parked send must have been admitted");
        // SAFETY: this test owns the admitted node, slot, and mailbox.
        unsafe {
            crate::mailbox::hew_msg_node_free(second);
            crate::read_slot::hew_read_slot_free(slot);
            crate::mailbox::mailbox_close(mailbox);
            crate::mailbox::hew_mailbox_free(mailbox);
        }
    }

    /// A blocked sender wake carries the incarnation that registered, not the
    /// allocation address. The hook destroys that sender after readiness is
    /// deposited, then deterministically placement-allocates a fresh suspended
    /// actor at the exact same address before wake resolution. Pointer-only
    /// liveness wakes the replacement; identity resolution must refuse it.
    #[test]
    fn blocked_sender_wake_refuses_reused_actor_address() {
        let _guard = crate::runtime_test_guard();
        let sched = NoWorkerSchedulerForTest::install();
        let sender_stub = stub_actor();
        let sender = TrackedTestActor::install(sender_stub);
        let sender_ptr = sender.ptr();
        let sender_id = sender.id;

        // SAFETY: this test exclusively owns the bounded mailbox and slot.
        let mailbox = unsafe {
            crate::mailbox::hew_mailbox_new_with_policy(
                1,
                crate::internal::types::HewOverflowPolicy::Block,
            )
        };
        assert!(!mailbox.is_null());
        assert_eq!(
            // SAFETY: mailbox and payload are valid for the complete copying call.
            unsafe { crate::mailbox::hew_mailbox_send(mailbox, 1, ptr::null_mut(), 0) },
            0
        );
        let slot = crate::read_slot::hew_read_slot_new();
        let (rc, _id) =
            // SAFETY: sender, mailbox, and slot remain live until the waiter is resolved.
            unsafe {
                crate::mailbox::mailbox_await_send(mailbox, 2, ptr::null_mut(), 0, sender_ptr, slot)
            };
        assert_eq!(rc, crate::mailbox::MAILBOX_AWAIT_SEND_SUSPEND);

        assert!(
            BLOCKED_SENDER_REINCARNATION
                .compare_exchange(
                    ptr::null_mut(),
                    sender_ptr,
                    Ordering::AcqRel,
                    Ordering::Acquire,
                )
                .is_ok(),
            "blocked sender reincarnation target already installed"
        );
        let _hook = crate::mailbox::BlockedSenderPreWakeHookGuard::install(
            sender_id,
            reincarnate_blocked_sender_at_same_address,
        );

        // Dequeue removes the waiter and deposits readiness before the hook
        // destroys/reuses the sender allocation and releases wake resolution.
        // SAFETY: this test is the mailbox's sole consumer.
        let first = unsafe { crate::mailbox::hew_mailbox_try_recv(mailbox) };
        assert!(!first.is_null());
        // SAFETY: dequeue transferred ownership of the first node.
        unsafe { crate::mailbox::hew_msg_node_free(first) };

        assert_eq!(sender.ptr(), sender_ptr, "the allocation address is reused");
        assert_ne!(sender.id, sender_id, "the replacement has a fresh identity");
        assert_eq!(
            sender.actor_state.load(Ordering::Acquire),
            HewActorState::Suspended as i32,
            "the replacement incarnation must not be resumed"
        );
        assert_eq!(
            sched.pop_global(),
            None,
            "no scheduler entry may be minted for the replacement incarnation"
        );

        // SAFETY: this test is still the mailbox's sole consumer.
        let second = unsafe { crate::mailbox::hew_mailbox_try_recv(mailbox) };
        assert!(!second.is_null());
        // SAFETY: this test owns the admitted node, slot, and mailbox.
        unsafe {
            crate::mailbox::hew_msg_node_free(second);
            crate::read_slot::hew_read_slot_free(slot);
            crate::mailbox::mailbox_close(mailbox);
            crate::mailbox::hew_mailbox_free(mailbox);
        }
    }

    /// The same UAF guard exercised through the full reply path: a reply
    /// published on a channel whose parked-waiter caller has been freed
    /// (untracked) must reach `enqueue_resume`, find the caller dead, and drop
    /// the wake — never deref the stale `caller_actor`. This mirrors the
    /// orphan-retire teardown (`hew_reply_channel_retire_orphaned_ask_sender_ref`)
    /// the callee mailbox runs while a caller is gone.
    #[test]
    fn reply_to_freed_parked_waiter_drops_wake() {
        let _guard = crate::runtime_test_guard();
        let sched = NoWorkerSchedulerForTest::install();
        let actor = TrackedTestActor::install(stub_actor());
        actor
            .actor_state
            .store(HewActorState::Suspended as i32, Ordering::Release);
        actor.suspended_cont.store(
            ptr::null_mut::<u8>().wrapping_add(1).cast(),
            Ordering::Release,
        );
        actor.cont_tag.store(
            crate::internal::types::ContTag::Parked as i32,
            Ordering::Release,
        );
        let actor_ptr = actor.ptr();

        let ch = crate::reply_channel::hew_reply_channel_new();
        let payload = 99_i64;
        // SAFETY: `ch` is a fresh live channel; retain the sender ref the reply
        // consumes; arm the parked-waiter BEFORE the caller is freed (the
        // production order: set_parked_waiter happens-before the ask submit).
        unsafe {
            crate::reply_channel::hew_reply_channel_retain(ch);
            crate::reply_channel::hew_reply_channel_set_parked_waiter(ch, actor_ptr);
        }

        // Free (untrack) the caller while the reply is still in flight.
        actor.untrack();

        // SAFETY: the reply fires on a channel whose `caller_actor` is now stale;
        // the deposit + wake must not deref the freed caller.
        unsafe {
            let delivered = crate::reply_channel::hew_reply(
                ch,
                (&raw const payload).cast_mut().cast(),
                std::mem::size_of::<i64>(),
            );
            assert!(
                delivered,
                "the reply still deposits its value on the channel"
            );
        }

        assert_eq!(
            actor.actor_state.load(Ordering::Acquire),
            HewActorState::Suspended as i32,
            "the reply must not revive a freed caller"
        );
        assert_eq!(
            sched.pop_global(),
            None,
            "a reply to a freed parked waiter must enqueue nothing"
        );

        // The value sits on `ch`; drain + free so the test leaks nothing.
        // SAFETY: the test still holds a channel reference.
        unsafe {
            let v = crate::reply_channel::hew_reply_wait(ch).cast::<i64>();
            assert!(!v.is_null());
            crate::mem::buf_free(v.cast());
            crate::reply_channel::hew_reply_channel_free(ch);
        }
    }

    /// `enqueue_resume` is fail-closed: a terminal (`Stopped`) actor is never
    /// enqueued — the CAS fails and the actor stays terminal, mirroring the
    /// `Idle → Runnable` waker discipline that closes the use-after-free window.
    #[test]
    fn enqueue_resume_fail_closed_on_terminal_actor() {
        let sched = NoWorkerSchedulerForTest::install();
        // Tracked (live in the registry) but TERMINAL — so this exercises the
        // state-CAS fail-closed arm, not the registry-liveness drop.
        let actor = TrackedTestActor::install(stub_actor());
        actor
            .actor_state
            .store(HewActorState::Stopped as i32, Ordering::Release);
        actor.suspended_cont.store(
            ptr::null_mut::<u8>().wrapping_add(1).cast(),
            Ordering::Release,
        );
        let actor_ptr = actor.ptr();

        // SAFETY: actor is live (tracked); terminal so it is never resumed/enqueued.
        unsafe { enqueue_resume_pinned(actor_ptr, ptr::null_mut()) };

        assert_eq!(
            actor.actor_state.load(Ordering::Acquire),
            HewActorState::Stopped as i32,
            "a terminal actor must not be revived by a wake"
        );
        assert_eq!(
            sched.pop_global(),
            None,
            "a terminal actor must never be enqueued"
        );
    }

    /// Wake-routing net: `enqueue_resume` resolves the scheduler it enqueues
    /// on through `get_scheduler()` → `rt_default()`, which `enter()` does
    /// not reroute. A wake for an actor owned by a
    /// NON-default runtime would silently land on the default runtime's
    /// scheduler, so the net traps BEFORE the mis-routed enqueue. The DEFAULT
    /// control is the existing `enqueue_resume_wakes_suspended_actor` — a default
    /// actor enqueues without tripping the net — so single-runtime behaviour is
    /// unchanged.
    #[test]
    fn enqueue_resume_traps_on_foreign_runtime_wake() {
        let sched = NoWorkerSchedulerForTest::install();
        // A tracked, parked, Suspended actor stamped to a non-default runtime.
        let mut stub = stub_actor();
        stub.runtime_id = crate::runtime_id::RuntimeId(1);
        let actor = TrackedTestActor::install(stub);
        actor
            .actor_state
            .store(HewActorState::Suspended as i32, Ordering::Release);
        // Park a (non-null sentinel) handle so the wake edge sees a published
        // slot rather than the FG3 mid-park window; the sentinel is never resumed.
        actor.suspended_cont.store(
            ptr::null_mut::<u8>().wrapping_add(1).cast(),
            Ordering::Release,
        );
        actor.cont_tag.store(
            crate::internal::types::ContTag::Parked as i32,
            Ordering::Release,
        );
        let actor_ptr = actor.ptr();

        let trapped = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            // SAFETY: actor is live (tracked) for this scope; the sentinel handle
            // is never resumed. The trap fires after the registry lock is
            // released, so it does not poison the live-actor registry.
            unsafe { enqueue_resume_pinned(actor_ptr, ptr::null_mut()) };
        }));
        assert!(
            trapped.is_err(),
            "waking a non-default-runtime actor through the un-rerouted default scheduler must TRAP"
        );
        assert_eq!(
            sched.pop_global(),
            None,
            "the trap must fire BEFORE the mis-routed enqueue — nothing reaches the queue"
        );
    }

    /// FG3: a wake that fires before the park publishes a handle (the
    /// `suspended_cont` slot is still null) is RECORDED via `pending_wake`
    /// rather than lost, so the suspend edge can re-enqueue it.
    #[test]
    fn enqueue_resume_mid_park_records_pending_wake() {
        let _sched = NoWorkerSchedulerForTest::install();
        let actor = TrackedTestActor::install(stub_actor());
        // Park not yet published: state not Suspended, slot null.
        actor
            .actor_state
            .store(HewActorState::Running as i32, Ordering::Release);
        let actor_ptr = actor.ptr();

        // SAFETY: actor is live (tracked); null slot means no handle is ever
        // resumed.
        unsafe { enqueue_resume_pinned(actor_ptr, ptr::null_mut()) };

        assert!(
            crate::coro_exec::take_pending_wake(&actor),
            "a wake in the park window must be recorded, not lost (FG3)"
        );
    }

    /// Stale-wake guard: a direct delivery (successful `Suspended → Runnable`
    /// CAS) must CONSUME the `pending_wake` marker, not leave it set.
    ///
    /// This pins the exact interleaving of the fabricated-timeout race: a
    /// readiness source's `enqueue_resume` loads a null `suspended_cont`
    /// mid-park and marks `pending_wake`; the park publishes `Suspended` and
    /// its FG3 drain runs FIRST (finds no marker yet); the source then marks,
    /// re-checks, sees `Suspended`, and wins the CAS — delivering directly with
    /// the marker unconsumed. The test enters `enqueue_resume` with that exact
    /// pre-state (parked + marker set) and asserts the delivery consumes the
    /// marker. A surviving marker would re-enqueue a wake with no readiness
    /// behind it at the next park, and a resumed `select` would fabricate a
    /// timeout while its event sat queued.
    #[test]
    fn enqueue_resume_direct_delivery_consumes_pending_marker() {
        let sched = NoWorkerSchedulerForTest::install();
        let actor = TrackedTestActor::install(stub_actor());
        // Fully parked: Suspended, published (sentinel) handle, Parked tag.
        actor
            .actor_state
            .store(HewActorState::Suspended as i32, Ordering::Release);
        actor.suspended_cont.store(
            ptr::null_mut::<u8>().wrapping_add(1).cast(),
            Ordering::Release,
        );
        actor.cont_tag.store(
            crate::internal::types::ContTag::Parked as i32,
            Ordering::Release,
        );
        // The unconsumed marker: recorded by this wake's own mid-park mark
        // (the park's FG3 drain already ran and missed it).
        crate::coro_exec::mark_pending_wake(&actor);
        let actor_ptr = actor.ptr();

        // SAFETY: actor is live (tracked); the sentinel handle is never resumed
        // (no worker thread exists under NoWorkerSchedulerForTest).
        unsafe { enqueue_resume_pinned(actor_ptr, ptr::null_mut()) };

        assert_eq!(
            actor.actor_state.load(Ordering::Acquire),
            HewActorState::Runnable as i32,
            "the direct delivery must win the Suspended -> Runnable CAS"
        );
        assert_eq!(
            sched.pop_global(),
            Some(actor_ptr),
            "the woken actor must be enqueued exactly once"
        );
        assert!(
            !crate::coro_exec::take_pending_wake(&actor),
            "a direct delivery must consume the pending marker — a surviving \
             marker is a STALE wake for the actor's next park (the \
             fabricated-timeout race)"
        );
    }

    /// Stale-wake guard, CAS-lose direction: a wake that loses the
    /// `Suspended → Runnable` CAS to an ALREADY-`Runnable` actor must NOT
    /// record a pending marker.
    ///
    /// This pins the duplicate-marker interleaving: the waker marks
    /// `pending_wake` mid-park; the park publishes `Suspended` and its FG3
    /// drain consumes the marker and re-enqueues (state now `Runnable`); the
    /// waker's CAS then loses. The old unconditional re-mark created a second
    /// marker with no readiness behind it — the same stale wake the
    /// direct-delivery consume closes. The wake is already delivered: the
    /// drain's `AcqRel` swap reading the waker's Release mark orders the
    /// readiness deposit before the drain's enqueue, so nothing is lost by
    /// not marking. The test enters `enqueue_resume` with the drain's exact
    /// post-state (parked handle, `Runnable`, marker already consumed) and
    /// asserts no marker is recorded and no second enqueue occurs.
    #[test]
    fn enqueue_resume_cas_lose_to_runnable_does_not_mark() {
        let sched = NoWorkerSchedulerForTest::install();
        let actor = TrackedTestActor::install(stub_actor());
        // The drain's post-state: handle parked, marker consumed, and the
        // actor already `Runnable` (the drain won and enqueued).
        actor
            .actor_state
            .store(HewActorState::Runnable as i32, Ordering::Release);
        actor.suspended_cont.store(
            ptr::null_mut::<u8>().wrapping_add(1).cast(),
            Ordering::Release,
        );
        actor.cont_tag.store(
            crate::internal::types::ContTag::Parked as i32,
            Ordering::Release,
        );
        let actor_ptr = actor.ptr();

        // SAFETY: actor is live (tracked); the sentinel handle is never
        // resumed (no worker thread exists under NoWorkerSchedulerForTest).
        unsafe { enqueue_resume_pinned(actor_ptr, ptr::null_mut()) };

        assert_eq!(
            sched.pop_global(),
            None,
            "a lost CAS must not enqueue a second delivery"
        );
        assert!(
            !crate::coro_exec::take_pending_wake(&actor),
            "losing the CAS to Runnable must not record a marker — the \
             delivery already in flight covers this wake, and a recorded \
             marker is a stale wake for the actor's next park"
        );
    }

    /// The park completing inside the waker's CAS-fail → mark gap: publish
    /// `Suspended` (the lifecycle park's `Idle → Suspended` win), then run the
    /// one-shot drain, which finds NO marker — the waker's mark has not landed
    /// yet. This is steps 3-4 of the lost-wake interleaving, forced into the
    /// exact window via `ENQUEUE_RESUME_CAS_FAIL_HOOK`.
    fn park_completes_inside_cas_fail_gap(actor: *mut HewActor) {
        // SAFETY: the test owns the tracked actor for the whole call.
        let a = unsafe { &*actor };
        a.actor_state
            .compare_exchange(
                HewActorState::Idle as i32,
                HewActorState::Suspended as i32,
                Ordering::AcqRel,
                Ordering::Acquire,
            )
            .expect("the park must win Idle -> Suspended inside the gap");
        assert!(
            !crate::coro_exec::take_pending_wake(a),
            "the park's one-shot drain runs BEFORE the waker's mark and \
             must find no marker (that ordering IS the lost-wake window)"
        );
    }

    /// Lifecycle-park lost-wake guard: the exact 5-step strand interleaving,
    /// forced deterministically.
    ///
    /// (1) the lifecycle park stores the handle, state still `Idle`; (2) the
    /// waker loads the non-null handle and its `Suspended → Runnable` CAS
    /// FAILS observing `Idle`; (3-4) the park wins `Idle → Suspended` and
    /// runs its ONE-SHOT drain, finding no marker (both forced into the
    /// CAS-fail → mark gap by the hook); (5) the waker's mark lands AFTER
    /// the only drain that could have consumed it. Without the post-mark
    /// re-check + CAS retry the actor strands `Suspended` with a set marker
    /// and the one-shot wake hangs until an unrelated wake happens by. The
    /// retry must deliver: `Runnable`, enqueued exactly once, marker
    /// consumed.
    #[test]
    fn enqueue_resume_mark_after_drain_retries_and_delivers() {
        let sched = NoWorkerSchedulerForTest::install();
        let actor = TrackedTestActor::install(stub_actor());
        // Step 1: the lifecycle park's window — handle stored, state Idle.
        actor
            .actor_state
            .store(HewActorState::Idle as i32, Ordering::Release);
        actor.suspended_cont.store(
            ptr::null_mut::<u8>().wrapping_add(1).cast(),
            Ordering::Release,
        );
        actor.cont_tag.store(
            crate::internal::types::ContTag::Parked as i32,
            Ordering::Release,
        );
        let actor_ptr = actor.ptr();

        // Steps 2-5 with the park completion (3-4) forced into the gap.
        let _hook = EnqueueResumeCasFailHookGuard::install(park_completes_inside_cas_fail_gap);
        // SAFETY: actor is live (tracked); the sentinel handle is never
        // resumed (no worker thread exists under NoWorkerSchedulerForTest).
        unsafe { enqueue_resume_pinned(actor_ptr, ptr::null_mut()) };

        assert_eq!(
            actor.actor_state.load(Ordering::Acquire),
            HewActorState::Runnable as i32,
            "the retry must win Suspended -> Runnable — a Suspended actor \
             here is the stranded lost wake"
        );
        assert_eq!(
            sched.pop_global(),
            Some(actor_ptr),
            "the retry must enqueue the delivery exactly once"
        );
        assert_eq!(sched.pop_global(), None, "no duplicate enqueue");
        assert!(
            !crate::coro_exec::take_pending_wake(&actor),
            "the retry's delivery must consume the marker it recorded — a \
             surviving marker is the stale wake for the actor's next park"
        );
    }

    #[test]
    fn enqueue_resume_rechecks_each_competing_park_cycle() {
        static RETRIES: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
        fn another_activation(actor: *mut HewActor) {
            if RETRIES.fetch_add(1, Ordering::SeqCst) == 0 {
                // A competing pending-wake drain enqueued and resumed the actor
                // after our Suspended recheck but before our retry CAS.
                // SAFETY: the test retains this tracked actor across the hook.
                let actor = unsafe { &*actor };
                actor
                    .actor_state
                    .store(HewActorState::Idle as i32, Ordering::Release);
                let _ = crate::coro_exec::take_pending_wake(actor);
            }
        }
        struct ResetRetry;
        impl Drop for ResetRetry {
            fn drop(&mut self) {
                crate::activation::ENQUEUE_RESUME_RETRY_HOOK.access(|hook| *hook = None);
            }
        }
        let sched = NoWorkerSchedulerForTest::install();
        let actor = TrackedTestActor::install(stub_actor());
        actor
            .suspended_cont
            .store(ptr::dangling_mut::<u8>().cast(), Ordering::Release);
        actor
            .actor_state
            .store(HewActorState::Idle as i32, Ordering::Release);
        RETRIES.store(0, Ordering::SeqCst);
        crate::activation::ENQUEUE_RESUME_RETRY_HOOK
            .access(|hook| *hook = Some(another_activation));
        let _reset = ResetRetry;
        let _hook = EnqueueResumeCasFailHookGuard::install(park_completes_inside_cas_fail_gap);
        // SAFETY: tracked actor; the sentinel continuation is never resumed.
        unsafe { enqueue_resume_pinned(actor.ptr(), ptr::null_mut()) };
        assert_eq!(RETRIES.load(Ordering::SeqCst), 2);
        assert_eq!(
            actor.actor_state.load(Ordering::Acquire),
            HewActorState::Runnable as i32
        );
        assert_eq!(sched.pop_global(), Some(actor.ptr()));
        assert_eq!(sched.pop_global(), None);
        assert!(!crate::coro_exec::take_pending_wake(&actor));
    }

    /// A reply to a channel whose waiter is a PARKED
    /// CONTINUATION wakes the caller actor via `enqueue_resume` (CAS
    /// Suspended -> Runnable + enqueue), NOT the condvar. The resumed
    /// continuation reads the now-ready value on its resume edge.
    #[test]
    fn reply_to_parked_waiter_enqueues_resume() {
        // Serialize against tests that read the process-wide reply-channel
        // counter (actor::tests::native_ask_*). Acquire the channel-counter
        // guard BEFORE installing the scheduler (the actor tests' lock order).
        let _guard = crate::runtime_test_guard();
        let sched = NoWorkerSchedulerForTest::install();
        let actor = TrackedTestActor::install(stub_actor());
        // The caller is parked: Suspended with a published (sentinel) handle.
        actor
            .actor_state
            .store(HewActorState::Suspended as i32, Ordering::Release);
        actor.suspended_cont.store(
            ptr::null_mut::<u8>().wrapping_add(1).cast(),
            Ordering::Release,
        );
        actor.cont_tag.store(
            crate::internal::types::ContTag::Parked as i32,
            Ordering::Release,
        );
        let actor_ptr = actor.ptr();

        let ch = crate::reply_channel::hew_reply_channel_new();
        let payload = 42_i64;
        // SAFETY: `ch` is a fresh live channel; retain for the sender ref the
        // reply consumes; `actor_ptr` is live (tracked) for this scope.
        unsafe {
            crate::reply_channel::hew_reply_channel_retain(ch);
            crate::reply_channel::hew_reply_channel_set_parked_waiter(ch, actor_ptr);
            let delivered = crate::reply_channel::hew_reply(
                ch,
                (&raw const payload).cast_mut().cast(),
                std::mem::size_of::<i64>(),
            );
            assert!(delivered, "reply to a parked waiter must deliver the value");
        }

        assert_eq!(
            actor.actor_state.load(Ordering::Acquire),
            HewActorState::Runnable as i32,
            "a parked-continuation reply must wake the caller via enqueue_resume"
        );
        assert_eq!(
            sched.pop_global(),
            Some(actor_ptr),
            "the woken caller actor must be enqueued exactly once"
        );

        // The value is held on `ch` for the resume edge to read; drain + free.
        // SAFETY: `ch` is still live (the test holds the waiter reference).
        unsafe {
            let v = crate::reply_channel::hew_reply_wait(ch).cast::<i64>();
            assert!(!v.is_null(), "the reply value must be readable on resume");
            assert_eq!(*v, 42, "the resumed caller binds the CORRECT reply value");
            crate::mem::buf_free(v.cast());
            crate::reply_channel::hew_reply_channel_free(ch);
        }
    }

    /// A reply to a channel with NO parked waiter (a foreign/main-thread
    /// condvar ask) does NOT touch the scheduler queue; the condvar wakes the
    /// foreign thread.
    #[test]
    fn reply_to_condvar_waiter_does_not_enqueue() {
        // Serialize against the process-wide reply-channel counter (see the
        // parked-waiter test above) — guard before installing the scheduler.
        let _guard = crate::runtime_test_guard();
        let sched = NoWorkerSchedulerForTest::install();

        let ch = crate::reply_channel::hew_reply_channel_new();
        let payload = 7_i64;
        // SAFETY: `ch` is a fresh live channel; retain for the sender ref. No
        // `set_parked_waiter` -> `caller_actor` stays null (condvar path).
        unsafe {
            crate::reply_channel::hew_reply_channel_retain(ch);
            let delivered = crate::reply_channel::hew_reply(
                ch,
                (&raw const payload).cast_mut().cast(),
                std::mem::size_of::<i64>(),
            );
            assert!(delivered, "condvar reply must still deliver the value");
        }

        assert!(
            sched.pop_global().is_none(),
            "a condvar-waiter reply must not enqueue any actor (E6 foreign-thread path)"
        );

        // SAFETY: `ch` is still live; the value was deposited on the fast path.
        unsafe {
            let v = crate::reply_channel::hew_reply_wait(ch).cast::<i64>();
            assert!(!v.is_null());
            assert_eq!(*v, 7);
            crate::mem::buf_free(v.cast());
            crate::reply_channel::hew_reply_channel_free(ch);
        }
    }

    /// The SUSPEND edge parks a scratch continuation, publishes `Suspended`,
    /// and does NOT re-enqueue (no pending wake) — the worker is freed. The
    /// per-cont tag is `Parked` and the slot carries the handle (the resume
    /// re-entry discriminator).
    #[test]
    fn park_suspended_activation_publishes_suspended_and_parks_cont() {
        let sched = NoWorkerSchedulerForTest::install();
        let actor = stub_actor();
        actor
            .actor_state
            .store(HewActorState::Running as i32, Ordering::Release);
        let actor_ptr: *mut HewActor = (&raw const actor).cast_mut();

        let frame = crate::coro_exec::test_support::ScratchFrameOwner::new(2);
        let handle = frame.handle();

        // SAFETY: actor owned by this frame; scratch handle is live.
        let parked = unsafe { park_suspended_activation(actor_ptr, handle) };
        assert!(parked, "park must succeed from Running with an Empty tag");

        assert_eq!(
            actor.actor_state.load(Ordering::Acquire),
            HewActorState::Suspended as i32,
            "suspend edge publishes Suspended"
        );
        assert_eq!(
            actor.suspended_cont.load(Ordering::Acquire),
            handle,
            "the handle is parked for the resume re-entry"
        );
        assert_eq!(
            actor.cont_tag.load(Ordering::Acquire),
            crate::internal::types::ContTag::Parked as i32
        );
        assert!(
            sched.pop_global().is_none(),
            "no pending wake -> the worker is freed without re-enqueue"
        );

        // Clean up the parked scratch frame.
        // SAFETY: parked handle is live and not yet destroyed.
        assert!(unsafe { crate::coro_exec::destroy_parked(&actor) }.is_ok());
    }

    #[test]
    fn incoming_context_survives_checked_resume() {
        use crate::coro_exec::test_support::{ScratchFrame, ScratchFrameOwner};
        use crate::execution_context::{HewExecutionContext, TestExecutionContext};

        unsafe extern "C-unwind" fn inspect(frame: *mut c_void) {
            // SAFETY: this activation owns the installed context and parked frame.
            unsafe {
                let context = &*crate::execution_context::current_context();
                let actor = &*context.actor;
                let invocation = actor.checked_invocation.load(Ordering::Acquire);
                let mut incoming = crate::tracing::HewTraceContext::default();
                crate::call_metadata::hew_call_trace(&raw mut incoming);
                (*frame.cast::<ScratchFrame>()).resumes.store(
                    u32::from(
                        context.trace.trace_id_hi == 9
                            && context.trace.trace_id_lo == 13
                            && context.trace.span_id == 23
                            && context.trace.parent_span_id == 17
                            && incoming == crate::call_metadata::fixture(7).trace
                            && context.incoming == crate::call_metadata::fixture(7),
                    ),
                    Ordering::Release,
                );
                crate::actor_native::hew_actor_coro_finish(invocation.cast(), ptr::null_mut());
                (*frame.cast::<ScratchFrame>()).resume = None;
            }
        }

        let _runtime = crate::runtime_test_guard();
        let _recording = crate::tracing::tracing_test_guard();
        let enabled = crate::tracing::hew_trace_is_enabled();
        crate::tracing::hew_trace_enable(0);
        let actor = stub_actor();
        actor
            .actor_state
            .store(HewActorState::Running as i32, Ordering::Release);
        let actor_ptr = (&raw const actor).cast_mut();
        let frame = ScratchFrameOwner::new(1);
        {
            let _context = TestExecutionContext::install(HewExecutionContext {
                actor: actor_ptr,
                incoming: crate::call_metadata::fixture(7),
                trace: crate::tracing::HewTraceContext {
                    trace_id_hi: 9,
                    trace_id_lo: 13,
                    span_id: 23,
                    parent_span_id: 17,
                    flags: 0,
                },
                ..HewExecutionContext::default()
            });
            // SAFETY: the activation exclusively owns this invocation and frame.
            unsafe {
                crate::actor_native::hew_actor_coro_state_new();
                (*frame.handle().cast::<ScratchFrame>()).resume = Some(inspect);
                assert!(park_suspended_activation(actor_ptr, frame.handle()));
            }
        }
        actor
            .actor_state
            .store(HewActorState::Runnable as i32, Ordering::Release);
        activate_actor(actor_ptr);
        crate::tracing::hew_trace_enable(enabled);
        assert_eq!(frame.resumes.load(Ordering::Acquire), 1, "resumed trace");
        assert_eq!(frame.destroyed.load(Ordering::Acquire), 1);
    }

    #[test]
    fn resumed_checked_crash_preserves_message_identity_after_invocation_cleanup() {
        unsafe extern "C-unwind" fn fail_after_resume(frame: *mut c_void) {
            let context = crate::execution_context::current_context();
            // SAFETY: the test owns this active actor, invocation and scratch frame.
            unsafe {
                let actor = &*(*context).actor;
                let invocation = actor.checked_invocation.load(Ordering::Acquire);
                crate::actor_native::hew_actor_coro_finish(
                    invocation.cast(),
                    crate::fault::hew_fault_new(212),
                );
                (*frame.cast::<crate::coro_exec::test_support::ScratchFrame>()).resume = None;
            }
        }

        let _runtime = crate::runtime_test_guard();
        let actor = stub_actor();
        actor
            .actor_state
            .store(HewActorState::Running as i32, Ordering::Release);
        let actor_ptr = (&raw const actor).cast_mut();
        let (_ready, waker) = crate::wake::blocking::Readiness::new();
        let frame = crate::coro_exec::test_support::ScratchFrameOwner::new(1);
        // SAFETY: the test publishes one invocation and one parked frame, both
        // exclusively owned by the activation driven below.
        unsafe {
            let invocation =
                crate::coro_state::hew_coro_state_new(waker.descriptor(), ptr::null_mut());
            (*invocation).execution_mut().actor_message_type = 71;
            actor
                .checked_invocation
                .store(invocation.cast(), Ordering::Release);
            (*frame
                .handle()
                .cast::<crate::coro_exec::test_support::ScratchFrame>())
            .resume = Some(fail_after_resume);
            assert!(park_suspended_activation(actor_ptr, frame.handle()));
        }
        actor
            .actor_state
            .store(HewActorState::Runnable as i32, Ordering::Release);
        activate_actor(actor_ptr);
        let report = crate::crash::last_crash().expect("the crash was recorded");
        assert_eq!(report.actor.id, actor.id);
        assert_eq!(report.actor.msg_type, 71);
        assert_eq!(report.code, 212);
        assert!(actor.checked_invocation.load(Ordering::Acquire).is_null());
        assert_eq!(frame.destroyed.load(Ordering::Acquire), 1);
    }

    /// Full seed round-trip through `activate_actor`: park a scratch cont that
    /// completes on its 2nd resume, wake it twice, and assert the resume
    /// re-entry drives it to Ready and destroys it exactly once — the actor
    /// settles to Idle and the slot is nulled (FG1/FG4).
    #[test]
    fn activate_resumes_parked_cont_to_ready_and_destroys_once() {
        let _g = SCHED_TEST_MUTEX
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let actor = stub_actor();
        actor
            .actor_state
            .store(HewActorState::Running as i32, Ordering::Release);
        let actor_ptr: *mut HewActor = (&raw const actor).cast_mut();

        // Scratch frame: Ready on the 2nd resume.
        let frame = crate::coro_exec::test_support::ScratchFrameOwner::new(2);
        let handle = frame.handle();

        // SAFETY: actor owned; scratch handle live.
        assert!(unsafe { park_suspended_activation(actor_ptr, handle) });
        assert_eq!(
            actor.actor_state.load(Ordering::Acquire),
            HewActorState::Suspended as i32
        );

        // First wake + activate: resume #1 -> Pending -> re-parked Suspended.
        actor
            .actor_state
            .store(HewActorState::Runnable as i32, Ordering::Release);
        activate_actor(actor_ptr);
        assert_eq!(
            actor.actor_state.load(Ordering::Acquire),
            HewActorState::Suspended as i32,
            "Pending resume re-parks the actor as Suspended"
        );
        assert_eq!(
            frame.resumes.load(Ordering::Acquire),
            1,
            "exactly one resume on the first activation"
        );
        assert_eq!(
            actor.cont_tag.load(Ordering::Acquire),
            crate::internal::types::ContTag::Parked as i32
        );

        // Second wake + activate: resume #2 -> Ready -> destroy once -> Idle.
        actor
            .actor_state
            .store(HewActorState::Runnable as i32, Ordering::Release);
        activate_actor(actor_ptr);
        assert_eq!(
            frame.resumes.load(Ordering::Acquire),
            2,
            "second activation drove the continuation to completion"
        );
        assert_eq!(
            frame.destroyed.load(Ordering::Acquire),
            1,
            "FG1: the Ready continuation is destroyed exactly once"
        );
        assert!(
            actor.suspended_cont.load(Ordering::Acquire).is_null(),
            "FG4: the slot is nulled in the Destroyed critical section"
        );
        // A completed resume re-arms the tag `Destroyed -> Empty` on the
        // quiescent edge so the actor can park a new continuation on its next
        // `await`.
        assert_eq!(
            actor.cont_tag.load(Ordering::Acquire),
            crate::internal::types::ContTag::Empty as i32,
            "P1-B: the completed continuation is reclaimed and the tag re-armed to Empty"
        );
        assert_eq!(
            actor.actor_state.load(Ordering::Acquire),
            HewActorState::Idle as i32,
            "a completed resume with an empty mailbox settles to Idle"
        );
    }

    /// Deadlock avoidance: the suspend/resume executor edges hold no per-actor
    /// state lock, so a message sent while the actor is `Suspended` lands in the
    /// mailbox without blocking, and the resume re-entry settles to `Runnable`
    /// so it is served. `production_suspend_edge_releases_the_actor_lock`
    /// covers the lock release on the real dispatch edge.
    #[test]
    fn suspended_actor_accepts_sends_without_blocking() {
        // The worker-less scheduler holds SCHED_TEST_MUTEX for us AND lets the
        // settle path call `sched_enqueue` without a draining worker.
        let _sched = NoWorkerSchedulerForTest::install();
        // SAFETY: fresh mailbox, no preconditions.
        let mailbox = unsafe { mailbox::hew_mailbox_new() };
        assert!(!mailbox.is_null());

        let mut actor = stub_actor();
        actor.mailbox = mailbox.cast();
        actor
            .actor_state
            .store(HewActorState::Running as i32, Ordering::Release);
        let actor_ptr: *mut HewActor = (&raw const actor).cast_mut();

        // Park a scratch cont (completes on the 1st resume).
        let frame = crate::coro_exec::test_support::ScratchFrameOwner::new(1);
        let handle = frame.handle();
        // SAFETY: actor owned; scratch handle live.
        assert!(unsafe { park_suspended_activation(actor_ptr, handle) });
        assert_eq!(
            actor.actor_state.load(Ordering::Acquire),
            HewActorState::Suspended as i32
        );

        // A sender enqueues while the actor is Suspended — must not block and
        // must land in the mailbox (no lock held against it).
        assert_eq!(
            // SAFETY: mailbox is live; null payload of size 0 is valid.
            unsafe { mailbox::hew_mailbox_send(mailbox, 5, ptr::null_mut(), 0) },
            0,
            "a send to a Suspended actor must not block or fail"
        );
        assert!(
            // SAFETY: mailbox is live.
            unsafe { hew_mailbox_has_messages(mailbox.cast::<HewMailbox>()) != 0 },
            "the message landed in the mailbox"
        );

        // Wake + activate: resume #1 -> Ready -> destroy once. The pending
        // mailbox message means the settle re-enqueues as Runnable.
        actor
            .actor_state
            .store(HewActorState::Runnable as i32, Ordering::Release);
        activate_actor(actor_ptr);
        assert_eq!(
            frame.destroyed.load(Ordering::Acquire),
            1,
            "the resumed continuation is destroyed exactly once"
        );
        assert_eq!(
            actor.actor_state.load(Ordering::Acquire),
            HewActorState::Runnable as i32,
            "a queued message after a completed resume re-enqueues the actor"
        );

        // The queued turns refer to the actor.
        release_queue_for_test();
        // Teardown: drain the queued message + free the mailbox safely.
        // SAFETY: single-threaded test; nothing else references the mailbox.
        unsafe {
            let msg = mailbox::hew_mailbox_try_recv(mailbox.cast::<HewMailbox>());
            if !msg.is_null() {
                hew_msg_node_free(msg);
            }
            mailbox::hew_mailbox_free(mailbox);
        }
    }

    /// A stall's turn cancellation asked for while a resumed handler runs
    /// finds `Running` and wakes nobody. When that handler waits again, the
    /// park requeues the actor and the next resume takes the cancellation.
    #[test]
    fn a_turn_cancel_asked_for_during_a_resume_requeues_the_parking_actor() {
        let sched = NoWorkerSchedulerForTest::install();
        // SAFETY: fresh mailbox, no preconditions.
        let mailbox = unsafe { mailbox::hew_mailbox_new() };
        assert!(!mailbox.is_null());
        let mut actor = stub_actor();
        actor.mailbox = mailbox.cast();
        actor
            .actor_state
            .store(HewActorState::Running as i32, Ordering::Release);
        let actor_ptr: *mut HewActor = (&raw const actor).cast_mut();

        // The resumed handler has waited again: its frame is parked and the
        // activation still holds `Running`.
        let frame = crate::coro_exec::test_support::ScratchFrameOwner::new(1);
        assert!(crate::coro_exec::begin_park(&actor).is_ok());
        // SAFETY: `frame` outlives the park.
        unsafe { crate::coro_exec::finish_park(&actor, frame.handle()) };
        // The stall asked while the handler ran, so it woke nobody.
        // SAFETY: the mailbox is live.
        assert!(unsafe { mailbox::mailbox_request_turn_cancel(mailbox.cast()) });

        // SAFETY: this test owns the activation.
        unsafe { crate::activation::settle_pending_resume(actor_ptr) };
        assert_eq!(
            actor.actor_state.load(Ordering::Acquire),
            HewActorState::Runnable as i32,
            "the park leaves the cancelled turn runnable"
        );
        assert_eq!(sched.pop_global(), Some(actor_ptr));

        activate_actor(actor_ptr);
        assert!(
            // SAFETY: the mailbox is live.
            !unsafe { mailbox::mailbox_turn_cancel_pending(mailbox.cast()) },
            "the resume takes the cancellation"
        );
        assert_eq!(frame.resumes.load(Ordering::Acquire), 1);
        assert_eq!(frame.destroyed.load(Ordering::Acquire), 1);
        // SAFETY: nothing else references the mailbox.
        unsafe { mailbox::hew_mailbox_free(mailbox) };
    }

    #[test]
    fn xorshift64_produces_different_values() {
        let mut rng = Xorshift64::new(42);
        let a = rng.next_u64();
        let b = rng.next_u64();
        let c = rng.next_u64();

        assert_ne!(a, b);
        assert_ne!(b, c);
        assert_ne!(a, c);
    }

    unsafe extern "C-unwind" fn noop_dispatch(
        _ctx: *mut crate::execution_context::HewExecutionContext,
        _state: *mut std::ffi::c_void,
        _msg_type: i32,
        _data: *mut std::ffi::c_void,
        _size: usize,
        _borrow_mode: i32,
    ) -> *mut c_void {
        std::ptr::null_mut()
    }

    #[test]
    fn activate_records_dispatch_span_events() {
        let _g = SCHED_TEST_MUTEX
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        // Also hold the tracing serialization lock: this test calls
        // hew_trace_reset/enable/drain and must not race with tracing-module
        // tests that hold their own tracing lock.  Consistent lock order:
        // SCHED_TEST_MUTEX first, then TRACING_TEST_LOCK.
        let _tg = crate::tracing::tracing_test_guard();
        crate::tracing::hew_trace_reset();
        crate::tracing::hew_trace_enable(1);

        // SAFETY: creating a new mailbox with no preconditions.
        let mailbox = unsafe { mailbox::hew_mailbox_new() };
        assert!(!mailbox.is_null());
        assert_eq!(
            // SAFETY: mailbox is non-null and was just created above.
            unsafe { mailbox::hew_mailbox_send(mailbox, 77, ptr::null_mut(), 0) },
            0
        );

        let actor = HewActor {
            sched_link_next: AtomicPtr::new(ptr::null_mut()),
            id: 42,
            state: ptr::null_mut(),
            state_size: 0,
            dispatch: Some(noop_dispatch),
            mailbox: mailbox.cast(),
            actor_state: AtomicI32::new(HewActorState::Runnable as i32),
            budget: AtomicI32::new(HEW_MSG_BUDGET),
            init_state: ptr::null_mut(),
            init_state_size: 0,
            coalesce_match_fn: None,
            terminate_fn: None,
            state_drop_fn: None,
            state_clone_fn: None,
            terminate_called: AtomicBool::new(false),
            terminate_finished: AtomicBool::new(false),
            dispatch_active: AtomicBool::new(false),
            error_code: AtomicI32::new(0),
            supervisor: ptr::null_mut(),
            supervisor_child_index: -1,
            priority: AtomicI32::new(actor::HEW_PRIORITY_NORMAL),
            idle_count: AtomicI32::new(0),
            hibernation_threshold: AtomicI32::new(0),
            hibernating: AtomicI32::new(0),
            prof_messages_processed: AtomicU64::new(0),
            prof_processing_time_ns: AtomicU64::new(0),
            suspended_cont: AtomicPtr::new(std::ptr::null_mut()),
            cont_tag: AtomicI32::new(crate::internal::types::ContTag::Empty as i32),
            pending_wake: AtomicBool::new(false),
            suspended_reply_channel: AtomicPtr::new(std::ptr::null_mut()),
            suspended_cancel_token: AtomicPtr::new(std::ptr::null_mut()),
            runtime_id: crate::runtime_id::RuntimeId::DEFAULT,
            runtime: crate::platform::executor::RuntimeHandle::null(),
            send_pin_count: std::sync::atomic::AtomicU32::new(0),
            local_pid_id: crate::lifetime::local_handles::HewLocalPidId::INVALID,
            sys_dispatch: None,
            state_drop_consumed: AtomicBool::new(false),
            parked_ask_channel: AtomicPtr::new(std::ptr::null_mut()),
            checked_invocation: AtomicPtr::new(std::ptr::null_mut()),
            #[cfg(not(target_arch = "wasm32"))]
            external_trap: crate::actor::ExternalTrap::new(),
            #[cfg(not(target_arch = "wasm32"))]
            native: None,
            parse_errors: crate::parse_error_slot::ActorParseErrors::new(),
            state_lock: crate::actor::ActorStateLock::new(),
        };
        let actor_ptr: *mut HewActor = (&raw const actor).cast_mut();

        activate_actor(actor_ptr);

        let mut events = [crate::tracing::HewTraceEvent {
            trace_id_hi: 0,
            trace_id_lo: 0,
            span_id: 0,
            parent_span_id: 0,
            actor_id: 0,
            event_type: 0,
            msg_type: 0,
            timestamp_ns: 0,
        }; 4];
        // SAFETY: events buffer is valid and large enough for 4 entries.
        let count = unsafe { crate::tracing::hew_trace_drain(events.as_mut_ptr(), 4) };
        assert_eq!(count, 2);
        assert_eq!(events[0].event_type, crate::tracing::SPAN_BEGIN);
        assert_eq!(events[0].actor_id, 42);
        assert_eq!(events[0].msg_type, 77);
        assert_eq!(events[1].event_type, crate::tracing::SPAN_END);
        assert_eq!(events[1].msg_type, 77);

        // SAFETY: mailbox was created in this test and is not used afterwards.
        unsafe { mailbox::hew_mailbox_free(mailbox) };
        crate::tracing::hew_trace_reset();
    }

    // Observations captured by `trap_self_mid_dispatch` from INSIDE the
    // activation, so the test can assert the dispatch-ownership invariant that
    // gates `hew_actor_free` against the free-under-active-dispatch UAF.
    static MID_DISPATCH_ACTIVE: AtomicBool = AtomicBool::new(false);
    static MID_DISPATCH_STATE: AtomicI32 = AtomicI32::new(-1);
    static MID_DISPATCH_FREE_REFUSED: AtomicBool = AtomicBool::new(false);

    /// Dispatch handler that traps its own actor mid-dispatch (modelling an
    /// external `hew_actor_trap` forcing the actor terminal while a worker still
    /// owns the activation), then snapshots — from inside the still-running
    /// activation — the dispatch-ownership flag, the (now terminal) state, and
    /// whether the free-quiescence predicate would refuse to free at this
    /// instant. This is the exact dangerous window: state is `Crashed` but the
    /// worker is still reading the actor box.
    unsafe extern "C-unwind" fn trap_self_mid_dispatch(
        ctx: *mut crate::execution_context::HewExecutionContext,
        _state: *mut std::ffi::c_void,
        _msg_type: i32,
        _data: *mut std::ffi::c_void,
        _size: usize,
        _borrow_mode: i32,
    ) -> *mut c_void {
        // SAFETY: the scheduler installs a valid context for the dispatch.
        let actor = unsafe { (*ctx).actor };
        // SAFETY: `actor` is the live actor owning this activation.
        unsafe {
            crate::actor::trap_live_actor(actor, 1);
            let a = &*actor;
            MID_DISPATCH_ACTIVE.store(a.dispatch_active.load(Ordering::Acquire), Ordering::SeqCst);
            MID_DISPATCH_STATE.store(a.actor_state.load(Ordering::Acquire), Ordering::SeqCst);
            // The free-quiescence predicate the free path uses: terminal state
            // AND no active dispatch. Inside this handler the activation is
            // still owned, so it must refuse (so an async free waits us out).
            let terminal = a.actor_state.load(Ordering::Acquire) == HewActorState::Crashed as i32;
            let owned = a.dispatch_active.load(Ordering::Acquire);
            MID_DISPATCH_FREE_REFUSED.store(terminal && owned, Ordering::SeqCst);
        }
        std::ptr::null_mut()
    }

    /// A worker that wins an activation owns the actor box until it leaves
    /// `activate_actor` — even when an external trap forces the actor terminal
    /// mid-dispatch. `dispatch_active` stays set across the trap (so the async
    /// free path that the trap's supervisor-notify ultimately drives waits the
    /// worker out instead of reclaiming the box+mailbox under it), and is
    /// cleared once the activation returns. Regression guard for the
    /// free-under-active-dispatch use-after-free that surfaced as a corrupted
    /// msg-node tripping the envelope-mode dispatch guard on Windows-IOCP timing
    /// (#58/#2 `child_supervisor_recovery_recreates_nested_subtree`).
    #[test]
    fn activation_owns_actor_across_external_trap_until_settle() {
        let _g = SCHED_TEST_MUTEX
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);

        MID_DISPATCH_ACTIVE.store(false, Ordering::SeqCst);
        MID_DISPATCH_STATE.store(-1, Ordering::SeqCst);
        MID_DISPATCH_FREE_REFUSED.store(false, Ordering::SeqCst);

        // SAFETY: creating a new mailbox with no preconditions.
        let mailbox = unsafe { mailbox::hew_mailbox_new() };
        assert!(!mailbox.is_null());
        assert_eq!(
            // SAFETY: mailbox is non-null and was just created above.
            unsafe { mailbox::hew_mailbox_send(mailbox, 1, ptr::null_mut(), 0) },
            0
        );

        let mut actor = stub_actor();
        actor.dispatch = Some(trap_self_mid_dispatch);
        actor.mailbox = mailbox.cast();
        actor.actor_state = AtomicI32::new(HewActorState::Runnable as i32);
        let actor_ptr: *mut HewActor = Box::into_raw(Box::new(actor));

        activate_actor(actor_ptr);

        // SAFETY: `actor_ptr` is still owned by this test (no supervisor free).
        let a = unsafe { &*actor_ptr };

        // Inside the activation, after the trap: the actor was terminal AND the
        // activation still owned it — exactly the window a naive free would
        // have reclaimed the box in.
        assert!(
            MID_DISPATCH_ACTIVE.load(Ordering::SeqCst),
            "dispatch_active must stay set across an external trap while the worker owns the activation"
        );
        assert_eq!(
            MID_DISPATCH_STATE.load(Ordering::SeqCst),
            HewActorState::Crashed as i32,
            "the trap must have published the terminal state mid-dispatch"
        );
        assert!(
            MID_DISPATCH_FREE_REFUSED.load(Ordering::SeqCst),
            "free-quiescence must REFUSE while terminal-but-dispatch-active (the UAF window)"
        );

        // After the activation returns, ownership is released so the free path
        // can proceed.
        assert!(
            !a.dispatch_active.load(Ordering::Acquire),
            "dispatch_active must clear once the activation leaves activate_actor"
        );
        assert_eq!(
            a.actor_state.load(Ordering::Acquire),
            HewActorState::Crashed as i32,
            "the actor remains Crashed after the activation settles"
        );

        // SAFETY: the test exclusively owns the actor and mailbox; the mailbox
        // drain releases any node enqueued before the trap.
        unsafe {
            mailbox::hew_mailbox_free(mailbox);
            drop(Box::from_raw(actor_ptr));
        }
    }

    // Cross-thread coordination for the CAS->marker-gap race test. The worker
    // thread (running `activate_actor`) and a concurrent freer thread rendezvous
    // through these so the free races the worker's post-trap settle reads.
    static GAP_TRAP_FIRED: AtomicBool = AtomicBool::new(false);
    static GAP_FREE_RETURNED: AtomicI32 = AtomicI32::new(i32::MIN);
    static GAP_FLAG_AT_TRAP: AtomicBool = AtomicBool::new(false);

    /// Hook fired at the CAS->marker-gap location (immediately after the
    /// `Runnable -> Running` CAS wins, while the worker owns the activation).
    /// Models an external `hew_actor_trap` from another thread landing in the
    /// gap: it forces the actor terminal (`Running -> Crashed`), snapshots the
    /// dispatch-ownership flag, then SIGNALS a concurrent freer thread to call
    /// `hew_actor_free` while this worker is still inside the activation and
    /// about to run its settle reads of the actor box. The free must observe
    /// `dispatch_active == true` and WAIT, never reclaiming the box under us.
    ///
    /// Pre-fix (claim AFTER the CAS) the flag could be `false` here, so the freer
    /// would reclaim the box and the worker's subsequent settle reads (and the
    /// guard's own `dispatch_active` store on frame exit) would touch freed
    /// memory — the UAF this guards against, caught by ASan/LSan.
    fn trap_then_signal_free(actor: *mut HewActor) {
        // SAFETY: the activation owns this actor and the freer is waiting.
        let a = unsafe { &*actor };
        // SAFETY: the activation keeps the actor live through the trap.
        unsafe { crate::actor::hew_actor_trap(actor, 1) };
        GAP_FLAG_AT_TRAP.store(a.dispatch_active.load(Ordering::Acquire), Ordering::SeqCst);

        // Explicit free claims a runtime-owned allocation on entry. Wait for
        // that claim before letting this activation proceed to its settle.
        crate::lifetime::live_actors::mark_runtime_owned(a);
        GAP_TRAP_FIRED.store(true, Ordering::Release);
        wait_for("explicit free to claim the actor allocation", || {
            a.send_pin_count.load(Ordering::Acquire) & !crate::lifetime::live_actors::LIFETIME_REFS
                == 0
        });
    }

    /// `dispatch_active` is claimed BEFORE the `Runnable -> Running` CAS, so an
    /// external trap landing in the CAS->marker gap (the actor is `Running` and
    /// owned) keeps the flag set, and a concurrent `hew_actor_free` racing the
    /// worker's settle WAITS on the flag instead of reclaiming the box under the
    /// worker. ASan/LSan catch the use-after-free if the flag is set after the
    /// CAS.
    #[test]
    fn activation_claims_ownership_before_running_cas_closes_gap() {
        // Unique ids across repeated runs so the process-wide `LIVE_ACTORS`
        // registry never collides with a prior iteration's actor.
        static GAP_ID: AtomicU64 = AtomicU64::new(900_001);

        // `runtime_test_guard` installs a worker-less default runtime (so
        // `track_actor` / `hew_actor_free` have runtime authority) and holds the
        // shared scheduler-test lock for serialization.
        let _rt = crate::runtime_test_guard();

        GAP_TRAP_FIRED.store(false, Ordering::SeqCst);
        GAP_FREE_RETURNED.store(i32::MIN, Ordering::SeqCst);
        GAP_FLAG_AT_TRAP.store(false, Ordering::SeqCst);

        let _hook = ActivatePostCasHookGuard::install(trap_then_signal_free);

        // SAFETY: creating a new mailbox with no preconditions.
        let mailbox = unsafe { mailbox::hew_mailbox_new() };
        assert!(!mailbox.is_null());
        assert_eq!(
            // SAFETY: mailbox is non-null and was just created above.
            unsafe { mailbox::hew_mailbox_send(mailbox, 1, ptr::null_mut(), 0) },
            0
        );

        // Track the actor in `LIVE_ACTORS` so the freer thread's `hew_actor_free`
        // runs its full production path (quiescence wait -> untrack -> reclaim).
        // The freer OWNS the box reclaim; the test must not free it again.
        let mut actor = stub_actor();
        actor.dispatch = Some(noop_dispatch);
        actor.mailbox = mailbox.cast();
        actor.actor_state = AtomicI32::new(HewActorState::Runnable as i32);
        actor.id = GAP_ID.fetch_add(1, Ordering::Relaxed);
        let actor_ptr: *mut HewActor = Box::into_raw(Box::new(actor));
        // SAFETY: freshly-boxed, fully-initialized actor.
        assert!(unsafe { crate::lifetime::live_actors::track_test_actor(actor_ptr) });

        // Freer thread: wait for the gap trap, then race `hew_actor_free` against
        // the worker's settle. `hew_actor_free` must block on `dispatch_active`.
        let freer_ptr = actor_ptr as usize;
        let freer = std::thread::spawn(move || {
            wait_for("the activation to trap", || {
                GAP_TRAP_FIRED.load(Ordering::Acquire)
            });
            let p = freer_ptr as *mut HewActor;
            // SAFETY: `p` is the tracked actor box; `hew_actor_free` reclaims it.
            let rc = unsafe { crate::actor::hew_actor_free(p) };
            GAP_FREE_RETURNED.store(rc, Ordering::SeqCst);
        });

        // Worker: the post-CAS hook traps + signals the freer, then this returns
        // through the settle (reading the actor box) while the freer races; the
        // freer must be blocked on `dispatch_active`.
        activate_actor(actor_ptr);

        freer.join().expect("freer thread panicked");

        // The flag was set at the trap instant (claimed before the CAS), so the
        // freer's quiescence wait could never observe terminal-without-marker.
        assert!(
            GAP_FLAG_AT_TRAP.load(Ordering::SeqCst),
            "dispatch_active must be set at the gap trap (claimed before the CAS)"
        );
        // The free completed (rc 0) — it waited the worker out, then reclaimed.
        assert_eq!(
            GAP_FREE_RETURNED.load(Ordering::SeqCst),
            0,
            "the concurrent free must succeed after waiting out the activation"
        );

        // The freer's `hew_actor_free` reclaimed BOTH the actor box and its
        // mailbox (and untracked it from `LIVE_ACTORS`). The test owns neither
        // afterward — freeing again would be a double-free. `mailbox` is left
        // unused past this point intentionally.
        let _ = mailbox;
    }

    /// A lost `Runnable -> Running` CAS must clear the `dispatch_active` flag the
    /// worker optimistically set before the CAS — otherwise a non-owning worker
    /// would leave the flag set and wedge a later free to its deadline. This
    /// guards the no-deadlock half of the CAS->marker-gap fix (every failure path
    /// of the claim-before-CAS clears the flag).
    #[test]
    fn lost_running_cas_clears_optimistic_dispatch_active() {
        let _g = SCHED_TEST_MUTEX
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);

        let mut actor = stub_actor();
        // `Idle` is not terminal (it passes the early terminal-state skip and
        // reaches the claim + CAS) but is not `Runnable` either, so the
        // `Runnable -> Running` CAS fails — exercising the lost-CAS path that
        // must clear the optimistically-claimed flag.
        actor.actor_state = AtomicI32::new(HewActorState::Idle as i32);
        let actor_ptr: *mut HewActor = Box::into_raw(Box::new(actor));
        activate_actor(actor_ptr);

        // SAFETY: the test exclusively owns the actor.
        let a = unsafe { &*actor_ptr };
        assert!(
            !a.dispatch_active.load(Ordering::Acquire),
            "a worker that lost the Runnable->Running CAS must clear the optimistic flag"
        );
        assert_eq!(
            a.actor_state.load(Ordering::Acquire),
            HewActorState::Idle as i32,
            "a lost CAS must not change the actor state"
        );

        // SAFETY: the test exclusively owns the actor box.
        unsafe { drop(Box::from_raw(actor_ptr)) };
    }

    /// A dispatch handler that returns a non-null `coro.begin`-shaped handle:
    /// the suspend outcome. Allocates a scratch coroutine frame (leaked as
    /// a raw pointer — the executor's `destroy_parked` reclaims it) and hands its
    /// handle back, modelling a handler that suspended at a non-final
    /// `coro.suspend`. Completes on the 1st resume.
    unsafe extern "C-unwind" fn suspend_once_dispatch(
        _ctx: *mut crate::execution_context::HewExecutionContext,
        _state: *mut std::ffi::c_void,
        _msg_type: i32,
        _data: *mut std::ffi::c_void,
        _size: usize,
        _borrow_mode: i32,
    ) -> *mut c_void {
        crate::coro_exec::test_support::ScratchFrame::into_executor_owned_handle(1)
    }

    /// A handler that returns a
    /// non-null handle from the dispatch trampoline drives the dispatch loop to
    /// PARK the activation — CAS `Running → Suspended`, store the handle, break
    /// the message loop without re-enqueue (the worker is freed). This proves the
    /// trampoline-return → `park_suspended_activation` wiring, not just the
    /// executor edge in isolation.
    #[test]
    fn dispatch_returning_handle_parks_the_activation() {
        let _sched = NoWorkerSchedulerForTest::install();
        // SAFETY: fresh mailbox with a single message to drive one dispatch.
        let mailbox = unsafe { mailbox::hew_mailbox_new() };
        assert!(!mailbox.is_null());
        assert_eq!(
            // SAFETY: mailbox is live; null payload of size 0 is valid.
            unsafe { mailbox::hew_mailbox_send(mailbox, 1, ptr::null_mut(), 0) },
            0
        );

        let mut actor = stub_actor();
        actor.dispatch = Some(suspend_once_dispatch);
        actor.mailbox = mailbox.cast();
        actor
            .actor_state
            .store(HewActorState::Runnable as i32, Ordering::Release);
        let actor_ptr: *mut HewActor = (&raw const actor).cast_mut();

        activate_actor(actor_ptr);

        // The handler suspended: the dispatch loop parked the returned handle.
        assert_eq!(
            actor.actor_state.load(Ordering::Acquire),
            HewActorState::Suspended as i32,
            "a handler that returns a non-null handle parks the activation as Suspended"
        );
        assert!(
            !actor.suspended_cont.load(Ordering::Acquire).is_null(),
            "the returned handle is parked in the resume slot"
        );
        assert_eq!(
            actor.cont_tag.load(Ordering::Acquire),
            crate::internal::types::ContTag::Parked as i32,
            "the parked cont tag is Parked"
        );

        // Teardown: destroy the parked scratch frame exactly once (the abandoned
        // path the C1 free wiring formalizes in the next layer) + free mailbox.
        // SAFETY: the parked handle is live and not yet destroyed.
        assert!(unsafe { crate::coro_exec::destroy_parked(&actor) }.is_ok());
        // SAFETY: single-threaded test; mailbox unused afterwards.
        unsafe {
            let msg = mailbox::hew_mailbox_try_recv(mailbox.cast::<HewMailbox>());
            if !msg.is_null() {
                hew_msg_node_free(msg);
            }
            mailbox::hew_mailbox_free(mailbox);
        }
    }

    /// A handler that
    /// suspends (returns a non-null handle) must leave the actor's per-actor
    /// state lock RELEASED while it is parked, so a sender / another message is
    /// never blocked by a suspended actor holding its lock. Drives the FULL
    /// production message loop (`activate_actor` → lock acquire → dispatch → lock
    /// release → park) with a real dispatch fn + a registered lock, and asserts
    /// the lock is NOT held once the actor is `Suspended`. The lock seat is the
    /// test-mode auto-created sidecar `dispatch_lock_seat_for_actor` resolves.
    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn production_suspend_edge_releases_the_actor_lock() {
        let _sched = NoWorkerSchedulerForTest::install();
        // SAFETY: fresh mailbox with a single message to drive one dispatch.
        let mailbox = unsafe { mailbox::hew_mailbox_new() };
        assert!(!mailbox.is_null());
        assert_eq!(
            // SAFETY: mailbox is live; null payload of size 0 is valid.
            unsafe { mailbox::hew_mailbox_send(mailbox, 1, ptr::null_mut(), 0) },
            0
        );

        let mut actor = stub_actor();
        actor.dispatch = Some(suspend_once_dispatch);
        actor.mailbox = mailbox.cast();
        actor
            .actor_state
            .store(HewActorState::Runnable as i32, Ordering::Release);
        let actor_ptr: *mut HewActor = (&raw const actor).cast_mut();

        // Prime the per-actor state lock seat the dispatch loop will
        // acquire/release (the same test-mode sidecar `dispatch_lock_seat_for_actor`
        // resolves), and confirm it starts unheld.
        let _seat = crate::actor::actor_state_lock_seat(actor_ptr);
        assert_eq!(
            crate::actor::actor_state_lock_is_held_for_test(actor_ptr),
            Some(false),
            "the actor lock starts unheld"
        );

        activate_actor(actor_ptr);

        // The handler suspended → the activation is parked as Suspended.
        assert_eq!(
            actor.actor_state.load(Ordering::Acquire),
            HewActorState::Suspended as i32,
            "the suspending handler parks the activation"
        );
        assert_eq!(
            crate::actor::actor_state_lock_is_held_for_test(actor_ptr),
            Some(false),
            "the per-actor state lock is released across the suspend edge (R2 P0)"
        );

        // A concurrent send to the Suspended actor must not block (no lock held).
        assert_eq!(
            // SAFETY: mailbox is live; null payload of size 0 is valid.
            unsafe { mailbox::hew_mailbox_send(mailbox, 2, ptr::null_mut(), 0) },
            0,
            "a send to a Suspended actor must not block"
        );

        // Teardown: destroy the parked frame once + drain + free mailbox.
        // SAFETY: the parked handle is live and not yet destroyed.
        assert!(unsafe { crate::coro_exec::destroy_parked(&actor) }.is_ok());
        // SAFETY: single-threaded test; mailbox unused afterwards.
        unsafe {
            loop {
                let msg = mailbox::hew_mailbox_try_recv(mailbox.cast::<HewMailbox>());
                if msg.is_null() {
                    break;
                }
                hew_msg_node_free(msg);
            }
            mailbox::hew_mailbox_free(mailbox);
        }
    }

    /// A dispatch handler that suspends and stays Pending across TWO resumes
    /// before completing — models a handler that suspends at a non-final
    /// `coro.suspend`, is resumed once (still Pending), then completes on the
    /// second resume. The trampoline-equivalent first poll is modelled by
    /// returning the handle (Pending); the executor drives the rest.
    unsafe extern "C-unwind" fn suspend_twice_dispatch(
        _ctx: *mut crate::execution_context::HewExecutionContext,
        _state: *mut std::ffi::c_void,
        _msg_type: i32,
        _data: *mut std::ffi::c_void,
        _size: usize,
        _borrow_mode: i32,
    ) -> *mut c_void {
        crate::coro_exec::test_support::ScratchFrame::into_executor_owned_handle(2)
    }

    /// Full production round trip (pending, then resume): a suspendable
    /// handler's trampoline-produced handle is parked, woken via the production
    /// wake edge (`enqueue_resume`), resumed to completion, and destroyed exactly
    /// once — driving `dispatch → park → enqueue_resume → resume(Pending) →
    /// re-park → enqueue_resume → resume(Ready) → destroy → settle`. Proves the
    /// trampoline-produced handle (not a bare seed) completes the executor cycle
    /// with no leak.
    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn production_round_trip_pending_then_resume_to_ready_destroys_once() {
        let sched = NoWorkerSchedulerForTest::install();
        // SAFETY: fresh mailbox with one message to drive the first dispatch.
        let mailbox = unsafe { mailbox::hew_mailbox_new() };
        assert!(!mailbox.is_null());
        assert_eq!(
            // SAFETY: mailbox is live; null payload of size 0 is valid.
            unsafe { mailbox::hew_mailbox_send(mailbox, 1, ptr::null_mut(), 0) },
            0
        );

        let mut stub = stub_actor();
        stub.dispatch = Some(suspend_twice_dispatch);
        stub.mailbox = mailbox.cast();
        stub.actor_state
            .store(HewActorState::Runnable as i32, Ordering::Release);
        // Tracked: the production wake edge (`enqueue_resume`) now confirms
        // registry liveness before resuming.
        let actor = TrackedTestActor::install(stub);
        let actor_ptr = actor.ptr();

        // Dispatch → the handler suspends; the activation parks.
        activate_actor(actor_ptr);
        assert_eq!(
            actor.actor_state.load(Ordering::Acquire),
            HewActorState::Suspended as i32,
            "the suspending handler parks the activation"
        );
        let parked_handle = actor.suspended_cont.load(Ordering::Acquire);
        assert!(!parked_handle.is_null(), "a handle is parked");

        // Wake #1: enqueue_resume → Runnable → activate → resume #1 (Pending) →
        // re-park as Suspended.
        // SAFETY: actor live; parked handle is the executor-owned frame.
        unsafe { enqueue_resume_pinned(actor_ptr, parked_handle) };
        assert_eq!(
            actor.actor_state.load(Ordering::Acquire),
            HewActorState::Runnable as i32,
            "the wake CASes Suspended -> Runnable"
        );
        // A worker dequeues before it activates; the dequeue is what releases
        // the queue entry's pin lease on this allocation.
        assert_eq!(sched.pop_global(), Some(actor_ptr));
        activate_actor(actor_ptr);
        assert_eq!(
            actor.actor_state.load(Ordering::Acquire),
            HewActorState::Suspended as i32,
            "a Pending resume re-parks the activation"
        );

        // Wake #2: enqueue_resume → activate → resume #2 (Ready) → destroy once →
        // settle to Idle (empty mailbox).
        // SAFETY: actor live; same parked handle.
        unsafe { enqueue_resume_pinned(actor_ptr, parked_handle) };
        assert_eq!(sched.pop_global(), Some(actor_ptr));
        activate_actor(actor_ptr);
        assert_eq!(
            actor.actor_state.load(Ordering::Acquire),
            HewActorState::Idle as i32,
            "a completed resume with an empty mailbox settles to Idle"
        );
        assert!(
            actor.suspended_cont.load(Ordering::Acquire).is_null(),
            "FG4: the slot is nulled when the Ready continuation is destroyed"
        );
        // The tag is re-armed `Destroyed -> Empty` so this actor can park a
        // new continuation on its next `await`.
        assert_eq!(
            actor.cont_tag.load(Ordering::Acquire),
            crate::internal::types::ContTag::Empty as i32,
            "P1-B: the completed continuation is reclaimed and the tag re-armed to Empty"
        );

        // SAFETY: single-threaded test; mailbox unused afterwards.
        unsafe { mailbox::hew_mailbox_free(mailbox) };
    }

    /// Multi-await at the scheduler layer: one actor parks, is woken, resumes
    /// to completion and is re-armed, then services a second message that also
    /// suspends. Without the quiescent re-arm the second `begin_park` would
    /// refuse from the terminal `Destroyed` tag and leak the handle. Both
    /// continuations are destroyed exactly once.
    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn p1b_multi_await_parks_and_completes_twice_on_one_actor() {
        let sched = NoWorkerSchedulerForTest::install();
        // SAFETY: fresh mailbox; two messages drive two dispatches.
        let mailbox = unsafe { mailbox::hew_mailbox_new() };
        assert!(!mailbox.is_null());
        // SAFETY: mailbox live; null payloads of size 0 are valid.
        unsafe {
            assert_eq!(mailbox::hew_mailbox_send(mailbox, 1, ptr::null_mut(), 0), 0);
            assert_eq!(mailbox::hew_mailbox_send(mailbox, 1, ptr::null_mut(), 0), 0);
        }

        let mut stub = stub_actor();
        stub.dispatch = Some(suspend_once_dispatch);
        stub.mailbox = mailbox.cast();
        stub.actor_state
            .store(HewActorState::Runnable as i32, Ordering::Release);
        // Tracked: the production wake edge (`enqueue_resume`) now confirms
        // registry liveness before resuming.
        let actor = TrackedTestActor::install(stub);
        let actor_ptr = actor.ptr();

        // ── First await cycle. ──
        // Dispatch → the handler suspends; the activation parks the 1st handle.
        activate_actor(actor_ptr);
        assert_eq!(
            actor.actor_state.load(Ordering::Acquire),
            HewActorState::Suspended as i32,
            "first dispatch parks the activation"
        );
        let handle1 = actor.suspended_cont.load(Ordering::Acquire);
        assert!(!handle1.is_null(), "first handle is parked");
        assert_eq!(
            actor.cont_tag.load(Ordering::Acquire),
            crate::internal::types::ContTag::Parked as i32
        );

        // Wake → resume(Ready) → destroy once → re-arm to Empty. The mailbox
        // still has the 2nd message, so the completed resume settles to Runnable
        // (not Idle) and is re-enqueued.
        // SAFETY: actor live; handle1 is the executor-owned frame.
        unsafe { enqueue_resume_pinned(actor_ptr, handle1) };
        // A worker dequeues before it activates; the dequeue releases the queue
        // entry's pin lease on this allocation.
        assert_eq!(sched.pop_global(), Some(actor_ptr));
        activate_actor(actor_ptr);
        assert!(
            actor.suspended_cont.load(Ordering::Acquire).is_null(),
            "FG4: first handle's slot nulled on destroy"
        );
        assert_eq!(
            actor.cont_tag.load(Ordering::Acquire),
            crate::internal::types::ContTag::Empty as i32,
            "P1-B: tag re-armed to Empty after the first completion"
        );

        // The completed resume left a message in the mailbox, so the activation
        // re-enqueued the actor. Dequeue that entry too - it holds its own pin
        // lease on the allocation.
        assert_eq!(
            sched.pop_global(),
            Some(actor_ptr),
            "a completed resume with a non-empty mailbox re-enqueues the actor"
        );

        // ── Second await cycle (the one a one-shot tag would leak). ──
        // Ensure the actor is Runnable to service the 2nd message, then dispatch.
        actor
            .actor_state
            .store(HewActorState::Runnable as i32, Ordering::Release);
        activate_actor(actor_ptr);
        assert_eq!(
            actor.actor_state.load(Ordering::Acquire),
            HewActorState::Suspended as i32,
            "second dispatch parks a NEW continuation (re-arm worked)"
        );
        let handle2 = actor.suspended_cont.load(Ordering::Acquire);
        assert!(!handle2.is_null(), "second handle is parked");
        assert_eq!(
            actor.cont_tag.load(Ordering::Acquire),
            crate::internal::types::ContTag::Parked as i32
        );

        // Wake → resume(Ready) → destroy once → re-arm. Mailbox now empty → Idle.
        // SAFETY: actor live; handle2 is the executor-owned frame.
        unsafe { enqueue_resume_pinned(actor_ptr, handle2) };
        assert_eq!(sched.pop_global(), Some(actor_ptr));
        activate_actor(actor_ptr);
        assert!(
            actor.suspended_cont.load(Ordering::Acquire).is_null(),
            "FG4: second handle's slot nulled on destroy"
        );
        assert_eq!(
            actor.cont_tag.load(Ordering::Acquire),
            crate::internal::types::ContTag::Empty as i32,
            "P1-B: tag re-armed to Empty after the second completion (ready for a third)"
        );
        assert_eq!(
            actor.actor_state.load(Ordering::Acquire),
            HewActorState::Idle as i32,
            "the actor settles to Idle once the mailbox drains"
        );

        // SAFETY: single-threaded test; mailbox unused afterwards.
        unsafe { mailbox::hew_mailbox_free(mailbox) };
    }

    /// The actor whose stop the re-parking resume outline latches, and the
    /// terminate-callback counter it must end up firing.
    static STOP_ON_RESUME_ACTOR: AtomicPtr<HewActor> = AtomicPtr::new(ptr::null_mut());
    static STOP_ON_RESUME_TERMINATED: AtomicU64 = AtomicU64::new(0);

    /// A resume outline that models the reported race: the continuation is
    /// executing in `Running` when another thread calls `hew_actor_terminate` (which
    /// observes `Running` and latches the out-of-band flag), and then hits
    /// another await. It leaves the frame's resume slot non-null, so
    /// `hew_cont_poll` reports `Pending` and the executor would re-park it.
    ///
    /// Latching from inside the outline is the deterministic single-threaded
    /// equivalent of the concurrent stop: the actor is `Running` at exactly the
    /// instant `hew_actor_terminate` reads its state, which is the only interleaving
    /// in which the flag is taken.
    unsafe extern "C-unwind" fn stop_during_resume_outline(_frame: *mut std::ffi::c_void) {
        let actor = STOP_ON_RESUME_ACTOR.swap(ptr::null_mut(), Ordering::AcqRel);
        if !actor.is_null() {
            // SAFETY: the actor is live for the duration of the activation that
            // is driving this resume.
            unsafe { crate::actor::hew_actor_terminate(actor) };
        }
    }

    unsafe extern "C-unwind" fn stop_on_resume_terminate(_state: *mut std::ffi::c_void) {
        STOP_ON_RESUME_TERMINATED.fetch_add(1, Ordering::AcqRel);
    }

    /// Regression: an out-of-band stop must not be STRANDED by a resumed
    /// continuation that re-parks.
    ///
    /// `activate_actor` returns immediately after `resume_suspended_activation`
    /// when a live parked continuation is present, so the loop-top stop-latch
    /// check is on the fresh-dispatch path only — a resumed activation never
    /// reaches it. A continuation that was `Running` when `hew_actor_terminate`
    /// latched and then returned `Pending` must not go back to `Suspended` with
    /// `stop_requested` still set, or the actor never reaches `Stopped` if the
    /// awaited operation never wakes again.
    ///
    /// Bite-proof: without the resume-path latch consult the actor ends
    /// `Suspended` with a live parked frame and `terminated == 0`, so all three
    /// assertions below fail closed. The companion coverage — an ORDINARY
    /// handler held in `Running` across the stop — is
    /// `actor::tests::…allocation-failure…`, which is why this path was
    /// uncovered.
    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn terminate_latched_during_resume_ends_a_reparking_continuation() {
        let sched = NoWorkerSchedulerForTest::install();
        STOP_ON_RESUME_TERMINATED.store(0, Ordering::Release);

        // SAFETY: fresh mailbox owned by this test.
        let mailbox = unsafe { mailbox::hew_mailbox_new() };
        assert!(!mailbox.is_null());
        // `call_terminate_fn` skips a null-state actor, so give it real state.
        // SAFETY: malloc returns a valid 8-byte allocation or null.
        let state = crate::mem::buf_try_alloc(8);
        assert!(!state.is_null());

        let mut stub = stub_actor();
        stub.mailbox = mailbox.cast();
        stub.state = state;
        stub.state_size = 8;
        stub.terminate_fn = Some(stop_on_resume_terminate);
        stub.actor_state
            .store(HewActorState::Suspended as i32, Ordering::Release);
        let actor = TrackedTestActor::install(stub);
        let actor_ptr = actor.ptr();
        STOP_ON_RESUME_ACTOR.store(actor_ptr, Ordering::Release);

        // Park a continuation that never completes. `suspends_before_done` is
        // irrelevant here because the outline is replaced — the frame's resume
        // slot is never nulled, so every poll reports `Pending`.
        let mut frame = crate::coro_exec::test_support::ScratchFrameOwner::new(u32::MAX);
        frame.resume = Some(stop_during_resume_outline);
        let handle = frame.into_handle();
        // SAFETY: the actor is live and owned by this test thread.
        unsafe {
            assert!(crate::coro_exec::begin_park(&actor).is_ok());
            crate::coro_exec::finish_park(&actor, handle);
            assert!(crate::coro_exec::has_live_parked_cont(&actor));
        }

        // Wake it, then run the activation. It takes the resume-before-loop
        // path; the outline latches the stop; the poll reports `Pending`.
        // SAFETY: the actor is live (tracked) and `handle` is its parked frame.
        unsafe { enqueue_resume_pinned(actor_ptr, handle) };
        // A worker dequeues before it activates; the dequeue releases the
        // queue entry's pin lease on this allocation.
        assert_eq!(sched.pop_global(), Some(actor_ptr));
        activate_actor(actor_ptr);

        assert_eq!(
            actor.actor_state.load(Ordering::Acquire),
            HewActorState::Stopped as i32,
            "a termination latched during the resume must drive the actor \
             terminal, not leave it Suspended with the request stranded"
        );
        assert_eq!(
            STOP_ON_RESUME_TERMINATED.load(Ordering::Acquire),
            0,
            "a termination ends the actor without its stop hook"
        );
        assert!(
            actor.suspended_cont.load(Ordering::Acquire).is_null(),
            "FG4: the cancelled park's slot is nulled"
        );

        // SAFETY: `handle` came from ScratchFrameOwner::into_handle above; the
        // destroy outline freed only its heap_guard, not the outer frame.
        let frame =
            unsafe { crate::coro_exec::test_support::ScratchFrameOwner::from_handle(handle) };
        assert_eq!(
            frame.destroyed.load(Ordering::Acquire),
            1,
            "the cancelled continuation is destroyed exactly once"
        );
        drop(frame);
        // SAFETY: single-threaded test; both allocations unused afterwards.
        unsafe {
            crate::mem::buf_free(state);
            mailbox::hew_mailbox_free(mailbox);
        }
    }

    /// Regression: stopping an actor whose `ask` handler is PARKED must not
    /// strand the asking thread.
    ///
    /// The suspend edge MOVES the caller's reply-channel reference into
    /// `suspended_reply_channel` — the resumed coroutine body, not the unwound
    /// trampoline frame, deposits the reply — so once an out-of-band stop
    /// destroys the continuation that slot holds the ONLY reference to the
    /// asking thread's channel. The stop path mirrors the crash path: publish
    /// the orphaned failure, release exactly once.
    ///
    /// Bite-proof, both halves:
    /// - Drop the retire from `cancel_parked_activation_for_stop` and the
    ///   `recv_timeout` below trips — the asker never returns.
    /// - Retire TWICE (or release without publishing) and the channel-count
    ///   assertion trips instead: a double release underflows/double-frees and
    ///   a missing release leaves `baseline + 1`. Asserting the count is what
    ///   catches a resolution that happens zero or twice rather than once.
    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn stopping_a_parked_ask_handler_unblocks_the_asking_thread() {
        /// `*mut HewActor` is not `Send`; the asking thread only ever calls the
        /// C ABI entry point on it, which is the production contract.
        struct AskTarget(*mut HewActor);
        // SAFETY: the actor outlives the asking thread (joined below) and is
        // tracked in `LIVE_ACTORS` for the whole of it.
        unsafe impl Send for AskTarget {}

        let sched = NoWorkerSchedulerForTest::install();
        let baseline = crate::reply_channel::active_channel_count();

        // SAFETY: fresh mailbox owned by this test.
        let mailbox = unsafe { mailbox::hew_mailbox_new() };
        assert!(!mailbox.is_null());

        let mut stub = stub_actor();
        stub.dispatch = Some(suspend_once_dispatch);
        stub.mailbox = mailbox.cast();
        // Idle would let `hew_actor_stop` short-circuit straight to Stopped, so
        // start Runnable: the send finds an actor that already has (as far as it
        // is concerned) a queued activation, and this test drives it by hand.
        stub.actor_state
            .store(HewActorState::Runnable as i32, Ordering::Release);
        let actor = TrackedTestActor::install(stub);
        let actor_ptr = actor.ptr();
        let (send_hook, linked, release_sender) =
            crate::actor::SendPostEnqueueHookGuard::install(actor.id);

        // A REAL blocking ask from another thread: it creates the channel,
        // enqueues the node carrying it, and parks in `hew_reply_wait`.
        let target = AskTarget(actor_ptr);
        let (done_tx, done_rx) = std::sync::mpsc::channel::<bool>();
        let asker = std::thread::spawn(move || {
            let target = target;
            // SAFETY: the actor is live and tracked for this thread's lifetime.
            let reply = unsafe { crate::actor::hew_actor_ask(target.0, 1, ptr::null_mut(), 0) };
            if !reply.is_null() {
                // SAFETY: a deposited reply value is caller-owned.
                unsafe { crate::mem::buf_free(reply) };
            }
            // Sending AFTER the ask returns means the caller-side
            // `hew_reply_channel_free` has already run, so the count read on the
            // main thread sees the fully-settled refcount.
            let _ = done_tx.send(reply.is_null());
        });

        // Count reservation deliberately precedes node reachability, so
        // mailbox length is not a publication rendezvous. Pause after the
        // exact node is linked, then release the sender into its no-op wake
        // handoff against this already-Runnable actor.
        linked.wait();
        release_sender.wait();
        drop(send_hook);

        // Dispatch it: the handler suspends still owing the reply.
        activate_actor(actor_ptr);
        assert_eq!(
            actor.actor_state.load(Ordering::Acquire),
            HewActorState::Suspended as i32,
            "the ask handler parked"
        );
        assert!(
            !actor
                .suspended_reply_channel
                .load(Ordering::Acquire)
                .is_null(),
            "the suspend edge transferred the caller's reply channel to the actor slot"
        );

        // Termination: latches, CASes Suspended → Runnable, and enqueues.
        // SAFETY: the actor is live and owned by this test.
        unsafe { crate::actor::hew_actor_terminate(actor_ptr) };
        // Drive the activation the stop queued (no workers under this guard).
        // A worker dequeues before it activates; the dequeue releases the
        // queue entry's pin lease on this allocation.
        assert_eq!(sched.pop_global(), Some(actor_ptr));
        activate_actor(actor_ptr);
        assert_eq!(
            actor.actor_state.load(Ordering::Acquire),
            HewActorState::Stopped as i32,
            "the stop cancelled the park and drove the actor terminal"
        );
        assert!(
            actor
                .suspended_reply_channel
                .load(Ordering::Acquire)
                .is_null(),
            "the reply slot is cleared once resolved"
        );

        // Half one: the asking thread RETURNS.
        let reply_was_null = done_rx
            .recv_timeout(std::time::Duration::from_secs(10))
            .expect("stopping a parked ask handler must unblock the asking thread");
        assert!(
            reply_was_null,
            "a stopped handler deposits no value; the ask fails"
        );
        asker.join().expect("asking thread panicked");

        // Half two: the reference was released EXACTLY once.
        assert_eq!(
            crate::reply_channel::active_channel_count(),
            baseline,
            "the orphaned ask channel is released exactly once by the stop path"
        );

        // SAFETY: single-threaded again; mailbox unused afterwards.
        unsafe { mailbox::hew_mailbox_free(mailbox) };
    }

    /// Regression: freeing an actor DIRECTLY, with no stop first, must not
    /// strand a parked `ask`.
    ///
    /// `hew_actor_free` destroys the parked continuation itself
    /// (`coro_exec::destroy_parked`, so the frame does not leak) and then drives
    /// the actor terminal and reclaims the box. That is the same abandonment the
    /// stop path performs, and it carries the same debt: the suspend edge MOVED
    /// the asking thread's reply-sender reference into `suspended_reply_channel`,
    /// and destroying the continuation means nothing will ever deposit a reply
    /// through it.
    ///
    /// Bite-proof, both halves:
    /// - Drop the retire from `hew_actor_free_inner`'s destroy branch AND from
    ///   actor resource teardown and the `recv_timeout` below trips:
    ///   the asking thread never returns from `hew_reply_wait`.
    /// - Retire twice, or release without publishing, and the channel-count
    ///   assertion trips instead -- zero releases leaves `baseline + 1`, two
    ///   underflow. Asserting the count is what distinguishes "resolved once"
    ///   from "resolved at all".
    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn freeing_an_actor_with_a_parked_ask_unblocks_the_asking_thread() {
        struct AskTarget(*mut HewActor);
        struct AskChannel(*mut crate::reply_channel::HewReplyChannel);
        // SAFETY: the actor outlives the asking thread's use of it -- the thread
        // reports submission complete before this test activates or frees it.
        unsafe impl Send for AskTarget {}
        // SAFETY: the channel is internally synchronized and this test gives
        // the asking thread exclusive ownership of its creator reference.
        unsafe impl Send for AskChannel {}

        let _sched = NoWorkerSchedulerForTest::install();
        let baseline = crate::reply_channel::active_channel_count();
        let channel = crate::reply_channel::hew_reply_channel_new();
        assert!(!channel.is_null());

        // SAFETY: fresh mailbox owned by the actor; `hew_actor_free` reclaims it.
        let mailbox = unsafe { mailbox::hew_mailbox_new() };
        assert!(!mailbox.is_null());
        // SAFETY: buf_try_alloc returns a valid 8-byte allocation. The free
        // path reclaims this with `buf_free`.
        let state = crate::mem::buf_try_alloc(8);
        assert!(!state.is_null());

        let mut stub = stub_actor();
        stub.dispatch = Some(suspend_once_dispatch);
        stub.mailbox = mailbox.cast();
        stub.state = state;
        stub.state_size = 8;
        // Runnable, not Idle: the ask must find an actor this test drives by
        // hand rather than one the send path short-circuits.
        stub.actor_state
            .store(HewActorState::Runnable as i32, Ordering::Release);
        stub.id = 9_100_001;
        // Owned by `hew_actor_free` below, not by a `TrackedTestActor` guard --
        // the guard would free the box a second time.
        let actor_ptr: *mut HewActor = Box::into_raw(Box::new(stub));
        // SAFETY: `actor_ptr` is a freshly-boxed, fully-initialized actor.
        assert!(unsafe { crate::lifetime::live_actors::track_test_actor(actor_ptr) });

        // A REAL blocking ask from another thread, split at the public
        // with-channel API so submission completion is an exact rendezvous.
        // Mailbox length is only an observability count: the lock-free queue
        // publishes it before the producer links the node, so a non-zero count
        // does not authorize this test's manual activation.
        let target = AskTarget(actor_ptr);
        let channel = AskChannel(channel);
        let (submitted_tx, submitted_rx) = std::sync::mpsc::channel::<i32>();
        let (done_tx, done_rx) = std::sync::mpsc::channel::<bool>();
        let asker = std::thread::spawn(move || {
            let target = target;
            let channel = channel;
            // SAFETY: the actor is live through the submission acknowledgement;
            // the channel's creator reference belongs to this thread.
            let submitted = unsafe {
                crate::actor::hew_actor_ask_with_channel(target.0, 1, ptr::null_mut(), 0, channel.0)
            };
            let _ = submitted_tx.send(submitted);
            let reply = if submitted == 0 {
                // SAFETY: successful submission retained the queued sender
                // reference; this thread still owns the creator reference.
                unsafe { crate::reply_channel::hew_reply_wait(channel.0) }
            } else {
                ptr::null_mut()
            };
            if !reply.is_null() {
                // SAFETY: a deposited reply value is caller-owned.
                unsafe { crate::mem::buf_free(reply) };
            }
            // SAFETY: release this thread's creator reference after the wait.
            unsafe { crate::reply_channel::hew_reply_channel_free(channel.0) };
            // Sent AFTER the wait and caller-side release, so the count read on
            // the main thread sees the fully-settled refcount.
            let _ = done_tx.send(reply.is_null());
        });

        assert_eq!(
            submitted_rx
                .recv_timeout(std::time::Duration::from_secs(10))
                .expect("the asking thread must report submission completion"),
            0,
            "the ask submission succeeds"
        );

        // Dispatch on a separate thread and rendezvous on the registration the
        // free path actually consumes, not on an approximate mailbox count.
        let activation_target = AskTarget(actor_ptr);
        let activation = std::thread::spawn(move || {
            let activation_target = activation_target;
            activate_actor(activation_target.0);
        });
        // SAFETY: the actor stays live until the activation joins and the free below.
        let parked = unsafe { &*actor_ptr };
        let deadline = std::time::Instant::now() + std::time::Duration::from_secs(10);
        while parked.parked_ask_channel.load(Ordering::Acquire).is_null() {
            assert!(
                std::time::Instant::now() < deadline,
                "the ask handler never registered its parked reply channel"
            );
            std::thread::yield_now();
        }
        activation.join().expect("ask activation panicked");
        assert_eq!(
            parked.actor_state.load(Ordering::Acquire),
            HewActorState::Suspended as i32,
            "the ask handler parked"
        );
        assert!(
            !parked
                .suspended_reply_channel
                .load(Ordering::Acquire)
                .is_null(),
            "the suspend edge transferred the caller's reply channel to the actor slot"
        );

        // The path under test: a DIRECT free, with no stop and no further
        // activation. Everything after this point must not touch the actor.
        // SAFETY: the actor is live, tracked, and not the current actor.
        let rc = unsafe { crate::actor::hew_actor_free(actor_ptr) };
        assert_eq!(
            rc, 0,
            "freeing a parked actor succeeds: the destroy branch latches it out \
             of the non-quiescent Suspended window"
        );

        // Half one: the asking thread RETURNS.
        let reply_was_null = done_rx
            .recv_timeout(std::time::Duration::from_secs(10))
            .expect("freeing an actor with a parked ask must unblock the asking thread");
        assert!(
            reply_was_null,
            "a freed handler deposits no value; the ask fails"
        );
        asker.join().expect("asking thread panicked");

        // Half two: the reference was released EXACTLY once.
        assert_eq!(
            crate::reply_channel::active_channel_count(),
            baseline,
            "the orphaned ask channel is released exactly once by the free path"
        );
    }

    /// Ready immediately: a run-to-completion dispatch (the trampoline drove
    /// the coroutine to Ready in one step, deposited the reply, and returned a
    /// null handle) does NOT park — the activation settles normally.
    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn ready_immediately_dispatch_does_not_park() {
        let _sched = NoWorkerSchedulerForTest::install();
        // SAFETY: fresh mailbox with one message.
        let mailbox = unsafe { mailbox::hew_mailbox_new() };
        assert!(!mailbox.is_null());
        assert_eq!(
            // SAFETY: mailbox is live; null payload of size 0 is valid.
            unsafe { mailbox::hew_mailbox_send(mailbox, 1, ptr::null_mut(), 0) },
            0
        );

        let mut actor = stub_actor();
        // noop_dispatch returns null — modelling a handler the trampoline drove
        // to Ready on the first poll (reply deposited, no park).
        actor.dispatch = Some(noop_dispatch);
        actor.mailbox = mailbox.cast();
        actor
            .actor_state
            .store(HewActorState::Runnable as i32, Ordering::Release);
        let actor_ptr: *mut HewActor = (&raw const actor).cast_mut();

        activate_actor(actor_ptr);

        // No park: the actor never reaches Suspended, the slot stays empty.
        assert_ne!(
            actor.actor_state.load(Ordering::Acquire),
            HewActorState::Suspended as i32,
            "a Ready-immediately dispatch must NOT park the activation"
        );
        assert!(
            actor.suspended_cont.load(Ordering::Acquire).is_null(),
            "no handle is parked for a Ready-immediately dispatch"
        );
        assert_eq!(
            actor.cont_tag.load(Ordering::Acquire),
            crate::internal::types::ContTag::Empty as i32,
            "the cont tag stays Empty when nothing parks"
        );

        // SAFETY: single-threaded test; mailbox unused afterwards.
        unsafe { mailbox::hew_mailbox_free(mailbox) };
    }

    /// The counters are process-wide, and tests that hold no scheduler lock
    /// keep adding to them: the stall-takeover tests call
    /// `take_stalled_work` on private schedulers, and every mailbox test sends.
    /// Every reset runs under the scheduler lock, so between resets the counts
    /// only grow. A reset must drop a count far above anything those tests can
    /// add, and a send or receive must raise the count it touches.
    #[test]
    fn metrics_reset_zeroes_interval_counters_and_mailboxes_count_traffic() {
        const EARLIER: u64 = 1 << 48;
        let _guard = SchedTestLock::acquire();
        let counters = [
            &TASKS_SPAWNED,
            &STEALS_TOTAL,
            &MESSAGES_SENT,
            &MESSAGES_RECEIVED,
        ];
        for counter in counters {
            counter.fetch_add(EARLIER, Ordering::Relaxed);
        }
        hew_sched_metrics_reset();
        for counter in counters {
            assert!(
                counter.load(Ordering::Relaxed) < EARLIER,
                "the reset drops what was counted before it"
            );
        }

        // SAFETY: the mailbox is created, used and freed on this thread.
        unsafe {
            let mailbox = mailbox::hew_mailbox_new();
            let value: i32 = 7;
            let sent = MESSAGES_SENT.load(Ordering::Relaxed);
            mailbox::hew_mailbox_send(
                mailbox,
                1,
                std::ptr::addr_of!(value).cast::<c_void>().cast_mut(),
                std::mem::size_of::<i32>(),
            );
            assert!(MESSAGES_SENT.load(Ordering::Relaxed) > sent);
            let received = MESSAGES_RECEIVED.load(Ordering::Relaxed);
            let node = mailbox::hew_mailbox_try_recv(mailbox);
            assert!(!node.is_null());
            mailbox::hew_msg_node_free(node);
            assert!(MESSAGES_RECEIVED.load(Ordering::Relaxed) > received);
            mailbox::hew_mailbox_free(mailbox);
        }
    }

    #[test]
    fn metrics_reset_preserves_an_active_worker_gauge() {
        let _guard = SchedTestLock::acquire();
        let prior = crate::activation::ACTIVE_ACTIVATIONS.swap(1, Ordering::AcqRel);

        hew_sched_metrics_reset();

        assert_eq!(
            hew_sched_metrics_active_workers(),
            1,
            "a live worker must retain its gauge across an interval counter reset"
        );
        crate::activation::ACTIVE_ACTIVATIONS.store(prior, Ordering::Release);
    }

    /// The reactor, which ticks the timer wheel, must be stopped during runtime
    /// cleanup so it doesn't access freed timer-wheel memory. We start the
    /// global wheel (which starts the reactor), then call `hew_runtime_cleanup`
    /// and verify the reactor is stopped.
    #[test]
    fn reactor_stops_during_runtime_cleanup() {
        use crate::timer_periodic::TICKER_TEST_MUTEX;

        // Serialize against the actor/monitor/link test family (all of which hold
        // the shared scheduler-test lock via `runtime_test_guard`):
        // `hew_runtime_cleanup` → `cleanup_all_actors` frees EVERY registered
        // actor, so it must not run while a parallel test still has a live actor
        // (ASan heap-use-after-free). This test manages its own runtime lifecycle
        // (it calls `hew_runtime_cleanup` directly), so it takes the shared lock
        // without installing a runtime, then drives the global wheel itself.
        let _sched_guard = SchedTestLock::acquire();

        // Hold the shared ticker mutex for the duration of this test so it
        // cannot race with timer_periodic tests that poll the same globals.
        let _guard = TICKER_TEST_MUTEX
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);

        // Install a worker-less runtime so `hew_runtime_cleanup`'s runtime-owned
        // sweep (cleanup_all_actors → drain via rt_current) has a runtime to
        // read; cleanup detaches and drops it as its final step.
        install_scheduler_for_test(worker_less_scheduler_for_test());

        // Start the global wheel; the reactor is running before this returns.
        let _tw = crate::timer_periodic::global_wheel();

        // The reactor may have been stopped by a parallel test that shares
        // the global wheel. We can only assert the post-condition.
        hew_runtime_cleanup();

        assert!(
            !crate::reactor::reactor_running(),
            "the reactor must be stopped after runtime cleanup"
        );
    }

    /// Build a worker-less scheduler suitable for deterministic lifecycle tests.
    fn worker_less_scheduler_for_test() -> Scheduler {
        super::worker_less_scheduler()
    }

    /// The default runtime is detached from its slot *before* it is freed, and
    /// freed exactly once on cleanup. A leak detector cannot see thread-backed
    /// handle leaks, so this uses an exact per-instance drop probe
    /// ([`runtime::install_drop_probe_for_test`]).
    #[test]
    fn default_runtime_detaches_before_free_and_drops_exactly_once() {
        let _g = SCHED_TEST_MUTEX
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);

        let rt_ptr = install_scheduler_for_test(worker_less_scheduler_for_test());

        // Bind a per-instance drop probe to *this* runtime so the oracle counts
        // only its own drop, never a concurrent drop from a parallel test.
        let probe = runtime::install_drop_probe_for_test(rt_ptr);

        // While installed, nothing has been freed.
        assert_eq!(
            probe.load(Ordering::SeqCst),
            0,
            "installing the runtime must not free anything"
        );

        // Detach: the slot is cleared, but the box is still alive (not yet freed)
        // — proving the free is driven by the explicit drop, never by the slot.
        let taken = runtime::take_default().expect("a runtime was installed");
        assert!(
            runtime::default_runtime_ptr(Ordering::SeqCst).is_null(),
            "take_default must clear the slot before the runtime is freed"
        );
        assert_eq!(
            probe.load(Ordering::SeqCst),
            0,
            "detaching the runtime from its slot must not free it"
        );

        // Explicit drop is the single free site — exactly once, never twice.
        drop(taken);
        assert_eq!(
            probe.load(Ordering::SeqCst),
            1,
            "the detached runtime must be freed exactly once on explicit drop"
        );

        // The slot is empty and a second teardown is a harmless no-op (no double
        // free): take_default returns None and the drop count is unchanged.
        assert!(runtime::take_default().is_none());
        assert_eq!(
            probe.load(Ordering::SeqCst),
            1,
            "a second teardown of an empty slot must not free anything"
        );
    }

    /// A second `install_default` is a harmless no-op that frees the rejected
    /// runtime exactly once (the "second `hew_sched_init` is a no-op" contract):
    /// no leak of the loser, no displacement of the installed runtime.
    #[test]
    fn second_install_is_noop_and_frees_the_rejected_runtime_once() {
        let _g = SCHED_TEST_MUTEX
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);

        let first = install_scheduler_for_test(worker_less_scheduler_for_test());

        // Attempt to install a second runtime: rejected (slot occupied). Bind a
        // drop probe to the rejected runtime so the oracle counts only *its*
        // free, immune to concurrent drops from parallel tests.
        let rejected = Box::new(RuntimeInner::new(worker_less_scheduler_for_test()));
        let probe = runtime::install_drop_probe_for_test(&raw const *rejected);
        let installed = runtime::install_default(rejected);
        assert!(!installed, "second install must be rejected");
        // The rejected runtime is freed immediately, exactly once.
        assert_eq!(
            probe.load(Ordering::SeqCst),
            1,
            "install_default must free the rejected runtime exactly once"
        );
        // The originally-installed runtime is still the one in the slot.
        assert_eq!(
            runtime::default_runtime_ptr(Ordering::SeqCst),
            first,
            "second install must not displace the installed runtime"
        );

        take_default_runtime_for_test();
    }

    #[test]
    fn spawn_failure_teardown_joins_partial_worker_set_and_drops_scheduler() {
        use std::sync::Arc;

        let _g = SCHED_TEST_MUTEX
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);

        let sched = Scheduler::new(vec![Parker::new()], Vec::new(), 0);
        let _rt_ptr = install_scheduler_for_test(sched);

        let exited = Arc::new(AtomicBool::new(false));
        let exited2 = Arc::clone(&exited);
        let handle = thread::spawn(move || {
            wait_for_scheduler_shutdown();
            exited2.store(true, Ordering::Release);
        });

        teardown_after_spawn_failure(vec![Some(handle)]);

        assert!(
            exited.load(Ordering::Acquire),
            "spawn-failure teardown must join every spawned worker"
        );
        assert!(
            runtime::default_runtime_ptr(Ordering::Acquire).is_null(),
            "spawn-failure teardown must clear the default runtime pointer"
        );
    }

    #[test]
    fn take_scheduler_waits_for_timed_out_worker_authority() {
        let _g = SCHED_TEST_MUTEX
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let rt_ptr = install_scheduler_for_test(worker_less_scheduler_for_test());
        // SAFETY: the installed runtime remains live until the successful retry.
        let sched_ptr: *const Scheduler = unsafe { &raw const (*rt_ptr).scheduler };

        let (release, handle) = gated_worker();

        let timed_out = teardown_workers(sched_ptr, Some(vec![Some(handle)]), true);
        assert!(!timed_out.all_joined);
        assert!(timed_out.runtime.is_none());
        assert_eq!(
            runtime::default_runtime_ptr(Ordering::Acquire),
            rt_ptr,
            "take=true must not detach a runtime with a timed-out worker"
        );
        // SAFETY: timeout retained the installed runtime and scheduler.
        unsafe { &*sched_ptr }.worker_handles.access(|handles| {
            assert_eq!(
                handles.iter().filter(|handle| handle.is_some()).count(),
                1,
                "take=true must preserve the timed-out JoinHandle"
            );
        });

        release.send(()).unwrap();
        let joined = teardown_workers(sched_ptr, None, true);
        assert!(joined.all_joined);
        assert!(
            runtime::default_runtime_ptr(Ordering::Acquire).is_null(),
            "successful retry must detach the runtime"
        );
        drop(joined.runtime);
    }

    /// `hew_sched_shutdown` must skip joining the calling thread's own
    /// handle to avoid self-join deadlock.  We insert the spawned
    /// thread's `JoinHandle` into `worker_handles` and then call
    /// `hew_sched_shutdown` from that same thread.
    #[test]
    fn shutdown_skips_self_join() {
        let _g = SCHED_TEST_MUTEX
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);

        let sched = Scheduler::new(vec![Parker::new()], Vec::new(), 0);
        let _rt_ptr = install_scheduler_for_test(sched);

        let (installed, wait_installed) = std::sync::mpsc::channel();
        let (done, completion) = std::sync::mpsc::channel();
        let handle = thread::spawn(move || {
            wait_installed.recv_timeout(EVENT_TIMEOUT).unwrap();
            // Now worker_handles contains our own JoinHandle.  Without
            // the self-join skip this would deadlock.
            hew_sched_shutdown();
            done.send(()).unwrap();
        });

        // Insert the thread's handle into worker_handles so
        // hew_sched_shutdown will encounter it during the join loop.
        {
            let sched = get_scheduler().expect("scheduler installed above");
            sched
                .worker_handles
                .access(|handles| handles.push(Some(handle)));
        }
        installed.send(()).unwrap();
        completion
            .recv_timeout(EVENT_TIMEOUT)
            .expect("self shutdown must return");

        // A later caller owns and joins the finished self handle before freeing
        // the runtime.
        hew_runtime_cleanup();
        assert!(
            runtime::default_runtime_ptr(Ordering::Acquire).is_null(),
            "cleanup must join the deferred self handle and reclaim the runtime"
        );
    }

    #[test]
    fn shutdown_releases_worker_handles_while_join_pending() {
        use std::sync::Arc;

        let _g = SCHED_TEST_MUTEX
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);

        let sched = Scheduler::new(vec![Parker::new()], Vec::new(), 0);
        let rt_ptr = install_scheduler_for_test(sched);
        // Stable borrow of the installed scheduler for this test's field reads;
        // valid until `take_default_runtime_for_test` frees the runtime below.
        // SAFETY: `rt_ptr` is live for the whole test (held under SCHED_TEST_MUTEX).
        let sched_ptr: *const Scheduler = unsafe { &raw const (*rt_ptr).scheduler };

        let (release_worker, handle) = gated_worker();
        // SAFETY: sched_ptr borrows the installed runtime, valid until cleanup below.
        unsafe { &*sched_ptr }
            .worker_handles
            .access(|handles| handles.push(Some(handle)));

        let shutdown_done = Arc::new(AtomicBool::new(false));
        let shutdown_done2 = Arc::clone(&shutdown_done);
        let shutdown_thread = thread::spawn(move || {
            hew_sched_shutdown();
            shutdown_done2.store(true, Ordering::Release);
        });

        // worker_handles must stay accessible while shutdown joins a blocked
        // worker; wait for the handles to transfer, not just the shutdown flag.
        wait_for("shutdown to take the worker handles", || {
            // SAFETY: the scheduler remains installed until cleanup below.
            unsafe { &*sched_ptr }
                .worker_handles
                .try_access(|handles| handles.is_empty())
                == Some(true)
        });
        let join_pending = !shutdown_done.load(Ordering::Acquire);

        release_worker.send(()).unwrap();
        shutdown_thread.join().unwrap();
        // SAFETY: sched_ptr remains valid until the cleanup swap below.
        let handles_empty = unsafe { &*sched_ptr }
            .worker_handles
            .access(|handles| handles.is_empty());

        take_default_runtime_for_test();
        assert!(
            join_pending,
            "shutdown should still be waiting on the worker join during the concurrent touch"
        );
        assert!(shutdown_done.load(Ordering::Acquire));
        assert!(handles_empty);
    }

    #[test]
    fn runtime_cleanup_joins_workers_and_drops_scheduler() {
        use std::sync::Arc;

        // Serialize against the actor/monitor/link test family (all of which hold
        // the shared scheduler-test lock via `runtime_test_guard`): this test runs
        // the process-global `hew_runtime_cleanup` → `cleanup_all_actors`, which
        // frees EVERY actor in the registry. Without serialization it tears down
        // an actor a parallel libtest thread is still using (ASan
        // heap-use-after-free). This test installs and manages its own runtime, so
        // it takes the shared lock directly (no guard-installed runtime).
        let _sched_guard = SchedTestLock::acquire();

        install_scheduler_for_test(worker_less_scheduler_for_test());

        let joined = Arc::new(AtomicBool::new(false));
        let joined2 = Arc::clone(&joined);
        let handle = thread::spawn(move || {
            wait_for_scheduler_shutdown();
            joined2.store(true, Ordering::Release);
        });
        get_scheduler()
            .expect("scheduler installed above")
            .worker_handles
            .access(|handles| handles.push(Some(handle)));

        hew_runtime_cleanup();
        assert!(
            joined.load(Ordering::Acquire),
            "runtime cleanup must join any remaining worker handles"
        );
        assert!(
            runtime::default_runtime_ptr(Ordering::Acquire).is_null(),
            "runtime cleanup must clear the default runtime pointer"
        );
    }

    #[test]
    fn timed_out_real_worker_keeps_runtime_installed_until_later_cleanup() {
        let _sched_guard = SchedTestLock::acquire();
        assert!(
            runtime::default_runtime_ptr(Ordering::Acquire).is_null(),
            "test requires an empty default runtime slot"
        );

        let (_gate, entered, release) = WorkerShutdownGateGuard::install(0);
        assert_eq!(hew_sched_init(), 0, "real scheduler init");
        assert_eq!(
            hew_sched_init(),
            0,
            "second scheduler init on an already-initialized runtime must stay idempotent"
        );
        let rt_ptr = runtime::default_runtime_ptr(Ordering::Acquire);
        assert!(!rt_ptr.is_null(), "real scheduler must install a runtime");
        let probe = runtime::install_drop_probe_for_test(rt_ptr);

        let shutdown = thread::spawn(|| hew_sched_shutdown());
        entered.wait();
        shutdown.join().expect("scheduler shutdown must return");

        let installed = runtime::default_runtime_ptr(Ordering::Acquire);
        assert_eq!(
            installed, rt_ptr,
            "shutdown timeout must retain the runtime"
        );
        assert_eq!(
            probe.load(Ordering::Acquire),
            0,
            "shutdown timeout must not drop the runtime"
        );
        // SAFETY: the runtime remains installed until the final cleanup below.
        let sched = unsafe { &(*rt_ptr).scheduler };
        assert_eq!(
            sched.worker_join_state.load(Ordering::Acquire),
            WORKERS_PENDING,
            "shutdown timeout must publish pending-worker state"
        );
        sched.worker_handles.access(|handles| {
            assert_eq!(
                handles.iter().filter(|handle| handle.is_some()).count(),
                1,
                "the timed-out worker handle must remain scheduler-owned"
            );
        });

        hew_runtime_cleanup();
        assert_eq!(
            runtime::default_runtime_ptr(Ordering::Acquire),
            rt_ptr,
            "cleanup timeout must retain the runtime"
        );
        assert_eq!(
            probe.load(Ordering::Acquire),
            0,
            "cleanup timeout must not drop the runtime"
        );

        release.wait();
        hew_runtime_cleanup();
        assert!(
            runtime::default_runtime_ptr(Ordering::Acquire).is_null(),
            "later cleanup must join the released worker and detach the runtime"
        );
        assert_eq!(
            probe.load(Ordering::Acquire),
            1,
            "later cleanup must reclaim the runtime exactly once"
        );
    }

    /// Drop-order oracle for supervisor roots: a registered
    /// top-level supervisor root lives in the runtime-owned `supervisor_roots`
    /// list, and `hew_runtime_cleanup` frees it via `free_registered_supervisors`
    /// **while the runtime is still installed** — before the runtime is detached
    /// and dropped.
    ///
    /// `free_registered_supervisors` consumes that list while the runtime is
    /// still installed, and detach/drop remains the final step.
    #[test]
    fn runtime_cleanup_frees_supervisor_root_before_detach() {
        let _g = SCHED_TEST_MUTEX
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);

        install_scheduler_for_test(worker_less_scheduler_for_test());

        // Register a top-level supervisor root on the runtime-owned list.
        let sup = crate::supervisor::test_tree::unstarted();
        // SAFETY: sup is a valid pointer.
        unsafe { crate::shutdown::hew_shutdown_register_supervisor(sup) };
        assert!(
            crate::shutdown::is_supervisor_registered_for_test(sup),
            "supervisor root must be registered on the runtime-owned list before cleanup"
        );

        // Bind a per-instance drop probe to the installed runtime so the oracle
        // counts only its own drop, immune to concurrent parallel-test drops.
        let probe =
            runtime::install_drop_probe_for_test(runtime::default_runtime_ptr(Ordering::SeqCst));

        hew_runtime_cleanup();

        assert!(
            runtime::default_runtime_ptr(Ordering::SeqCst).is_null(),
            "cleanup must detach the runtime as its final step"
        );
        assert_eq!(
            probe.load(Ordering::SeqCst),
            1,
            "cleanup must drop the runtime exactly once after sweeping supervisor roots"
        );
    }

    #[test]
    fn runtime_cleanup_after_main_skips_unjoined_runtime() {
        let _g = SCHED_TEST_MUTEX
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);

        install_scheduler_for_test(worker_less_scheduler_for_test());

        let sup = crate::supervisor::test_tree::unstarted();
        // SAFETY: sup is valid and remains registered until cleanup below.
        unsafe { crate::shutdown::hew_shutdown_register_supervisor(sup) };

        hew_runtime_cleanup_after_main();

        assert!(
            !runtime::default_runtime_ptr(Ordering::SeqCst).is_null(),
            "main-return cleanup must not detach a runtime whose workers were not shut down"
        );
        assert!(
            crate::shutdown::is_supervisor_registered_for_test(sup),
            "unsafe-to-clean main return must leave supervisor roots for process teardown"
        );

        hew_runtime_cleanup();
    }

    #[test]
    fn drain_is_idle_requires_empty_scheduler() {
        let _g = SCHED_TEST_MUTEX
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        // SAFETY: single-threaded test setup; the deque lives for the whole test.
        let (queued_work, queued_stealer) = unsafe { crate::deque::WorkDeque::new() };
        let sched = Scheduler::new(vec![Parker::new()], vec![queued_stealer], 0);
        let rt_ptr = install_scheduler_for_test(sched);
        // Stable borrow of the installed scheduler; valid until teardown below.
        // SAFETY: `rt_ptr` is live for the whole test (held under SCHED_TEST_MUTEX).
        let sched_ptr: *const Scheduler = unsafe { &raw const (*rt_ptr).scheduler };

        crate::activation::ACTIVE_ACTIVATIONS.store(0, Ordering::Release);
        assert!(
            drain_is_idle(),
            "empty scheduler should be considered drained"
        );

        crate::activation::ACTIVE_ACTIVATIONS.store(1, Ordering::Release);
        assert!(
            !drain_is_idle(),
            "active worker must keep drain wait alive until dispatch completes"
        );

        crate::activation::ACTIVE_ACTIVATIONS.store(0, Ordering::Release);
        // SAFETY: sched_ptr was allocated above and remains owned by this test.
        unsafe {
            (&*sched_ptr)
                .global_queue
                .push(std::ptr::dangling_mut::<()>());
        };
        assert!(
            !drain_is_idle(),
            "global queue work must keep drain wait alive"
        );
        // SAFETY: sched_ptr remains valid until the cleanup swap below.
        let drain_local = unsafe { &*sched_ptr };
        assert!(
            drain_local
                .global_queue
                .steal_batch_and_pop(&queued_work)
                .is_some(),
            "test setup must be able to drain injected work"
        );
        while queued_work.pop().is_some() {}

        queued_work.push(std::ptr::dangling_mut::<()>());
        assert!(
            !drain_is_idle(),
            "local worker deque work must keep drain wait alive"
        );
        assert_eq!(queued_work.pop(), Some(std::ptr::dangling_mut::<()>()));
        assert!(
            drain_is_idle(),
            "scheduler should report drained after work clears"
        );

        let mut suspended = stub_actor();
        suspended.id = 0xD2A1_0002;
        suspended
            .actor_state
            .store(HewActorState::Suspended as i32, Ordering::Release);
        let suspended_ptr = &raw mut suspended;
        // SAFETY: the stack actor remains live until it is untracked below.
        assert!(unsafe { crate::lifetime::live_actors::track_test_actor(suspended_ptr) });
        assert!(
            !drain_is_idle(),
            "a parked handler must keep shutdown draining independently of wake source"
        );
        assert!(crate::lifetime::live_actors::untrack_actor(suspended_ptr));
        assert!(
            drain_is_idle(),
            "removing the final parked activation must restore idle"
        );

        take_default_runtime_for_test();
        crate::activation::ACTIVE_ACTIVATIONS.store(0, Ordering::Release);
    }

    /// A worker that claims, moves work and releases while the idle scan is
    /// between its reads leaves every queue looking empty; the changed claim
    /// epoch is what refuses idle. Without the closing epoch read the scan
    /// reports idle here.
    #[test]
    fn a_claim_opened_and_closed_during_the_idle_scan_is_not_idle() {
        fn claim_and_release_worker_zero() {
            let sched = get_scheduler().expect("worker-less scheduler installed");
            drop(ActivationClaim::new(&sched.workers[0].epoch));
        }
        struct HookGuard;
        impl Drop for HookGuard {
            fn drop(&mut self) {
                DRAIN_SCAN_HOOK.access(|hook| *hook = None);
            }
        }

        let _sched = NoWorkerSchedulerForTest::install();
        crate::activation::ACTIVE_ACTIVATIONS.store(0, Ordering::Release);
        assert!(drain_is_idle(), "an empty scheduler is idle");

        let hook = HookGuard;
        DRAIN_SCAN_HOOK.access(|slot| *slot = Some(claim_and_release_worker_zero));
        assert!(
            !drain_is_idle(),
            "a claim inside the scan may have moved work past it"
        );
        drop(hook);
        assert!(drain_is_idle(), "with no claim during the scan it is idle");
    }

    /// An off-pool wake makes its actor runnable before it pushes the queue
    /// entry. In that gap the actor is on no queue and no worker holds it;
    /// its runnable state is what keeps the drain waiting.
    #[test]
    fn runnable_actor_between_its_wake_and_queue_push_is_not_idle() {
        let _sched = NoWorkerSchedulerForTest::install();
        crate::activation::ACTIVE_ACTIVATIONS.store(0, Ordering::Release);
        let mut woken = stub_actor();
        woken.id = 0xD2A1_0004;
        woken
            .actor_state
            .store(HewActorState::Runnable as i32, Ordering::Release);
        let woken_ptr = &raw mut woken;
        // SAFETY: the stack actor remains live until it is untracked below.
        assert!(unsafe { crate::lifetime::live_actors::track_test_actor(woken_ptr) });
        assert!(
            !drain_is_idle(),
            "a runnable actor not yet queued is work still to drain"
        );
        woken
            .actor_state
            .store(HewActorState::Idle as i32, Ordering::Release);
        assert!(
            drain_is_idle(),
            "an idle tracked actor leaves the drain idle"
        );
        assert!(crate::lifetime::live_actors::untrack_actor(woken_ptr));
    }

    /// The suspended-actor drain rule (the ask-abandonment table):
    /// suspended without an ask → blocks the drain; suspended with a LIVE ask
    /// → blocks; suspended with a CANCELLED ask → does NOT block. An abandoned
    /// ask (`await … | after d` deadline / cancel already resolved the caller)
    /// is not in-flight work, and holding the drain open on it regresses the
    /// never-hangs abandonment contract into a drain timeout + abnormal exit.
    #[test]
    fn drain_gate_applies_the_suspended_actor_ask_abandonment_table() {
        let _g = SCHED_TEST_MUTEX
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        install_scheduler_for_test(worker_less_scheduler_for_test());
        crate::activation::ACTIVE_ACTIVATIONS.store(0, Ordering::Release);

        let mut suspended = stub_actor();
        suspended.id = 0xD2A1_0003;
        suspended
            .actor_state
            .store(HewActorState::Suspended as i32, Ordering::Release);
        let suspended_ptr = &raw mut suspended;
        // SAFETY: the stack actor remains live until it is untracked below.
        assert!(unsafe { crate::lifetime::live_actors::track_test_actor(suspended_ptr) });
        assert!(
            !drain_is_idle(),
            "a parked handler with no ask must keep shutdown draining"
        );

        // Attach a live ask: the gate slot owns a retained channel reference,
        // mirroring the suspend edge.
        let ask_channel = crate::reply_channel::hew_reply_channel_new();
        assert!(!ask_channel.is_null());
        // SAFETY: `ask_channel` was just created and is live.
        unsafe { crate::reply_channel::hew_reply_channel_retain(ask_channel) };
        suspended
            .parked_ask_channel
            .store(ask_channel.cast(), Ordering::Release);
        assert!(
            !drain_is_idle(),
            "a parked handler serving a LIVE ask is in-flight work and must \
             keep shutdown draining"
        );

        // Abandon the ask (the `await … | after d` deadline / cancel path sets
        // this flag): the parked handler is no longer in-flight work.
        // SAFETY: `ask_channel` is live; cancel only records the flag.
        unsafe { crate::reply_channel::hew_reply_channel_cancel(ask_channel) };
        assert!(
            drain_is_idle(),
            "a parked handler whose dispatching ask was abandoned must not \
             hold the shutdown drain open"
        );

        // Release the gate reference through the production helper (swap under
        // the registry lock), then drop the constructor reference.
        release_parked_ask_channel(&suspended);
        assert!(
            suspended
                .parked_ask_channel
                .load(Ordering::Acquire)
                .is_null(),
            "gate release must clear the slot"
        );
        // SAFETY: releases the `hew_reply_channel_new` constructor reference.
        unsafe { crate::reply_channel::hew_reply_channel_free(ask_channel) };
        assert!(
            !drain_is_idle(),
            "clearing the gate returns the parked handler to the no-ask rule: \
             it blocks the drain again"
        );

        assert!(crate::lifetime::live_actors::untrack_actor(suspended_ptr));
        assert!(
            drain_is_idle(),
            "removing the final parked activation must restore idle"
        );

        take_default_runtime_for_test();
        crate::activation::ACTIVE_ACTIVATIONS.store(0, Ordering::Release);
    }

    /// A budget-exhausted actor's requeue leaves the worker's LIFO slot to the
    /// peer it woke, so the peer runs next and the requeue waits at the FIFO
    /// tail. Taking the slot would evict the peer and resume the same actor.
    #[test]
    fn budget_exhausted_requeue_leaves_woken_peer_in_lifo_slot() {
        static PEER: AtomicPtr<HewActor> = AtomicPtr::new(ptr::null_mut());
        unsafe extern "C-unwind" fn wake_peer_dispatch(
            _ctx: *mut crate::execution_context::HewExecutionContext,
            _state: *mut c_void,
            _msg_type: i32,
            _data: *mut c_void,
            _size: usize,
            _borrow_mode: i32,
        ) -> *mut c_void {
            sched_enqueue(PEER.load(Ordering::Acquire));
            ptr::null_mut()
        }

        let sched = NoWorkerSchedulerForTest::install();
        // SAFETY: the test thread owns this deque and stands in for its worker.
        let (local, _stealer) = unsafe { crate::deque::WorkDeque::new() };
        let sched_ref = get_scheduler().expect("worker-less scheduler installed");
        let _worker = CurrentWorkerDequeGuard::enter(&sched_ref, 0, &local);

        // SAFETY: fresh mailbox, owned through the end of the test.
        let mailbox = unsafe { mailbox::hew_mailbox_new() };
        assert!(!mailbox.is_null());
        for msg_type in [1, 2] {
            // SAFETY: `mailbox` is live and the empty payload has no ownership.
            let sent = unsafe { mailbox::hew_mailbox_send(mailbox, msg_type, ptr::null_mut(), 0) };
            assert_eq!(sent, 0);
        }

        let mut peer = stub_actor();
        peer.id = 0x2849_0002;
        let peer_ptr: *mut HewActor = (&raw mut peer).cast();
        PEER.store(peer_ptr, Ordering::Release);

        let mut actor = stub_actor();
        actor.id = 0x2849_0001;
        actor.dispatch = Some(wake_peer_dispatch);
        actor.mailbox = mailbox.cast();
        actor
            .actor_state
            .store(HewActorState::Runnable as i32, Ordering::Release);
        actor.budget.store(1, Ordering::Release);
        let actor_ptr: *mut HewActor = (&raw mut actor).cast();

        activate_actor(actor_ptr);

        let slot = get_scheduler()
            .expect("worker-less scheduler installed")
            .workers[0]
            .lifo
            .swap(ptr::null_mut(), Ordering::SeqCst);
        let evicted = local.pop();
        let requeued = sched.take_global_with_queue_ref();
        assert_eq!(slot, peer_ptr, "the woken peer keeps the LIFO slot");
        assert!(evicted.is_none(), "the requeue must not evict the peer");
        assert_eq!(
            requeued,
            Some(actor_ptr),
            "the budget-exhausted actor waits at the FIFO tail"
        );

        // SAFETY: each pointer was taken from exactly one queue entry.
        unsafe {
            release_scheduler_queue_ref(slot);
            release_scheduler_queue_ref(actor_ptr);
        }
        assert_eq!(peer.send_pin_count.load(Ordering::Acquire), 0);
        assert_eq!(actor.send_pin_count.load(Ordering::Acquire), 0);
        PEER.store(ptr::null_mut(), Ordering::Release);

        // SAFETY: the activation returned; this test is the sole consumer of
        // the message the exhausted budget left behind.
        unsafe {
            let msg = mailbox::hew_mailbox_try_recv(mailbox);
            assert!(!msg.is_null());
            hew_msg_node_free(msg);
            mailbox::hew_mailbox_free(mailbox);
        }
    }

    #[test]
    fn dequeued_self_reenqueue_waits_for_prior_activation_release() {
        let sched = NoWorkerSchedulerForTest::install();

        // SAFETY: fresh mailbox, owned through the end of the test.
        let mailbox = unsafe { mailbox::hew_mailbox_new() };
        assert!(!mailbox.is_null());
        for msg_type in [1, 2] {
            // SAFETY: `mailbox` is live and the empty payload has no ownership.
            let sent = unsafe { mailbox::hew_mailbox_send(mailbox, msg_type, ptr::null_mut(), 0) };
            assert_eq!(sent, 0);
        }

        let mut actor = stub_actor();
        actor.id = 0x2848;
        actor.dispatch = Some(noop_dispatch);
        actor.mailbox = mailbox.cast();
        actor
            .actor_state
            .store(HewActorState::Runnable as i32, Ordering::Release);
        actor.budget.store(1, Ordering::Release);
        let actor_ptr: *mut HewActor = (&raw mut actor).cast();
        let actor_addr = actor_ptr as usize;

        // Hold the first activation after it has consumed one message,
        // transitioned Running -> Runnable, and published its self-reenqueue,
        // but before its ownership guard can clear `dispatch_active`.
        let (owner_hook, owner_entered, owner_release) =
            ActivationHookGuard::install_pre_terminal_lock(actor.id);
        let owner = std::thread::spawn(move || activate_actor(actor_addr as *mut HewActor));
        owner_entered.wait();

        assert_eq!(
            actor.actor_state.load(Ordering::Acquire),
            HewActorState::Runnable as i32
        );
        assert!(actor.dispatch_active.load(Ordering::Acquire));
        // SAFETY: the first activation consumed exactly one of the two nodes.
        assert_eq!(unsafe { mailbox::hew_mailbox_len(mailbox) }, 1);

        let queued = sched
            .take_global_with_queue_ref()
            .expect("budget exhaustion must publish the self-reenqueue");
        assert_eq!(queued, actor_ptr);

        // Drive the real production dequeue path until it observes the busy
        // ownership marker. The retained queue reference keeps the actor live
        // across this handoff.
        let (busy_hook, busy_entered, busy_release) =
            SchedulerQueueHandoffHookGuard::install_activate_claim_busy(actor.id);
        let queued_addr = queued as usize;
        let consumer =
            std::thread::spawn(move || activate_queued_actor(queued_addr as *mut HewActor, None));
        busy_entered.wait();

        // Let the old activation release ownership, then let the dequeuer
        // finish the claim handoff and consume the remaining message.
        owner_release.wait();
        owner.join().expect("first activation must return");
        drop(owner_hook);
        busy_release.wait();
        consumer.join().expect("second activation must return");
        drop(busy_hook);

        // SAFETY: both production activations have joined.
        assert_eq!(unsafe { mailbox::hew_mailbox_len(mailbox) }, 0);
        assert_eq!(
            actor.actor_state.load(Ordering::Acquire),
            HewActorState::Idle as i32
        );
        assert!(!actor.dispatch_active.load(Ordering::Acquire));
        assert_eq!(actor.send_pin_count.load(Ordering::Acquire), 0);
        assert!(
            sched.take_global_with_queue_ref().is_none(),
            "completed handoff must not leave a duplicate queue entry"
        );

        // SAFETY: both threads joined and the actor will no longer use its
        // test-owned mailbox.
        unsafe { mailbox::hew_mailbox_free(mailbox) };
    }

    /// An actor that a worker has POPPED but not yet activated is not idle.
    ///
    /// The window is real and was reachable: `local.pop()` takes the actor off
    /// the queue, and `crate::activation::ACTIVE_ACTIVATIONS` is only incremented later, inside the
    /// dispatch. An observer in between saw empty queues and zero active
    /// workers — "idle" — while a dispatch that may CRASH an actor was about to
    /// run, and shutdown joined the workers on that answer.
    ///
    /// The pre-claim handoff hook parks a REAL worker in exactly that window,
    /// so this is a deterministic rendezvous rather than a repeated-attempt
    /// probe. Without the pop-to-activation claim the assertion below fails on
    /// the first run.
    #[test]
    fn a_popped_actor_awaiting_activation_is_not_idle() {
        struct MailboxGuard(*mut mailbox::HewMailbox);
        impl Drop for MailboxGuard {
            fn drop(&mut self) {
                // SAFETY: owned exclusively after `_scheduler` joins workers in Drop.
                unsafe { mailbox::hew_mailbox_free(self.0) };
            }
        }

        struct ReleaseOnDrop(Option<std::sync::Arc<std::sync::Barrier>>);
        impl ReleaseOnDrop {
            fn release(&mut self) {
                if let Some(barrier) = self.0.take() {
                    barrier.wait();
                }
            }
        }
        impl Drop for ReleaseOnDrop {
            fn drop(&mut self) {
                self.release();
            }
        }

        let _rt = crate::runtime_test_guard();
        // SAFETY: fresh mailbox, owned through the end of the test and freed
        // after `_scheduler` shuts down and joins workers.
        let mailbox = unsafe { mailbox::hew_mailbox_new() };
        assert!(!mailbox.is_null());
        let _mailbox_guard = MailboxGuard(mailbox);
        // SAFETY: `mailbox` is live and the empty payload has no ownership.
        let sent = unsafe { mailbox::hew_mailbox_send(mailbox, 1, ptr::null_mut(), 0) };
        assert_eq!(sent, 0);

        // Declared before `_scheduler` so worker teardown finishes before `actor`
        // and its mailbox leave scope, even during a panic unwind.
        let mut actor = stub_actor();
        actor.id = 0x5EED_0001;
        actor.dispatch = Some(noop_dispatch);
        actor.mailbox = mailbox.cast();
        actor
            .actor_state
            .store(HewActorState::Runnable as i32, Ordering::Release);
        actor.budget.store(1, Ordering::Release);
        let actor_ptr: *mut HewActor = (&raw mut actor).cast();

        let _scheduler = RealSchedulerForTest::install();

        let (hook, entered, release) =
            SchedulerQueueHandoffHookGuard::install_activate_pre_claim(actor.id);

        // Publish through the production enqueue so a real worker pops it.
        sched_enqueue(actor_ptr);

        // The worker is now inside `activate_queued_actor`, past the pop and
        // before the claim: the actor is on no queue and in no activation.
        entered.wait();
        let mut release_guard = ReleaseOnDrop(Some(release));
        assert!(
            settled_claim_epochs(&get_scheduler().expect("real scheduler installed")).is_none(),
            "a worker holding a popped actor must hold its claim"
        );
        assert!(
            !drain_is_idle(),
            "the scheduler is not idle while a popped actor has not reached its \
             activation; reading idle here is what let shutdown join the workers \
             over a queued crash"
        );

        release_guard.release();
        drop(hook);

        // The counterfactual: once the activation completes, the same probe
        // reports idle. Without it, a permanently-false `drain_is_idle` would
        // pass the assertion above while breaking every drain.
        wait_for(
            "the activation to finish and the scheduler to become idle",
            drain_is_idle,
        );
    }

    #[test]
    fn omitting_busy_handoff_retry_strands_self_reenqueue() {
        let sched = NoWorkerSchedulerForTest::install();

        // SAFETY: fresh mailbox, owned through the end of the test.
        let mailbox = unsafe { mailbox::hew_mailbox_new() };
        assert!(!mailbox.is_null());
        for msg_type in [1, 2] {
            // SAFETY: `mailbox` is live and the empty payload has no ownership.
            let sent = unsafe { mailbox::hew_mailbox_send(mailbox, msg_type, ptr::null_mut(), 0) };
            assert_eq!(sent, 0);
        }

        let mut actor = stub_actor();
        actor.id = 0x2848_0001;
        actor.dispatch = Some(noop_dispatch);
        actor.mailbox = mailbox.cast();
        actor
            .actor_state
            .store(HewActorState::Runnable as i32, Ordering::Release);
        actor.budget.store(1, Ordering::Release);
        let actor_ptr: *mut HewActor = (&raw mut actor).cast();
        let actor_addr = actor_ptr as usize;

        let (owner_hook, owner_entered, owner_release) =
            ActivationHookGuard::install_pre_terminal_lock(actor.id);
        let owner = std::thread::spawn(move || activate_actor(actor_addr as *mut HewActor));
        owner_entered.wait();

        let queued = sched
            .take_global_with_queue_ref()
            .expect("budget exhaustion must publish the self-reenqueue");
        assert_eq!(queued, actor_ptr);
        // SAFETY: `queued` transfers the real self-reenqueue reference, and
        // the owner rendezvous keeps `dispatch_active` busy.
        assert!(unsafe { discard_dequeued_if_busy_omitting_handoff_retry_for_test(queued) });

        owner_release.wait();
        owner.join().expect("first activation must return");
        drop(owner_hook);

        assert_eq!(
            actor.actor_state.load(Ordering::Acquire),
            HewActorState::Runnable as i32
        );
        assert!(!actor.dispatch_active.load(Ordering::Acquire));
        // SAFETY: only the first production activation consumed a node.
        assert_eq!(unsafe { mailbox::hew_mailbox_len(mailbox) }, 1);
        assert_eq!(actor.send_pin_count.load(Ordering::Acquire), 0);
        assert!(
            sched.take_global_with_queue_ref().is_none(),
            "pre-fix discard leaves no scheduler entry for the Runnable actor"
        );

        // Retire the deliberately stranded node before freeing the test-owned
        // mailbox.
        // SAFETY: both threads joined and this test is now the sole consumer.
        unsafe {
            let msg = mailbox::hew_mailbox_try_recv(mailbox);
            assert!(!msg.is_null());
            hew_msg_node_free(msg);
            mailbox::hew_mailbox_free(mailbox);
        }
    }

    #[test]
    #[allow(
        clippy::too_many_lines,
        reason = "single scenario test keeps setup, hook assertion, and cleanup together"
    )]
    fn activate_keeps_worker_active_until_reenqueue_decision_finishes() {
        static HOOK_SEEN: AtomicBool = AtomicBool::new(false);

        fn assert_pending_work_still_counts_active(_actor: *mut HewActor) {
            HOOK_SEEN.store(true, Ordering::Release);
            assert_eq!(
                crate::activation::ACTIVE_ACTIVATIONS.load(Ordering::Acquire),
                1,
                "worker must stay active until re-enqueue decision is resolved"
            );
            assert!(
                !drain_is_idle(),
                "shutdown drain must not observe idle while activation still owns pending work"
            );
        }

        let _g = SCHED_TEST_MUTEX
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);

        let _hook = ActivatePreReenqueueHookGuard::install(assert_pending_work_still_counts_active);
        HOOK_SEEN.store(false, Ordering::Release);

        let sched = Scheduler::new(vec![Parker::new()], Vec::new(), 0);
        let rt_ptr = install_scheduler_for_test(sched);
        // Stable borrow of the installed scheduler; valid until teardown below.
        // SAFETY: `rt_ptr` is live for the whole test (held under SCHED_TEST_MUTEX).
        let sched_ptr: *const Scheduler = unsafe { &raw const (*rt_ptr).scheduler };

        // SAFETY: mailbox is created for this test and freed before exit.
        let mailbox = unsafe { mailbox::hew_mailbox_new() };
        assert!(!mailbox.is_null());
        assert_eq!(
            // SAFETY: mailbox is valid and owned by this test.
            unsafe { mailbox::hew_mailbox_send(mailbox, 1, ptr::null_mut(), 0) },
            0
        );
        assert_eq!(
            // SAFETY: mailbox is valid and owned by this test.
            unsafe { mailbox::hew_mailbox_send(mailbox, 2, ptr::null_mut(), 0) },
            0
        );

        let actor = HewActor {
            sched_link_next: AtomicPtr::new(ptr::null_mut()),
            id: 7,
            state: ptr::null_mut(),
            state_size: 0,
            dispatch: Some(noop_dispatch),
            mailbox: mailbox.cast(),
            actor_state: AtomicI32::new(HewActorState::Runnable as i32),
            budget: AtomicI32::new(1),
            init_state: ptr::null_mut(),
            init_state_size: 0,
            coalesce_match_fn: None,
            terminate_fn: None,
            state_drop_fn: None,
            state_clone_fn: None,
            terminate_called: AtomicBool::new(false),
            terminate_finished: AtomicBool::new(false),
            dispatch_active: AtomicBool::new(false),
            error_code: AtomicI32::new(0),
            supervisor: ptr::null_mut(),
            supervisor_child_index: -1,
            priority: AtomicI32::new(actor::HEW_PRIORITY_NORMAL),
            idle_count: AtomicI32::new(0),
            hibernation_threshold: AtomicI32::new(0),
            hibernating: AtomicI32::new(0),
            prof_messages_processed: AtomicU64::new(0),
            prof_processing_time_ns: AtomicU64::new(0),
            suspended_cont: AtomicPtr::new(std::ptr::null_mut()),
            cont_tag: AtomicI32::new(crate::internal::types::ContTag::Empty as i32),
            pending_wake: AtomicBool::new(false),
            suspended_reply_channel: AtomicPtr::new(std::ptr::null_mut()),
            suspended_cancel_token: AtomicPtr::new(std::ptr::null_mut()),
            runtime_id: crate::runtime_id::RuntimeId::DEFAULT,
            runtime: crate::platform::executor::RuntimeHandle::null(),
            send_pin_count: std::sync::atomic::AtomicU32::new(0),
            local_pid_id: crate::lifetime::local_handles::HewLocalPidId::INVALID,
            sys_dispatch: None,
            state_drop_consumed: AtomicBool::new(false),
            parked_ask_channel: AtomicPtr::new(std::ptr::null_mut()),
            checked_invocation: AtomicPtr::new(std::ptr::null_mut()),
            #[cfg(not(target_arch = "wasm32"))]
            external_trap: crate::actor::ExternalTrap::new(),
            #[cfg(not(target_arch = "wasm32"))]
            native: None,
            parse_errors: crate::parse_error_slot::ActorParseErrors::new(),
            state_lock: crate::actor::ActorStateLock::new(),
        };
        let actor_ptr: *mut HewActor = (&raw const actor).cast_mut();

        crate::activation::ACTIVE_ACTIVATIONS.store(0, Ordering::Release);
        activate_actor(actor_ptr);

        assert!(
            HOOK_SEEN.load(Ordering::Acquire),
            "test hook must run before the re-enqueue decision"
        );
        assert_eq!(
            crate::activation::ACTIVE_ACTIVATIONS.load(Ordering::Acquire),
            0
        );
        // SAFETY: sched_ptr remains valid until the cleanup swap below.
        let sched = unsafe { &*sched_ptr };
        assert!(
            !sched.global_queue.is_empty(),
            "pending mailbox work must be re-enqueued before the worker becomes idle"
        );

        // Drain the scheduled actor pointer so the scheduler can be dropped cleanly.
        // SAFETY: single-threaded test cleanup; the deque lives for the rest of the test.
        let (drain_deque, _drain_stealer) = unsafe { crate::deque::WorkDeque::new() };
        assert_eq!(
            sched.global_queue.steal_batch_and_pop(&drain_deque),
            Some(actor_ptr.cast())
        );
        while drain_deque.pop().is_some() {}

        // SAFETY: mailbox is owned by this test and no longer referenced after activation.
        unsafe { mailbox::hew_mailbox_free(mailbox) };

        take_default_runtime_for_test();
        crate::activation::ACTIVE_ACTIVATIONS.store(0, Ordering::Release);
    }

    /// Two retained ask nodes enter the real mailbox. `activate_actor` dequeues
    /// the first (making it the frame-owned in-flight ask), then deterministic
    /// crash injection drives the production trap publisher while the second
    /// ask is still queued. The trap must reclaim the queued node BEFORE
    /// notification can transfer the crashed incarnation, and the activation
    /// must independently retire its in-flight node. Exact node identities,
    /// channel refs, exact actor-registry identity, and coroutine-frame gauges
    /// all balance.
    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    #[expect(
        clippy::undocumented_unsafe_blocks,
        reason = "the production-path FFI witness keeps exact ownership assertions in activation order"
    )]
    fn injected_crash_settles_inflight_and_queued_asks_before_activation_returns() {
        let _rt = crate::runtime_test_guard();
        let _sched = NoWorkerSchedulerForTest::install();

        let frame_baseline = crate::observe::coroutine_snapshot();

        // SAFETY: fresh mailbox, owned until the end of the test.
        let mailbox = unsafe { mailbox::hew_mailbox_new() };
        assert!(!mailbox.is_null());
        let inflight_ch = crate::reply_channel::hew_reply_channel_new();
        let queued_ch = crate::reply_channel::hew_reply_channel_new();
        assert!(!inflight_ch.is_null() && !queued_ch.is_null());
        // Mint the sender-side references transferred to the two ask nodes.
        // SAFETY: both channels are fresh and creator-owned.
        unsafe {
            crate::reply_channel::hew_reply_channel_retain(inflight_ch);
            crate::reply_channel::hew_reply_channel_retain(queued_ch);
        }
        // SAFETY: live mailbox, empty payloads, valid retained channels.
        assert_eq!(
            unsafe {
                mailbox::hew_mailbox_send_with_reply(
                    mailbox,
                    1,
                    ptr::null_mut(),
                    0,
                    inflight_ch.cast(),
                )
            },
            0
        );
        assert_eq!(
            unsafe {
                mailbox::hew_mailbox_send_with_reply(
                    mailbox,
                    2,
                    ptr::null_mut(),
                    0,
                    queued_ch.cast(),
                )
            },
            0
        );
        let inflight_node =
            mailbox::ask_node_for_reply_channel_for_test(inflight_ch.cast::<c_void>());
        let queued_node = mailbox::ask_node_for_reply_channel_for_test(queued_ch.cast::<c_void>());
        assert!(!inflight_node.is_null() && !queued_node.is_null());
        assert_ne!(inflight_node, queued_node);

        let mut stub = stub_actor();
        stub.dispatch = Some(noop_dispatch);
        stub.mailbox = mailbox.cast();
        stub.actor_state
            .store(HewActorState::Runnable as i32, Ordering::Release);
        let actor = TrackedTestActor::install(stub);
        let actor_ptr = actor.ptr();
        assert!(crate::lifetime::live_actors::is_actor_live_with_id(
            actor.id, actor_ptr
        ));

        // Crash at the production seam after dequeue and before handler entry:
        // one node is frame-owned and one is still mailbox-owned.
        crate::deterministic::hew_fault_inject_crash(actor.id, 1);
        activate_actor(actor_ptr);

        assert_eq!(
            actor.actor_state.load(Ordering::Acquire),
            HewActorState::Crashed as i32
        );
        assert_eq!(
            // SAFETY: mailbox remains live; activation has returned.
            unsafe { mailbox::hew_mailbox_len(mailbox) },
            0
        );
        assert!(
            mailbox::ask_node_for_reply_channel_for_test(inflight_ch.cast()).is_null(),
            "the exact in-flight node is retired by its activation owner"
        );
        assert!(
            mailbox::ask_node_for_reply_channel_for_test(queued_ch.cast()).is_null(),
            "the exact queued node is retired by the last live mailbox owner"
        );
        for ch in [inflight_ch, queued_ch] {
            // SAFETY: the test still owns each creator reference.
            assert!(unsafe { crate::reply_channel::hew_reply_channel_is_ready_for_test(ch) });
            assert_eq!(
                // SAFETY: creator reference keeps ch live.
                unsafe { crate::reply_channel::ref_count_for_test(ch) },
                1,
                "each sender-side reference is consumed exactly once"
            );
        }
        let frame_after = crate::observe::coroutine_snapshot();
        assert_eq!(frame_after.live, frame_baseline.live);
        assert_eq!(
            frame_after.frame_bytes_live,
            frame_baseline.frame_bytes_live
        );

        // SAFETY: release creator refs after all channel assertions.
        unsafe {
            crate::reply_channel::hew_reply_channel_free(inflight_ch);
            crate::reply_channel::hew_reply_channel_free(queued_ch);
        }

        let actor_id = actor.id;
        drop(actor);
        assert!(!crate::lifetime::live_actors::is_actor_live_with_id(
            actor_id, actor_ptr
        ));
        // SAFETY: no actor or activation references the drained mailbox now.
        unsafe { mailbox::hew_mailbox_free(mailbox) };
    }

    thread_local! {
        /// Passes the test's driver-owned channel into the C-ABI dispatch fn
        /// (which cannot take extra args) so the handler can open the swap with
        /// the exact channel the test created and later verifies is torn down.
        static CATCH_UNWIND_SWAP_DRIVER: std::cell::Cell<*mut c_void> =
            const { std::cell::Cell::new(std::ptr::null_mut()) };
    }

    static CATCH_UNWIND_STATE_DROP_COUNT: AtomicU64 = AtomicU64::new(0);

    unsafe extern "C-unwind" fn catch_unwind_state_clone(_state: *const c_void) -> *mut c_void {
        ptr::null_mut()
    }

    unsafe extern "C" fn catch_unwind_state_drop(_state: *mut c_void) {
        CATCH_UNWIND_STATE_DROP_COUNT.fetch_add(1, Ordering::SeqCst);
    }

    /// A dispatch handler that models a child suspending-closure call which
    /// Rust-unwinds (panics) WHILE its scoped reply-channel swap is still open —
    /// exactly the bypass the `catch_unwind` `Err` edge must clean up. It
    /// installs the driver channel as a scoped swap (as the
    /// `SuspendingCallClosure` driver does) and then panics BEFORE the codegen
    /// swap-pop runs, so the swap is left open across the unwind.
    unsafe extern "C-unwind" fn swap_open_then_panic_dispatch(
        _ctx: *mut crate::execution_context::HewExecutionContext,
        state: *mut std::ffi::c_void,
        _msg_type: i32,
        _data: *mut std::ffi::c_void,
        _size: usize,
        _borrow_mode: i32,
    ) -> *mut c_void {
        // Model generated overwrite lowering immediately before a Rust-authored
        // C-unwind callback panics: the clear makes snapshot authority one-way.
        // SAFETY: the test actor registers one live u64 state field.
        assert!(unsafe {
            crate::cont::hew_dispatch_state_cleanup_clear(state, std::mem::size_of::<u64>() as u64)
        });
        let driver = CATCH_UNWIND_SWAP_DRIVER.with(std::cell::Cell::get);
        crate::execution_context::hew_context_reply_channel_swap_push(driver);
        panic!("suspending-closure child Rust-unwound with the reply-channel swap open");
    }

    /// A Rust unwind caught by the dispatcher's
    /// `catch_unwind` (`dispatch_result == Err`) that crossed a child
    /// suspending-closure ramp while the scoped reply-channel swap was still
    /// OPEN must be cleaned up on the `Err` teardown edge. Drives the FULL
    /// production dispatch loop
    /// (`activate_actor` → lock acquire → `catch_unwind(dispatch)` → `Err` →
    /// swap unwind → teardown) with a real ask message carrying the OUTER reply
    /// channel and a handler that opens the swap then panics, and asserts:
    ///   * the driver-owned channel is torn down exactly once (no leak), and
    ///   * ONLY the driver — the OUTER ask channel is left intact, so the outer
    ///     ask still routes to its own channel (not the driver channel), and
    ///   * with no double-free: the outer channel is still a live, free-once
    ///     channel and the swap stack is fully drained.
    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn catch_unwind_err_edge_unwinds_open_swap_and_frees_driver_channel() {
        // This test measures `active_channel_count()` deltas, so it must hold
        // the crate-wide serialization guard for its entire body (the
        // documented convention in `reply_channel::tests`) — a concurrent
        // test allocating or freeing a reply channel corrupts the deltas.
        // Acquired outermost, before the scheduler install, matching the
        // crate's global lock order.
        let _rt = crate::runtime_test_guard();
        let _sched = NoWorkerSchedulerForTest::install();

        let baseline = crate::reply_channel::active_channel_count();
        assert_eq!(
            crate::execution_context::reply_channel_swap_stack_depth(),
            0,
            "the swap stack starts empty"
        );

        // OUTER ask channel: the message's reply channel — the real outer
        // routing lane that must survive the child's unwind. `new` is the
        // waiter ref; retain the independent sender ref that the mailbox node
        // carries, matching production ask construction. Crash publication
        // consumes only that sender ref, leaving the waiter able to observe the
        // classified null reply and release its own ref below.
        let outer_ch = crate::reply_channel::hew_reply_channel_new();
        assert!(!outer_ch.is_null());
        // SAFETY: outer_ch was just created and is live.
        unsafe { crate::reply_channel::hew_reply_channel_retain(outer_ch) };

        // DRIVER-owned channel for the child suspending-closure swap: new
        // (creator ref) + retain (sender ref), exactly as the
        // `SuspendingCallClosure` driver wires it. The unwind must free BOTH
        // refs because the child never deposited.
        let driver_ch = crate::reply_channel::hew_reply_channel_new();
        assert!(!driver_ch.is_null());
        // SAFETY: driver_ch was just created and is live.
        unsafe { crate::reply_channel::hew_reply_channel_retain(driver_ch) };
        CATCH_UNWIND_SWAP_DRIVER.with(|c| c.set(driver_ch.cast()));
        CATCH_UNWIND_STATE_DROP_COUNT.store(0, Ordering::SeqCst);

        assert_eq!(
            crate::reply_channel::active_channel_count(),
            baseline + 2,
            "outer + driver channels are live before dispatch"
        );

        // One ask message carrying the OUTER reply channel.
        // SAFETY: fresh mailbox with a single ask message to drive one dispatch.
        let mailbox = unsafe { mailbox::hew_mailbox_new() };
        assert!(!mailbox.is_null());
        assert_eq!(
            // SAFETY: mailbox is live; null payload of size 0 with a valid
            // outer reply channel is a well-formed ask send.
            unsafe {
                mailbox::hew_mailbox_send_with_reply(
                    mailbox.cast(),
                    1,
                    ptr::null_mut(),
                    0,
                    outer_ch.cast(),
                )
            },
            0
        );

        let mut state = 73_u64;
        let mut actor = stub_actor();
        actor.dispatch = Some(swap_open_then_panic_dispatch);
        actor.mailbox = mailbox.cast();
        actor.state = ptr::from_mut(&mut state).cast();
        actor.state_size = std::mem::size_of::<u64>();
        actor.state_clone_fn = Some(catch_unwind_state_clone);
        actor.state_drop_fn = Some(catch_unwind_state_drop);
        actor
            .actor_state
            .store(HewActorState::Runnable as i32, Ordering::Release);
        let actor_ptr: *mut HewActor = (&raw const actor).cast_mut();

        // Drive the dispatch: the handler opens the swap then Rust-unwinds; the
        // dispatcher's `catch_unwind` catches it (`Err`) and the `Err` edge
        // unwinds the still-open swap and tears the driver channel down BEFORE
        // the normal reply teardown reads/clears the reply channel.
        activate_actor(actor_ptr);

        assert!(
            actor.state_drop_consumed.load(Ordering::Acquire),
            "the caught-unwind edge must transfer authority after generated state clear"
        );
        assert_eq!(
            CATCH_UNWIND_STATE_DROP_COUNT.load(Ordering::SeqCst),
            1,
            "the mutated state snapshot must be consumed exactly once"
        );

        assert_eq!(
            crate::execution_context::reply_channel_swap_stack_depth(),
            0,
            "the catch_unwind Err edge drained every open swap (no leftover frame)"
        );
        assert_eq!(
            crate::reply_channel::active_channel_count(),
            baseline + 1,
            "the driver channel was torn down exactly once on the catch_unwind Err \
             edge — and ONLY the driver: the outer ask channel survives, so the \
             outer ask still routes to its own channel; no leak, no wrong-channel free"
        );

        // The OUTER channel is still a live, free-once channel: releasing its
        // sole ref reclaims it exactly once (no double-free / corruption from
        // the swap bracket crossing the unwind).
        // SAFETY: outer_ch is live and holds exactly one ref.
        unsafe { crate::reply_channel::hew_reply_channel_free(outer_ch) };
        assert_eq!(
            crate::reply_channel::active_channel_count(),
            baseline,
            "the outer channel was intact and freed exactly once"
        );

        CATCH_UNWIND_SWAP_DRIVER.with(|c| c.set(std::ptr::null_mut()));
        // SAFETY: single-threaded test; mailbox unused afterwards.
        unsafe { mailbox::hew_mailbox_free(mailbox) };
    }
}
