//! Runtime instance state — the de-globalized home for process-wide
//! authorities.
//!
//! # Why this module exists
//!
//! Runtime authorities (the scheduler, the live-actor table, the name registry,
//! shutdown phase, timers, the reactor, the node slot, …) need a single owned
//! teardown root. That keeps teardown order explicit and makes multi-runtime
//! support possible without shared-global test serialization.
//!
//! [`RuntimeInner`] gathers those authorities into one owned struct. A single
//! **droppable** default slot ([`DEFAULT_RUNTIME`]) holds the one runtime that
//! today's AOT and JIT programs use. The slot is an [`AtomicPtr`] (not a
//! `OnceLock`) because the runtime must be *freeable* on
//! `hew_runtime_cleanup`, releasing the scheduler's
//! crossbeam deques, parkers, and stealer handles. A bare `OnceLock<RuntimeInner>`
//! could never free.
//!
//! # M1 scope (internal de-globalization only)
//!
//! This module adds **no** new `#[no_mangle] extern "C"` symbol. `RuntimeInner`,
//! and the slot helpers are pure Rust internals. The default runtime is
//! constructed and torn down exclusively through the existing lifecycle entry
//! points (`hew_sched_init` / `hew_runtime_cleanup` / `hew_sched_shutdown`).
//! The public host/embedding handle API (`hew_runtime_new/retain/release/...`)
//! is a later deliverable and is intentionally absent here.
//!
//! Subsystems migrate into [`RuntimeInner`] one at a time; each migration flips
//! a resolver's *source* to read its field off [`rt_default`] without changing
//! any caller or any observable behaviour. Single-runtime behaviour is
//! identical: there is exactly one runtime, and every resolver reads it.

#![cfg(not(target_arch = "wasm32"))]

use std::cell::Cell;
use std::sync::atomic::{AtomicI32, AtomicPtr, AtomicUsize, Ordering};

use crate::hew_node::NodeSlot;
use crate::lifetime::live_actors::LiveActors;
use crate::lifetime::local_handles::LocalHandles;
use crate::lifetime::poison_safe::PoisonSafe;
use crate::registry::ShardedRegistry;
use crate::scheduler::Scheduler;
use crate::supervisor::roots::SupervisorPtr;

// `RuntimeId` is defined in the always-compiled `runtime_id` module (it must
// exist on wasm too, where this native `runtime` module is configured out, so
// `HewActor` and its wasm mirror can stamp the same type). Re-exported here so
// native callers keep using `crate::runtime::RuntimeId`.
pub use crate::runtime_id::RuntimeId;

/// The owned state of one Hew runtime instance.
///
/// Each field is an owned runtime authority. Subsystems migrate into this
/// struct one authority at a time.
///
/// Dropping a `RuntimeInner` drops every owned field in declaration order.
/// For the scheduler this releases the crossbeam deques, parkers, stealer
/// handles, and global injector queue — exactly the resources the old
/// `AtomicPtr<Scheduler>` slot existed to free on cleanup.
pub(crate) struct RuntimeInner {
    /// Stable identity of this runtime instance.
    id: RuntimeId,
    /// M:N work-stealing scheduler. Was the `SCHEDULER` global pointer.
    pub(crate) scheduler: Scheduler,
    /// Live-actor liveness registry. Was the `LIVE_ACTORS` global.
    pub(crate) live_actors: LiveActors,
    /// Stable semantic routes for process-local actor/supervisor handles.
    /// Routes contain IDs only; raw allocation liveness remains owned by
    /// `live_actors` and the supervisor controls.
    pub(crate) local_handles: LocalHandles,
    /// Name registry mapping actor names to pointers (256 `RwLock` shards). Was
    /// the `REGISTRY` global. Swept by `hew_registry_clear` during cleanup while
    /// the runtime is still installed, then dropped with the runtime.
    pub(crate) registry: ShardedRegistry,
    /// Published program-end phase (running/requested/stopping/done).
    /// `PHASE_RUNNING == 0`, so a freshly-constructed runtime starts running.
    pub(crate) shutdown_phase: AtomicI32,
    /// External work admitted before explicit shutdown, including publication
    /// that has not yet reached an actor mailbox or scheduler queue.
    pub(crate) shutdown_ingress: crate::shutdown::ExternalIngress,
    /// Registered top-level supervisors stopped (bottom-up) during graceful
    /// shutdown and freed by `hew_runtime_cleanup`. Was the
    /// `TOP_LEVEL_SUPERVISORS` global.
    pub(crate) supervisor_roots: PoisonSafe<Vec<SupervisorPtr>>,
    /// Distributed-node state: the active node, legacy local route slot,
    /// known-node list,
    /// and remote-ask reply table. Was the `CURRENT_NODE` + `pid::LOCAL_NODE_ID`
    /// + `KNOWN_NODES` + `REPLY_TABLE` globals.
    pub(crate) node: NodeSlot,
    /// User-defined metric registry (`std::metrics`) and its fail-closed
    /// self-metrics. Was the `metrics::REGISTRY` + `NAMES_DROPPED` /
    /// `SERIES_DROPPED` / `INVALID_OPS` / `COLLISION_REJECTED` globals; resolved
    /// through `rt_current().metrics` by the `metrics` module. A second runtime
    /// scrapes its own counters without aliasing another's.
    pub(crate) metrics: crate::metrics::MetricsState,
    /// Actor monitor table and monitor-reference counter. Was the
    /// `monitor::MONITOR_TABLE` + `MONITOR_REF_COUNTER` globals; resolved
    /// through `rt_current().monitors` by the monitor module.
    pub(crate) monitors: crate::monitor::MonitorState,
    /// Blocking-work thread pool for deadline-bounded syscall offload (DNS,
    /// TCP connect). Was the process-global `blocking_pool::SHARED_POOL`
    /// singleton; resolved through `rt_current()` by `shared_blocking_pool()`.
    /// Lazily created on the first offload — a runtime that never touches
    /// DNS/TCP spawns no pool threads — and stopped (queue drained, workers
    /// joined) in `hew_runtime_cleanup` (and at the head of `RuntimeInner::drop`)
    /// before `scheduler` or `live_actors` drop. Two runtimes no longer share
    /// (or leak) one process-lifetime pool.
    pub(crate) blocking_pool: std::sync::OnceLock<crate::blocking_pool::OwnedBlockingPool>,
    /// Per-instance drop observer for the "exactly once" teardown oracles.
    ///
    /// Replaces the former process-global `RUNTIME_INNER_DROPS` counter, whose
    /// delta-based (`before` → `before + 1`) assertions were corrupted under
    /// parallel test execution: any `RuntimeInner` built and dropped by a test
    /// in another module (which does not hold `SCHED_TEST_MUTEX`) bumped the
    /// shared counter between an oracle's `before` read and its final assert,
    /// producing an intermittent off-by-one (issue #2572). A probe is bound to a
    /// single runtime instance, so it counts *only that instance's* drop and is
    /// immune to concurrent drops elsewhere. Left `None` for every runtime a
    /// test does not explicitly observe.
    #[cfg(test)]
    pub(crate) drop_probe: std::sync::Mutex<Option<std::sync::Arc<std::sync::atomic::AtomicUsize>>>,
}

impl RuntimeInner {
    /// Construct the inner state for a runtime that owns `scheduler`.
    pub(crate) fn new(scheduler: Scheduler) -> Self {
        Self {
            id: RuntimeId::DEFAULT,
            scheduler,
            live_actors: LiveActors::new(),
            local_handles: LocalHandles::new(),
            registry: ShardedRegistry::new(),
            shutdown_phase: AtomicI32::new(crate::shutdown::PHASE_RUNNING),
            shutdown_ingress: crate::shutdown::ExternalIngress::default(),
            supervisor_roots: PoisonSafe::new(Vec::new()),
            node: NodeSlot::new(),
            metrics: crate::metrics::MetricsState::new(),
            monitors: crate::monitor::MonitorState::new(),
            blocking_pool: std::sync::OnceLock::new(),
            #[cfg(test)]
            drop_probe: std::sync::Mutex::new(None),
        }
    }

    /// This runtime's identity.
    ///
    /// The actor spawn path stamps every actor with its spawning runtime's id
    /// (`build_spawned_actor` reads `rt_current().runtime_id()`), and the
    /// cross-runtime send/ask/by-id check compares the calling runtime's id
    /// against the target actor's stamped id. Named `runtime_id` rather than
    /// `id` to disambiguate from the actor PID, which is also an `id`.
    #[inline]
    #[allow(
        dead_code,
        reason = "consumed by the actor spawn stamp and cross-runtime send check in the following commit"
    )]
    pub(crate) fn runtime_id(&self) -> RuntimeId {
        self.id
    }

    /// This runtime's blocking pool, created on first use.
    ///
    /// The [`OnceLock`](std::sync::OnceLock) keeps the pool private to the
    /// runtime while `blocking_pool::shared_blocking_pool()` reads the raw
    /// pointer through this accessor. First call spawns the pool's worker
    /// threads; the pool is stopped when this runtime drops.
    pub(crate) fn blocking_pool(&self) -> *mut crate::blocking_pool::HewBlockingPool {
        self.blocking_pool
            .get_or_init(crate::blocking_pool::OwnedBlockingPool::new)
            .as_ptr()
    }
}

/// Test-only per-instance drop observer: bind a fresh counter to a single
/// installed `RuntimeInner` so an "exactly once" teardown oracle counts only
/// *that instance's* drop.
///
/// This replaces the former process-global `RUNTIME_INNER_DROPS` counter, whose
/// delta assertions were corrupted under parallel test execution by unrelated
/// `RuntimeInner`s built and dropped in other modules (issue #2572). The caller
/// must hold `SCHED_TEST_MUTEX` and pass a pointer to a live runtime it owns.
#[cfg(test)]
pub(crate) fn install_drop_probe_for_test(
    ptr: *const RuntimeInner,
) -> std::sync::Arc<std::sync::atomic::AtomicUsize> {
    let probe = std::sync::Arc::new(std::sync::atomic::AtomicUsize::new(0));
    // SAFETY: `ptr` refers to a live `RuntimeInner` the caller owns and keeps
    // installed for the duration of the test; `drop_probe` uses interior
    // mutability (a `Mutex`) so a shared reference may set it.
    let inner = unsafe { &*ptr };
    *inner
        .drop_probe
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner) = Some(std::sync::Arc::clone(&probe));
    probe
}

/// Stop any pool still attached to a worker-less runtime before its
/// scheduler is freed. Node tickers have already joined at detachment.
impl Drop for RuntimeInner {
    fn drop(&mut self) {
        #[cfg(not(target_arch = "wasm32"))]
        crate::blocking_pool::stop_for_runtime(self);
        #[cfg(test)]
        if let Ok(mut guard) = self.drop_probe.lock() {
            if let Some(probe) = guard.take() {
                probe.fetch_add(1, std::sync::atomic::Ordering::SeqCst);
            }
        }
    }
}

// ── Default runtime slot ────────────────────────────────────────────────

/// Default runtime pointer. Installed once by `hew_sched_init()` (via
/// [`install_default`]), freed by `hew_runtime_cleanup()` (via
/// [`take_default`]). Using `AtomicPtr` rather than `OnceLock` keeps the
/// inner state *droppable*: cleanup detaches the pointer and drops the boxed
/// `RuntimeInner`, freeing the scheduler's deques/parkers/stealers — a
/// `OnceLock<RuntimeInner>` could never free.
pub(crate) static DEFAULT_RUNTIME: AtomicPtr<RuntimeInner> = AtomicPtr::new(std::ptr::null_mut());

/// Count of off-dispatch threads currently borrowing [`DEFAULT_RUNTIME`] via
/// [`DefaultRuntimeGuard`]. `take_default` and `swap_default` swap
/// `DEFAULT_RUNTIME` and wait until this count reaches zero before returning
/// the detached `RuntimeInner` for freeing, preventing detached threads (such
/// as abandonable `blocking_pool` workers completing late) from reading a freed
/// `RuntimeInner` or `Scheduler`.
static DEFAULT_BORROWS: AtomicUsize = AtomicUsize::new(0);

#[cfg(debug_assertions)]
thread_local! {
    static TLS_DEFAULT_BORROWS: Cell<usize> = const { Cell::new(0) };
}

/// Scoped borrow of the installed default `RuntimeInner` for off-dispatch
/// threads. Keeps [`DEFAULT_BORROWS`] non-zero until dropped so `take_default`
/// cannot free the runtime underneath the borrow.
#[derive(Debug)]
pub(crate) struct DefaultRuntimeGuard {
    ptr: *const RuntimeInner,
}

impl std::ops::Deref for DefaultRuntimeGuard {
    type Target = RuntimeInner;

    #[inline]
    fn deref(&self) -> &RuntimeInner {
        // SAFETY: `rt_default` verified `DEFAULT_RUNTIME == ptr` after
        // incrementing `DEFAULT_BORROWS`, and teardown waits for
        // `DEFAULT_BORROWS == 0` after swapping `DEFAULT_RUNTIME` before freeing.
        unsafe { &*self.ptr }
    }
}

impl Drop for DefaultRuntimeGuard {
    #[inline]
    fn drop(&mut self) {
        #[cfg(debug_assertions)]
        TLS_DEFAULT_BORROWS.with(|c| c.set(c.get().saturating_sub(1)));
        DEFAULT_BORROWS.fetch_sub(1, Ordering::Release);
    }
}

/// Scoped reference to the calling thread's `RuntimeInner`.
///
/// Scheduler workers and entered scopes resolve via [`CURRENT_RUNTIME`] TLS with
/// zero atomic RMWs (`Tls`); off-dispatch threads hold a [`DefaultRuntimeGuard`]
/// (`Default`).
pub(crate) enum RuntimeRef {
    Tls(&'static RuntimeInner),
    Default(DefaultRuntimeGuard),
}

impl std::ops::Deref for RuntimeRef {
    type Target = RuntimeInner;

    #[inline]
    fn deref(&self) -> &RuntimeInner {
        match self {
            Self::Tls(rt) => rt,
            Self::Default(guard) => guard,
        }
    }
}

impl RuntimeRef {
    /// Project a field or sub-object out of this borrowed runtime while
    /// keeping the underlying runtime guard alive.
    #[inline]
    pub(crate) fn project<T: ?Sized>(
        self,
        f: impl FnOnce(&RuntimeInner) -> &T,
    ) -> RuntimeSubRef<T> {
        let ptr: *const T = f(&self);
        RuntimeSubRef { rt: self, ptr }
    }
}

/// Scoped sub-reference tied to a [`RuntimeRef`] borrow guard.
pub(crate) struct RuntimeSubRef<T: ?Sized> {
    #[cfg_attr(
        not(test),
        expect(
            dead_code,
            reason = "keeps the RuntimeRef borrow guard alive while this sub-reference is used"
        )
    )]
    rt: RuntimeRef,
    ptr: *const T,
}

// SAFETY: `RuntimeRef` guarantees the underlying `RuntimeInner` stays live until
// this guard drops; exposing `&T` across threads is sound whenever `T: Sync`.
unsafe impl<T: ?Sized + Sync> Send for RuntimeSubRef<T> {}
// SAFETY: see `Send`.
unsafe impl<T: ?Sized + Sync> Sync for RuntimeSubRef<T> {}

impl<T: ?Sized> std::ops::Deref for RuntimeSubRef<T> {
    type Target = T;

    #[inline]
    fn deref(&self) -> &T {
        // SAFETY: `rt` keeps `RuntimeInner` (and its sub-object at `ptr`)
        // alive for the lifetime of `self`.
        unsafe { &*self.ptr }
    }
}

impl<T: ?Sized> RuntimeSubRef<T> {
    /// Narrow this sub-reference to a nested field while keeping the same
    /// runtime guard alive.
    #[cfg(test)]
    #[inline]
    pub(crate) fn map<U: ?Sized>(self, f: impl FnOnce(&T) -> &U) -> RuntimeSubRef<U> {
        let ptr: *const U = f(&self);
        RuntimeSubRef { rt: self.rt, ptr }
    }
}

fn drain_default_borrows() {
    #[cfg(debug_assertions)]
    debug_assert_eq!(
        TLS_DEFAULT_BORROWS.with(Cell::get),
        0,
        "hew-runtime: cannot drain DEFAULT_RUNTIME while the same thread holds a DefaultRuntimeGuard"
    );
    while DEFAULT_BORROWS.load(Ordering::SeqCst) != 0 {
        std::hint::spin_loop();
        std::thread::yield_now();
    }
}

/// Borrow the default `RuntimeInner`, if one is installed.
///
/// Off-dispatch callers hold the returned [`DefaultRuntimeGuard`] only for
/// short non-blocking operations; `take_default` waits for all active guards
/// to drop before freeing the detached runtime.
#[inline]
pub(crate) fn rt_default() -> Option<DefaultRuntimeGuard> {
    if DEFAULT_RUNTIME.load(Ordering::Acquire).is_null() {
        return None;
    }
    DEFAULT_BORROWS.fetch_add(1, Ordering::SeqCst);
    let ptr = DEFAULT_RUNTIME.load(Ordering::SeqCst);
    if ptr.is_null() {
        DEFAULT_BORROWS.fetch_sub(1, Ordering::Release);
        None
    } else {
        #[cfg(debug_assertions)]
        TLS_DEFAULT_BORROWS.with(|c| c.set(c.get() + 1));
        Some(DefaultRuntimeGuard { ptr })
    }
}

thread_local! {
    /// Per-thread current runtime, selected by `enter()` at a dispatch
    /// boundary or worker entry. Null when this thread is off the dispatch
    /// path (the I/O reactor, the teardown reaper drain, the periodic-timer
    /// ticker, a fresh program thread before `hew_sched_init`), in which case
    /// [`rt_current`] resolves through the [`DEFAULT_RUNTIME`] fallback.
    ///
    /// Const-init null mirrors `CURRENT_EXECUTION_CONTEXT`
    /// (`execution_context.rs`). The pointer, when non-null, was installed by
    /// `enter()` against a `RuntimeInner` that outlives the installing guard on
    /// this thread — scheduler workers `enter()` their owning runtime at loop
    /// entry, and the actor terminate body `enter()`s it beside the
    /// execution-context install so user `on(stop)` code resolves the right
    /// runtime. The slot is non-null on those entered paths and null off them
    /// (where the read falls through to the default).
    static CURRENT_RUNTIME: Cell<*const RuntimeInner> = const { Cell::new(std::ptr::null()) };
}

/// Resolve the runtime that owns the work on this thread — TLS-first, then the
/// default-slot fallback, fail-closed when neither is installed.
///
/// This is the resolver every de-globalized subsystem reads through (the
/// live-actor registry, name registry, shutdown phase, supervisor roots,
/// timers, node slot). It reads the per-thread [`CURRENT_RUNTIME`] selection
/// first; off the dispatch path (the slot is null) it returns the installed
/// default runtime; with neither installed it **panics**.
///
/// # The default-slot fallback (off-dispatch path)
///
/// The `else` arm reads [`DEFAULT_RUNTIME`] and is **load-bearing in M2, not a
/// fail-open shortcut**. Off-dispatch threads never `enter()` — the I/O reactor
/// reading `live_actors` — and resolve their (single, default) runtime
/// through this arm. Deleting it would re-trap every off-dispatch reader. It is
/// removed at M4 (the two-runtime / JIT-entry milestone), once a TLS install
/// covers every dispatch path and a null slot can fail closed as a missed
/// `enter()`; `no-fail-open-fallback-after-authority` fires there, not here —
/// single-runtime totality is not yet proven.
///
/// # Why fail-closed, not lazy-default
///
/// The explicit-install model (Q119/A119) requires a runtime to be installed
/// before any runtime authority is touched: AOT and JIT programs install it via
/// `hew_sched_init`; tests install it via the runtime test guard
/// (`crate::runtime_test_guard`) or `NoWorkerSchedulerForTest`. There is no
/// lazy auto-create — both the TLS slot and the default slot being unset is a
/// hard logic error, so it traps loudly instead of fabricating state that would
/// leak past the missing lifecycle call.
#[inline]
pub(crate) fn rt_current() -> RuntimeRef {
    let p = CURRENT_RUNTIME.with(Cell::get);
    if p.is_null() {
        // Off-dispatch / single-runtime fallback (M1 behaviour preserved).
        // Removed at M4; required now for the off-dispatch readers above.
        RuntimeRef::Default(rt_default().unwrap_or_else(|| {
            panic!(
                "hew-runtime: no runtime installed — a runtime authority was used \
                 before hew_sched_init (production) or without a runtime test guard \
                 (tests). Install a default RuntimeInner first."
            )
        }))
    } else {
        // SAFETY: a non-null TLS pointer was installed by `enter()` against a
        // `RuntimeInner` that outlives the installing guard on this thread
        // (the guard restores the previous pointer on drop). This arm is taken
        // on scheduler workers (worker-loop `enter()`) and in the actor
        // terminate body (terminate `enter()`).
        RuntimeRef::Tls(unsafe { &*p })
    }
}

/// Resolve the id of the runtime bound on this thread, without panicking when
/// none is installed.
///
/// Same TLS-first → default-slot resolution order as [`rt_current`], but
/// returns `None` instead of trapping when neither is installed. The
/// cross-runtime send boundary uses this so it can run on a thread that has no
/// runtime bound (an alias send issued before `hew_sched_init`, or in a unit
/// test that drives a send path without a runtime guard): with no runtime
/// installed there is no second runtime an actor could be foreign to, so the
/// boundary treats the pointer as in-runtime rather than fabricating a trap the
/// pre-check never used to take. Reads only the id discriminant, never a
/// borrowed authority.
#[inline]
pub(crate) fn rt_current_id() -> Option<RuntimeId> {
    let p = CURRENT_RUNTIME.with(Cell::get);
    if p.is_null() {
        rt_default().map(|rt| rt.runtime_id())
    } else {
        // SAFETY: a non-null TLS pointer was installed by `enter()` against a
        // `RuntimeInner` that outlives the installing guard on this thread,
        // exactly as in `rt_current`.
        Some(unsafe { (*p).runtime_id() })
    }
}

/// Like [`rt_current`] but returns `None` instead of panicking when no runtime
/// is installed. Same TLS-first → default-slot resolution order.
///
/// The observability read/reset surface (`metrics::render_snapshot`,
/// `metrics::self_metrics`, `metrics::session_reset_metrics`) resolves through
/// this: a host may scrape or reset before `hew_sched_init` installs a runtime
/// or after teardown drops it, where there are simply no per-runtime metrics to
/// read or clear. The register/mutate surface keeps the fail-closed
/// [`rt_current`] resolver, since emitting a metric requires its owning runtime.
#[inline]
pub(crate) fn rt_current_opt() -> Option<RuntimeRef> {
    let p = CURRENT_RUNTIME.with(Cell::get);
    if p.is_null() {
        rt_default().map(RuntimeRef::Default)
    } else {
        // SAFETY: a non-null TLS pointer was installed by `enter()` against a
        // `RuntimeInner` that outlives the installing guard on this thread,
        // exactly as in `rt_current`.
        Some(RuntimeRef::Tls(unsafe { &*p }))
    }
}

/// Install `rt` as this thread's [`CURRENT_RUNTIME`] for the lifetime of the
/// returned guard, restoring the previously-installed runtime when the guard
/// drops.
///
/// Mirrors [`crate::execution_context::set_current_context`] (a `Cell::replace`
/// returning the previous pointer) plus the `TestExecutionContext` RAII restore
/// — the same save/restore precedent the dispatch boundary already trusts. The
/// guard's `Drop` restores the saved pointer on **every** exit edge (normal
/// return, panic, trap), so nested `enter()` calls compose: an inner guard
/// restores the outer thread-current on drop, and unwinding through an
/// `enter()` scope still rebinds the previous runtime (`lifecycle-symmetry`).
///
/// `#[must_use]`: dropping the guard immediately would restore the previous
/// runtime on the very next line, defeating the install.
///
/// # Safety
///
/// `rt` must outlive **every** [`rt_current`] dereference on this thread until
/// the returned [`EnterGuard`] drops. `enter` stores `rt` as a raw pointer in
/// [`CURRENT_RUNTIME`], and `rt_current` hands that pointer back as an apparent
/// `&'static RuntimeInner` (see its `# SAFETY` arm). A `&RuntimeInner` borrow
/// shorter than the guard's scope would let `rt_current` observe a dangling
/// reference after `rt` is freed — a use-after-free. The borrow's lifetime is
/// not checked by the compiler against the guard, so the caller carries that
/// obligation. No Arc or refcount is taken; ownership stays with whoever owns
/// the runtime.
///
/// The production callers discharge this as follows:
/// - scheduler workers hold a `*const RuntimeInner` valid until join
///   (`WorkerRuntimePtr`), so the entered runtime outlives the worker loop;
/// - the actor terminate body enters the default runtime (`rt_default`), which
///   is process-lifetime once installed.
#[must_use]
#[cfg_attr(
    target_arch = "wasm32",
    allow(
        dead_code,
        reason = "the production callers (scheduler workers, actor terminate body) are native-only (cfg(not(wasm32))); the wasm32 cooperative runtime has no threads to enter, so this is unused there but kept for parity with the native resolver"
    )
)]
pub(crate) unsafe fn enter(rt: &RuntimeInner) -> EnterGuard {
    let prev = CURRENT_RUNTIME.with(|c| c.replace(rt as *const RuntimeInner));
    EnterGuard { prev }
}

/// RAII guard returned by [`enter`]; restores the previous [`CURRENT_RUNTIME`]
/// pointer when dropped.
///
/// Holds the pointer that was current when [`enter`] ran (null when the thread
/// was off the dispatch path). The guard never owns or frees the runtime it
/// installed — it only owns the *restore* of the previous selection — so it is
/// safe to drop after the entered runtime itself is gone, as long as the
/// previous pointer it restores is still valid (it is, by the same
/// outlives-the-guard contract that governs the entered runtime).
#[cfg_attr(
    target_arch = "wasm32",
    allow(
        dead_code,
        reason = "constructed only by `enter`, whose production callers are native-only; unused on the cooperative wasm32 runtime"
    )
)]
pub(crate) struct EnterGuard {
    prev: *const RuntimeInner,
}

impl Drop for EnterGuard {
    fn drop(&mut self) {
        CURRENT_RUNTIME.with(|c| c.set(self.prev));
    }
}

/// Publish `inner` as the default runtime via compare-exchange.
///
/// Returns `true` when this call installed `inner`. Returns `false` when a
/// runtime was already installed; in that case the passed-in box is dropped so a
/// second `hew_sched_init` remains a harmless no-op.
pub(crate) fn install_default(inner: Box<RuntimeInner>) -> bool {
    let ptr = Box::into_raw(inner);
    if DEFAULT_RUNTIME
        .compare_exchange(
            std::ptr::null_mut(),
            ptr,
            Ordering::AcqRel,
            Ordering::Relaxed,
        )
        .is_err()
    {
        // Another initialization beat us — drop ours.
        // SAFETY: we just allocated this box via `Box::into_raw`.
        drop(unsafe { Box::from_raw(ptr) });
        return false;
    }
    crate::program_end::reset();
    true
}

/// Stop lending the old runtime and wait for off-dispatch readers. Only
/// tests replace a live default with a temporary one and restore it later.
pub(crate) fn swap_default(replacement: *mut RuntimeInner) -> *mut RuntimeInner {
    let previous = DEFAULT_RUNTIME.swap(replacement, Ordering::SeqCst);
    if !previous.is_null() {
        drain_default_borrows();
    }
    previous
}

/// Recover exclusive ownership only after the last shared access. A node
/// ticker enters the runtime directly, outside the default borrow counter.
/// Joining it in `Drop` alone would be too late for `Box::from_raw`.
///
/// # Safety
///
/// `ptr` is null or a detached runtime allocated with `Box::into_raw`. The
/// caller has drained slot borrows and joined the scheduler workers.
unsafe fn reclaim_detached(ptr: *mut RuntimeInner) -> Option<Box<RuntimeInner>> {
    if ptr.is_null() {
        return None;
    }
    #[cfg(not(target_arch = "wasm32"))]
    crate::swim_driver::stop_drivers_for_runtime(ptr);
    // SAFETY: the caller detached the box and the last ticker has joined.
    Some(unsafe { Box::from_raw(ptr) })
}

/// Detach and reclaim the default runtime, if one is installed.
///
/// The caller owns the returned box and decides when it drops — letting
/// `hew_runtime_cleanup` perform the scheduler-frees-last drop order. Returns
/// `None` when no runtime was installed.
pub(crate) fn take_default() -> Option<Box<RuntimeInner>> {
    crate::shutdown_signal::disarm_runtime_handlers();
    if !crate::shutdown::finish_for_cleanup() {
        crate::set_last_error("runtime cleanup: shutdown work remains active");
        return None;
    }
    let initiation = crate::shutdown::initiation_guard();
    let ptr = swap_default(std::ptr::null_mut());
    drop(initiation);
    // SAFETY: the scheduler is stopped and the slot no longer lends this runtime.
    unsafe { reclaim_detached(ptr) }
}

/// Raw default-runtime pointer for the worker-loop swap-detection handshake.
///
/// Workers cache the pointer they bound to and compare against this on each
/// iteration; the test-only scheduler-swap harness relies on the comparison
/// to drain cleanly before freeing a transient runtime. Production never swaps
/// the pointer after init, so this comparison is compiled out of release
/// builds — hence the `#[cfg(test)]` gate.
#[cfg(test)]
#[inline]
pub(crate) fn default_runtime_ptr(ordering: Ordering) -> *mut RuntimeInner {
    DEFAULT_RUNTIME.load(ordering)
}

// ── Test-only default-slot manipulation ──────────────────────────────────
//
// The scheduler's free-path UAF tests install a worker-less scheduler and
// later restore the previous one. Before de-globalization they swapped the
// `SCHEDULER` pointer directly; now they swap the `RuntimeInner` pointer. These
// helpers keep that manipulation in one place and out of the production path.

/// Report whether the runtime at `ptr` owns a worker-backed scheduler.
///
/// The runtime test guard installs only **worker-less** placeholder runtimes,
/// and must reclaim its placeholder on drop only while it is still that
/// placeholder. Pointer-equality alone is unsound: when a test upgrades to a
/// real scheduler (`init_real_scheduler_for_test` frees the placeholder, then
/// `hew_sched_init` installs a worker-backed runtime), the allocator may hand
/// the freed box's address back for the new runtime (an ABA alias) — so a
/// guard that frees on pointer-equality alone would free a *live* worker-backed
/// runtime out from under its running workers. Checking that the slot's runtime
/// is still worker-less defeats that alias: a reused address now holds a
/// worker-backed scheduler, so the guard correctly declines to free it. A
/// `NoWorkerSchedulerForTest` that swaps the placeholder out and back leaves it
/// worker-less, so the guard still reclaims it (no leak).
///
/// # Safety
///
/// `ptr` must be null or a valid pointer to an installed `RuntimeInner` (the
/// caller holds the scheduler-test lock, so the slot is not concurrently freed).
#[cfg(test)]
pub(crate) unsafe fn runtime_ptr_is_worker_backed(ptr: *mut RuntimeInner) -> bool {
    if ptr.is_null() {
        return false;
    }
    // SAFETY: caller guarantees `ptr` is a live installed runtime.
    let inner = unsafe { &*ptr };
    inner.scheduler.is_worker_backed()
}

/// Free a `RuntimeInner` raw pointer previously boxed for a test guard
/// (test-only). No-op on null.
///
/// # Safety
///
/// `inner` must be a pointer obtained from `Box::into_raw` for a `RuntimeInner`
/// that is no longer installed in the slot and is unreferenced by any thread
/// (the caller — the runtime test guard — holds `SCHED_TEST_MUTEX` and frees on
/// teardown, after any spawned worker has been joined).
#[cfg(test)]
pub(crate) unsafe fn free_runtime_for_test(inner: *mut RuntimeInner) {
    // SAFETY: the caller has detached and drained the test runtime.
    drop(unsafe { reclaim_detached(inner) });
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::scheduler::worker_less_scheduler;

    /// Read the raw `CURRENT_RUNTIME` thread-local pointer without resolving
    /// through `rt_current` (which would panic when no default is installed).
    fn current_slot() -> *const RuntimeInner {
        CURRENT_RUNTIME.with(Cell::get)
    }

    /// Force the slot back to null on construction and on drop, so the test is
    /// independent of which pooled thread runs it (mirrors `ContextResetGuard`
    /// in `execution_context.rs`). The slot is private to this module, so the
    /// test rather than a production caller owns the reset.
    struct RuntimeSlotResetGuard;

    impl RuntimeSlotResetGuard {
        fn new() -> Self {
            CURRENT_RUNTIME.with(|c| c.set(std::ptr::null()));
            Self
        }
    }

    impl Drop for RuntimeSlotResetGuard {
        fn drop(&mut self) {
            CURRENT_RUNTIME.with(|c| c.set(std::ptr::null()));
        }
    }

    /// Nested `enter()` saves and restores the previous selection: entering A
    /// then B makes B current; dropping B's guard restores A; dropping A's guard
    /// restores null. This is the `lifecycle-symmetry` contract the dispatch
    /// boundary and worker entry rely on (the shape of
    /// `execution_context::nested_install_restores_previous_context`).
    #[test]
    fn nested_enter_restores_previous_runtime() {
        let _reset = RuntimeSlotResetGuard::new();
        let rt_a = RuntimeInner::new(worker_less_scheduler());
        let rt_b = RuntimeInner::new(worker_less_scheduler());
        let a_ptr = &raw const rt_a;
        let b_ptr = &raw const rt_b;

        assert!(current_slot().is_null(), "slot starts null");

        // SAFETY: `rt_a`/`rt_b` are stack locals that outlive their guards —
        // each guard is dropped before its runtime leaves scope — satisfying
        // `enter`'s lifetime obligation.
        let guard_a = unsafe { enter(&rt_a) };
        assert_eq!(current_slot(), a_ptr, "A is current after entering A");

        {
            // SAFETY: as above; `guard_b` is dropped before `rt_b` leaves scope.
            let guard_b = unsafe { enter(&rt_b) };
            assert_eq!(current_slot(), b_ptr, "B is current after entering B");
            drop(guard_b);
        }
        assert_eq!(current_slot(), a_ptr, "dropping B restores A");

        drop(guard_a);
        assert!(current_slot().is_null(), "dropping A restores null");
    }

    /// An `enter()` guard restores the previous selection even when the scope
    /// unwinds: the guard's `Drop` runs during panic unwinding, so a panic
    /// inside an `enter(B)` scope rebinds A, not leaks B. Without the matched
    /// restore on the panic edge, `rt_current()` on this thread would keep
    /// resolving the unwound runtime (`lifecycle-symmetry`).
    #[test]
    fn enter_restores_previous_runtime_on_panic() {
        let _reset = RuntimeSlotResetGuard::new();
        let rt_a = RuntimeInner::new(worker_less_scheduler());
        let rt_b = RuntimeInner::new(worker_less_scheduler());
        let a_ptr = &raw const rt_a;

        // SAFETY: `rt_a`/`rt_b` are stack locals that outlive their guards —
        // `guard_a` is dropped before `rt_a` leaves scope, and `_guard_b` drops
        // on the panic edge before `rt_b` leaves scope — satisfying `enter`'s
        // lifetime obligation.
        let guard_a = unsafe { enter(&rt_a) };
        assert_eq!(current_slot(), a_ptr, "A is current");

        let unwound = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            // SAFETY: as above; `_guard_b` drops during unwinding, before `rt_b`
            // leaves scope.
            let _guard_b = unsafe { enter(&rt_b) };
            assert_eq!(current_slot(), &raw const rt_b, "B is current");
            panic!("unwind through the enter(B) scope");
        }));
        assert!(unwound.is_err(), "the inner scope panicked");

        // Drop during unwinding must have restored A, not left B installed.
        assert_eq!(current_slot(), a_ptr, "panic-path drop restores A");

        drop(guard_a);
        assert!(current_slot().is_null(), "dropping A restores null");
    }

    #[test]
    fn test_runtime_waits_for_scheduler_readers_before_drop() {
        let runtime = crate::runtime_test_guard();
        let ptr = default_runtime_ptr(Ordering::SeqCst);
        let drops = install_drop_probe_for_test(ptr);
        let observed = std::sync::Arc::clone(&drops);
        let (ready, acquired) = std::sync::mpsc::channel();
        let reader = std::thread::spawn(move || {
            let guard = rt_default().expect("installed runtime");
            ready.send(()).unwrap();
            // The slot must close to new readers while this one can still
            // finish its idle check. No delay can guarantee this ordering.
            while !default_runtime_ptr(Ordering::SeqCst).is_null() {
                std::thread::yield_now();
            }
            assert_eq!(observed.load(Ordering::SeqCst), 0);
            drop(guard);
        });
        acquired.recv().unwrap();
        drop(runtime);
        reader.join().unwrap();
        assert_eq!(drops.load(Ordering::SeqCst), 1);
    }

    #[test]
    fn take_default_waits_for_active_borrow_guard_drop() {
        let _rt = crate::runtime_test_guard();
        let (borrowed_tx, borrowed_rx) = std::sync::mpsc::channel();
        let (release_tx, release_rx) = std::sync::mpsc::channel();

        let borrower = std::thread::spawn(move || {
            let guard = rt_default().expect("default runtime installed");
            let id = guard.runtime_id();
            borrowed_tx.send(()).unwrap();
            release_rx.recv().unwrap();
            assert_eq!(guard.runtime_id(), id);
            drop(guard);
        });

        borrowed_rx.recv().unwrap();
        let (taken_tx, taken_rx) = std::sync::mpsc::channel();
        let taker = std::thread::spawn(move || {
            let taken = take_default();
            taken_tx.send(taken.is_some()).unwrap();
            drop(taken);
        });

        std::thread::sleep(std::time::Duration::from_millis(20));
        assert!(
            matches!(
                taken_rx.try_recv(),
                Err(std::sync::mpsc::TryRecvError::Empty)
            ),
            "take_default must wait until every off-dispatch DefaultRuntimeGuard drops"
        );

        release_tx.send(()).unwrap();
        borrower.join().unwrap();
        assert!(
            taken_rx
                .recv_timeout(std::time::Duration::from_secs(5))
                .expect("take_default completes once borrow drops"),
            "take_default must return Some(runtime) after the borrow drops"
        );
        taker.join().unwrap();
    }
}
