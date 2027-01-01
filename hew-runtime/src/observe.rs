//! Canonical runtime observability registry.
//!
//! Cheap gauges stay live at all times. Hot counters (per-allocation and
//! per-turn) are opt-in through `HEW_OBSERVE` or the runtime toggle below and
//! are sharded by worker to avoid cache-line contention when enabled.

use crate::profiler::actor_registry as actors;

use std::cell::Cell;
use std::collections::{BTreeMap, HashMap};
use std::ffi::c_void;
use std::fmt::Write as _;
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::{Condvar, Mutex};

use crate::actor::HEW_MAX_WORKERS;
use crate::lifetime::PoisonSafe;
use crate::util::MutexExt;
use hew_cabi::string::{string_as_str, string_from_str, HewString};

// The WASI driver and its allocator only write the shared shard.
pub(crate) const SHARD_COUNT: usize = if cfg!(target_arch = "wasm32") {
    1
} else {
    HEW_MAX_WORKERS + 1
};
static SHARDS_IN_USE: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(1);
pub(crate) const OBSERVE_BARRIER_OK: i64 = 0;

thread_local! {
    static WORKER_SHARD: Cell<usize> = const { Cell::new(0) };
}

static HOT_TIER_ENABLED: AtomicBool = AtomicBool::new(false);

// Keep the counters written by one worker together, away from other workers'
// cache lines. Heap accounting is hot enough that packed atomic arrays cause
// false sharing even when every worker uses a distinct index.
#[repr(align(128))]
struct HeapCounters {
    allocated: AtomicU64,
    freed: AtomicU64,
    allocations: AtomicU64,
    frees: AtomicU64,
    collection_retains: AtomicU64,
    collection_detaches: AtomicU64,
    string_copied_bytes: AtomicU64,
    string_retains: AtomicU64,
    dyn_copied_bytes: AtomicU64,
    dyn_detaches: AtomicU64,
    dyn_retains: AtomicU64,
    collection_copied_elements: AtomicU64,
    collection_copied_bytes: AtomicU64,
    collection_traversed_slots: AtomicU64,
}

impl HeapCounters {
    const fn new() -> Self {
        Self {
            allocated: AtomicU64::new(0),
            freed: AtomicU64::new(0),
            allocations: AtomicU64::new(0),
            frees: AtomicU64::new(0),
            collection_retains: AtomicU64::new(0),
            collection_detaches: AtomicU64::new(0),
            string_copied_bytes: AtomicU64::new(0),
            string_retains: AtomicU64::new(0),
            dyn_copied_bytes: AtomicU64::new(0),
            dyn_detaches: AtomicU64::new(0),
            dyn_retains: AtomicU64::new(0),
            collection_copied_elements: AtomicU64::new(0),
            collection_copied_bytes: AtomicU64::new(0),
            collection_traversed_slots: AtomicU64::new(0),
        }
    }
}

static HEAP_COUNTERS: [HeapCounters; SHARD_COUNT] = [const { HeapCounters::new() }; SHARD_COUNT];

static SCHEDULER_PARKS_TOTAL: crate::util::ShardedCounter = crate::util::ShardedCounter::new();
static SCHEDULER_UNPARKS_TOTAL: crate::util::ShardedCounter = crate::util::ShardedCounter::new();
static COROUTINES_LIVE: crate::util::ShardedGauge = crate::util::ShardedGauge::new();
static COROUTINES_SUSPENDED: crate::util::ShardedGauge = crate::util::ShardedGauge::new();
static COROUTINES_RESUMES_TOTAL: crate::util::ShardedCounter = crate::util::ShardedCounter::new();
static COROUTINES_SUSPENDS_TOTAL: crate::util::ShardedCounter = crate::util::ShardedCounter::new();
static COROUTINES_FRAME_BYTES_LIVE: crate::util::ShardedGauge = crate::util::ShardedGauge::new();
static REACTOR_REGISTRATIONS_LIVE: AtomicU64 = AtomicU64::new(0);
static REACTOR_READY_EVENTS_TOTAL: AtomicU64 = AtomicU64::new(0);
static ACTORS_CRASHES_TOTAL: AtomicU64 = AtomicU64::new(0);
static SUPERVISOR_GIVEUPS_TOTAL: AtomicU64 = AtomicU64::new(0);
/// Crash counts by `(trap_kind, actor_type)`, the labels of
/// [`crate::failure_kinds::CRASH_SERIES`].
static CRASHES_BY_KIND: crate::lifetime::PoisonSafe<Vec<((&'static str, String), u64)>> =
    crate::lifetime::PoisonSafe::new(Vec::new());
static ACTORS_RESTARTS_TOTAL: AtomicU64 = AtomicU64::new(0);
static THREADS_BLOCKING_COUNT: AtomicU64 = AtomicU64::new(0);
static IO_HANDLES_LIVE: AtomicU64 = AtomicU64::new(0);
static POOL_THREADS: AtomicU64 = AtomicU64::new(0);
static POOL_SATURATIONS_TOTAL: AtomicU64 = AtomicU64::new(0);

#[derive(Debug, Clone, Copy, Default)]
pub struct AttributedTurn {
    pub turns_total: u64,
    pub duration_ns_total: u64,
}

#[derive(Debug, Clone, Copy, Default)]
pub struct HotCounterSnapshot {
    pub heap_allocated_total: u64,
    pub heap_freed_total: u64,
    pub heap_allocations_total: u64,
    pub heap_frees_total: u64,
    pub collection_retains_total: u64,
    pub collection_detaches_total: u64,
    pub string_copied_bytes_total: u64,
    pub string_retains_total: u64,
    pub dyn_copied_bytes_total: u64,
    pub dyn_detaches_total: u64,
    pub dyn_retains_total: u64,
    pub collection_copied_elements_total: u64,
    pub collection_copied_bytes_total: u64,
    pub collection_traversed_slots_total: u64,
    pub actor_turns_total: u64,
    pub actor_turn_duration_ns_total: u64,
}

#[derive(Debug, Clone, Copy, Default)]
pub struct CoroutineSnapshot {
    pub live: u64,
    pub suspended: u64,
    pub resumes_total: u64,
    pub suspends_total: u64,
    pub frame_bytes_live: u64,
}

#[derive(Debug, Clone, Copy, Default)]
pub struct RuntimeHookSnapshot {
    pub reactor_registrations_live: u64,
    pub reactor_ready_events_total: u64,
    pub actors_crashes_total: u64,
    pub actors_restarts_total: u64,
    pub threads_blocking_count: u64,
    pub io_handles_live: u64,
    pub pool_threads: u64,
    pub pool_saturations_total: u64,
}

#[inline]
#[must_use]
pub fn observe_hot_tier_enabled() -> bool {
    HOT_TIER_ENABLED.load(Ordering::Relaxed)
}

pub fn set_hot_tier_enabled(enabled: bool) {
    HOT_TIER_ENABLED.store(enabled, Ordering::Release);
}

#[inline]
pub(crate) fn current_shard() -> usize {
    WORKER_SHARD.with(Cell::get)
}

/// Configure the hot observe tier from `HEW_OBSERVE`.
///
/// Accepted true values are `1`, `true`, `yes`, `on`, and `hot`. Unset, the tier
/// follows whether `HEW_PPROF` or `HEW_OBSERVE_RECORD` asks for observation. A program reads it as its image registers,
/// before any Hew code runs, whether or not it starts a scheduler; an
/// embedder reads it as it creates its runtime.
pub(crate) fn configure_from_env() {
    let enabled = match std::env::var("HEW_OBSERVE") {
        Ok(value) => matches!(value.as_str(), "1" | "true" | "yes" | "on" | "hot"),
        Err(_) => {
            cfg!(not(target_arch = "wasm32"))
                && ["HEW_PPROF", "HEW_OBSERVE_RECORD"]
                    .into_iter()
                    .any(|name| std::env::var_os(name).is_some())
        }
    };
    set_hot_tier_enabled(enabled);
    #[cfg(not(target_arch = "wasm32"))]
    crate::fault::configure_from_env();
}

/// One past the highest shard any thread has been pinned to; shards at or
/// above it have never been written, so readers can stop summing there.
pub(crate) fn shards_in_use() -> usize {
    SHARDS_IN_USE.load(Ordering::Acquire).min(SHARD_COUNT)
}

#[cold]
#[inline(never)]
fn record_heap_alloc_slow(size: u64) {
    let shard = current_shard();
    let counters = &HEAP_COUNTERS[shard];
    counters.allocations.fetch_add(1, Ordering::Relaxed);
    counters.allocated.fetch_add(size, Ordering::Relaxed);
}

#[cold]
#[inline(never)]
fn record_heap_free_slow(size: u64) {
    let shard = current_shard();
    let counters = &HEAP_COUNTERS[shard];
    counters.frees.fetch_add(1, Ordering::Relaxed);
    counters.freed.fetch_add(size, Ordering::Relaxed);
}

#[inline]
pub(crate) fn record_heap_alloc(size: u64) {
    if observe_hot_tier_enabled() {
        record_heap_alloc_slow(size);
    }
}

#[inline]
pub(crate) fn record_heap_free(size: u64) {
    if observe_hot_tier_enabled() {
        record_heap_free_slow(size);
    }
}

/// UTF-8 bytes written by concatenation and append, including the old
/// prefix whenever storage has to grow or detach. Charge a growing
/// allocation even if the allocator happens to extend it in place.
#[inline]
pub(crate) fn record_string_copy(bytes: usize) {
    HEAP_COUNTERS[current_shard()]
        .string_copied_bytes
        .fetch_add(bytes as u64, Ordering::Relaxed);
}

/// Count string copies that share the text. Immortal literals and the empty
/// string have no owner count to raise.
#[inline]
pub(crate) fn record_string_retain() {
    if observe_hot_tier_enabled() {
        HEAP_COUNTERS[current_shard()]
            .string_retains
            .fetch_add(1, Ordering::Relaxed);
    }
}

/// Count erased carrier copies separately from concrete clones.
pub(crate) fn record_dyn_retain() {
    if observe_hot_tier_enabled() {
        HEAP_COUNTERS[current_shard()]
            .dyn_retains
            .fetch_add(1, Ordering::Relaxed);
    }
}

/// One successful detach copies exactly one concrete payload.
pub(crate) fn record_dyn_detach(width: usize) {
    if observe_hot_tier_enabled() {
        let counters = &HEAP_COUNTERS[current_shard()];
        counters.dyn_detaches.fetch_add(1, Ordering::Relaxed);
        counters
            .dyn_copied_bytes
            .fetch_add(width as u64, Ordering::Relaxed);
    }
}

/// Count backing interests independently of allocator activity.
#[inline]
pub(crate) fn record_collection_retain() {
    if observe_hot_tier_enabled() {
        HEAP_COUNTERS[current_shard()]
            .collection_retains
            .fetch_add(1, Ordering::Relaxed);
    }
}

/// Count the occupied elements and payload bytes copied into private storage.
/// A map element comprises its key and value, excluding table padding.
pub(crate) fn record_collection_detach(elements: usize, width: usize, slots: usize) {
    if observe_hot_tier_enabled() {
        let counters = &HEAP_COUNTERS[current_shard()];
        counters.collection_detaches.fetch_add(1, Ordering::Relaxed);
        counters
            .collection_copied_elements
            .fetch_add(elements as u64, Ordering::Relaxed);
        counters
            .collection_copied_bytes
            .fetch_add((elements * width) as u64, Ordering::Relaxed);
        counters
            .collection_traversed_slots
            .fetch_add(slots as u64, Ordering::Relaxed);
    }
}

/// Count examined slots, including vacancies and tombstones.
#[inline]
pub(crate) fn record_collection_traversal(slots: usize) {
    if observe_hot_tier_enabled() {
        HEAP_COUNTERS[current_shard()]
            .collection_traversed_slots
            .fetch_add(slots as u64, Ordering::Relaxed);
    }
}

pub(crate) fn record_actor_turn(duration_ns: u64) {
    if observe_hot_tier_enabled() {
        let record = &DISPATCH_SHARDS[current_shard()];
        record.turns.fetch_add(1, Ordering::Relaxed);
        record
            .turn_duration_ns
            .fetch_add(duration_ns, Ordering::Relaxed);
    }
}

/// Turns recorded across every active shard.
fn turns_total() -> u64 {
    DISPATCH_SHARDS[..shards_in_use()]
        .iter()
        .map(|record| record.turns.load(Ordering::Relaxed))
        .sum()
}

/// Turn duration recorded across every active shard.
fn turn_duration_ns_total() -> u64 {
    DISPATCH_SHARDS[..shards_in_use()]
        .iter()
        .map(|record| record.turn_duration_ns.load(Ordering::Relaxed))
        .sum()
}

#[cfg(all(test, not(hew_sanitized)))]
thread_local! {
    /// Frame bytes this thread holds, so a test can balance its own frames
    /// while other tests allocate on theirs.
    static THREAD_FRAME_BYTES: std::cell::Cell<u64> = const { std::cell::Cell::new(0) };
}

#[cfg(all(test, not(hew_sanitized)))]
pub(crate) fn thread_frame_bytes_for_test() -> u64 {
    THREAD_FRAME_BYTES.get()
}

pub(crate) fn record_coroutine_frame_alloc(frame_bytes: u64) {
    COROUTINES_LIVE.fetch_add(1, Ordering::Relaxed);
    COROUTINES_FRAME_BYTES_LIVE.fetch_add(frame_bytes, Ordering::Relaxed);
    #[cfg(all(test, not(hew_sanitized)))]
    THREAD_FRAME_BYTES.set(THREAD_FRAME_BYTES.get().wrapping_add(frame_bytes));
}

pub(crate) fn record_coroutine_frame_free(frame_bytes: u64) {
    COROUTINES_LIVE.fetch_sub(1, Ordering::Relaxed);
    COROUTINES_FRAME_BYTES_LIVE.fetch_sub(frame_bytes, Ordering::Relaxed);
    #[cfg(all(test, not(hew_sanitized)))]
    THREAD_FRAME_BYTES.set(THREAD_FRAME_BYTES.get().wrapping_sub(frame_bytes));
}

pub(crate) fn record_coroutine_suspend() {
    COROUTINES_SUSPENDS_TOTAL.fetch_add(1, Ordering::Relaxed);
    COROUTINES_SUSPENDED.fetch_add(1, Ordering::Relaxed);
}

pub(crate) fn record_coroutine_resume() {
    COROUTINES_RESUMES_TOTAL.fetch_add(1, Ordering::Relaxed);
    COROUTINES_SUSPENDED.fetch_sub(1, Ordering::Relaxed);
}

/// Count one actor crash under its kind and actor type.
pub(crate) fn record_actor_crash(kind: &str, actor_type: &str) {
    ACTORS_CRASHES_TOTAL.fetch_add(1, Ordering::Relaxed);
    let kind = crate::failure_kinds::TRAP_KIND_LABEL_VALUES
        .iter()
        .copied()
        .find(|known| *known == kind)
        .unwrap_or(crate::failure_kinds::KIND_UNKNOWNFAULT);
    CRASHES_BY_KIND.access(|counts| {
        match counts
            .iter_mut()
            .find(|((k, t), _)| *k == kind && t == actor_type)
        {
            Some((_, count)) => *count += 1,
            None => counts.push(((kind, actor_type.to_owned()), 1)),
        }
    });
}

/// Count a supervisor giving up on a child.
pub(crate) fn record_supervisor_giveup() {
    SUPERVISOR_GIVEUPS_TOTAL.fetch_add(1, Ordering::Relaxed);
}

#[cfg(test)]
pub(crate) fn supervisor_giveups() -> u64 {
    SUPERVISOR_GIVEUPS_TOTAL.load(Ordering::Relaxed)
}

/// The calling thread's worker index plus one; zero off the worker pool.
#[must_use]
pub(crate) fn current_worker_id() -> u32 {
    u32::try_from(current_shard()).unwrap_or(u32::MAX)
}

pub(crate) fn record_actor_restart() {
    ACTORS_RESTARTS_TOTAL.fetch_add(1, Ordering::Relaxed);
}

/// Whether an actor's turn is calling. A turn cannot wait for its own
/// attribution, so it asks before it calls [`hew_observe_barrier`].
#[no_mangle]
pub extern "C" fn hew_observe_in_actor_turn() -> i32 {
    i32::from(crate::execution_context::current_context_is_actor_dispatch())
}

/// Wait for the attribution of the dispatches that have begun. It blocks its
/// thread, which a dispatch may need in order to end, so `std.observe` calls
/// it on the blocking pool.
#[no_mangle]
pub extern "C" fn hew_observe_barrier() -> i64 {
    crate::platform::host_io::observe_barrier()
}

/// High bit of `DispatchShard::closed_state`: set while out-of-order closes
/// are pending or draining under `pending_closes`, forcing concurrent closes
/// onto the slow path so no completion can be stranded.
const CLOSED_PENDING_BIT: u64 = 1u64 << 63;
const CLOSED_SEQ_MASK: u64 = !CLOSED_PENDING_BIT;

/// One shard's dispatch in progress, its dispatch counts and its hot-tier
/// turn attribution.
///
/// Only the shard's own thread writes the record on a worker shard, so each
/// record sits on its own cache lines: packed per-field arrays made every
/// dispatch begin and close invalidate seven other workers' lines, and one
/// attribution map took a global lock on every hot-tier turn. Readers merge
/// the shards.
#[repr(align(128))]
struct DispatchShard {
    /// The actor being dispatched, or zero between turns.
    actor: AtomicU64,
    /// The poll state of the shard's worker thread. It lives while the shard
    /// dispatches an actor.
    poll: std::sync::atomic::AtomicPtr<hew_cabi::HewPoll>,
    /// The dispatch function of that actor, the handler registry's key.
    dispatch: AtomicU64,
    /// The message type being dispatched, for failure records and the hang
    /// snapshot. Zero between turns.
    msg_type: std::sync::atomic::AtomicI32,
    /// Monotonic 1-based dispatch sequence count begun on this shard.
    begun: AtomicU64,
    /// Contiguous completion watermark (`0..=watermark` have all closed), with
    /// [`CLOSED_PENDING_BIT`] set whenever out-of-order closes are buffered in
    /// `pending_closes`.
    closed_state: AtomicU64,
    /// Buffered coalesced inclusive ranges (`start -> end`, disjoint and
    /// non-adjacent) for dispatches that closed ahead of an earlier parked or
    /// concurrent dispatch on the same shard.
    pending_closes: PoisonSafe<Option<BTreeMap<u64, u64>>>,
    /// Hot tier: turns run on this shard and their total duration.
    turns: AtomicU64,
    turn_duration_ns: AtomicU64,
    /// Hot tier: this shard's turns by dispatch function and message type.
    attributed: PoisonSafe<Option<HashMap<(usize, i32), AttributedTurn>>>,
}

impl DispatchShard {
    const fn new() -> Self {
        Self {
            actor: AtomicU64::new(0),
            poll: std::sync::atomic::AtomicPtr::new(std::ptr::null_mut()),
            dispatch: AtomicU64::new(0),
            msg_type: std::sync::atomic::AtomicI32::new(0),
            begun: AtomicU64::new(0),
            closed_state: AtomicU64::new(0),
            pending_closes: PoisonSafe::new(None),
            turns: AtomicU64::new(0),
            turn_duration_ns: AtomicU64::new(0),
            attributed: PoisonSafe::new(None),
        }
    }

    fn now(&self) -> DispatchNow {
        DispatchNow {
            actor: self.actor.load(Ordering::Relaxed),
            dispatch: self.dispatch.load(Ordering::Relaxed),
            msg_type: self.msg_type.load(Ordering::Relaxed),
        }
    }

    /// Show `now` as this shard's turn and return the one shown before.
    fn swap_now(&self, now: DispatchNow) -> DispatchNow {
        let before = self.now();
        if before != now {
            self.actor.store(now.actor, Ordering::Relaxed);
            self.dispatch.store(now.dispatch, Ordering::Relaxed);
            self.msg_type.store(now.msg_type, Ordering::Relaxed);
        }
        before
    }
}

static DISPATCH_SHARDS: [DispatchShard; SHARD_COUNT] =
    [const { DispatchShard::new() }; SHARD_COUNT];

static DISPATCH_BARRIER_WAITERS: AtomicU64 = AtomicU64::new(0);
#[cfg(test)]
static DISPATCH_BARRIER_MUTEX_ACQUISITIONS: AtomicU64 = AtomicU64::new(0);

static DISPATCH_BARRIER: DispatchBarrier = DispatchBarrier {
    lock: Mutex::new(()),
    cond: Condvar::new(),
};

struct DispatchBarrier {
    lock: Mutex<()>,
    cond: Condvar,
}

/// An open dispatch, closed against the shard and sequence number it began on.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[must_use]
pub(crate) struct ObserveDispatchTicket {
    shard: usize,
    seq: u64,
}

fn dispatch_barrier_lock() -> std::sync::MutexGuard<'static, ()> {
    #[cfg(test)]
    DISPATCH_BARRIER_MUTEX_ACQUISITIONS.fetch_add(1, Ordering::Relaxed);
    DISPATCH_BARRIER.lock.lock_or_recover()
}

/// The turn a shard runs now: its actor, dispatch function and message.
/// Zero while the shard runs no turn.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub(crate) struct DispatchNow {
    actor: u64,
    dispatch: u64,
    msg_type: i32,
}

impl DispatchNow {
    pub(crate) fn new(actor: u64, dispatch: usize, msg_type: i32) -> Self {
        Self {
            actor,
            dispatch: dispatch as u64,
            msg_type,
        }
    }
}

/// The turn the calling thread shows as running. Only stack-switching fiber
/// runs read it, to start as part of the turn that starts them.
#[cfg(hew_stack_switch)]
pub(crate) fn dispatch_now() -> DispatchNow {
    DISPATCH_SHARDS[current_shard()].now()
}

/// Show `now` as the turn the calling thread runs and return the one shown
/// before. A turn that parks and resumes puts itself back with this, since a
/// turn that ran on the shard in between has replaced or cleared it.
pub(crate) fn swap_dispatch_now(now: DispatchNow) -> DispatchNow {
    DISPATCH_SHARDS[current_shard()].swap_now(now)
}

/// Publish a dispatch start on the calling thread's shard.
///
/// The count needs no ordering of its own: whatever lets a barrier caller
/// learn of this dispatch (a reply, a message) is sequenced after it, so the
/// barrier's read of the count happens after it too.
pub(crate) fn observe_dispatch_begin(
    actor_id: u64,
    dispatch: usize,
    msg_type: i32,
) -> ObserveDispatchTicket {
    let shard = current_shard();
    let record = &DISPATCH_SHARDS[shard];
    let _ = record.swap_now(DispatchNow::new(actor_id, dispatch, msg_type));
    let seq = record.begun.fetch_add(1, Ordering::Relaxed) + 1;
    ObserveDispatchTicket { shard, seq }
}

/// Insert `seq` into the disjoint, non-adjacent inclusive range map, merging
/// with any immediately preceding and/or following range so long runs of
/// consecutive closes behind a parked ticket stay O(1) in memory.
fn insert_pending_close(pending: &mut BTreeMap<u64, u64>, seq: u64) {
    let merge_prev = pending.range(..=seq).next_back().map(|(&s, &e)| (s, e));
    if let Some((_, prev_end)) = merge_prev {
        if seq <= prev_end {
            return;
        }
    }
    let merged_end = seq
        .checked_add(1)
        .and_then(|next| pending.remove(&next))
        .unwrap_or(seq);
    if let Some((prev_start, prev_end)) = merge_prev {
        if prev_end.checked_add(1) == Some(seq) {
            pending.insert(prev_start, merged_end);
            return;
        }
    }
    pending.insert(seq, merged_end);
}

#[cold]
#[inline(never)]
fn observe_dispatch_close_slow(record: &DispatchShard, seq: u64) {
    record.pending_closes.access(|slot| {
        // Setting `CLOSED_PENDING_BIT` under the shard lock forces concurrent
        // fast-path CAS updates onto this path until we publish the watermark.
        let state = record
            .closed_state
            .fetch_or(CLOSED_PENDING_BIT, Ordering::AcqRel);
        let mut watermark = state & CLOSED_SEQ_MASK;
        let has_pending = if seq == watermark + 1 {
            watermark = seq;
            if let Some(pending) = slot.as_mut() {
                while let Some(end) = pending.remove(&(watermark + 1)) {
                    watermark = end;
                }
                !pending.is_empty()
            } else {
                false
            }
        } else if seq > watermark {
            let pending = slot.get_or_insert_with(BTreeMap::new);
            insert_pending_close(pending, seq);
            true
        } else {
            slot.as_ref().is_some_and(|pending| !pending.is_empty())
        };
        let next_state = if has_pending {
            watermark | CLOSED_PENDING_BIT
        } else {
            watermark
        };
        // Releases attribution writes and satisfies Dekker store-load ordering
        // with `DISPATCH_BARRIER_WAITERS` on both x86_64 and ARM64.
        record.closed_state.store(next_state, Ordering::SeqCst);
    });
}

fn observe_dispatch_close(ticket: ObserveDispatchTicket) {
    let record = &DISPATCH_SHARDS[ticket.shard];
    record.actor.store(0, Ordering::Relaxed);
    record.msg_type.store(0, Ordering::Relaxed);
    // Fast path: in-order close with no pending out-of-order tickets. Because
    // `ticket.seq - 1` has `CLOSED_PENDING_BIT` clear, this `SeqCst` CAS
    // atomically verifies no out-of-order closes are buffered, releases
    // attribution writes and satisfies Dekker store-load ordering with
    // `DISPATCH_BARRIER_WAITERS` on both x86_64 and ARM64.
    if record
        .closed_state
        .compare_exchange(
            ticket.seq - 1,
            ticket.seq,
            Ordering::SeqCst,
            Ordering::Relaxed,
        )
        .is_err()
    {
        observe_dispatch_close_slow(record, ticket.seq);
    }

    if DISPATCH_BARRIER_WAITERS.load(Ordering::SeqCst) > 0 {
        let _guard = dispatch_barrier_lock();
        DISPATCH_BARRIER.cond.notify_all();
    }
}

pub(crate) fn observe_dispatch_attributed(ticket: ObserveDispatchTicket) {
    observe_dispatch_close(ticket);
}

pub(crate) fn observe_dispatch_abandon(ticket: ObserveDispatchTicket) {
    observe_dispatch_close(ticket);
}

pub extern "C" fn hew_observe_probe_turn(
    dispatch_ptr: *const c_void,
    msg_type: i32,
    duration_ns: u64,
) {
    if !observe_hot_tier_enabled() || dispatch_ptr.is_null() || duration_ns == 0 {
        return;
    }
    DISPATCH_SHARDS[current_shard()].attributed.access(|slot| {
        let entry = slot
            .get_or_insert_with(HashMap::new)
            .entry((dispatch_ptr as usize, msg_type))
            .or_default();
        entry.turns_total = entry.turns_total.saturating_add(1);
        entry.duration_ns_total = entry.duration_ns_total.saturating_add(duration_ns);
    });
}

pub extern "C" fn hew_observe_probe_suspend(dispatch_ptr: *const c_void) {
    if !observe_hot_tier_enabled() || dispatch_ptr.is_null() {
        return;
    }
    let _ = dispatch_ptr;
}

#[must_use]
pub fn hot_counters_snapshot() -> HotCounterSnapshot {
    let n = shards_in_use();
    let mut snapshot = HotCounterSnapshot::default();
    for record in &DISPATCH_SHARDS[..n] {
        snapshot.actor_turns_total += record.turns.load(Ordering::Relaxed);
        snapshot.actor_turn_duration_ns_total += record.turn_duration_ns.load(Ordering::Relaxed);
    }
    for counters in &HEAP_COUNTERS[..n] {
        snapshot.heap_allocated_total += counters.allocated.load(Ordering::Relaxed);
        snapshot.heap_freed_total += counters.freed.load(Ordering::Relaxed);
        snapshot.heap_allocations_total += counters.allocations.load(Ordering::Relaxed);
        snapshot.heap_frees_total += counters.frees.load(Ordering::Relaxed);
        snapshot.collection_retains_total += counters.collection_retains.load(Ordering::Relaxed);
        snapshot.collection_detaches_total += counters.collection_detaches.load(Ordering::Relaxed);
        snapshot.string_copied_bytes_total += counters.string_copied_bytes.load(Ordering::Relaxed);
        snapshot.string_retains_total += counters.string_retains.load(Ordering::Relaxed);
        snapshot.dyn_copied_bytes_total += counters.dyn_copied_bytes.load(Ordering::Relaxed);
        snapshot.dyn_detaches_total += counters.dyn_detaches.load(Ordering::Relaxed);
        snapshot.dyn_retains_total += counters.dyn_retains.load(Ordering::Relaxed);
        snapshot.collection_copied_elements_total +=
            counters.collection_copied_elements.load(Ordering::Relaxed);
        snapshot.collection_copied_bytes_total +=
            counters.collection_copied_bytes.load(Ordering::Relaxed);
        snapshot.collection_traversed_slots_total +=
            counters.collection_traversed_slots.load(Ordering::Relaxed);
    }
    snapshot
}

#[must_use]
pub fn scheduler_parks_total() -> u64 {
    SCHEDULER_PARKS_TOTAL.load(Ordering::Relaxed)
}

#[must_use]
pub fn scheduler_unparks_total() -> u64 {
    SCHEDULER_UNPARKS_TOTAL.load(Ordering::Relaxed)
}

pub(crate) fn coroutine_suspends() -> u64 {
    COROUTINES_SUSPENDS_TOTAL.load(Ordering::Relaxed)
}

#[must_use]
pub fn coroutine_snapshot() -> CoroutineSnapshot {
    CoroutineSnapshot {
        live: COROUTINES_LIVE.load(Ordering::Relaxed),
        suspended: COROUTINES_SUSPENDED.load(Ordering::Relaxed),
        resumes_total: COROUTINES_RESUMES_TOTAL.load(Ordering::Relaxed),
        suspends_total: coroutine_suspends(),
        frame_bytes_live: COROUTINES_FRAME_BYTES_LIVE.load(Ordering::Relaxed),
    }
}

impl AttributedTurn {
    fn add(&mut self, other: &Self) {
        self.turns_total = self.turns_total.saturating_add(other.turns_total);
        self.duration_ns_total = self
            .duration_ns_total
            .saturating_add(other.duration_ns_total);
    }
}

#[must_use]
pub fn attributed_turns_snapshot() -> Vec<((usize, i32), AttributedTurn)> {
    let mut merged = HashMap::<(usize, i32), AttributedTurn>::new();
    for record in &DISPATCH_SHARDS[..shards_in_use()] {
        record.attributed.access(|slot| {
            for (key, turn) in slot.iter().flatten() {
                merged.entry(*key).or_default().add(turn);
            }
        });
    }
    merged.into_iter().collect()
}

#[must_use]
fn attributed_turns_totals() -> AttributedTurn {
    let mut totals = AttributedTurn::default();
    for record in &DISPATCH_SHARDS[..shards_in_use()] {
        record.attributed.access(|slot| {
            for turn in slot.iter().flat_map(HashMap::values) {
                totals.add(turn);
            }
        });
    }
    totals
}

#[must_use]
pub fn runtime_hook_snapshot() -> RuntimeHookSnapshot {
    RuntimeHookSnapshot {
        reactor_registrations_live: REACTOR_REGISTRATIONS_LIVE.load(Ordering::Relaxed),
        reactor_ready_events_total: REACTOR_READY_EVENTS_TOTAL.load(Ordering::Relaxed),
        actors_crashes_total: ACTORS_CRASHES_TOTAL.load(Ordering::Relaxed),
        actors_restarts_total: ACTORS_RESTARTS_TOTAL.load(Ordering::Relaxed),
        threads_blocking_count: THREADS_BLOCKING_COUNT.load(Ordering::Relaxed),
        io_handles_live: IO_HANDLES_LIVE.load(Ordering::Relaxed),
        pool_threads: POOL_THREADS.load(Ordering::Relaxed),
        pool_saturations_total: POOL_SATURATIONS_TOTAL.load(Ordering::Relaxed),
    }
}

fn heap_counter_sum(field: impl Fn(&HeapCounters) -> &AtomicU64) -> u64 {
    HEAP_COUNTERS[..shards_in_use()]
        .iter()
        .map(|counters| field(counters).load(Ordering::Relaxed))
        .sum()
}

/// Pre-aggregated read-once values shared across a full scrape so each shard
/// lock and live-actor walk runs at most once per scrape.
///
/// Heap counters (`heap_live_bytes` and `hot_counters`) are always sampled
/// before any scrape-internal `HashMap`/`Vec`/`String` allocation so scraping
/// does not perturb its own heap metrics.
struct ScrapeSnapshot {
    hot_enabled: bool,
    heap_live_bytes: u64,
    hot_counters: Option<HotCounterSnapshot>,
    attributed_totals: Option<AttributedTurn>,
    mailbox: actors::MailboxAggregate,
}

type AttributedTurnEntry = ((usize, i32), AttributedTurn);

impl ScrapeSnapshot {
    fn collect_for_scrape() -> (Self, Option<Vec<AttributedTurnEntry>>) {
        // Sample all zero-allocation heap and hot counters first so scrape
        // allocations (merged attribution map/vec, mailbox depths, output text)
        // never inflate reported heap metrics.
        let hot_enabled = observe_hot_tier_enabled();
        let heap_live_bytes = crate::profiler::allocator::hew_memory_bytes_live();
        let hot_counters = hot_enabled.then(hot_counters_snapshot);
        let attributed_turns = hot_enabled.then(attributed_turns_snapshot);
        let attributed_totals = attributed_turns.as_ref().map(|turns| {
            let mut totals = AttributedTurn::default();
            for (_, turn) in turns {
                totals.add(turn);
            }
            totals
        });
        let snapshot = Self {
            hot_enabled,
            heap_live_bytes,
            hot_counters,
            attributed_totals,
            mailbox: actors::mailbox_aggregate(),
        };
        (snapshot, attributed_turns)
    }

    #[cfg(all(feature = "profiler", not(target_arch = "wasm32")))]
    fn collect_for_scalars() -> Self {
        let hot_enabled = observe_hot_tier_enabled();
        let heap_live_bytes = crate::profiler::allocator::hew_memory_bytes_live();
        let hot_counters = hot_enabled.then(hot_counters_snapshot);
        Self {
            hot_enabled,
            heap_live_bytes,
            hot_counters,
            attributed_totals: hot_enabled.then(attributed_turns_totals),
            mailbox: actors::mailbox_aggregate(),
        }
    }
}

/// Read one scalar series, or `None` when the name is unknown or the series is
/// not being collected.
#[must_use]
pub fn read_u64(name: &str) -> Option<u64> {
    let uncollected = observe_series()
        .iter()
        .any(|&(series, _, collection)| series == name && !collection.collected());
    if uncollected {
        return None;
    }
    read_u64_collected(name, None)
}

fn read_hot_heap_u64(name: &str, snapshot: Option<&ScrapeSnapshot>) -> Option<u64> {
    let hot = snapshot.and_then(|s| s.hot_counters);
    match name {
        "heap.allocated_total" => Some(hot.map_or_else(
            || heap_counter_sum(|counters| &counters.allocated),
            |h| h.heap_allocated_total,
        )),
        "heap.freed_total" => Some(hot.map_or_else(
            || heap_counter_sum(|counters| &counters.freed),
            |h| h.heap_freed_total,
        )),
        "heap.allocations_total" => Some(hot.map_or_else(
            || heap_counter_sum(|counters| &counters.allocations),
            |h| h.heap_allocations_total,
        )),
        "heap.frees_total" => Some(hot.map_or_else(
            || heap_counter_sum(|counters| &counters.frees),
            |h| h.heap_frees_total,
        )),
        "string.copied_bytes_total" => Some(hot.map_or_else(
            || heap_counter_sum(|counters| &counters.string_copied_bytes),
            |h| h.string_copied_bytes_total,
        )),
        "string.retains_total" => Some(hot.map_or_else(
            || heap_counter_sum(|counters| &counters.string_retains),
            |h| h.string_retains_total,
        )),
        "collection.retains_total" => Some(hot.map_or_else(
            || heap_counter_sum(|counters| &counters.collection_retains),
            |h| h.collection_retains_total,
        )),
        "collection.detaches_total" => Some(hot.map_or_else(
            || heap_counter_sum(|counters| &counters.collection_detaches),
            |h| h.collection_detaches_total,
        )),
        "collection.copied_elements_total" => Some(hot.map_or_else(
            || heap_counter_sum(|counters| &counters.collection_copied_elements),
            |h| h.collection_copied_elements_total,
        )),
        "collection.copied_bytes_total" => Some(hot.map_or_else(
            || heap_counter_sum(|counters| &counters.collection_copied_bytes),
            |h| h.collection_copied_bytes_total,
        )),
        "collection.traversed_slots_total" => Some(hot.map_or_else(
            || heap_counter_sum(|counters| &counters.collection_traversed_slots),
            |h| h.collection_traversed_slots_total,
        )),
        _ => None,
    }
}

fn read_u64_collected(name: &str, snapshot: Option<&ScrapeSnapshot>) -> Option<u64> {
    if let Some(value) = read_hot_heap_u64(name, snapshot) {
        return Some(value);
    }
    match name {
        "actors.live" => Some(crate::lifetime::live_actors::actor_count() as u64),
        "scheduler.runnable_actors" => Some(actors::state_count(
            crate::internal::types::HewActorState::Runnable as i32,
        )),
        "scheduler.runnable_coroutines" => Some(actors::runnable_coroutine_count()),
        "mailbox.depth" => Some(
            snapshot
                .map_or_else(actors::mailbox_aggregate, |s| s.mailbox)
                .sum_depth,
        ),
        "mailbox.depth_max" => Some(
            snapshot
                .map_or_else(actors::mailbox_aggregate, |s| s.mailbox)
                .max_depth,
        ),
        "mailbox.depth_p99" => Some(
            snapshot
                .map_or_else(actors::mailbox_aggregate, |s| s.mailbox)
                .p99_depth,
        ),
        "heap.live_bytes" => Some(snapshot.map_or_else(
            || crate::profiler::allocator::hew_memory_bytes_live(),
            |s| s.heap_live_bytes,
        )),
        "observe.hot_enabled" => Some(u64::from(
            snapshot.map_or_else(observe_hot_tier_enabled, |s| s.hot_enabled),
        )),
        "scheduler.parks_total" => Some(crate::observe::scheduler_parks_total()),
        "scheduler.unparks_total" => Some(crate::observe::scheduler_unparks_total()),
        "actors.turns_total" => Some(
            snapshot
                .and_then(|s| s.hot_counters)
                .map_or_else(turns_total, |h| h.actor_turns_total),
        ),
        "actors.turn_duration_ns_total" => Some(
            snapshot
                .and_then(|s| s.hot_counters)
                .map_or_else(turn_duration_ns_total, |h| h.actor_turn_duration_ns_total),
        ),
        "actors.attributed_turns_total" => Some(
            snapshot
                .and_then(|s| s.attributed_totals)
                .unwrap_or_else(attributed_turns_totals)
                .turns_total,
        ),
        "actors.attributed_turn_duration_ns_total" => Some(
            snapshot
                .and_then(|s| s.attributed_totals)
                .unwrap_or_else(attributed_turns_totals)
                .duration_ns_total,
        ),
        "actors.crashes_total" => Some(ACTORS_CRASHES_TOTAL.load(Ordering::Relaxed)),
        "actors.restarts_total" => Some(ACTORS_RESTARTS_TOTAL.load(Ordering::Relaxed)),
        "supervisor.giveups_total" => Some(SUPERVISOR_GIVEUPS_TOTAL.load(Ordering::Relaxed)),
        "coroutines.live" => Some(COROUTINES_LIVE.load(Ordering::Relaxed)),
        "coroutines.suspended" => Some(COROUTINES_SUSPENDED.load(Ordering::Relaxed)),
        "coroutines.resumes_total" => Some(COROUTINES_RESUMES_TOTAL.load(Ordering::Relaxed)),
        "coroutines.suspends_total" => Some(COROUTINES_SUSPENDS_TOTAL.load(Ordering::Relaxed)),
        "coroutines.frame_bytes_live" => Some(COROUTINES_FRAME_BYTES_LIVE.load(Ordering::Relaxed)),
        "threads.blocking_count" => Some(THREADS_BLOCKING_COUNT.load(Ordering::Relaxed)),
        "reactor.registrations_live" => Some(REACTOR_REGISTRATIONS_LIVE.load(Ordering::Relaxed)),
        "reactor.ready_events_total" => Some(REACTOR_READY_EVENTS_TOTAL.load(Ordering::Relaxed)),
        "io.handles_live" => Some(IO_HANDLES_LIVE.load(Ordering::Relaxed)),
        "pool.threads" => Some(POOL_THREADS.load(Ordering::Relaxed)),
        "pool.saturations_total" => Some(POOL_SATURATIONS_TOTAL.load(Ordering::Relaxed)),
        _ => crate::platform::host_io::read_host_observe_u64(name)
            .or_else(|| crate::metrics::read_u64(name)),
    }
}

/// Whether a series is recorded at all times or only while the hot tier is on.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Collection {
    Always,
    HotTier,
}

impl Collection {
    /// Whether series of this collection are being recorded now. An
    /// uncollected series is absent: `read` answers `None` and the scrape
    /// leaves it out, rather than reporting a count nothing recorded.
    fn collected(self) -> bool {
        self.collected_when(observe_hot_tier_enabled())
    }

    fn collected_when(self, hot_enabled: bool) -> bool {
        self == Self::Always || hot_enabled
    }
}

/// The canonical scalar series: name, scrape kind and when it is collected.
fn observe_series() -> &'static [(&'static str, &'static str, Collection)] {
    &[
        ("observe.hot_enabled", "gauge", Collection::Always),
        ("heap.live_bytes", "gauge", Collection::Always),
        ("heap.allocated_total", "counter", Collection::HotTier),
        ("heap.freed_total", "counter", Collection::HotTier),
        ("heap.allocations_total", "counter", Collection::HotTier),
        ("string.copied_bytes_total", "counter", Collection::HotTier),
        ("string.retains_total", "counter", Collection::HotTier),
        ("collection.retains_total", "counter", Collection::HotTier),
        ("collection.detaches_total", "counter", Collection::HotTier),
        (
            "collection.copied_elements_total",
            "counter",
            Collection::HotTier,
        ),
        (
            "collection.copied_bytes_total",
            "counter",
            Collection::HotTier,
        ),
        (
            "collection.traversed_slots_total",
            "counter",
            Collection::HotTier,
        ),
        ("heap.frees_total", "counter", Collection::HotTier),
        ("scheduler.workers", "gauge", Collection::Always),
        ("scheduler.runnable_actors", "gauge", Collection::Always),
        ("scheduler.runnable_coroutines", "gauge", Collection::Always),
        ("scheduler.queue_depth", "gauge", Collection::Always),
        ("scheduler.steals_total", "counter", Collection::Always),
        ("scheduler.parks_total", "counter", Collection::Always),
        ("scheduler.unparks_total", "counter", Collection::Always),
        ("actors.live", "gauge", Collection::Always),
        ("actors.turns_total", "counter", Collection::HotTier),
        (
            "actors.turn_duration_ns_total",
            "counter",
            Collection::HotTier,
        ),
        (
            "actors.attributed_turns_total",
            "counter",
            Collection::HotTier,
        ),
        (
            "actors.attributed_turn_duration_ns_total",
            "counter",
            Collection::HotTier,
        ),
        ("actors.crashes_total", "counter", Collection::Always),
        ("actors.restarts_total", "counter", Collection::Always),
        ("supervisor.giveups_total", "counter", Collection::Always),
        ("mailbox.depth", "gauge", Collection::Always),
        ("mailbox.depth_max", "gauge", Collection::Always),
        ("mailbox.depth_p99", "gauge", Collection::Always),
        ("coroutines.live", "gauge", Collection::Always),
        ("coroutines.suspended", "gauge", Collection::Always),
        ("coroutines.resumes_total", "counter", Collection::Always),
        ("coroutines.suspends_total", "counter", Collection::Always),
        ("coroutines.frame_bytes_live", "gauge", Collection::Always),
        ("threads.blocking_count", "gauge", Collection::Always),
        ("reactor.registrations_live", "gauge", Collection::Always),
        ("reactor.ready_events_total", "counter", Collection::Always),
        ("io.handles_live", "gauge", Collection::Always),
        ("pool.threads", "gauge", Collection::Always),
        ("pool.saturations_total", "counter", Collection::Always),
        ("node.peers", "gauge", Collection::Always),
        ("node.routes", "gauge", Collection::Always),
        ("node.gossip_in_total", "counter", Collection::HotTier),
        ("node.gossip_out_total", "counter", Collection::HotTier),
        ("node.pending_asks", "gauge", Collection::Always),
        ("swim.alive", "gauge", Collection::Always),
        ("swim.suspect", "gauge", Collection::Always),
        ("swim.dead", "gauge", Collection::Always),
        ("swim.quarantined", "gauge", Collection::Always),
        ("registry.names", "gauge", Collection::Always),
    ]
}

/// Rendered Prometheus series names of the per-handler attributed-turn series
/// the scrape emits from [`push_attributed_turn_series`]. These are already in
/// rendered form (`_`, never `.`); they are the base names of the labelled
/// `{dispatch,msg_type,handler}` series. A user metric whose rendered name
/// equals one of these would emit a duplicate `# TYPE` block and shadow the
/// runtime's per-handler telemetry, so the registry rejects it.
const ATTRIBUTED_TURN_SERIES_NAMES: [&str; 2] = [
    "actors_attributed_turns_by_handler_total",
    "actors_attributed_turn_duration_ns_by_handler_total",
];

/// Canonical (dotted) names of the attributed-turn series, for `series_text`.
const ATTRIBUTED_TURN_SERIES_CANONICAL: [&str; 2] = [
    "actors.attributed_turns_by_handler_total",
    "actors.attributed_turn_duration_ns_by_handler_total",
];

/// Rendered Prometheus series name of the per-child supervisor restart series
/// the scrape emits from [`push_restarts_by_child_series`]. Already in
/// rendered form (`_`, never `.`); the base name of the labelled
/// `{supervisor,child}` series. A user metric whose rendered name equals this
/// would emit a duplicate `# TYPE` block and shadow the runtime's per-child
/// restart telemetry, so the registry rejects it.
const SUPERVISOR_RESTART_SERIES_NAMES: [&str; 1] = ["supervisor_restarts_by_child_total"];

/// Canonical (dotted) name of the supervisor restart series, for `series_text`.
const SUPERVISOR_RESTART_SERIES_CANONICAL: [&str; 1] = ["supervisor.restarts_by_child_total"];

const MAILBOX_LOSS_SERIES: [&str; 6] = [
    "mailbox.dropped_new_total",
    "mailbox.dropped_old_total",
    "mailbox.coalesced_total",
    "mailbox.dropped_on_stop_total",
    "timer.refused_total",
    "timer.rejected_total",
];

/// Canonical name of the terminal-loss series labelled by actor type, which
/// outlives the incarnations it counts.
const MAILBOX_TERMINAL_LOSS_BY_TYPE_SERIES: &str = "mailbox.dropped_on_stop_by_type_total";

/// Rendered Prometheus series names of the user-metric registry self-metrics
/// the scrape emits from [`push_user_metric_self_series`]. Already in rendered
/// form. A user metric that shadowed one of these would mask the very
/// fail-closed drop/reject counters that tell an operator data was dropped, so
/// the registry rejects it.
const SELF_METRIC_NAMES: [&str; 4] = [
    "hew_metrics_names_dropped_total",
    "hew_metrics_series_dropped_total",
    "hew_metrics_invalid_ops_total",
    "hew_metrics_collision_rejected_total",
];

/// Render a metric name into its Prometheus series name. Prometheus names
/// cannot contain `.`, so the scrape maps every `.` to `_`. This is the single
/// source of truth for that mapping: both the scrape render and the registry's
/// collision check must agree on it, or a user metric whose rendered name
/// equals a built-in's (`heap.live_bytes` vs `heap_live_bytes`) could slip
/// past a canonical-name check and corrupt the built-in's scrape output.
#[must_use]
pub fn render_prometheus_name(name: &str) -> String {
    name.replace('.', "_")
}

/// Every rendered Prometheus series name the scrape owns. This is the single
/// authoritative set the registry's collision check consults so that *no*
/// scrape-owned name can be shadowed by a user metric — the `observe_series()`
/// built-ins (rendered), the per-handler attributed-turn series, the per-child
/// supervisor restart series, and the user-metric registry self-metrics.
///
/// Returning rendered names keeps the collision check on the rendered form (see
/// [`rendered_name_collides_with_builtin`]): the scrape render is non-injective,
/// so a distinct dotted canonical name can still collapse onto a reserved
/// rendered series.
fn reserved_rendered_names() -> impl Iterator<Item = String> {
    observe_series()
        .iter()
        .map(|(builtin, _, _)| render_prometheus_name(builtin))
        .chain(
            ATTRIBUTED_TURN_SERIES_NAMES
                .iter()
                .map(|s| (*s).to_string()),
        )
        .chain(
            SUPERVISOR_RESTART_SERIES_NAMES
                .iter()
                .map(|s| (*s).to_string()),
        )
        .chain(
            MAILBOX_LOSS_SERIES
                .iter()
                .chain([&MAILBOX_TERMINAL_LOSS_BY_TYPE_SERIES])
                .map(|name| render_prometheus_name(name)),
        )
        .chain(SELF_METRIC_NAMES.iter().map(|s| (*s).to_string()))
}

/// True when `name`'s *rendered* Prometheus series name collides with any
/// scrape-owned reserved rendered name.
///
/// The user-metric registry (`crate::metrics`) rejects any registration whose
/// rendered name collides with a reserved name so a user metric cannot shadow
/// runtime telemetry in the shared scrape output. The reserved set covers every
/// series the scrape emits itself — the `observe_series()` built-ins, the
/// per-handler attributed-turn series, and the registry self-metrics. The check
/// is on the rendered form (`.` → `_`) rather than the canonical name because
/// the scrape render is non-injective: `heap_live_bytes` and `heap.live_bytes`
/// are distinct canonical names but render to the same series, and the second
/// is the built-in.
#[must_use]
pub fn rendered_name_collides_with_builtin(name: &str) -> bool {
    let rendered = render_prometheus_name(name);
    reserved_rendered_names().any(|reserved| reserved == rendered)
}

fn prometheus_label_value(value: &str) -> String {
    let mut escaped = String::with_capacity(value.len());
    for ch in value.chars() {
        match ch {
            '\\' => escaped.push_str("\\\\"),
            '"' => escaped.push_str("\\\""),
            '\n' => escaped.push_str("\\n"),
            _ => escaped.push(ch),
        }
    }
    escaped
}

fn push_attributed_turn_series(out: &mut String, mut turns: Vec<AttributedTurnEntry>) {
    turns.sort_by_key(|((dispatch_ptr, msg_type), _)| (*dispatch_ptr, *msg_type));
    if turns.is_empty() {
        return;
    }

    out.push_str("# TYPE ");
    out.push_str(ATTRIBUTED_TURN_SERIES_NAMES[0]);
    out.push_str(" counter\n");
    for ((dispatch_ptr, msg_type), turn) in &turns {
        let handler =
            crate::actor_names::handler_name(*dispatch_ptr, *msg_type).unwrap_or_default();
        out.push_str(ATTRIBUTED_TURN_SERIES_NAMES[0]);
        out.push_str("{dispatch=\"0x");
        write!(out, "{dispatch_ptr:x}").expect("write to String cannot fail");
        out.push_str("\",msg_type=\"");
        out.push_str(&msg_type.to_string());
        out.push_str("\",handler=\"");
        out.push_str(&prometheus_label_value(&handler));
        out.push_str("\"} ");
        out.push_str(&turn.turns_total.to_string());
        out.push('\n');
    }

    out.push_str("# TYPE ");
    out.push_str(ATTRIBUTED_TURN_SERIES_NAMES[1]);
    out.push_str(" counter\n");
    for ((dispatch_ptr, msg_type), turn) in &turns {
        let handler =
            crate::actor_names::handler_name(*dispatch_ptr, *msg_type).unwrap_or_default();
        out.push_str(ATTRIBUTED_TURN_SERIES_NAMES[1]);
        out.push_str("{dispatch=\"0x");
        write!(out, "{dispatch_ptr:x}").expect("write to String cannot fail");
        out.push_str("\",msg_type=\"");
        out.push_str(&msg_type.to_string());
        out.push_str("\",handler=\"");
        out.push_str(&prometheus_label_value(&handler));
        out.push_str("\"} ");
        out.push_str(&turn.duration_ns_total.to_string());
        out.push('\n');
    }
}

/// The crash counter, labelled by kind and actor type. Every kind in the
/// generated list appears, at zero when no actor crashed with it, so a query
/// for one kind does not depend on it having happened.
fn push_crash_series(out: &mut String) {
    use crate::failure_kinds::{CRASH_LABEL_KEYS, CRASH_SERIES, TRAP_KIND_LABEL_VALUES};
    let mut counts = CRASHES_BY_KIND.access(|counts| counts.clone());
    counts.sort();
    out.push_str("# TYPE ");
    out.push_str(CRASH_SERIES);
    out.push_str(" counter\n");
    let mut line = |kind: &str, actor_type: &str, value: u64| {
        let _ = writeln!(
            out,
            "{CRASH_SERIES}{{{}=\"{}\",{}=\"{}\"}} {value}",
            CRASH_LABEL_KEYS[0],
            prometheus_label_value(kind),
            CRASH_LABEL_KEYS[1],
            prometheus_label_value(actor_type),
        );
    };
    for kind in TRAP_KIND_LABEL_VALUES {
        if !counts.iter().any(|((counted, _), _)| counted == kind) {
            line(kind, "", 0);
        }
    }
    for ((kind, actor_type), count) in &counts {
        line(kind, actor_type, *count);
    }
}

fn push_restarts_by_child_series(out: &mut String) {
    let rows = crate::platform::host_io::supervisor_restarts_by_child_snapshot();
    if rows.is_empty() {
        return;
    }

    out.push_str("# TYPE ");
    out.push_str(SUPERVISOR_RESTART_SERIES_NAMES[0]);
    out.push_str(" counter\n");
    for (supervisor, child, restarts) in &rows {
        out.push_str(SUPERVISOR_RESTART_SERIES_NAMES[0]);
        out.push_str("{supervisor=\"");
        out.push_str(&prometheus_label_value(supervisor));
        out.push_str("\",child=\"");
        out.push_str(&prometheus_label_value(child));
        out.push_str("\"} ");
        out.push_str(&restarts.to_string());
        out.push('\n');
    }
}

/// Append the developer-defined metrics (`std::metrics`) to the scrape, in
/// Prometheus text form, alongside the runtime built-ins. Metric names already
/// have dots mapped to underscores by the registry snapshot; label values are
/// escaped through [`prometheus_label_value`] so a value carrying `"`, `\`, or
/// a newline cannot break the line format.
fn push_user_metric_series(out: &mut String) {
    for metric in crate::metrics::render_snapshot() {
        out.push_str("# TYPE ");
        out.push_str(&metric.prometheus_name);
        out.push(' ');
        out.push_str(metric.type_token);
        out.push('\n');
        if let Some(sum) = metric.histogram_sum {
            // A histogram must expose `_count` and `_sum` under the base name;
            // a bare sample under `# TYPE name histogram` is invalid exposition
            // and drops the sum. The Phase A scalar histogram carries no `le`
            // buckets, so emit the count and sum lines only. (Bucketed `_bucket`
            // lines arrive with the bucketed/labelled follow-on.)
            let count = metric.series.first().map_or(0, |(_, v)| *v);
            out.push_str(&metric.prometheus_name);
            out.push_str("_count ");
            out.push_str(&count.to_string());
            out.push('\n');
            out.push_str(&metric.prometheus_name);
            out.push_str("_sum ");
            out.push_str(&sum.to_string());
            out.push('\n');
            continue;
        }
        for (label_values, value) in &metric.series {
            out.push_str(&metric.prometheus_name);
            if !metric.label_keys.is_empty() {
                out.push('{');
                for (i, (key, val)) in metric
                    .label_keys
                    .iter()
                    .zip(label_values.iter())
                    .enumerate()
                {
                    if i > 0 {
                        out.push(',');
                    }
                    out.push_str(key);
                    out.push_str("=\"");
                    out.push_str(&prometheus_label_value(val));
                    out.push('"');
                }
                out.push('}');
            }
            out.push(' ');
            out.push_str(&value.to_string());
            out.push('\n');
        }
    }
    push_user_metric_self_series(out);
}

/// Append the registry self-metrics — the fail-closed drop/reject counters — so
/// a user discovers dropped data by reading the same scrape.
fn push_user_metric_self_series(out: &mut String) {
    let self_metrics = crate::metrics::self_metrics();
    // Values are paired with `SELF_METRIC_NAMES` positionally, so the rendered
    // names stay the single source the reserved-name set also consults.
    let values = [
        self_metrics.names_dropped,
        self_metrics.series_dropped,
        self_metrics.invalid_ops,
        self_metrics.collision_rejected,
    ];
    for (name, value) in SELF_METRIC_NAMES.iter().zip(values) {
        out.push_str("# TYPE ");
        out.push_str(name);
        out.push_str(" counter\n");
        out.push_str(name);
        out.push(' ');
        out.push_str(&value.to_string());
        out.push('\n');
    }
}

fn push_mailbox_loss_series(out: &mut String) {
    let losses = actors::mailbox_losses();
    for (index, name) in MAILBOX_LOSS_SERIES.iter().enumerate() {
        let name = render_prometheus_name(name);
        let _ = writeln!(out, "# TYPE {name} counter");
        for &(actor_id, values) in &losses {
            let serial = crate::pid::hew_pid_serial(actor_id);
            let _ = writeln!(out, "{name}{{actor=\"{serial}\"}} {}", values[index]);
        }
    }
    let name = render_prometheus_name(MAILBOX_TERMINAL_LOSS_BY_TYPE_SERIES);
    let mut counts = crate::mailbox::terminal_losses_by_type();
    counts.sort_unstable();
    let _ = writeln!(out, "# TYPE {name} counter");
    for (dispatch, retired) in counts {
        let actor_type = crate::actor_names::type_name(dispatch);
        let _ = writeln!(
            out,
            "{name}{{dispatch=\"0x{dispatch:x}\",actor_type=\"{}\"}} {retired}",
            prometheus_label_value(&actor_type),
        );
    }
}

#[must_use]
pub fn scrape_text() -> String {
    let (snapshot, attributed_turns) = ScrapeSnapshot::collect_for_scrape();
    let hot_enabled = snapshot.hot_enabled;
    let mut out = String::new();
    for (name, kind, collection) in observe_series() {
        if !collection.collected_when(hot_enabled) {
            continue;
        }
        if let Some(value) = read_u64_collected(name, Some(&snapshot)) {
            let prometheus_name = render_prometheus_name(name);
            if prometheus_name == crate::failure_kinds::CRASH_SERIES {
                push_crash_series(&mut out);
                continue;
            }
            out.push_str("# TYPE ");
            out.push_str(&prometheus_name);
            out.push(' ');
            out.push_str(kind);
            out.push('\n');
            out.push_str(&prometheus_name);
            out.push(' ');
            out.push_str(&value.to_string());
            out.push('\n');
        }
    }
    if let Some(turns) = attributed_turns {
        push_attributed_turn_series(&mut out, turns);
    }
    push_restarts_by_child_series(&mut out);
    if hot_enabled {
        push_mailbox_loss_series(&mut out);
    }
    push_user_metric_series(&mut out);
    out
}

#[must_use]
pub fn series_text() -> String {
    let mut out = String::new();
    for (name, _, _) in observe_series() {
        out.push_str(name);
        out.push('\n');
    }
    for name in ATTRIBUTED_TURN_SERIES_CANONICAL {
        out.push_str(name);
        out.push('\n');
    }
    for name in SUPERVISOR_RESTART_SERIES_CANONICAL {
        out.push_str(name);
        out.push('\n');
    }
    for name in MAILBOX_LOSS_SERIES
        .iter()
        .chain([&MAILBOX_TERMINAL_LOSS_BY_TYPE_SERIES])
    {
        out.push_str(name);
        out.push('\n');
    }
    // Developer-defined metrics (`std::metrics`), by canonical name, plus the
    // registry self-metrics — the same names the scrape renders.
    for metric in crate::metrics::render_snapshot() {
        out.push_str(&metric.canonical_name);
        out.push('\n');
    }
    for name in SELF_METRIC_NAMES {
        out.push_str(name);
        out.push('\n');
    }
    out
}

fn u64_to_i64_saturating(value: u64) -> i64 {
    i64::try_from(value).unwrap_or(i64::MAX)
}

/// Read one metric by canonical name. Returns -1 when the metric is unknown or
/// not collected.
///
/// # Safety
///
/// `name` must be null (canonical empty) or a live managed string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_observe_read_u64(name: *const HewString) -> i64 {
    // SAFETY: the caller keeps the managed owner alive for this borrow.
    let name = unsafe { string_as_str(name) };
    read_u64(name).map_or(-1, u64_to_i64_saturating)
}

/// Return the current scrape text as an owned managed string.
///
/// # Ownership
///
/// The caller receives one owner and releases it with `hew_string_drop`.
#[no_mangle]
pub extern "C" fn hew_observe_scrape() -> *mut HewString {
    string_from_str(&scrape_text())
}

/// Return the canonical metric series names as newline-delimited text.
///
/// # Ownership
///
/// The returned handle follows the same ownership rules as
/// [`hew_observe_scrape`].
#[no_mangle]
pub extern "C" fn hew_observe_series() -> *mut HewString {
    string_from_str(&series_text())
}

#[cfg(not(target_arch = "wasm32"))]
mod native {
    use super::{
        dispatch_barrier_lock, shards_in_use, Ordering, ACTORS_CRASHES_TOTAL,
        ACTORS_RESTARTS_TOTAL, CLOSED_SEQ_MASK, COROUTINES_FRAME_BYTES_LIVE, COROUTINES_LIVE,
        COROUTINES_RESUMES_TOTAL, COROUTINES_SUSPENDED, COROUTINES_SUSPENDS_TOTAL, CRASHES_BY_KIND,
        DISPATCH_BARRIER, DISPATCH_BARRIER_WAITERS, DISPATCH_SHARDS, HEAP_COUNTERS,
        IO_HANDLES_LIVE, OBSERVE_BARRIER_OK, POOL_SATURATIONS_TOTAL, POOL_THREADS,
        REACTOR_READY_EVENTS_TOTAL, REACTOR_REGISTRATIONS_LIVE, SCHEDULER_PARKS_TOTAL,
        SCHEDULER_UNPARKS_TOTAL, SHARDS_IN_USE, SHARD_COUNT, SUPERVISOR_GIVEUPS_TOTAL,
        THREADS_BLOCKING_COUNT, WORKER_SHARD,
    };
    #[cfg(feature = "profiler")]
    use super::{observe_series, read_u64_collected, PoisonSafe, ScrapeSnapshot};
    use std::time::{Duration, Instant};

    use crate::util::CondvarExt;

    const OBSERVE_BARRIER_ERR_TIMEOUT: i64 = -2;
    const OBSERVE_BARRIER_TIMEOUT: Duration = Duration::from_secs(30);

    struct DispatchBarrierWaiter;

    impl Drop for DispatchBarrierWaiter {
        fn drop(&mut self) {
            DISPATCH_BARRIER_WAITERS.fetch_sub(1, Ordering::AcqRel);
        }
    }

    #[cfg(feature = "profiler")]
    mod profiler_support {
        use super::{observe_series, read_u64_collected, PoisonSafe, ScrapeSnapshot};
        use std::collections::BTreeMap;

        static RC_LIVE_BY_LABEL: PoisonSafe<BTreeMap<usize, u64>> =
            PoisonSafe::new(BTreeMap::new());

        pub(crate) fn record_rc_allocation(label: *const std::ffi::c_char) {
            RC_LIVE_BY_LABEL.access(|counts| *counts.entry(label as usize).or_default() += 1);
        }

        pub(crate) fn record_rc_free(label: *const std::ffi::c_char) {
            RC_LIVE_BY_LABEL.access(|counts| {
                let count = counts
                    .get_mut(&(label as usize))
                    .expect("allocated Rc label is registered");
                *count -= 1;
                if *count == 0 {
                    counts.remove(&(label as usize));
                }
            });
        }

        /// Live Rc blocks by payload type name, merging labels that render alike.
        pub(crate) fn rc_live_by_type() -> Vec<hew_observe_protocol::RcSurvivorType> {
            let mut by_name = BTreeMap::<String, u64>::new();
            RC_LIVE_BY_LABEL.access(|counts| {
                for (&label, &count) in counts.iter() {
                    // SAFETY: a non-zero row's headers retain this NUL-terminated label,
                    // and the lock orders this read before the final free's removal.
                    let name =
                        unsafe { std::ffi::CStr::from_ptr(label as *const std::ffi::c_char) };
                    *by_name
                        .entry(name.to_string_lossy().into_owned())
                        .or_default() += count;
                }
            });
            by_name
                .into_iter()
                .map(|(type_name, count)| hew_observe_protocol::RcSurvivorType { type_name, count })
                .collect()
        }

        pub(crate) fn runtime_series_snapshot() -> Vec<hew_observe_protocol::RuntimeSeries> {
            let snapshot = ScrapeSnapshot::collect_for_scalars();
            let hot_enabled = snapshot.hot_enabled;
            observe_series()
                .iter()
                .filter(|(_, _, collection)| collection.collected_when(hot_enabled))
                .filter_map(|(name, kind, _)| {
                    read_u64_collected(name, Some(&snapshot)).map(|value| {
                        hew_observe_protocol::RuntimeSeries {
                            name: (*name).to_owned(),
                            kind: (*kind).to_owned(),
                            value,
                        }
                    })
                })
                .collect()
        }
    }

    #[cfg(feature = "profiler")]
    pub(crate) use profiler_support::{
        rc_live_by_type, record_rc_allocation, record_rc_free, runtime_series_snapshot,
    };

    /// Pin the calling thread to its own counter shard.
    pub(crate) fn set_current_worker_shard(worker_id: usize) {
        let shard = worker_id.saturating_add(1).min(SHARD_COUNT - 1);
        // AcqRel prevents subsequent counter writes on `shard` from hoisting
        // before the high-water mark update and pairs with `shards_in_use`'s Acquire load.
        DISPATCH_SHARDS[shard].poll.store(
            crate::turn_poll::ThreadPoll::current().into_raw(),
            Ordering::Release,
        );
        SHARDS_IN_USE.fetch_max(shard + 1, Ordering::AcqRel);
        WORKER_SHARD.with(|slot| slot.set(shard));
    }

    pub(crate) fn record_scheduler_park() {
        SCHEDULER_PARKS_TOTAL.fetch_add(1, Ordering::Relaxed);
    }

    pub(crate) fn record_scheduler_unpark() {
        SCHEDULER_UNPARKS_TOTAL.fetch_add(1, Ordering::Relaxed);
    }

    pub(crate) fn record_reactor_registration() {
        REACTOR_REGISTRATIONS_LIVE.fetch_add(1, Ordering::Relaxed);
    }

    pub(crate) fn record_reactor_unregistration(count: u64) {
        let _ = REACTOR_REGISTRATIONS_LIVE.fetch_update(
            Ordering::Relaxed,
            Ordering::Relaxed,
            |value| Some(value.saturating_sub(count)),
        );
    }

    pub(crate) fn record_reactor_ready_event() {
        REACTOR_READY_EVENTS_TOTAL.fetch_add(1, Ordering::Relaxed);
    }

    pub(crate) fn record_io_handle_opened() {
        IO_HANDLES_LIVE.fetch_add(1, Ordering::Relaxed);
    }

    pub(crate) fn record_io_handle_closed() {
        let _ = IO_HANDLES_LIVE.fetch_update(Ordering::Relaxed, Ordering::Relaxed, |value| {
            value.checked_sub(1)
        });
    }

    pub(crate) fn record_pool_threads(threads: usize) {
        POOL_THREADS.store(threads as u64, Ordering::Relaxed);
    }

    pub(crate) fn record_pool_saturation() {
        POOL_SATURATIONS_TOTAL.fetch_add(1, Ordering::Relaxed);
    }

    /// One worker shard's turn in progress.
    #[derive(Debug, Clone, Copy)]
    pub(crate) struct BusyWorker {
        /// Worker index plus one; zero for threads off the pool.
        pub worker_id: usize,
        pub actor_id: u64,
        pub dispatch: usize,
        pub msg_type: i32,
    }

    /// What every active worker shard is dispatching now.
    #[must_use]
    pub(crate) fn busy_workers() -> Vec<BusyWorker> {
        DISPATCH_SHARDS[..shards_in_use()]
            .iter()
            .enumerate()
            .filter_map(|(shard, record)| {
                let actor_id = record.actor.load(Ordering::Relaxed);
                (actor_id != 0).then(|| BusyWorker {
                    worker_id: shard,
                    actor_id,
                    dispatch: usize::try_from(record.dispatch.load(Ordering::Relaxed)).unwrap_or(0),
                    msg_type: record.msg_type.load(Ordering::Relaxed),
                })
            })
            .collect()
    }

    /// The actors whose turns run a deferred action on their worker now.
    ///
    /// # Safety
    /// No worker thread ends during the call.
    pub(crate) unsafe fn turns_in_deferred_actions() -> Vec<u64> {
        DISPATCH_SHARDS[..shards_in_use()]
            .iter()
            .filter_map(|record| {
                let actor = record.actor.load(Ordering::Acquire);
                let poll =
                    crate::turn_poll::ThreadPoll::from_raw(record.poll.load(Ordering::Acquire));
                // SAFETY: a shard with an actor has its worker, which the
                // caller keeps from ending.
                (actor != 0 && unsafe { poll.runs_deferred_action() }).then_some(actor)
            })
            .collect()
    }

    pub(crate) fn record_blocking_start() {
        THREADS_BLOCKING_COUNT.fetch_add(1, Ordering::Relaxed);
    }

    pub(crate) fn record_blocking_finish() {
        let _ =
            THREADS_BLOCKING_COUNT.fetch_update(Ordering::Relaxed, Ordering::Relaxed, |value| {
                value.checked_sub(1)
            });
    }

    /// The barrier's cut: the dispatches each active shard had begun when it started.
    pub(super) struct DispatchCut {
        counts: [u64; SHARD_COUNT],
        len: usize,
    }

    pub(super) fn dispatch_cut() -> DispatchCut {
        let len = shards_in_use();
        let mut counts = [0u64; SHARD_COUNT];
        for (slot, record) in counts[..len].iter_mut().zip(&DISPATCH_SHARDS[..len]) {
            *slot = record.begun.load(Ordering::Acquire);
        }
        DispatchCut { counts, len }
    }

    /// Whether every dispatch inside `cut` has closed. Each shard tracks a
    /// contiguous completion watermark (`closed_state & CLOSED_SEQ_MASK`), so
    /// a later dispatch closing ahead of an earlier parked or concurrent
    /// dispatch on the same shard cannot satisfy the cut early.
    pub(super) fn cut_closed(cut: &DispatchCut) -> bool {
        DISPATCH_SHARDS[..cut.len]
            .iter()
            .zip(&cut.counts[..cut.len])
            .all(|(record, &begun)| {
                begun == 0
                    || (record.closed_state.load(Ordering::SeqCst) & CLOSED_SEQ_MASK) >= begun
            })
    }

    /// Wait for the dispatches visible at the cut, subject to the timeout.
    pub(crate) fn native_observe_barrier() -> i64 {
        let cut = dispatch_cut();
        if cut_closed(&cut) {
            return OBSERVE_BARRIER_OK;
        }

        let deadline = Instant::now() + OBSERVE_BARRIER_TIMEOUT;
        let mut guard = dispatch_barrier_lock();
        DISPATCH_BARRIER_WAITERS.fetch_add(1, Ordering::SeqCst);
        let _waiter = DispatchBarrierWaiter;

        while !cut_closed(&cut) {
            let now = Instant::now();
            if now >= deadline {
                crate::set_last_error("observe.barrier: timed out after 30 seconds");
                return OBSERVE_BARRIER_ERR_TIMEOUT;
            }
            let remaining = deadline.saturating_duration_since(now);
            let (next_guard, _) = DISPATCH_BARRIER
                .cond
                .wait_timeout_or_recover(guard, remaining);
            guard = next_guard;
        }

        OBSERVE_BARRIER_OK
    }

    /// Reset metrics that are safe to clear while dispatchers are live.
    pub(crate) fn reset_live_safe_counters() {
        let n = shards_in_use();
        for counters in &HEAP_COUNTERS[..n] {
            counters.allocated.store(0, Ordering::Relaxed);
            counters.freed.store(0, Ordering::Relaxed);
            counters.allocations.store(0, Ordering::Relaxed);
            counters.frees.store(0, Ordering::Relaxed);
            counters.collection_retains.store(0, Ordering::Relaxed);
            counters.collection_detaches.store(0, Ordering::Relaxed);
            counters.string_copied_bytes.store(0, Ordering::Relaxed);
            counters.string_retains.store(0, Ordering::Relaxed);
            counters.dyn_copied_bytes.store(0, Ordering::Relaxed);
            counters.dyn_detaches.store(0, Ordering::Relaxed);
            counters.dyn_retains.store(0, Ordering::Relaxed);
            counters
                .collection_copied_elements
                .store(0, Ordering::Relaxed);
            counters.collection_copied_bytes.store(0, Ordering::Relaxed);
            counters
                .collection_traversed_slots
                .store(0, Ordering::Relaxed);
        }
        for record in &DISPATCH_SHARDS[..n] {
            record.turns.store(0, Ordering::Relaxed);
            record.turn_duration_ns.store(0, Ordering::Relaxed);
            record.attributed.access(|slot| {
                if let Some(map) = slot.as_mut() {
                    map.clear();
                }
            });
        }
        SCHEDULER_PARKS_TOTAL.store(0, Ordering::Relaxed);
        SCHEDULER_UNPARKS_TOTAL.store(0, Ordering::Relaxed);
        COROUTINES_RESUMES_TOTAL.store(0, Ordering::Relaxed);
        COROUTINES_SUSPENDS_TOTAL.store(0, Ordering::Relaxed);
        REACTOR_READY_EVENTS_TOTAL.store(0, Ordering::Relaxed);
        ACTORS_CRASHES_TOTAL.store(0, Ordering::Relaxed);
        SUPERVISOR_GIVEUPS_TOTAL.store(0, Ordering::Relaxed);
        CRASHES_BY_KIND.access(Vec::clear);
        ACTORS_RESTARTS_TOTAL.store(0, Ordering::Relaxed);
    }

    /// Reset observe/session counters after the runtime has quiesced.
    pub(crate) fn reset_all() {
        reset_live_safe_counters();
        COROUTINES_LIVE.store(0, Ordering::Relaxed);
        COROUTINES_SUSPENDED.store(0, Ordering::Relaxed);
        COROUTINES_FRAME_BYTES_LIVE.store(0, Ordering::Relaxed);
        REACTOR_REGISTRATIONS_LIVE.store(0, Ordering::Relaxed);
        THREADS_BLOCKING_COUNT.store(0, Ordering::Relaxed);

        crate::metrics::session_reset_metrics();
    }

    pub(crate) fn register_reset_hooks() {
        use std::sync::Once;
        static ONCE: Once = Once::new();
        ONCE.call_once(|| crate::session::register_reset_hook(reset_all));
    }
}

#[cfg(not(target_arch = "wasm32"))]
pub(crate) use native::{
    busy_workers, native_observe_barrier, record_blocking_finish, record_blocking_start,
    record_io_handle_closed, record_io_handle_opened, record_pool_saturation, record_pool_threads,
    record_reactor_ready_event, record_reactor_registration, record_reactor_unregistration,
    record_scheduler_park, record_scheduler_unpark, register_reset_hooks, reset_live_safe_counters,
    set_current_worker_shard, turns_in_deferred_actions,
};
#[cfg(all(test, not(target_arch = "wasm32")))]
use native::{cut_closed, dispatch_cut, reset_all};
#[cfg(all(feature = "profiler", not(target_arch = "wasm32")))]
pub(crate) use native::{
    rc_live_by_type, record_rc_allocation, record_rc_free, runtime_series_snapshot,
};

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_string::ManagedString;
    use hew_cabi::string::string_release;

    #[test]
    fn read_known_metric_and_unknown_sentinel() {
        let known = ManagedString::new("heap.live_bytes");
        let unknown = ManagedString::new("does.not.exist");
        // SAFETY: both fixtures own live managed names.
        unsafe {
            assert!(hew_observe_read_u64(known.as_ptr()) >= 0);
            assert_eq!(hew_observe_read_u64(unknown.as_ptr()), -1);
        }
    }

    #[test]
    fn a_hot_series_reads_none_and_leaves_the_scrape_while_uncollected() {
        let _guard = crate::runtime_test_guard();
        set_hot_tier_enabled(false);
        assert_eq!(read_u64("heap.allocated_total"), None);
        assert_eq!(read_u64("string.copied_bytes_total"), None);
        assert_eq!(read_u64("string.retains_total"), None);
        assert_eq!(read_u64("collection.retains_total"), None);
        assert_eq!(read_u64("collection.detaches_total"), None);
        assert_eq!(read_u64("collection.copied_elements_total"), None);
        assert_eq!(read_u64("collection.copied_bytes_total"), None);
        assert_eq!(read_u64("collection.traversed_slots_total"), None);
        assert_eq!(read_u64("actors.turns_total"), None);
        assert_eq!(read_u64("observe.hot_enabled"), Some(0));
        assert!(read_u64("heap.live_bytes").is_some());
        let hot_families = [
            "heap_allocated_total",
            "string_copied_bytes_total",
            "string_retains_total",
            "collection_retains_total",
            "collection_detaches_total",
            "collection_copied_elements_total",
            "collection_copied_bytes_total",
            "collection_traversed_slots_total",
            ATTRIBUTED_TURN_SERIES_NAMES[0],
            "mailbox_dropped_on_stop_by_type_total",
        ];
        let scrape = scrape_text();
        for family in hot_families {
            assert!(!scrape.contains(family), "{family} is not collected");
        }
        set_hot_tier_enabled(true);
        hew_observe_probe_turn(fake_dispatch as *const c_void, 7, 11);
        assert!(read_u64("heap.allocated_total").is_some());
        let scrape = scrape_text();
        for family in hot_families {
            assert!(scrape.contains(family), "{family} is collected");
        }
        set_hot_tier_enabled(false);
        reset_all();
    }

    #[test]
    fn string_copy_scrape_keeps_the_sample_taken_before_rendering() {
        let _guard = crate::runtime_test_guard();
        reset_all();
        set_hot_tier_enabled(true);
        set_current_worker_shard(0);
        record_string_copy(3);
        set_current_worker_shard(1);
        record_string_copy(5);
        let (snapshot, _) = ScrapeSnapshot::collect_for_scrape();
        record_string_copy(7);
        assert_eq!(
            read_u64_collected("string.copied_bytes_total", Some(&snapshot)),
            Some(8)
        );
        assert_eq!(read_u64("string.copied_bytes_total"), Some(15));
        assert!(scrape_text()
            .contains("# TYPE string_copied_bytes_total counter\nstring_copied_bytes_total 15\n"));
        set_current_worker_shard(0);
        reset_all();
        assert_eq!(read_u64("string.copied_bytes_total"), Some(0));
        set_hot_tier_enabled(false);
    }

    #[test]
    fn scrape_contains_canonical_series() {
        let scrape = scrape_text();
        assert!(scrape.contains("heap_live_bytes"));
        assert!(scrape.contains("scheduler_queue_depth"));
    }

    #[test]
    fn reserved_rendered_names_cover_every_scrape_owned_family() {
        let reserved: std::collections::HashSet<String> = reserved_rendered_names().collect();
        // A representative built-in (rendered) is reserved.
        assert!(
            reserved.contains("heap_live_bytes"),
            "observe_series built-ins must be reserved"
        );
        // Both per-handler attributed-turn series are reserved.
        for name in ATTRIBUTED_TURN_SERIES_NAMES {
            assert!(
                reserved.contains(name),
                "attributed-turn series `{name}` must be reserved"
            );
        }
        // All four registry self-metrics are reserved.
        for name in SELF_METRIC_NAMES {
            assert!(
                reserved.contains(name),
                "self-metric `{name}` must be reserved"
            );
        }
        // The collision check agrees: each reserved name is rejected, including
        // the dotted canonical form of a built-in that renders onto a reserved
        // series.
        assert!(rendered_name_collides_with_builtin("heap.live_bytes"));
        assert!(rendered_name_collides_with_builtin(
            "actors_attributed_turns_by_handler_total"
        ));
        assert!(rendered_name_collides_with_builtin(
            "hew_metrics_collision_rejected_total"
        ));
        assert!(rendered_name_collides_with_builtin(
            MAILBOX_TERMINAL_LOSS_BY_TYPE_SERIES
        ));
        // A genuinely user-owned name is not reserved.
        assert!(!rendered_name_collides_with_builtin("app.requests"));
    }

    #[test]
    fn scrape_renders_user_metrics_with_exact_values() {
        let _guard = crate::runtime_test_guard();
        reset_all();

        // A developer counter incremented five times, then a labelled gauge.
        let requests = crate::metrics::register_counter("app.requests");
        assert!(requests >= 0);
        for _ in 0..5 {
            crate::metrics::inc(requests);
        }

        let scrape = scrape_text();

        // The user counter renders with its exact value, dots → underscores,
        // and the correct # TYPE line — not `> 0`, the exact emitted bytes.
        assert!(
            scrape.contains("# TYPE app_requests counter"),
            "missing user-counter TYPE line:\n{scrape}"
        );
        assert!(
            scrape.contains("\napp_requests 5\n") || scrape.starts_with("app_requests 5\n"),
            "user counter must render the exact value `app_requests 5`:\n{scrape}"
        );

        // The registry self-metrics are present so a user can discover drops.
        assert!(scrape.contains("# TYPE hew_metrics_names_dropped_total counter"));

        // A built-in metric name is not corrupted by appending user metrics.
        assert!(scrape.contains("# TYPE heap_live_bytes gauge"));
        assert!(scrape.contains("scheduler_queue_depth"));

        // series() lists the canonical user-metric name alongside built-ins.
        let series = series_text();
        assert!(series.contains("\napp.requests\n") || series.contains("app.requests\n"));
        assert!(series.contains("heap.live_bytes"));
    }

    #[test]
    fn observe_read_u64_returns_exact_value_for_user_counter() {
        let _guard = crate::runtime_test_guard();
        reset_all();

        // A user-registered counter is unknown to observe's built-in match arms,
        // so `observe::read_u64` must fall through to `crate::metrics::read_u64`
        // and return the exact counter value directly — not via `scrape_text`,
        // not a sentinel, not None.
        let handle = crate::metrics::register_counter("app.observe_reads");
        assert!(handle >= 0);
        for _ in 0..7 {
            crate::metrics::inc(handle);
        }

        assert_eq!(
            read_u64("app.observe_reads"),
            Some(7),
            "observe::read_u64 must report the exact user-counter value via the fallthrough",
        );

        // An absent user name still propagates None through the same fallthrough.
        assert_eq!(read_u64("app.never.registered"), None);
    }

    #[test]
    fn scrape_escapes_user_label_values() {
        let _guard = crate::runtime_test_guard();
        reset_all();

        let base = crate::metrics::register_labelled(
            "app.routed",
            crate::metrics::MetricKind::Counter,
            &["path".to_string()],
        );
        assert!(base >= 0);
        // A label value carrying a quote must be escaped so the line stays
        // well-formed Prometheus text.
        let series = crate::metrics::resolve_series(base, &["a\"b".to_string()]);
        assert!(series >= 0);
        crate::metrics::inc(series);

        let scrape = scrape_text();
        assert!(
            scrape.contains("app_routed{path=\"a\\\"b\"} 1"),
            "label value must be quote-escaped and carry the exact value:\n{scrape}"
        );
    }

    #[test]
    fn scrape_renders_histogram_as_valid_count_and_sum() {
        let _guard = crate::runtime_test_guard();
        reset_all();

        // A scalar histogram with three observations: 5 + 42 + 500 = 547.
        let durations = crate::metrics::register_histogram("app.request_duration", &[]);
        assert!(durations >= 0);
        crate::metrics::histogram_record(durations, 5.0);
        crate::metrics::histogram_record(durations, 42.0);
        crate::metrics::histogram_record(durations, 500.0);

        let scrape = scrape_text();

        // Valid Prometheus histogram exposition: a `# TYPE ... histogram` line
        // followed by `_count` and `_sum` samples under the base name — not a
        // bare sample, which Prometheus rejects and which drops the sum.
        assert!(
            scrape.contains("# TYPE app_request_duration histogram"),
            "missing histogram TYPE line:\n{scrape}"
        );
        assert!(
            scrape.contains("\napp_request_duration_count 3\n"),
            "histogram must emit an exact _count sample:\n{scrape}"
        );
        assert!(
            scrape.contains("\napp_request_duration_sum 547\n"),
            "histogram must emit an exact _sum sample:\n{scrape}"
        );
        // The invalid bare sample (`name <value>` under TYPE histogram) must NOT
        // appear: every histogram line carries the `_count` / `_sum` suffix.
        assert!(
            !scrape.contains("\napp_request_duration 3\n"),
            "histogram must not emit a bare sample under TYPE histogram:\n{scrape}"
        );
    }

    unsafe extern "C-unwind" fn fake_dispatch(
        _ctx: *mut crate::execution_context::HewExecutionContext,
        _s: *mut c_void,
        _m: i32,
        _p: *mut c_void,
        _n: usize,
        _borrow_mode: i32,
    ) -> *mut c_void {
        std::ptr::null_mut()
    }

    #[test]
    fn scrape_includes_attributed_turns_by_handler() {
        let _guard = crate::runtime_test_guard();
        reset_all();
        set_hot_tier_enabled(true);
        let dispatch = fake_dispatch as *const c_void;
        hew_observe_probe_turn(dispatch, 7, 11);
        hew_observe_probe_turn(dispatch, 7, 13);

        let scrape = scrape_text();
        assert!(scrape.contains("actors_attributed_turns_by_handler_total"));
        assert!(scrape.contains("msg_type=\"7\""));
        assert!(scrape.contains(" 2\n"));
        assert!(scrape.contains("actors_attributed_turn_duration_ns_by_handler_total"));
        assert!(scrape.contains(" 24\n"));
        assert_eq!(read_u64("actors.attributed_turns_total"), Some(2));
        assert_eq!(
            read_u64("actors.attributed_turn_duration_ns_total"),
            Some(24)
        );

        set_hot_tier_enabled(false);
        reset_all();
    }

    #[test]
    fn observe_scrape_transfers_one_managed_owner() {
        let value = hew_observe_scrape();
        assert!(!value.is_null());
        // SAFETY: `value` is the live owner returned by the producer.
        unsafe {
            assert!(hew_cabi::string::string_as_str(value).contains("heap_live_bytes"));
            string_release(value);
        }
    }

    #[cfg(not(target_arch = "wasm32"))]
    mod native_tests {
        use super::*;
        use std::time::{Duration, Instant};

        #[test]
        fn live_metrics_reset_keeps_an_active_dispatch_ticket_closable() {
            let _runtime = crate::runtime_test_guard();
            reset_all();
            set_current_worker_shard(0);

            let ticket = observe_dispatch_begin(0, 0, 0);
            std::thread::spawn(|| crate::scheduler::hew_sched_metrics_reset())
                .join()
                .expect("live metrics reset thread must not panic");

            observe_dispatch_attributed(ticket);
            assert_eq!(hew_observe_barrier(), OBSERVE_BARRIER_OK);
        }

        #[test]
        fn observe_barrier_returns_immediately_when_already_attributed() {
            let _guard = crate::runtime_test_guard();
            reset_all();
            set_current_worker_shard(0);
            let ticket = observe_dispatch_begin(0, 0, 0);
            observe_dispatch_attributed(ticket);

            let started = Instant::now();
            assert_eq!(hew_observe_barrier(), OBSERVE_BARRIER_OK);
            assert!(
                started.elapsed() < Duration::from_millis(100),
                "already-attributed barrier should not wait for a future dispatch"
            );
        }

        /// Pin the test thread to a shard no worker or other test uses, so a
        /// concurrent dispatch elsewhere cannot move this test's counts.
        fn use_private_shard(index: usize) {
            set_current_worker_shard(crate::actor::HEW_MAX_WORKERS - 1 - index);
        }

        /// Each shard attributes its own turns; readers merge them, and a
        /// live-safe reset clears every shard.
        #[test]
        fn attributed_turns_merge_across_shards() {
            let _guard = crate::runtime_test_guard();
            reset_all();
            set_hot_tier_enabled(true);
            let dispatch = fake_dispatch as *const c_void;
            use_private_shard(0);
            hew_observe_probe_turn(dispatch, 9, 5);
            record_actor_turn(5);
            use_private_shard(1);
            hew_observe_probe_turn(dispatch, 9, 7);
            record_actor_turn(7);

            let merged: Vec<_> = attributed_turns_snapshot()
                .into_iter()
                .filter(|((key, msg_type), _)| *key == dispatch as usize && *msg_type == 9)
                .collect();
            assert_eq!(merged.len(), 1, "one row per handler, whatever the shard");
            assert_eq!(merged[0].1.turns_total, 2);
            assert_eq!(merged[0].1.duration_ns_total, 12);
            let private = |index: usize| &DISPATCH_SHARDS[crate::actor::HEW_MAX_WORKERS - index];
            for (index, duration) in [(0, 5), (1, 7)] {
                assert_eq!(private(index).turns.load(Ordering::Relaxed), 1);
                assert_eq!(
                    private(index).turn_duration_ns.load(Ordering::Relaxed),
                    duration
                );
            }

            crate::observe::reset_live_safe_counters();
            assert!(attributed_turns_snapshot()
                .iter()
                .all(|((key, _), _)| *key != dispatch as usize));
            assert_eq!(private(0).turns.load(Ordering::Relaxed), 0);
            assert_eq!(private(1).turns.load(Ordering::Relaxed), 0);
            set_hot_tier_enabled(false);
        }

        #[test]
        fn observe_barrier_holds_for_earlier_dispatch_when_later_dispatch_closes_first() {
            let _guard = crate::runtime_test_guard();
            use_private_shard(0);
            let earlier = observe_dispatch_begin(0, 0, 0);
            let cut = dispatch_cut();

            use_private_shard(1);
            let later = observe_dispatch_begin(0, 0, 0);
            observe_dispatch_attributed(later);
            assert!(
                !cut_closed(&cut),
                "a later close must not settle a cut that holds an earlier open dispatch"
            );

            observe_dispatch_attributed(earlier);
            assert!(
                cut_closed(&cut),
                "closing the earlier dispatch settles the cut"
            );
            assert_eq!(hew_observe_barrier(), OBSERVE_BARRIER_OK);
        }

        #[test]
        fn observe_barrier_wakes_when_its_cut_closes() {
            let _guard = crate::runtime_test_guard();
            use_private_shard(0);
            let open = observe_dispatch_begin(0, 0, 0);
            let (done_tx, done_rx) = std::sync::mpsc::channel();
            let waiter = std::thread::spawn(move || {
                done_tx.send(hew_observe_barrier()).unwrap();
            });
            wait_for_barrier_waiters(1);
            assert!(
                done_rx.try_recv().is_err(),
                "a barrier waits while its cut holds an open dispatch"
            );

            observe_dispatch_attributed(open);
            assert_eq!(
                done_rx.recv_timeout(Duration::from_secs(5)).unwrap(),
                OBSERVE_BARRIER_OK
            );
            waiter.join().unwrap();
        }

        #[test]
        fn observe_dispatch_close_uses_no_mutex_without_waiters() {
            let _guard = crate::runtime_test_guard();
            reset_all();
            DISPATCH_BARRIER_MUTEX_ACQUISITIONS.store(0, Ordering::Relaxed);
            set_current_worker_shard(0);

            for _ in 0..1024 {
                let ticket = observe_dispatch_begin(0, 0, 0);
                observe_dispatch_attributed(ticket);
            }

            assert_eq!(
                DISPATCH_BARRIER_MUTEX_ACQUISITIONS.load(Ordering::Relaxed),
                0,
                "dispatch begin/close should stay on the atomic fast path when no barrier is waiting"
            );
        }

        fn wait_for_barrier_waiters(expected: u64) {
            let deadline = Instant::now() + Duration::from_secs(5);
            while DISPATCH_BARRIER_WAITERS.load(Ordering::Acquire) != expected {
                assert!(
                    Instant::now() < deadline,
                    "barrier did not register its cut"
                );
                std::thread::yield_now();
            }
        }

        #[test]
        fn observe_barriers_keep_distinct_cuts_when_future_dispatch_remains_live() {
            let _guard = crate::runtime_test_guard();
            use_private_shard(0);
            let first = observe_dispatch_begin(0, 0, 0);
            let (first_tx, first_rx) = std::sync::mpsc::channel();
            let first_waiter = std::thread::spawn(move || {
                first_tx.send(hew_observe_barrier()).unwrap();
            });
            wait_for_barrier_waiters(1);

            use_private_shard(1);
            let second = observe_dispatch_begin(0, 0, 0);
            let (second_tx, second_rx) = std::sync::mpsc::channel();
            let second_waiter = std::thread::spawn(move || {
                second_tx.send(hew_observe_barrier()).unwrap();
            });
            wait_for_barrier_waiters(2);

            observe_dispatch_attributed(first);
            assert_eq!(
                first_rx.recv_timeout(Duration::from_secs(5)).unwrap(),
                OBSERVE_BARRIER_OK
            );
            assert!(
                second_rx.try_recv().is_err(),
                "a later cut still owns its live dispatch"
            );

            observe_dispatch_abandon(second);
            assert_eq!(
                second_rx.recv_timeout(Duration::from_secs(5)).unwrap(),
                OBSERVE_BARRIER_OK
            );
            first_waiter.join().unwrap();
            second_waiter.join().unwrap();
            assert_eq!(hew_observe_barrier(), OBSERVE_BARRIER_OK);
        }

        /// A session reset clears metrics, not the dispatch counts: a barrier
        /// after the reset still waits for a dispatch that opened before it.
        #[test]
        fn session_reset_keeps_an_open_dispatch_inside_the_next_cut() {
            let _guard = crate::runtime_test_guard();
            use_private_shard(0);
            let open = observe_dispatch_begin(0, 0, 0);
            reset_all();
            let cut = dispatch_cut();
            assert!(!cut_closed(&cut));
            observe_dispatch_abandon(open);
            assert!(cut_closed(&cut));
        }

        #[test]
        fn observe_barrier_rechecks_a_close_before_waiter_registration() {
            let _guard = crate::runtime_test_guard();
            reset_all();
            set_current_worker_shard(0);
            let ticket = observe_dispatch_begin(0, 0, 0);
            let guard = dispatch_barrier_lock();
            let (done_tx, done_rx) = std::sync::mpsc::channel();
            let waiter = std::thread::spawn(move || {
                done_tx.send(hew_observe_barrier()).unwrap();
            });
            observe_dispatch_attributed(ticket);
            drop(guard);
            assert_eq!(
                done_rx.recv_timeout(Duration::from_secs(5)).unwrap(),
                OBSERVE_BARRIER_OK
            );
            waiter.join().unwrap();
        }

        #[test]
        fn observe_barrier_fails_fast_from_worker_context() {
            let _guard = crate::runtime_test_guard();
            reset_all();
            let mut actor = std::mem::MaybeUninit::<crate::actor::HewActor>::uninit();
            let mut ctx = crate::execution_context::HewExecutionContext {
                actor: actor.as_mut_ptr(),
                ..crate::execution_context::HewExecutionContext::default()
            };
            let prev = crate::execution_context::set_current_context(&raw mut ctx);

            assert_eq!(hew_observe_in_actor_turn(), 1);

            let restored = crate::execution_context::set_current_context(prev);
            assert_eq!(restored, &raw mut ctx);
        }

        #[test]
        fn observe_barrier_waits_from_a_root_task_context() {
            let _guard = crate::runtime_test_guard();
            reset_all();
            let mut ctx = crate::execution_context::HewExecutionContext::default();
            let prev = crate::execution_context::set_current_context(&raw mut ctx);

            assert_eq!(hew_observe_barrier(), OBSERVE_BARRIER_OK);

            let restored = crate::execution_context::set_current_context(prev);
            assert_eq!(restored, &raw mut ctx);
        }

        #[cfg(feature = "profiler")]
        #[test]
        fn heap_counters_preserve_tier_and_reset_boundaries() {
            let _guard = crate::runtime_test_guard();
            reset_all();
            set_hot_tier_enabled(false);
            record_heap_alloc(128);
            set_hot_tier_enabled(true);
            set_current_worker_shard(0);
            record_heap_alloc(64);
            set_current_worker_shard(1);
            record_heap_alloc(32);
            record_heap_free(64);
            set_hot_tier_enabled(false);
            record_heap_free(32);

            let hot = hot_counters_snapshot();
            assert_eq!(hot.heap_allocated_total, 96);
            assert_eq!(hot.heap_freed_total, 64);
            assert_eq!(hot.heap_allocations_total, 2);
            assert_eq!(hot.heap_frees_total, 1);
            reset_live_safe_counters();
            let reset = hot_counters_snapshot();
            assert_eq!(reset.heap_allocated_total, 0);
            assert_eq!(reset.heap_freed_total, 0);
            assert_eq!(reset.heap_allocations_total, 0);
            assert_eq!(reset.heap_frees_total, 0);
            set_current_worker_shard(0);
        }
    }

    #[test]
    fn sharded_hot_counter_sum_on_read() {
        let _guard = crate::runtime_test_guard();
        reset_all();
        set_hot_tier_enabled(true);
        set_current_worker_shard(0);
        record_actor_turn(3);
        set_current_worker_shard(1);
        record_actor_turn(5);
        set_current_worker_shard(usize::MAX);
        record_actor_turn(11);

        let hot = hot_counters_snapshot();
        assert_eq!(hot.actor_turns_total, 3);
        assert_eq!(hot.actor_turn_duration_ns_total, 19);

        set_hot_tier_enabled(false);
        reset_all();
    }

    #[test]
    fn coroutine_frame_bytes_balance_across_alloc_free() {
        let _guard = crate::runtime_test_guard();
        reset_all();
        record_coroutine_frame_alloc(64);
        record_coroutine_frame_alloc(128);
        let live = coroutine_snapshot();
        assert_eq!(live.live, 2);
        assert_eq!(live.frame_bytes_live, 192);

        record_coroutine_frame_free(64);
        let after_one_free = coroutine_snapshot();
        assert_eq!(after_one_free.live, 1);
        assert_eq!(after_one_free.frame_bytes_live, 128);

        record_coroutine_frame_free(128);
        let balanced = coroutine_snapshot();
        assert_eq!(balanced.live, 0);
        assert_eq!(balanced.frame_bytes_live, 0);
    }

    #[test]
    fn parks_and_suspends_count_separate_invariants() {
        let _guard = crate::runtime_test_guard();
        reset_all();
        record_scheduler_park();
        record_scheduler_unpark();
        assert_eq!(scheduler_parks_total(), 1);
        assert_eq!(scheduler_unparks_total(), 1);
        assert_eq!(coroutine_snapshot().suspends_total, 0);

        record_coroutine_frame_alloc(96);
        record_coroutine_suspend();
        record_coroutine_resume();
        record_coroutine_frame_free(96);

        let snapshot = coroutine_snapshot();
        assert_eq!(scheduler_parks_total(), 1);
        assert_eq!(scheduler_unparks_total(), 1);
        assert_eq!(snapshot.suspends_total, 1);
        assert_eq!(snapshot.resumes_total, 1);
        assert_eq!(snapshot.suspended, 0);
        assert_eq!(snapshot.live, 0);
        assert_eq!(snapshot.frame_bytes_live, 0);
    }

    #[test]
    fn series_lists_static_and_attributed_metric_names() {
        let series = series_text();
        assert!(series.contains("heap.live_bytes\n"));
        assert!(series.contains("actors.attributed_turns_by_handler_total\n"));
        for name in [
            "collection.retains_total",
            "collection.detaches_total",
            "collection.copied_elements_total",
            "collection.copied_bytes_total",
            "collection.traversed_slots_total",
        ] {
            assert!(series.contains(&format!("{name}\n")), "missing {name}");
            assert!(
                rendered_name_collides_with_builtin(name),
                "{name} must be reserved"
            );
        }
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn sparse_high_shard_pin_stays_within_shards_in_use_upper_bound() {
        let _guard = crate::runtime_test_guard();
        reset_all();
        set_hot_tier_enabled(true);

        // Pin a higher worker shard before a lower one; `shards_in_use()` must
        // cover `max_used_shard + 1` across every reader.
        let high_worker = 12;
        set_current_worker_shard(high_worker);
        assert!(shards_in_use() >= high_worker + 2);
        record_heap_alloc(128);
        record_heap_free(32);
        record_actor_turn(19);
        let dispatch = fake_dispatch as *const c_void;
        hew_observe_probe_turn(dispatch, 41, 19);

        set_current_worker_shard(2);
        record_heap_alloc(64);
        record_actor_turn(11);
        hew_observe_probe_turn(dispatch, 41, 11);

        let hot = hot_counters_snapshot();
        assert_eq!(hot.heap_allocated_total, 192);
        assert_eq!(hot.heap_freed_total, 32);
        assert_eq!(hot.heap_allocations_total, 2);
        assert_eq!(hot.heap_frees_total, 1);
        assert_eq!(hot.actor_turns_total, 2);
        assert_eq!(hot.actor_turn_duration_ns_total, 30);
        assert_eq!(read_u64("heap.allocated_total"), Some(192));
        assert_eq!(read_u64("actors.turns_total"), Some(2));
        assert_eq!(read_u64("actors.turn_duration_ns_total"), Some(30));
        assert_eq!(read_u64("actors.attributed_turns_total"), Some(2));
        assert_eq!(
            read_u64("actors.attributed_turn_duration_ns_total"),
            Some(30)
        );

        let scrape = scrape_text();
        assert!(scrape.contains("actors_attributed_turns_total 2\n"));
        assert!(scrape.contains("actors_attributed_turn_duration_ns_total 30\n"));
        assert!(scrape.contains("msg_type=\"41\""));

        set_hot_tier_enabled(false);
        reset_all();
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn observe_barrier_waits_for_parked_dispatch_when_later_same_shard_dispatch_closes() {
        let _guard = crate::runtime_test_guard();
        reset_all();
        set_current_worker_shard(crate::actor::HEW_MAX_WORKERS - 4);

        // Dispatch A begins on this shard and parks; the barrier takes its cut.
        let parked_a = observe_dispatch_begin(1, 0, 1);
        let cut = dispatch_cut();
        let (done_tx, done_rx) = std::sync::mpsc::channel();
        let waiter = std::thread::spawn(move || {
            done_tx.send(hew_observe_barrier()).unwrap();
        });
        let deadline = std::time::Instant::now() + std::time::Duration::from_secs(5);
        while DISPATCH_BARRIER_WAITERS.load(Ordering::Acquire) != 1 {
            assert!(std::time::Instant::now() < deadline);
            std::thread::yield_now();
        }

        // Dispatches B and C begin and close on the SAME shard while A is still parked.
        let later_b = observe_dispatch_begin(2, 0, 2);
        observe_dispatch_attributed(later_b);
        let later_c = observe_dispatch_begin(3, 0, 3);
        observe_dispatch_attributed(later_c);

        assert!(
            !cut_closed(&cut),
            "closing later dispatches on the same shard must not satisfy a cut holding parked A"
        );
        assert!(
            done_rx.try_recv().is_err(),
            "barrier must stay blocked until parked dispatch A closes"
        );

        // Closing parked A drains buffered completions B and C and wakes the barrier.
        observe_dispatch_attributed(parked_a);
        assert!(cut_closed(&cut));
        assert_eq!(
            done_rx
                .recv_timeout(std::time::Duration::from_secs(5))
                .unwrap(),
            OBSERVE_BARRIER_OK
        );
        waiter.join().unwrap();

        // Subsequent in-order dispatches on the same shard settle cleanly.
        let next = observe_dispatch_begin(4, 0, 4);
        observe_dispatch_attributed(next);
        assert_eq!(hew_observe_barrier(), OBSERVE_BARRIER_OK);
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn parked_dispatch_coalesces_ten_thousand_consecutive_closes_into_one_range() {
        let _guard = crate::runtime_test_guard();
        reset_all();
        let worker = crate::actor::HEW_MAX_WORKERS - 5;
        set_current_worker_shard(worker);
        let shard = current_shard();
        let record = &DISPATCH_SHARDS[shard];

        let base_watermark = record.closed_state.load(Ordering::Acquire) & CLOSED_SEQ_MASK;
        let parked = observe_dispatch_begin(1, 0, 1);
        assert_eq!(parked.seq, base_watermark + 1);

        for i in 0..10_000_u64 {
            let later = observe_dispatch_begin(i + 2, 0, 2);
            observe_dispatch_attributed(later);
        }

        // All 10,000 later closes must coalesce into a single interval while
        // the watermark stays pinned before `parked`.
        assert_eq!(
            record.closed_state.load(Ordering::Acquire),
            base_watermark | CLOSED_PENDING_BIT
        );
        let range_count = record
            .pending_closes
            .access(|slot| slot.as_ref().map_or(0, BTreeMap::len));
        assert_eq!(
            range_count, 1,
            "10,000 consecutive out-of-order closes must coalesce into one interval"
        );

        // Closing the parked ticket drains the entire coalesced range in one step.
        observe_dispatch_attributed(parked);
        assert_eq!(
            record.closed_state.load(Ordering::Acquire),
            base_watermark + 10_001
        );
        let remaining = record
            .pending_closes
            .access(|slot| slot.as_ref().map_or(0, BTreeMap::len));
        assert_eq!(remaining, 0);
        assert_eq!(hew_observe_barrier(), OBSERVE_BARRIER_OK);
    }
}
