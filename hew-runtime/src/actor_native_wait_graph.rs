//! Proven dependencies of strict local actor turns.
//!
//! Direct nested invocations retain their actor turn identity. Independent task
//! invocations do not: executing a forked ask alone does not block its actor.
//! A readiness wake invalidates the outgoing dependency before scheduling the
//! actor, so a satisfied wait cannot participate in a later false cycle.

use crate::coro_state::HewCoroState;
use crate::lifetime::{live_actors, local_handles};
use crate::util::MutexExt;
use live_actors::ActorIncarnation;
use rustc_hash::{FxHashMap, FxHashSet};
use std::collections::VecDeque;
use std::ptr;
use std::sync::{Mutex, OnceLock};

/// The primitives the wait slot is built from; the Loom models compile the
/// same slot against Loom's.
mod sync {
    pub(super) use std::hint::spin_loop;
    pub(super) use std::sync::atomic::{fence, AtomicU64, AtomicU8, Ordering};
    pub(super) use std::sync::Mutex;
}

#[path = "actor_native_wait_graph_slot.rs"]
mod slot;
pub(crate) use slot::ActorWaitSlot;
use slot::PendingNode;

/// Serializes rare potential-cycle graph snapshots so two actors closing the
/// same knot simultaneously do not race diagnostic publication.
static CYCLE_CHECK_LOCK: Mutex<()> = Mutex::new(());

#[derive(Debug)]
pub struct HewActorWaitEdge {
    owner: ActorIncarnation,
    /// Inline first target avoids a heap `Vec` on single-target asks and waits.
    primary_target: Option<ActorIncarnation>,
    /// Additional targets for multi-arm `select` registrations.
    extra_targets: Box<[ActorIncarnation]>,
    external_progress: bool,
    operation: i32,
    reg_seq: u64,
    diagnostic: OnceLock<String>,
}

std::thread_local! {
    static WAIT_EDGE_POOL: crate::util::TlsBoxPool<HewActorWaitEdge> =
        const { crate::util::TlsBoxPool::new() };
}

impl HewActorWaitEdge {
    fn targets(&self) -> impl Iterator<Item = ActorIncarnation> + '_ {
        self.primary_target
            .into_iter()
            .chain(self.extra_targets.iter().copied())
    }

    fn can_block(&self) -> bool {
        !self.external_progress && self.primary_target.is_some()
    }
}

/// Run `f` against `owner`'s inline [`ActorWaitSlot`] using the current
/// thread's active dispatch context when it matches `owner` (zero registry
/// lookups), falling back to `live_actors::with_live_incarnation`.
#[inline]
fn with_actor_wait_slot<R>(
    owner: ActorIncarnation,
    f: impl FnOnce(&ActorWaitSlot) -> R,
) -> Option<R> {
    let current = crate::actor::current_actor_silent();
    if !current.is_null() {
        // SAFETY: `current_actor_silent()` returns a non-null pointer only
        // while the current stack frame's `HewExecutionContext` pins `current`.
        let current_incarnation = unsafe { ActorIncarnation::of(current) };
        if current_incarnation == owner {
            // SAFETY: `current` is pinned by the active execution context.
            return Some(f(unsafe { &*current }.active_wait_edge()));
        }
    }
    live_actors::with_live_incarnation(owner, |pin| f(pin.actor().active_wait_edge()))
}

/// A retired or untracked target never blocks: its asks and waits fail.
#[inline]
fn is_target_pending(target: ActorIncarnation) -> bool {
    live_actors::with_live_incarnation(target, |pin| pin.actor().active_wait_edge().is_pending())
        .unwrap_or(false)
}

fn snapshot_pending_actor(owner: ActorIncarnation) -> Option<PendingNode> {
    live_actors::with_live_incarnation(owner, |pin| {
        pin.actor().active_wait_edge().snapshot_if_pending()
    })
    .flatten()
}

fn still_pending(owner: ActorIncarnation, node: &PendingNode) -> bool {
    live_actors::with_live_incarnation(owner, |pin| {
        pin.actor().active_wait_edge().pending_since(node)
    })
    .unwrap_or(false)
}

impl HewActorWaitEdge {
    fn alloc_pooled(value: Self) -> *const Self {
        let mut slot = Some(value);
        WAIT_EDGE_POOL
            .try_with(|pool| pool.alloc(slot.take().expect("wait edge value present")))
            .unwrap_or_else(|_| {
                Box::into_raw(Box::new(slot.take().expect("wait edge value present")))
            })
            .cast_const()
    }

    /// Null when `owner` is no longer a live incarnation: a retired turn
    /// cannot take part in a wait cycle.
    fn register(owner: ActorIncarnation, target: ActorIncarnation, operation: i32) -> *const Self {
        let primary_target = Some(target);
        let Some(reg_seq) =
            with_actor_wait_slot(owner, |slot| slot.install(primary_target, &[], false))
        else {
            return ptr::null();
        };
        Self::alloc_pooled(Self {
            owner,
            primary_target,
            extra_targets: Box::default(),
            external_progress: false,
            operation,
            reg_seq,
            diagnostic: OnceLock::new(),
        })
    }

    fn register_alternatives(
        owner: ActorIncarnation,
        targets: Vec<ActorIncarnation>,
        external_progress: bool,
        operation: i32,
    ) -> *const Self {
        let mut iter = targets.into_iter();
        let primary_target = iter.next();
        let extra_targets: Box<[ActorIncarnation]> = iter.collect();
        let Some(reg_seq) = with_actor_wait_slot(owner, |slot| {
            slot.install(primary_target, &extra_targets, external_progress)
        }) else {
            return ptr::null();
        };
        Self::alloc_pooled(Self {
            owner,
            primary_target,
            extra_targets,
            external_progress,
            operation,
            reg_seq,
            diagnostic: OnceLock::new(),
        })
    }
}

/// Invalidate before readiness makes the actor runnable. The operation arms
/// its candidate again before the next poll, then confirms only a pending poll.
#[inline]
pub(crate) fn ready(owner: ActorIncarnation) {
    let _ = live_actors::with_live_incarnation(owner, |pin| {
        pin.actor().active_wait_edge().disarm();
    });
}

pub(crate) fn resolve_target(target: local_handles::HewLocalPidId) -> Option<ActorIncarnation> {
    local_handles::resolve_current_actor(target).and_then(|id| {
        live_actors::with_actor_send_by_id(id, |actor| {
            // SAFETY: this guard pins the exact destination during capture.
            unsafe { ActorIncarnation::of(actor) }
        })
    })
}

/// Select dependencies are alternatives. A timer or an independently driven
/// source is a possible escape, so that turn cannot prove a closed actor knot.
/// This registration replaces the owner's single strict dependency atomically.
pub(crate) fn select_alternatives(
    owner: ActorIncarnation,
    targets: Vec<ActorIncarnation>,
    external_progress: bool,
) -> *const HewActorWaitEdge {
    if owner.is_none() {
        return ptr::null();
    }
    HewActorWaitEdge::register_alternatives(owner, targets, external_progress, 3)
}

/// Create a candidate for an exact local actor dependency; null means the
/// invocation does not hold a proven actor turn or the destination has retired.
///
/// # Safety
/// `state` is the live invocation state for this operation.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_wait_edge_new(
    state: *const HewCoroState,
    target: local_handles::HewLocalPidId,
    operation: i32,
) -> *const HewActorWaitEdge {
    // SAFETY: the caller holds its invocation state throughout construction.
    let owner = unsafe { &*state }.execution().actor_turn;
    if owner.is_none() {
        return ptr::null();
    }
    let target = resolve_target(target);
    target.map_or(ptr::null(), |target| {
        HewActorWaitEdge::register(owner, target, operation)
    })
}

/// Register a dependency on the target incarnation already captured by a
/// local actor call during submission, avoiding a redundant handle and
/// live-actor registry lookup.
///
/// # Safety
/// `state` and `call` remain live through this registration.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_wait_edge_new_for_call(
    state: *const HewCoroState,
    call: *const crate::actor_call_native::HewActorCall,
    operation: i32,
) -> *const HewActorWaitEdge {
    // SAFETY: the caller retains both pointers for this call.
    let owner = unsafe { &*state }.execution().actor_turn;
    if owner.is_none() || call.is_null() {
        return ptr::null();
    }
    // SAFETY: the caller exclusively owns this live call operation.
    let Some(target) = unsafe { &*call }.target else {
        return ptr::null();
    };
    HewActorWaitEdge::register(owner, target, operation)
}

/// Register a dependency on the incarnation selected by a terminal observer.
/// A role's owner token is a supervisor, so resolving that token independently
/// cannot prove an actor wait cycle and can select a different child after a
/// restart.
///
/// # Safety
/// `state` and `wait` remain live through this registration.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_wait_edge_new_for_wait(
    state: *const HewCoroState,
    wait: *const crate::actor_native::HewNativeActorWait,
    operation: i32,
) -> *const HewActorWaitEdge {
    // SAFETY: the caller retains both pointers for this call.
    let owner = unsafe { &*state }.execution().actor_turn;
    // SAFETY: the same caller retains this wait until registration returns.
    let target = unsafe { &*wait }.target;
    if owner.is_none() || target.is_none() {
        return ptr::null();
    }
    HewActorWaitEdge::register(owner, target, operation)
}

/// Arm before checking the operation predicate, closing registration/wake races.
///
/// # Safety
/// The pointer is null or one live operation-owned edge.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_wait_edge_prepare(edge: *const HewActorWaitEdge) {
    // SAFETY: the caller retains this optional immutable edge.
    let Some(edge) = (unsafe { edge.as_ref() }) else {
        return;
    };
    let _ = with_actor_wait_slot(edge.owner, |slot| slot.prepare(edge.reg_seq));
}

/// Confirm a pending predicate and return 1 only when it closes a local cycle.
/// Wakes and confirmations synchronize through the slot's `SeqCst` state so
/// neither can resurrect a wake that happened between predicate inspection and
/// this confirmation, and two actors closing a cycle concurrently cannot both
/// miss each other's pending state.
///
/// # Safety
/// The pointer is null or a live edge prepared before the last pending poll.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_wait_edge_pending(edge: *const HewActorWaitEdge) -> i32 {
    // SAFETY: the operation holds its edge for this confirmation.
    let Some(edge) = (unsafe { edge.as_ref() }) else {
        return 0;
    };
    let marked = with_actor_wait_slot(edge.owner, |slot| slot.try_mark_pending(edge.reg_seq))
        .unwrap_or(false);
    if !marked {
        return 0;
    }

    // An independent or non-pending alternative rules out this edge before
    // the graph walk. Keep the edge pending so a later confirmation can close
    // a cycle through it.
    if !edge.can_block() || edge.targets().any(|target| !is_target_pending(target)) {
        return 0;
    }

    detect_cycle_slow(edge)
}

#[cold]
#[inline(never)]
fn detect_cycle_slow(edge: &HewActorWaitEdge) -> i32 {
    detect_cycle(edge, snapshot_pending_actor)
}

/// `read` snapshots one actor's pending registration. The walk reads each
/// actor once, so an actor can be woken and move on between two reads; a
/// knot is reported only after every member is shown to have stayed pending.
fn detect_cycle(
    edge: &HewActorWaitEdge,
    mut read: impl FnMut(ActorIncarnation) -> Option<PendingNode>,
) -> i32 {
    let _cycle_guard = CYCLE_CHECK_LOCK.lock_or_recover();

    // Walk only the subgraph reachable from `edge.owner` through `live_actors`
    // rather than scanning a global table. A turn is proven blocked only when
    // every alternative is another proven blocked turn.
    let mut active: FxHashMap<ActorIncarnation, PendingNode> = FxHashMap::default();
    let mut queue: VecDeque<ActorIncarnation> = VecDeque::new();
    let mut enqueued: FxHashSet<ActorIncarnation> = FxHashSet::default();

    queue.push_back(edge.owner);
    enqueued.insert(edge.owner);

    while let Some(curr) = queue.pop_front() {
        let Some(node) = read(curr) else {
            continue;
        };
        if !node.can_block {
            continue;
        }
        for target in node.targets() {
            if enqueued.insert(target) {
                queue.push_back(target);
            }
        }
        active.insert(curr, node);
    }
    if active
        .get(&edge.owner)
        .is_none_or(|owner| owner.seq != edge.reg_seq)
    {
        return 0;
    }

    let mut blocked: FxHashSet<ActorIncarnation> = active.keys().copied().collect();
    loop {
        let escaped: Vec<_> = blocked
            .iter()
            .filter(|owner| {
                active[owner]
                    .targets()
                    .any(|target| !blocked.contains(&target))
            })
            .copied()
            .collect();
        if escaped.is_empty() {
            break;
        }
        for owner in escaped {
            blocked.remove(&owner);
        }
    }
    if !blocked.contains(&edge.owner) {
        return 0;
    }
    // Every member was read before any is validated here, so members that
    // stayed pending from their read to this check were all pending at once:
    // a closed knot. A member that moved on refutes it; if it blocks again,
    // its own pending poll walks the graph again. The owner cannot re-arm
    // while it runs this check, so claiming its registration below proves it
    // stayed pending too.
    if blocked
        .iter()
        .any(|member| *member != edge.owner && !still_pending(*member, &active[member]))
    {
        return 0;
    }

    let mut path = Vec::new();
    let mut next = edge.owner;
    let mut visited = FxHashSet::default();
    while visited.insert(next) {
        path.push(next.actor_id());
        next = active[&next].primary_target.expect("blocked edge target");
    }
    path.push(next.actor_id());
    let operation = match edge.operation {
        0 => "ask",
        1 => "mailbox wait",
        2 => "actor termination wait",
        _ => "select",
    };
    let path = path
        .iter()
        .map(u64::to_string)
        .collect::<Vec<_>>()
        .join(" -> ");
    if !with_actor_wait_slot(edge.owner, |slot| slot.claim_pending(&active[&edge.owner]))
        .unwrap_or(false)
    {
        return 0;
    }
    let _ = edge
        .diagnostic
        .set(format!("local actor wait cycle at {operation}: {path}"));
    1
}

/// Materialize the diagnosed cycle as an ordinary owned logical fault.
///
/// # Safety
/// `edge` is live and its pending confirmation reported a cycle.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_wait_edge_fault(
    edge: *const HewActorWaitEdge,
) -> *mut crate::fault::HewFault {
    // SAFETY: the operation retains the diagnosed edge until this copy returns.
    let edge = unsafe { &*edge };
    Box::into_raw(Box::new(crate::fault::HewFault::with_message(
        crate::internal::types::HEW_TRAP_USER_PANIC,
        edge.diagnostic
            .get()
            .expect("confirmed actor cycle")
            .clone(),
    )))
}

/// Release the registration before the enclosing invocation can finish.
///
/// # Safety
/// The pointer is null or the unique edge pointer returned at construction.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_wait_edge_free(edge: *const HewActorWaitEdge) {
    if edge.is_null() {
        return;
    }
    let raw = edge.cast_mut();
    {
        // SAFETY: this call consumes the operation's unique edge ownership; borrow
        // metadata only before `free` drops the value in place.
        let edge_ref = unsafe { &*raw };
        let had_extra = !edge_ref.extra_targets.is_empty();
        let _ = with_actor_wait_slot(edge_ref.owner, |slot| {
            slot.clear_on_free(edge_ref.reg_seq, had_extra);
        });
    }
    if WAIT_EDGE_POOL
        .try_with(|pool| {
            // SAFETY: `raw` was allocated by `WAIT_EDGE_POOL` (or `Box::into_raw`)
            // and is no longer referenced anywhere else.
            unsafe { pool.free(raw) };
        })
        .is_err()
    {
        // SAFETY: fallback when thread-local storage is already tearing down.
        drop(unsafe { Box::from_raw(raw) });
    }
}

#[cfg(all(test, not(target_arch = "wasm32")))]
#[path = "actor_native_wait_graph_loom.rs"]
mod loom_models;

/// The slot's own protocol, without live actors, on every target.
#[cfg(test)]
mod slot_tests {
    use super::*;

    fn target(id: u64) -> ActorIncarnation {
        ActorIncarnation::from_id(id)
    }

    #[test]
    fn a_wake_or_a_re_pend_ends_the_pending_period_a_walk_read() {
        let slot = ActorWaitSlot::default();
        assert!(slot.snapshot_if_pending().is_none(), "never installed");
        let first = slot.install(Some(target(10)), &[], false);
        assert!(
            slot.snapshot_if_pending().is_none(),
            "installed, not pending"
        );
        assert!(!slot.try_mark_pending(first), "a disarmed slot cannot pend");
        slot.prepare(first);
        assert!(slot.try_mark_pending(first));
        let node = slot.snapshot_if_pending().expect("pending");
        assert_eq!(node.seq, first);
        assert_eq!(node.primary_target, Some(target(10)));
        assert!(node.can_block);
        assert!(slot.pending_since(&node));
        // A wake that loses its race re-pends the same registration.
        assert!(slot.disarm());
        assert!(!slot.disarm(), "an idle slot reports no interrupted wait");
        slot.prepare(first);
        assert!(slot.try_mark_pending(first));
        assert!(!slot.pending_since(&node), "the re-pend began a new period");
        assert!(!slot.claim_pending(&node), "a stale read claims nothing");
        let again = slot.snapshot_if_pending().expect("pending again");
        assert!(slot.claim_pending(&again));
        assert!(!slot.is_pending());
        slot.clear_on_free(first, false);
        assert!(slot.snapshot_if_pending().is_none());
    }

    #[test]
    fn a_newer_registration_replaces_an_older_one() {
        let slot = ActorWaitSlot::default();
        let older = slot.install(Some(target(10)), &[target(30)], true);
        let newer = slot.install(Some(target(20)), &[], false);
        assert!(newer > older);
        slot.prepare(older);
        assert!(
            !slot.try_mark_pending(older),
            "the older registration is gone"
        );
        slot.prepare(newer);
        assert!(slot.try_mark_pending(newer));
        slot.clear_on_free(older, true);
        let node = slot.snapshot_if_pending().expect("the newer wait survives");
        assert_eq!(node.targets().collect::<Vec<_>>(), [target(20)]);
        slot.clear_on_free(newer, false);
        let select = slot.install(Some(target(10)), &[target(30)], true);
        slot.prepare(select);
        assert!(slot.try_mark_pending(select));
        let node = slot.snapshot_if_pending().expect("pending select");
        assert!(!node.can_block, "external progress can escape");
        assert_eq!(node.targets().collect::<Vec<_>>(), [target(10), target(30)]);
        slot.clear_on_free(select, true);
    }
}

#[cfg(all(test, not(target_arch = "wasm32")))]
mod tests {
    use super::*;
    use crate::scheduler::NoWorkerSchedulerForTest;
    use crate::test_actor::TrackedTestActor;

    /// Live owners: the wait graph reads only tracked incarnations.
    struct Actors {
        tracked: Vec<TrackedTestActor>,
        _scheduler: NoWorkerSchedulerForTest,
        _runtime: crate::RuntimeTestGuard,
    }

    impl Actors {
        fn install(count: usize) -> Self {
            let runtime = crate::runtime_test_guard();
            let scheduler = NoWorkerSchedulerForTest::install();
            Self {
                tracked: (0..count)
                    .map(|_| TrackedTestActor::install_parked())
                    .collect(),
                _scheduler: scheduler,
                _runtime: runtime,
            }
        }

        fn incarnation(&self, index: usize) -> ActorIncarnation {
            self.tracked[index].incarnation()
        }
    }

    /// An incarnation of `actor`'s identity that is not live.
    fn retired(actor: ActorIncarnation) -> ActorIncarnation {
        ActorIncarnation::from_id(crate::lifetime::live_actors::successor_id_for_test(
            actor.actor_id(),
        ))
    }

    #[test]
    fn select_requires_every_alternative_to_close_the_actor_knot() {
        let actors = Actors::install(3);
        let (a, b, c) = (
            actors.incarnation(0),
            actors.incarnation(1),
            actors.incarnation(2),
        );
        for (external_progress, escaping_actor) in [(false, false), (true, false), (false, true)] {
            let outside = retired(a);
            let select = select_alternatives(a, vec![b, c], external_progress);
            let first = HewActorWaitEdge::register(b, a, 0);
            let second = HewActorWaitEdge::register(c, if escaping_actor { outside } else { a }, 0);
            // SAFETY: the fixture exclusively drives each live registration.
            unsafe {
                hew_actor_wait_edge_prepare(first);
                assert_eq!(hew_actor_wait_edge_pending(first), 0);
                hew_actor_wait_edge_prepare(second);
                assert_eq!(hew_actor_wait_edge_pending(second), 0);
                hew_actor_wait_edge_prepare(select);
                let cycle = hew_actor_wait_edge_pending(select);
                assert_eq!(cycle != 0, !external_progress && !escaping_actor);
                if cycle != 0 {
                    let fault = hew_actor_wait_edge_fault(select);
                    crate::fault::hew_fault_drop(fault);
                }
                hew_actor_wait_edge_free(select);
                hew_actor_wait_edge_free(first);
                hew_actor_wait_edge_free(second);
            }
        }
    }

    #[test]
    fn readiness_breaks_old_dependencies_before_actor_resumption() {
        let actors = Actors::install(2);
        let (a, b) = (actors.incarnation(0), actors.incarnation(1));
        let first = HewActorWaitEdge::register(a, b, 0);
        let second = HewActorWaitEdge::register(b, a, 2);
        // SAFETY: each pointer is an exclusively driven, live registration.
        unsafe {
            hew_actor_wait_edge_prepare(first);
            assert_eq!(hew_actor_wait_edge_pending(first), 0);
            ready(a);
            hew_actor_wait_edge_prepare(second);
            assert_eq!(hew_actor_wait_edge_pending(second), 0);
            hew_actor_wait_edge_prepare(first);
            assert_eq!(hew_actor_wait_edge_pending(first), 1);
            let fault = hew_actor_wait_edge_fault(first);
            crate::fault::hew_fault_drop(fault);
            hew_actor_wait_edge_free(first);
            hew_actor_wait_edge_free(second);
            let first = HewActorWaitEdge::register(a, b, 1);
            let second = HewActorWaitEdge::register(b, retired(a), 1);
            hew_actor_wait_edge_prepare(first);
            assert_eq!(hew_actor_wait_edge_pending(first), 0);
            hew_actor_wait_edge_prepare(second);
            assert_eq!(hew_actor_wait_edge_pending(second), 0);
            hew_actor_wait_edge_free(first);
            hew_actor_wait_edge_free(second);
        }
    }

    /// Arm and confirm a registration as its owner's pending poll does,
    /// without the cycle walk.
    unsafe fn mark_pending(edge: *const HewActorWaitEdge) {
        // SAFETY: the caller drives this live registration.
        let edge = unsafe { &*edge };
        assert!(with_actor_wait_slot(edge.owner, |slot| {
            slot.prepare(edge.reg_seq);
            slot.try_mark_pending(edge.reg_seq)
        })
        .unwrap());
    }

    #[test]
    fn stable_knot_is_reported_with_its_path() {
        let actors = Actors::install(3);
        let (x, y, z) = (
            actors.incarnation(0),
            actors.incarnation(1),
            actors.incarnation(2),
        );
        // SAFETY: the fixture exclusively drives each live registration.
        unsafe {
            let y_on_z = HewActorWaitEdge::register(y, z, 0);
            mark_pending(y_on_z);
            let z_on_x = HewActorWaitEdge::register(z, x, 0);
            mark_pending(z_on_x);
            let x_on_y = HewActorWaitEdge::register(x, y, 0);
            hew_actor_wait_edge_prepare(x_on_y);
            assert_eq!(hew_actor_wait_edge_pending(x_on_y), 1);
            let ids = [x, y, z, x].map(|actor| actor.actor_id().to_string());
            assert_eq!(
                (*x_on_y).diagnostic.get().unwrap(),
                &format!("local actor wait cycle at ask: {}", ids.join(" -> "))
            );
            for edge in [x_on_y, y_on_z, z_on_x] {
                hew_actor_wait_edge_free(edge);
            }
        }
    }

    #[test]
    fn owner_woken_during_the_walk_is_not_faulted() {
        let actors = Actors::install(3);
        let (x, y, w) = (
            actors.incarnation(0),
            actors.incarnation(1),
            actors.incarnation(2),
        );
        // SAFETY: the fixture exclusively drives each live registration.
        unsafe {
            let y_on_w = HewActorWaitEdge::register(y, w, 0);
            mark_pending(y_on_w);
            let x_on_y = HewActorWaitEdge::register(x, y, 0);
            mark_pending(x_on_y);
            let mut y_on_x: *const HewActorWaitEdge = ptr::null();
            let cycle = detect_cycle(&*x_on_y, |curr| {
                if curr == y && y_on_x.is_null() {
                    // W replies to Y, Y's handler finishes and replies to X,
                    // and Y's next handler asks X.
                    ready(y);
                    hew_actor_wait_edge_free(y_on_w);
                    ready(x);
                    y_on_x = HewActorWaitEdge::register(y, x, 0);
                    mark_pending(y_on_x);
                }
                snapshot_pending_actor(curr)
            });
            assert_eq!(cycle, 0, "a satisfied ask closed no cycle");
            assert!((*x_on_y).diagnostic.get().is_none());
            hew_actor_wait_edge_free(x_on_y);
            hew_actor_wait_edge_free(y_on_x);
        }
    }

    #[test]
    fn actor_woken_after_its_read_is_not_part_of_a_later_knot() {
        let actors = Actors::install(3);
        let (x, y, z) = (
            actors.incarnation(0),
            actors.incarnation(1),
            actors.incarnation(2),
        );
        // SAFETY: the fixture exclusively drives each live registration.
        unsafe {
            let y_on_z = HewActorWaitEdge::register(y, z, 0);
            mark_pending(y_on_z);
            let x_on_y = HewActorWaitEdge::register(x, y, 0);
            mark_pending(x_on_y);
            let mut z_on_x: *const HewActorWaitEdge = ptr::null();
            let cycle = detect_cycle(&*x_on_y, |curr| {
                if curr == z && z_on_x.is_null() {
                    // Z replies to Y after Y was read; Y's handler finishes
                    // and Y runs on while Z's next handler asks X.
                    ready(y);
                    hew_actor_wait_edge_free(y_on_z);
                    z_on_x = HewActorWaitEdge::register(z, x, 0);
                    mark_pending(z_on_x);
                }
                snapshot_pending_actor(curr)
            });
            assert_eq!(cycle, 0, "Y was runnable when Z closed the loop");
            assert!(with_actor_wait_slot(x, ActorWaitSlot::is_pending).unwrap());
            hew_actor_wait_edge_free(x_on_y);
            hew_actor_wait_edge_free(z_on_x);
        }
    }

    #[test]
    fn re_pended_registration_was_not_pending_throughout() {
        let actors = Actors::install(2);
        let (a, b) = (actors.incarnation(0), actors.incarnation(1));
        // SAFETY: the fixture exclusively drives this live registration.
        unsafe {
            let edge = HewActorWaitEdge::register(a, b, 1);
            mark_pending(edge);
            let first = snapshot_pending_actor(a).expect("pending");
            assert!(still_pending(a, &first));
            // A capacity wake that loses the race re-pends the same wait.
            ready(a);
            mark_pending(edge);
            let second = snapshot_pending_actor(a).expect("pending again");
            assert_eq!(second.seq, first.seq);
            assert_eq!(second.primary_target, first.primary_target);
            assert!(!still_pending(a, &first));
            assert!(still_pending(a, &second));
            hew_actor_wait_edge_free(edge);
        }
    }

    #[test]
    fn retired_owner_registers_no_dependency() {
        let actors = Actors::install(1);
        let live = actors.incarnation(0);
        assert!(HewActorWaitEdge::register(retired(live), live, 0).is_null());
        assert!(select_alternatives(retired(live), vec![live], false).is_null());
    }
}
