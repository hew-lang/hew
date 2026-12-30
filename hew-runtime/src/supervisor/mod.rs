//! Supervisor tree for Hew actors.
//!
//! Implements event-driven supervision with three restart strategies
//! (one-for-one, one-for-all, rest-for-one) and sliding-window restart
//! tracking.

use std::ffi::{c_char, c_int, c_void};
use std::ptr;
use std::sync::atomic::{AtomicBool, AtomicI32, AtomicPtr, AtomicUsize, Ordering};
use std::sync::{Arc, Condvar, Mutex};
use std::time::Duration;

use crate::actor::{self, HewActor, HewActorOpts};
use crate::clock::hew_now_ms;
use crate::exit_status::{FaultRecord, FaultRuling};
use crate::internal::types::{HewActorState, HewDispatchFn, HewLifecycleFn, HewSysDispatchFn};
use crate::mailbox;
use crate::mailbox_header::HewSysMsg;
use crate::set_last_error;
use crate::timer_wheel::{
    hew_timer_wheel_remove, hew_timer_wheel_schedule_handle, HewTimerEntry, HewTimerWheel,
};
use crate::util::{CondvarExt, MutexExt};

#[cfg(feature = "profiler")]
/// # Safety
/// The supervisor must remain registered under the roots lock until this returns.
pub(crate) unsafe fn pin_registered_supervisor(
    supervisor: *mut HewSupervisor,
) -> Option<crate::lifetime::local_handles::SupervisorPin> {
    // SAFETY: the caller retains the roots lock until the canonical pin is acquired.
    let supervisor_ref = unsafe { supervisor.as_ref() }?;
    let pin = crate::lifetime::local_handles::pin_current_supervisor(supervisor_ref.local_pid_id)?;
    (pin.supervisor() == supervisor).then_some(pin)
}

fn supervisor_strategy_name(strategy: c_int) -> &'static str {
    match strategy {
        STRATEGY_ONE_FOR_ONE => "one_for_one",
        STRATEGY_ONE_FOR_ALL => "one_for_all",
        STRATEGY_REST_FOR_ONE => "rest_for_one",
        _ => "unknown",
    }
}

#[cfg(feature = "profiler")]
fn actor_state_name(actor: *mut HewActor) -> &'static str {
    if actor.is_null() {
        return "Stopped";
    }
    // SAFETY: profiler snapshots only registered live pointers.
    let state = unsafe { (*actor).actor_state.load(Ordering::Relaxed) };
    if state == HewActorState::Idle as i32 {
        "Idle"
    } else if state == HewActorState::Runnable as i32 {
        "Runnable"
    } else if state == HewActorState::Running as i32 {
        "Running"
    } else if state == HewActorState::Suspended as i32 {
        "Suspended"
    } else if state == HewActorState::Stopping as i32 {
        "Stopping"
    } else if state == HewActorState::Crashed as i32 {
        "Crashed"
    } else if state == HewActorState::Stopped as i32 {
        "Stopped"
    } else {
        "Unknown"
    }
}

fn child_name(name: *const c_char, fallback: &str) -> String {
    if name.is_null() {
        fallback.to_owned()
    } else {
        // SAFETY: supervisor child names are stored as valid C strings.
        unsafe { std::ffi::CStr::from_ptr(name) }
            .to_string_lossy()
            .into_owned()
    }
}

#[cfg(feature = "profiler")]
fn append_supervisor_rows(
    rows: &mut Vec<hew_observe_protocol::SupervisorRow>,
    sup: *mut HewSupervisor,
    depth: u16,
) {
    use hew_observe_protocol::{SupervisorDetails, SupervisorRow};

    if sup.is_null() {
        return;
    }

    // SAFETY: copy non-roster scalars from the live allocation.
    let (self_actor, strategy) = unsafe { ((*sup).self_actor(), (*sup).strategy) };
    // SAFETY: the supervisor pin retains its self actor.
    let owner = unsafe { self_actor.as_ref() }.map(crate::profiler::actor_registry::actor_identity);
    let self_serial = crate::pid::hew_pid_serial(owner.as_ref().map_or(0, |actor| actor.actor_id));
    let strategy = supervisor_strategy_name(strategy);
    let label = format!("⊞ supervisor:{self_serial} [{strategy}]");
    rows.push(SupervisorRow {
        depth,
        label,
        state: "Supervisor".to_owned(),
        details: Some(SupervisorDetails {
            producer_instance_id: crate::tracing::producer_instance_id(),
            kind: "supervisor".to_owned(),
            actor: owner.clone(),
            owner: None,
            role: None,
            strategy: strategy.to_owned(),
            restarts: None,
            pool_members: None,
        }),
    });

    // Snapshot display data and exact nested pins under this node's roster,
    // then release it before recursive descent. No code ever holds two roster
    // mutexes, so parent/child traversal cannot invert another lifecycle path.
    let (child_rows, nested) = {
        // SAFETY: the caller retains the exact root or nested supervisor pin.
        let roster = unsafe { &(*sup).roster }.lock_or_recover();
        let child_rows = roster
            .children
            .iter()
            .take(roster.child_count)
            .enumerate()
            .filter(|(index, _)| {
                let spec = &roster.child_specs[*index];
                !(spec.spent && spec.member.is_some())
            })
            .map(|(index, child)| {
                let spec = &roster.child_specs[index];
                let name = child_name(spec.name, &format!("child[{index}]"));
                let restarts = if spec.circuit_breaker.crash_stats.is_null() {
                    0
                } else {
                    // SAFETY: crash stats pointer belongs to the child spec.
                    unsafe { (*spec.circuit_breaker.crash_stats).total_crashes }
                };
                // SAFETY: the roster retains this child until the guard is released.
                let identity =
                    unsafe { child.as_ref() }.map(crate::profiler::actor_registry::actor_identity);
                SupervisorRow {
                    depth: depth + 1,
                    label: format!("  {name} (restarts: {restarts})"),
                    state: actor_state_name(*child).to_owned(),
                    details: Some(SupervisorDetails {
                        producer_instance_id: crate::tracing::producer_instance_id(),
                        kind: "actor".to_owned(),
                        actor: identity,
                        owner: owner.clone(),
                        role: (!spec.name.is_null()).then_some(name),
                        strategy: strategy.to_owned(),
                        restarts: Some(u64::from(restarts)),
                        pool_members: None,
                    }),
                }
            })
            .collect::<Vec<_>>();
        let nested = roster
            .child_supervisors
            .iter()
            .copied()
            .zip(roster.child_supervisor_tokens.iter().copied())
            .filter_map(|(child, token)| {
                let pin = crate::lifetime::local_handles::pin_current_supervisor(token)?;
                (pin.supervisor() == child).then_some((child, pin))
            })
            .collect::<Vec<_>>();
        (child_rows, nested)
    };

    rows.extend(child_rows);
    for (child_sup, _pin) in nested {
        append_supervisor_rows(rows, child_sup, depth + 1);
    }
}

#[cfg(feature = "profiler")]
#[must_use]
/// # Panics
/// Panics if the snapshot violates the protocol schema.
pub fn snapshot_tree_json() -> String {
    let roots = crate::shutdown::registered_supervisors_snapshot();
    let mut rows = Vec::new();
    for root in roots {
        append_supervisor_rows(&mut rows, root.supervisor(), 0);
    }
    serde_json::to_string(&rows).expect("supervisor snapshot is JSON serializable")
}

/// Append `(supervisor_label, child_label, restarts)` rows for one supervisor
/// and, recursively, every nested child supervisor beneath it.
///
/// `restarts` reads the same `CrashStats::total_crashes` lifetime counter
/// `append_supervisor_rows` formats into its debug tree row above (under the
/// same `roster.lock_or_recover()` discipline), not the bounded
/// `roster.restart_times` history used only for the restart-budget window.
#[cfg(feature = "profiler")]
fn append_restart_rows(rows: &mut Vec<(String, String, u64)>, sup: *mut HewSupervisor) {
    if sup.is_null() {
        return;
    }

    // SAFETY: copy the self-actor pointer from the live allocation.
    let self_actor = unsafe { (*sup).self_actor() };
    let self_actor_id = if self_actor.is_null() {
        0
    } else {
        // SAFETY: self_actor belongs to the live supervisor.
        unsafe { (*self_actor).id }
    };
    let supervisor_label = format!("supervisor:{}", crate::pid::hew_pid_serial(self_actor_id));

    // Snapshot restart counts and nested pins under this node's roster, then
    // release it before recursive descent — same discipline as
    // `append_supervisor_rows` above.
    let (child_rows, nested) = {
        // SAFETY: top-level supervisor pointers remain valid while registered;
        // nested calls carry a stable pin acquired by their parent snapshot.
        let roster = unsafe { &(*sup).roster }.lock_or_recover();
        let child_rows = roster
            .children
            .iter()
            .take(roster.child_count)
            .enumerate()
            .filter(|(index, _)| {
                let spec = &roster.child_specs[*index];
                !(spec.spent && spec.member.is_some())
            })
            .map(|(index, _child)| {
                let spec = &roster.child_specs[index];
                let name = child_name(spec.name, &format!("child[{index}]"));
                let restarts: u64 = if spec.circuit_breaker.crash_stats.is_null() {
                    0
                } else {
                    // SAFETY: crash stats pointer belongs to the child spec.
                    u64::from(unsafe { (*spec.circuit_breaker.crash_stats).total_crashes })
                };
                (name, restarts)
            })
            .collect::<Vec<_>>();
        let nested = roster
            .child_supervisors
            .iter()
            .copied()
            .zip(roster.child_supervisor_tokens.iter().copied())
            .filter_map(|(child, token)| {
                let pin = crate::lifetime::local_handles::pin_current_supervisor(token)?;
                (pin.supervisor() == child).then_some((child, pin))
            })
            .collect::<Vec<_>>();
        (child_rows, nested)
    };

    for (child, restarts) in child_rows {
        rows.push((supervisor_label.clone(), child, restarts));
    }
    for (child_sup, _pin) in nested {
        append_restart_rows(rows, child_sup);
    }
}

/// Snapshot the lifetime restart total of every child across every registered
/// supervisor tree, as `(supervisor_label, child_label, restarts)` rows.
///
/// Backs the `supervisor.restarts_by_child_total` observe series
/// ([`crate::observe::scrape_text`]); mirrors [`snapshot_tree_json`]'s walk,
/// including an empty tree before runtime installation or after teardown.
#[cfg(feature = "profiler")]
#[must_use]
pub fn restarts_by_child_snapshot() -> Vec<(String, String, u64)> {
    let roots = crate::shutdown::registered_supervisors_snapshot();
    let mut rows = Vec::new();
    for root in roots {
        append_restart_rows(&mut rows, root.supervisor());
    }
    rows
}

// ---------------------------------------------------------------------------
// Child lookup result types
// ---------------------------------------------------------------------------

/// Reasons for non-`Live` slot results returned by child-lookup ABI functions.
///
/// C ABI: `u8`. Six reasons cover the v0.5 surface; the enum is extensible by
/// adding variants without breaking the `tag` discriminant.
#[repr(u8)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ChildSlotReason {
    /// `tag = Live`; reason field unused.
    Ok = 0,
    /// Slot transiently null mid-restart.
    Restarting = 1,
    /// Exponential-backoff window not yet elapsed.
    BackoffDelay = 2,
    /// Circuit breaker tripped; restart suppressed.
    CircuitOpen = 3,
    /// `max_restarts` hit in window; child is Dead.
    BudgetExhausted = 4,
    /// Supervisor is shut down (`cancelled || running == 0`).
    SupervisorShutdown = 5,
    /// Key out of range; codegen bug → fail-closed.
    UnknownSlot = 6,
}

/// Result of a typed child-slot lookup.
///
/// C ABI tagged struct passed by value (`tag + reason + 6-byte pad + handle`;
/// 16 bytes on 64-bit targets, 12 bytes on 32-bit targets).
/// Matches the `RecvError`-style tagged-union pattern used elsewhere in
/// `hew-runtime`.
///
/// # Ownership
///
/// `handle` is a **borrow**, not a transfer of ownership. The supervisor owns
/// the pointed-to actor for the slot's lifetime. The caller must not free it.
/// A subsequent restart may replace the pointer; treat any captured `handle`
/// as valid only within the current scheduler turn.
#[repr(C)]
#[derive(Debug)]
#[allow(
    clippy::pub_underscore_fields,
    reason = "C ABI struct: _pad is part of the wire layout"
)]
pub struct ChildLookupResult {
    /// Discriminant: 0 = Live, 1 = Transient, 2 = Dead.
    pub tag: u8,
    /// When `tag` is 1 or 2: a [`ChildSlotReason`] discriminant.
    pub reason: u8,
    /// Reserved alignment padding (callers treat as 0).
    pub _pad: [u8; 6],
    /// When `tag = 0`: the live `*mut HewActor`.
    ///
    /// For stable-role lookups (`hew_local_pid_supervisor_child_get`), this
    /// field carries the current child incarnation's `HewLocalPidId` encoded as
    /// a pointer-width integer. It must be passed to stable local-pid operations
    /// and never dereferenced.
    ///
    /// When `tag` is non-zero: null.
    pub handle: *mut HewActor,
}

const _: () = {
    assert!(std::mem::offset_of!(ChildLookupResult, tag) == 0);
    assert!(std::mem::offset_of!(ChildLookupResult, reason) == 1);
    assert!(std::mem::offset_of!(ChildLookupResult, handle) == 8);
    assert!(std::mem::size_of::<ChildLookupResult>() == 8 + std::mem::size_of::<*mut HewActor>());
};

impl ChildLookupResult {
    /// Construct a `Live` result carrying a valid actor pointer.
    #[must_use]
    pub fn live(handle: *mut HewActor) -> Self {
        Self {
            tag: 0,
            reason: ChildSlotReason::Ok as u8,
            _pad: [0; 6],
            handle,
        }
    }

    /// Construct a `Transient` result (slot is temporarily unavailable).
    #[must_use]
    pub fn transient(reason: ChildSlotReason) -> Self {
        Self {
            tag: 1,
            reason: reason as u8,
            _pad: [0; 6],
            handle: ptr::null_mut(),
        }
    }

    /// Construct a `Dead` result (slot will not recover without intervention).
    #[must_use]
    pub fn dead(reason: ChildSlotReason) -> Self {
        Self {
            tag: 2,
            reason: reason as u8,
            _pad: [0; 6],
            handle: ptr::null_mut(),
        }
    }

    /// Returns true if this result is `Live`.
    #[must_use]
    pub fn is_live(&self) -> bool {
        self.tag == 0
    }
}

// SAFETY: `handle` is a raw pointer to a `HewActor`. `HewActor` is `Send`;
// the pointer is only read by the receiver under the supervisor's slot lock.
unsafe impl Send for ChildLookupResult {}

// ---------------------------------------------------------------------------
// Constants
// ---------------------------------------------------------------------------

/// Initial capacity for the dynamic children `Vec`.
const SUP_INITIAL_CAPACITY: usize = 16;

mod restart_history;
mod restart_policy;
pub use restart_policy::{STRATEGY_ONE_FOR_ALL, STRATEGY_ONE_FOR_ONE, STRATEGY_REST_FOR_ONE};

/// Restart policies. `pub` for the same reason as the strategy constants:
/// codegen names them when emitting `HewChildSpec.restart_policy` from a
/// supervisor bootstrap.
pub const RESTART_PERMANENT: c_int = 0;
pub const RESTART_TRANSIENT: c_int = 1;
pub const RESTART_TEMPORARY: c_int = 2;

/// The restart kind a nested role is booked with: its spec's, or
/// `temporary` for a subtree registered with no spec to rebuild it from.
fn nested_policy(spec: Option<&SupervisorChildSpec>) -> c_int {
    spec.map_or(RESTART_TEMPORARY, |spec| spec.restart_policy)
}

/// The role a child declared with `policy` holds before its first occupant.
fn role_state(policy: c_int) -> role_book::RoleState {
    use crate::internal::types::ActorEndReason;
    role_book::RoleState::new([
        restart_policy_restarts(policy, ActorEndReason::Stopped),
        restart_policy_restarts(policy, ActorEndReason::Terminated),
        restart_policy_restarts(policy, ActorEndReason::Crashed),
    ])
}

/// Whether a child declared with `policy` comes back after it ends with `end`
/// (spec 5.2): a permanent child always, a transient one unless it stopped,
/// and a temporary one never.
pub(crate) fn restart_policy_restarts(
    policy: c_int,
    end: crate::internal::types::ActorEndReason,
) -> bool {
    match policy {
        RESTART_PERMANENT => true,
        RESTART_TRANSIENT => end != crate::internal::types::ActorEndReason::Stopped,
        _ => false,
    }
}

/// Read the declared child's stop bound while its incarnation remains owned:
/// nanoseconds, or `-1` when it has none.
/// # Safety
/// The actor and its supervising tree remain live through this lookup.
pub(crate) unsafe fn actor_stop_budget(actor: &HewActor) -> i64 {
    if actor.supervisor.is_null() {
        return -1;
    }
    // SAFETY: the active incarnation retains its supervising tree; the roster
    // lock protects the matching child and its declaration from replacement.
    let roster = unsafe { &(*actor.supervisor.cast::<HewSupervisor>()).roster }.lock_or_recover();
    roster
        .children
        .iter()
        .position(|child| std::ptr::eq(*child, actor))
        .and_then(|index| roster.child_specs.get(index))
        .map_or(-1, |spec| spec.stop_ns)
}

// ── CrashAction return tags (M-4) ─────────────────────────────────────────
//
// The child's drained native hook returns a tag in `std.failure.CrashAction`
// declaration order. GiveUp spends the role; Escalate transfers the failure;
// Restart applies the ordinary child policy, budget and circuit breaker.
pub const CRASH_ACTION_RESTART: i32 = 0;
pub const CRASH_ACTION_ESCALATE: i32 = 1;
pub const CRASH_ACTION_GIVE_UP: i32 = 2;

// ── Exit reasons ─────────────────────────────────────────────────────────
//
// Trap error codes and the typed `ExitReason` live in
// [`crate::internal::types`] so every runtime path uses the same canonical
// code for an actor crash. They are re-exported here for supervisor callers.
pub use crate::internal::types::{
    ExitReason, HEW_TRAP_ACTOR_SEND_FAILED, HEW_TRAP_DIVIDE_BY_ZERO, HEW_TRAP_HEAP_EXCEEDED,
    HEW_TRAP_INDEX_OUT_OF_BOUNDS, HEW_TRAP_INTEGER_OVERFLOW, HEW_TRAP_SHIFT_OUT_OF_RANGE,
    HEW_TRAP_SIGNED_MIN_DIV_NEG_ONE, HEW_TRAP_STACK_OVERFLOW,
};

/// C-unwind trap entry point invoked by generated code for a logical Hew
/// failure. It stamps the actor's typed exit reason and unwinds through LLVM
/// cleanup landing pads. This path is deliberately separate from hardware
/// signals, which are process-fatal.
///
/// # Safety
///
/// May be called in or out of actor dispatch. An uncaught top-level payload
/// reaches Rust's process panic boundary; actor dispatch catches it.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_trap_with_code(code: i32) {
    // SAFETY: forwarded caller contract; this bridge reports the code itself.
    unsafe { trap_with_code(code, false) }
}

/// The one native trap bridge. `reported` says the caller already wrote the
/// typed diagnostic line, which [`crate::fault::hew_fault_trap`] does so its
/// fault's message survives; this entry then reports nothing further.
///
/// # Safety
///
/// Same contract as [`hew_trap_with_code`].
pub(crate) unsafe fn trap_with_code(code: i32, reported: bool) {
    if !reported {
        crate::fault::raise_trap(code);
    }
    crate::cont::abort_if_crash_cleanup_finalizer_trap(trap_kind_name(code));
    let actor_stamped = crate::trap_code::stamp_current_actor_error_code(code);
    if actor_stamped && crate::execution_context::current_context_can_unwind() {
        std::panic::panic_any(crate::actor::HewPanic { code });
    }
    if !actor_stamped {
        // No actor owns this trap, so no supervisor can rule on it: it is an
        // unrecovered fault and the process reports `1` (HEW-SPEC-2026 5.8)
        // after its typed line. Terminating here rather than returning to the
        // generated `llvm.trap` is what keeps the private trap code out of the
        // process status. Queued output is written first.
        if !reported {
            crate::fault::report_trap_code(code);
        }
        crate::output::flush();
        crate::test_report::finish(1);
        // JUSTIFIED: a trap with no recovery authority ends the run; the OS
        // reclaims what the skipped destructors would have released.
        std::process::exit(1);
    }
    // No runtime-owned catch boundary exists below this call. Generated trap
    // sites follow this bridge with their target trap instruction, which owns
    // process termination without asking Rust's unwinder to cross foreign or
    // process-entry frames. Synchronous lifecycle contexts arrive here with an
    // actor stamped but intentionally return for that same generated fallback.
}

/// Map a trap code to a human-readable trap kind name.
///
/// Delegates to the canonical [`ExitReason`] naming so every registered trap
/// code (including additions) prints its real name here — the local table this
/// replaces had drifted, printing bare "Trap" for codes 207+. A raw signal
/// number (not a registered trap code) stays "Trap": this diagnostic names
/// codegen-emitted trap kinds, not hardware signals.
fn trap_kind_name(code: i32) -> &'static str {
    match ExitReason::from_error_code(code) {
        ExitReason::Signal(_) | ExitReason::Normal => "Trap",
        reason => reason.trap_kind_name(),
    }
}

/// Payload for [`HewSysMsg::DelayedRestart`] system messages.
#[repr(C)]
#[derive(Debug, Clone, Copy)]
struct DelayedRestartEvent {
    child_identity: u64,
    /// The arming the timer fired. The supervisor's timer control owns the
    /// crash record: the restart takes it only while this arming is still
    /// the role's, and its ruling settles it.
    arming: u64,
}

/// A group restart waiting for the incarnations it stopped to finish their
/// stop hooks and cleanup. The roster holds at most one: a failure while it
/// waits joins it, so every role in the group restarts exactly once.
struct PendingGroupRestart {
    /// Each failure the restart answers, with the crash record it rules on.
    failures: Vec<(RestartChildRole, FaultRecord)>,
    stopping: Vec<child_stop::ChildStop>,
    construction: Option<native::NativeReconstruction>,
    /// Roles whose replacement faulted in its `init` under a backoff, with
    /// the delay each waits out once the construction is over.
    delayed: Vec<(RestartChildRole, u64)>,
    readiness: Arc<ConstructionReadiness>,
    /// Registered with every completion in `stopping`, and woken by each
    /// stop's bound; the registrations are weak, so this is what keeps them
    /// live.
    waker: Arc<crate::wake::OwnedWaker>,
    /// The roles this restart takes, shared with what it stops.
    shared: Arc<GroupStop>,
    /// The roles as the last pass of the stops found them.
    passed: Vec<RestartChildRole>,
    /// Whether the group waits on the program's next idle edge for a stop no
    /// completion reports; it waits there once, however often it looks.
    edge_parked: Arc<AtomicBool>,
}

impl PendingGroupRestart {
    fn new(sup: *mut HewSupervisor) -> Self {
        // SAFETY: the caller keeps `sup` live; the direct id is immutable.
        let supervisor = unsafe { (*sup).local_pid_id };
        Self::sharing(sup, GroupStop::new(supervisor, Vec::new()))
    }

    /// A group restart over the role set its charge already published.
    fn sharing(sup: *mut HewSupervisor, shared: Arc<GroupStop>) -> Self {
        // SAFETY: the caller keeps `sup` live; the direct id is immutable.
        let supervisor = unsafe { (*sup).local_pid_id };
        let readiness = Arc::new(ConstructionReadiness::default());
        Self {
            failures: Vec::new(),
            stopping: Vec::new(),
            construction: None,
            delayed: Vec::new(),
            waker: group_restart_waker(supervisor, Arc::clone(&readiness)),
            readiness,
            shared,
            passed: Vec::new(),
            edge_parked: Arc::new(AtomicBool::new(false)),
        }
    }

    /// Take every stop the group made as far as it goes, cutting one whose
    /// bound has passed, and free each stopped actor that has finished.
    /// Whether none is still stopping. A stop no completion reports looks
    /// again at the program's next idle edge.
    /// Whether it waits only on the program's own work: the siblings it
    /// stops, or a replacement's `init` under way, which wakes it when the
    /// work it waits on moves.
    fn waits_on_program(&self) -> bool {
        self.construction.is_some() || !self.stopping.is_empty()
    }

    fn advance_stops(&mut self) -> bool {
        // Sampled before the look, so an end that lands while it looks wakes
        // the group again.
        let edge = crate::program_end::EdgeSample::take();
        self.stopping.retain_mut(|stop| {
            if stop.left() {
                // A stall left the child behind: it is never freed.
                return false;
            }
            if !stop.poll() {
                return true;
            }
            if !stop.child().is_null() {
                // SAFETY: the group owns this detached, terminal incarnation;
                // the runtime frees it once its last holder lets go.
                unsafe { actor::release_ended_actor(stop.child()) };
            }
            false
        });
        // With nothing to run the actor, its stop never moves on its own.
        if self.stopping.iter().any(|stop| !stop.reports_end())
            && (crate::driver::active() || crate::platform::executor::actor_progress_available())
            && !self.edge_parked.swap(true, Ordering::AcqRel)
        {
            crate::program_end::park_until_edge(
                Arc::new(GroupEdge {
                    waker: Arc::clone(&self.waker),
                    parked: Arc::clone(&self.edge_parked),
                }),
                edge,
            );
        }
        self.stopping.is_empty()
    }

    /// Whether a poll of the group's stops would find one further on.
    fn stops_can_advance(&self) -> bool {
        self.stopping.iter().any(child_stop::ChildStop::can_advance)
    }

    /// Give up on the restart once nothing it stopped is still stopping:
    /// every record is unrecovered and every stopped actor is freed. A
    /// worker-less runtime finishes the stops still under way first.
    fn abandon(mut self) {
        for (_, record) in self.failures.drain(..) {
            crate::exit_status::settle_supervised_fault(record, FaultRuling::Unrecovered);
        }
        if !crate::platform::executor::actor_progress_available() {
            for stop in &mut self.stopping {
                stop.finish_now();
            }
        }
        self.advance_stops();
    }
}

/// The roles one group restart takes. Each incarnation it stops shares it, as
/// does each nested supervisor it stops, for the actors that one stops in
/// turn. None of those roles returns before every one of those stops
/// finishes, so a stopping turn that waits for one of them waits on its own
/// stop.
#[derive(Debug)]
pub(crate) struct GroupStop {
    supervisor: crate::lifetime::local_handles::HewLocalPidId,
    roles: Mutex<Vec<RestartChildRole>>,
}

impl GroupStop {
    fn new(
        supervisor: crate::lifetime::local_handles::HewLocalPidId,
        roles: Vec<RestartChildRole>,
    ) -> Arc<Self> {
        Arc::new(Self {
            supervisor,
            roles: Mutex::new(roles),
        })
    }

    /// Whether this group restart takes the role at `slot` of `sup`.
    fn takes(&self, sup: *mut HewSupervisor, slot: u32, nested: bool) -> bool {
        // SAFETY: the caller's pin retains `sup`; its identity is immutable.
        if unsafe { (*sup).local_pid_id } != self.supervisor {
            return false;
        }
        // SAFETY: the caller's pin retains `sup` and its roster.
        let roster = unsafe { &(*sup).roster }.lock_or_recover();
        restart::strategy_role_at(&roster, slot, nested)
            .is_some_and(|role| self.roles.lock_or_recover().contains(&role))
    }

    /// Wake the restart waits on this group's supervisor, so a stopping turn
    /// parked on one reads why it stops.
    pub(crate) fn wake_waits(&self) {
        if let Some(pin) = crate::lifetime::local_handles::pin_current_supervisor(self.supervisor) {
            wake_restart_waiters(pin.supervisor());
        }
    }
}

/// Why an actor is stopping, as a restart wait in its turn reads it: the
/// group restart that stops it, or the supervisor whose stop takes it, with
/// the group restarts that supervisor's stop belongs to.
#[derive(Debug)]
pub(crate) struct StopOrigin {
    group: Option<Arc<GroupStop>>,
    supervisor: Option<Arc<crate::lifetime::local_handles::SupervisorControl>>,
}

impl StopOrigin {
    /// Every group restart this stop belongs to.
    fn groups(&self) -> Vec<Arc<GroupStop>> {
        let mut groups: Vec<_> = self.group.iter().cloned().collect();
        if let Some(control) = &self.supervisor {
            control.group_stops(&mut groups);
        }
        groups
    }
}

/// Record why `child` stops, before its stop request, and return the group
/// restarts the stop belongs to, whose waits the caller wakes once the stop
/// is requested.
///
/// # Safety
/// The caller owns the live child it is about to stop.
pub(crate) unsafe fn record_stop_origin(
    child: *mut HewActor,
    group: Option<Arc<GroupStop>>,
    supervisor: Option<Arc<crate::lifetime::local_handles::SupervisorControl>>,
) -> Vec<Arc<GroupStop>> {
    let origin = StopOrigin { group, supervisor };
    let groups = origin.groups();
    // SAFETY: the caller owns the live child.
    if let Some(native) = unsafe { &*child }.native.as_ref() {
        native.record_stop_origin(origin);
    }
    groups
}

/// The actor that owns the running work, a turn or a task one started, with
/// the group restarts its stop belongs to, when it is stopping.
pub(crate) fn current_stop_groups(
) -> Option<(crate::lifetime::live_actors::ActorPin, Vec<Arc<GroupStop>>)> {
    let owner = crate::lifetime::live_actors::pin_incarnation(crate::fault::owning_actor())?;
    let groups = owner
        .actor()
        .native
        .as_ref()
        .and_then(crate::actor_native::NativeActor::stop_origin)
        .map(StopOrigin::groups)?;
    Some((owner, groups))
}

/// Readiness survives mailbox closure so the unique teardown owner can drain
/// a cancelled constructor without relying on another supervisor dispatch.
#[derive(Default)]
struct ConstructionReadiness {
    ready: Mutex<bool>,
    changed: Condvar,
}

impl ConstructionReadiness {
    fn clear(&self) {
        *self.ready.lock_or_recover() = false;
    }

    fn is_ready(&self) -> bool {
        *self.ready.lock_or_recover()
    }

    /// Wait for the next readiness edge: a child constructor's wake, which a
    /// completed host operation raises too.
    #[cfg(not(target_arch = "wasm32"))]
    fn wait(&self) {
        if crate::driver::active() {
            crate::driver::advance_program(|| !*self.ready.lock_or_recover());
        } else {
            let mut ready = self.ready.lock_or_recover();
            while !*ready {
                ready = self.changed.wait_or_recover(ready);
            }
        }
    }
}

/// A readiness signal reaches both the live supervisor and a teardown owner
/// after mailbox admission closes. Neither path owns a frame pointer.
fn group_restart_waker(
    supervisor: crate::lifetime::local_handles::HewLocalPidId,
    readiness: Arc<ConstructionReadiness>,
) -> Arc<crate::wake::OwnedWaker> {
    struct Target {
        supervisor: crate::lifetime::local_handles::HewLocalPidId,
        readiness: Arc<ConstructionReadiness>,
    }
    unsafe extern "C" fn wake(context: *mut c_void) {
        // SAFETY: every descriptor holder retains this target allocation.
        let target = unsafe { &*context.cast::<Target>() };
        *target.readiness.ready.lock_or_recover() = true;
        target.readiness.changed.notify_one();
        crate::program_end::idle_edge();
        signal_group_restart(target.supervisor);
    }
    unsafe extern "C" fn retain(context: *mut c_void) {
        // SAFETY: the descriptor contract requires a live Arc reference.
        unsafe { Arc::increment_strong_count(context.cast::<Target>()) };
    }
    unsafe extern "C" fn release(context: *mut c_void) {
        // SAFETY: consumes exactly one reference acquired by retain.
        unsafe { Arc::decrement_strong_count(context.cast::<Target>()) };
    }
    let target = Arc::new(Target {
        supervisor,
        readiness,
    });
    let descriptor = crate::wake::HewWaker {
        context: Arc::as_ptr(&target).cast_mut().cast(),
        wake,
        retain,
        release,
    };
    // SAFETY: target keeps the allocation live during retain.
    Arc::new(unsafe { crate::wake::OwnedWaker::retain(&descriptor) })
}

/// A group restart's waker, parked until the program's next idle edge.
struct GroupEdge {
    waker: Arc<crate::wake::OwnedWaker>,
    parked: Arc<AtomicBool>,
}

impl crate::program_end::EdgeWaiter for GroupEdge {
    fn wake(self: Arc<Self>) {
        self.parked.store(false, Ordering::Release);
        self.waker.wake();
    }

    #[cfg(feature = "stall-dump")]
    fn describe(&self) -> String {
        String::from("a group restart")
    }
}

/// A shutdown request or a signal arrived (spec 5.3, 5.9): a restart whose
/// replacement is still in its `init` is cancelled, a stop held behind a
/// restart below a nested role applies now, and each supervisor takes a
/// turn, which applies a top-level stop held behind a restart and finds the
/// cancelled restart. A dispatch may hold its restart out of the roster as
/// the end arrives; its next look at the end epoch cuts it, so every
/// supervisor is signalled, not only those found restarting.
pub(crate) fn cut_for_program_end() {
    for token in crate::lifetime::local_handles::current_supervisor_tokens() {
        if let Some(pin) = crate::lifetime::local_handles::pin_current_supervisor(token) {
            let sup = pin.supervisor();
            // The replacement's `init` may hold the supervisor's turn or wait
            // with the restart back in the roster; either way its invocation
            // is registered with the control.
            pin.control().cancel_reconstruction();
            // SAFETY: the pin keeps the supervisor and its book live.
            let book = unsafe { &(*sup).book };
            for index in 0..book.nested_roles() {
                let slot = role_book::Slot::nested(index);
                let effects = book.write(slot, role_book::Event::EndArrived);
                role::apply_effects(sup, slot, effects);
            }
        }
        signal_group_restart(token);
    }
}

#[cfg(test)]
thread_local! {
    /// How many of this thread's next group restart signals the mailbox
    /// refuses, as it does when the message cannot be allocated.
    pub(crate) static REFUSE_GROUP_RESTART_SIGNALS: std::cell::Cell<u32> =
        const { std::cell::Cell::new(0) };
}

/// Ask a supervisor to look at its pending group restart again.
///
/// At most one signal is queued: the look it brings finds whatever changed
/// before it, so a signal raised while one is queued adds nothing. A
/// supervisor that takes no pin has closed, and its teardown owns the group
/// and looks at every idle edge. A signal the mailbox refuses is sent again
/// at the program's next idle edge.
fn signal_group_restart(supervisor: crate::lifetime::local_handles::HewLocalPidId) {
    let Some(pin) = crate::lifetime::local_handles::pin_current_supervisor(supervisor) else {
        return;
    };
    let sup = pin.supervisor();
    // SAFETY: the pin protects the self actor through mailbox admission.
    let self_actor = unsafe { (*sup).self_actor() };
    if self_actor.is_null() {
        return;
    }
    // SAFETY: the pin keeps the supervisor live.
    let queued = unsafe { &(*sup).group_signal_queued };
    if queued.swap(true, Ordering::AcqRel) {
        stall_note!(
            "{} has its group signal queued",
            lifecycle::supervisor_label(sup)
        );
        return;
    }
    #[cfg(test)]
    let refused = REFUSE_GROUP_RESTART_SIGNALS.with(|left| {
        let refuse = left.get() > 0;
        left.set(left.get().saturating_sub(1));
        refuse
    });
    #[cfg(not(test))]
    let refused = false;
    // SAFETY: the pin retains the target; the signal carries no payload.
    let sent = !refused
        && unsafe {
            actor::send_system_message(self_actor, HewSysMsg::GroupRestart, ptr::null_mut(), 0)
        };
    stall_note!(
        "{} group signal sent: {sent}",
        lifecycle::supervisor_label(sup)
    );
    if !sent {
        queued.store(false, Ordering::Release);
        if crate::driver::active() || crate::platform::executor::actor_progress_available() {
            crate::program_end::park_until_edge(
                Arc::new(GroupSignalRetry(supervisor)),
                crate::program_end::EdgeSample::take(),
            );
        }
    }
}

/// A group restart signal the mailbox refused, parked until the program's
/// next idle edge.
struct GroupSignalRetry(crate::lifetime::local_handles::HewLocalPidId);

impl crate::program_end::EdgeWaiter for GroupSignalRetry {
    fn wake(self: Arc<Self>) {
        signal_group_restart(self.0);
    }

    #[cfg(feature = "stall-dump")]
    fn describe(&self) -> String {
        String::from("a refused group restart signal")
    }
}

/// The teardowns still held, then each live supervisor: its self actor, its
/// flags and the group restart it holds, with every stop in that group.
///
/// Each part goes to `emit` before the next lock is taken, so a reader that
/// stops at a held lock has already handed over the supervisor it stopped at.
#[cfg(feature = "stall-dump")]
pub(crate) fn describe_supervisors(emit: &mut dyn FnMut(String)) {
    use std::fmt::Write as _;
    let mut teardowns = String::new();
    teardown::describe_teardowns(&mut teardowns);
    emit(teardowns);
    for token in crate::lifetime::local_handles::current_supervisor_tokens() {
        let Some(pin) = crate::lifetime::local_handles::pin_current_supervisor(token) else {
            continue;
        };
        let sup = pin.supervisor();
        let label = lifecycle::supervisor_label(sup);
        let mut out = String::new();
        // SAFETY: the pin keeps the supervisor and its self actor live.
        let self_actor = unsafe { (*sup).self_actor() };
        if !self_actor.is_null() {
            // SAFETY: the pin keeps the self actor and its mailbox live.
            unsafe {
                let mailbox = (*self_actor).mailbox.cast::<crate::mailbox::HewMailbox>();
                let _ = writeln!(
                    out,
                    "{label}: self actor state={} in_dispatch={} system_queued={} queued={}",
                    (*self_actor).actor_state.load(Ordering::Acquire),
                    (*self_actor).dispatch_active.load(Ordering::Acquire),
                    crate::mailbox::hew_mailbox_sys_len(mailbox),
                    crate::mailbox::hew_mailbox_len(mailbox),
                );
            }
        }
        // SAFETY: the pin keeps the supervisor live.
        let (running, cancelled, constructing, signal_queued) = unsafe {
            (
                (*sup).running.load(Ordering::Acquire),
                (*sup).cancelled.load(Ordering::Acquire),
                (*sup).constructing.load(Ordering::Acquire),
                (*sup).group_signal_queued.load(Ordering::Acquire),
            )
        };
        let _ = writeln!(
            out,
            "{label}: running={running} cancelled={cancelled} constructing={constructing} \
             group_signal_queued={signal_queued}; its roster follows",
        );
        emit(std::mem::take(&mut out));
        // A thread that stopped with this lock held is what the dump is for:
        // the caller gives up on this reader rather than wait with it.
        // SAFETY: the pin keeps the supervisor live.
        let roster = unsafe { &(*sup).roster }.lock_or_recover();
        let _ = writeln!(
            out,
            "{label}: dispatching={} retiring={} retiring_settled={} buffered_events={}",
            roster.dispatching,
            roster.retiring_children.len(),
            roster
                .retiring_children
                .iter()
                .filter(|child| child.is_settled())
                .count(),
            roster.construction_events.len(),
        );
        if let Some(group) = roster.pending_group_restart.as_ref() {
            let _ = writeln!(
                out,
                "{label}: group failures={} stopping={} construction={} delayed={} \
                 edge_parked={} ready={}",
                group.failures.len(),
                group.stopping.len(),
                group.construction.is_some(),
                group.delayed.len(),
                group.edge_parked.load(Ordering::Acquire),
                group.readiness.is_ready(),
            );
            for stop in &group.stopping {
                let _ = writeln!(
                    out,
                    "{label}:   stop nested={} completion={} finished={} left={} reports_end={}",
                    stop.child().is_null(),
                    stop.describe_completion(),
                    stop.finished(),
                    stop.left(),
                    stop.reports_end(),
                );
            }
        }
        drop(roster);
        emit(out);
    }
}

/// Overflow policy: drop new messages.
const OVERFLOW_DROP_NEW: c_int = 1;

// ---------------------------------------------------------------------------
// Child spec
// ---------------------------------------------------------------------------

/// Specification for a supervised child actor.
#[repr(C)]
#[derive(Debug)]
pub struct HewChildSpec {
    pub name: *const c_char,
    /// Without `init_fn`, registration copies only these wrapper bytes. Heap
    /// fields require clone registration or an explicit external-borrow contract
    /// through [`hew_supervisor_set_child_state_borrowed`]; copying the wrapper
    /// alone never transfers field ownership to the persistent template.
    pub init_state: *mut c_void,
    pub init_state_size: usize,
    pub dispatch: Option<HewDispatchFn>,
    pub restart_policy: c_int,
    pub mailbox_capacity: c_int,
    pub overflow: c_int,
    pub coalesce_match_fn: Option<mailbox::HewCoalesceMatchFn>,
    pub coalesce_fallback: c_int,
    /// Non-zero when the child actor participates in an actor-ref cycle.
    /// Future consumer: cycle-detection / Machine Lane B cycle handling.
    pub cycle_capable: c_int,
    /// Optional lifecycle wrapper that runs the child actor's `init()` /
    /// `#[on(start)]` hooks. `None` / null when the actor declares neither.
    ///
    /// Read during `hew_supervisor_add_child_spec`
    /// and copied into the internal spec so it fires on the INITIAL supervised
    /// spawn — the spawn happens inside `add_child_spec`, before any post-hoc
    /// setter runs, so the literal field (not the setter) is the load-bearing
    /// carrier for the initial fire. `restart_child_from_spec` then calls it on
    /// every spawn (initial and restart) from the one firing site.
    ///
    /// Read during `hew_supervisor_add_child_spec`
    /// and copied into the internal spec so it fires on the INITIAL supervised
    /// spawn — the spawn happens inside `add_child_spec`, before any post-hoc
    /// setter runs, so the literal field (not the setter) is the load-bearing
    /// carrier for the initial fire. `restart_child_from_spec` then calls it on
    /// every spawn (initial and restart) from the one firing site.
    ///
    /// ABI: this is the trailing `#[repr(C)]` field; the codegen-emitted
    /// `hew_child_spec_struct_type` mirror appends a matching `ptr` slot in the
    /// same position. Field-order drift here is wrong-code at the FFI boundary.
    pub lifecycle_fn: Option<HewLifecycleFn>,
    /// Per-child init thunk — the init-closure restart model.
    ///
    /// When `Some`, this thunk is THE source of the child's actor state on the
    /// initial spawn AND every restart, REPLACING the byte-copy state template
    /// (`init_state`). `restart_child_from_spec` calls `init_fn(config)` to
    /// PRODUCE a fresh, independently-owned state each time, so owned
    /// (`string`/`Vec`) init args get unaliased heap on every incarnation.
    /// `init_state`/`init_state_size` are left NULL/0 when this is
    /// `Some` (the template deep-copy in `add_child_spec` is skipped).
    ///
    /// Carried IN the spec literal (like `lifecycle_fn`) so the
    /// INITIAL supervised spawn — which happens inside `add_child_spec` before
    /// any post-hoc setter runs — uses the thunk. The mirror precedent is
    /// `SupervisorChildSpec.init_fn` for child *supervisors*.
    ///
    /// ABI: a trailing `#[repr(C)]` field; the codegen-emitted
    /// `hew_child_spec_struct_type` mirror appends a matching `ptr` slot.
    pub init_fn: Option<HewChildInitFn>,
    /// Pointer to the supervisor's construction-time config buffer, passed to
    /// `init_fn` on every call so the thunk re-reads `config.field` and
    /// re-clones config-derived owned values per incarnation. `null` when the
    /// supervisor takes no config (the thunk is a const-only producer).
    ///
    /// This is a BORROW: the buffer is owned by the supervisor (adopted once at
    /// the first `hew_supervisor_set_child_init_fn` call) and freed exactly once
    /// at supervisor teardown. `add_child_spec` copies the pointer into the
    /// internal spec; the thunk only READS it, never frees it.
    ///
    /// ABI: a trailing `#[repr(C)]` field; the codegen mirror appends a `ptr`.
    pub config: *mut c_void,
    /// Size in bytes of the config buffer at `config`. Carried so the supervisor
    /// can adopt the buffer with its exact length and the thunk can bounds-check
    /// config reads if needed. `0` when `config` is null.
    ///
    /// ABI: the final trailing `#[repr(C)]` field; the codegen mirror appends an
    /// `i64` slot. Field-order drift here is wrong-code at the FFI boundary.
    pub config_size: usize,
    /// Typed destructor for queued message payloads evicted before dispatch.
    pub message_drop_fn: Option<mailbox::HewMessageDropFn>,
    /// The child actor's SYSTEM dispatch entry point
    /// (`__hew_actor_sys_dispatch_<Actor>`), or `None` when the actor declares
    /// no `#[on(exit)]` / `#[on(down)]` hook.
    ///
    /// Carried IN the spec rather than set post-hoc so EVERY incarnation gets
    /// it: the initial supervised spawn happens inside `add_child_spec` before
    /// any setter could run, and each restart re-registers from this field.
    ///
    /// ABI: the final trailing `#[repr(C)]` field; the codegen-emitted
    /// `hew_child_spec_struct_type` mirror appends a matching `ptr` slot.
    /// Field-order drift here is wrong-code at the FFI boundary.
    pub sys_dispatch: Option<HewSysDispatchFn>,
}

/// Child lifecycle event (payload of [`HewSysMsg::ChildStopped`] /
/// [`HewSysMsg::ChildCrashed`]).
///
/// `crash_code` carries the trap-kind integer (`HEW_TRAP_*` constants, 201–205,
/// or other actor-defined error codes) captured from the child actor's
/// `error_code` slot at the moment of the trap. It is meaningful only when
/// `exit_state == HewActorState::Crashed`; for normal stops it is `0`.
/// Routing this through the event payload lets the supervisor record the real
/// trap code in crash statistics after the child's retained hook has drained.
///
/// `child_index` is `u32`: a negative index is unrepresentable. Child-supervisor
/// escalation is [`HewSysMsg::ChildSupervisorEscalated`] with its own payload,
/// so no field's meaning depends on another's value.
#[repr(C)]
#[derive(Debug, Clone, Copy)]
struct ChildEvent {
    child_index: u32,
    child_id: u64,
    exit_state: c_int,
    end_reason: crate::internal::types::ActorEndReason,
    crash_code: c_int,
    /// The crash record opened at the crash site. This supervisor's ruling
    /// settles it, or hands it to the next authority. `0` for a graceful stop,
    /// which is not a fault.
    fault_record: u64,
    /// The program's own policy leaves the child down: a `temporary` child,
    /// or a crash hook that answered `GiveUp`. A discarded event settles the
    /// record as accepted rather than unrecovered.
    declared: bool,
}

/// Payload of [`HewSysMsg::ChildSupervisorEscalated`]: a child SUPERVISOR
/// exhausted its restart budget and escalated to this supervisor.
///
/// A distinct type from [`ChildEvent`] because it names a distinct thing:
/// `supervisor_index` indexes `child_supervisors`, not `children`. No field
/// here changes another field's meaning.
#[repr(C)]
#[derive(Debug, Clone, Copy)]
struct ChildSupervisorEscalation {
    supervisor_index: u32,
    child_token: crate::lifetime::local_handles::HewLocalPidId,
    exit_state: c_int,
    crash_code: c_int,
    /// The escalated crash record. The escalation TRANSFERS ownership; this
    /// parent's ruling — not the send — settles it.
    fault_record: u64,
    /// Whether the escalating role is `temporary`: the program declared it
    /// stays down, so a parent that cannot rule on the escalation, because it
    /// is stopping or the role's stop was requested, accepts it (rule 6).
    declared: bool,
}

#[repr(C)]
#[derive(Clone, Copy)]
pub(crate) struct ChildSupervisorStopped {
    supervisor_index: u32,
    child_token: crate::lifetime::local_handles::HewLocalPidId,
}

/// Lifecycle mailbox inputs retained until native constructors have finished.
#[derive(Clone, Copy)]
enum ConstructionEvent {
    Actor(ChildEvent),
    Escalated(ChildSupervisorEscalation),
    Stopped(ChildSupervisorStopped),
    Delayed(DelayedRestartEvent),
}

impl ConstructionEvent {
    fn record(self) -> FaultRecord {
        FaultRecord::from_raw(match self {
            Self::Actor(event) => event.fault_record,
            Self::Escalated(event) => event.fault_record,
            // The timer control owns a delayed restart's record.
            Self::Stopped(_) | Self::Delayed(_) => 0,
        })
    }

    /// Settle the record of an event no supervisor will rule on. A crash the
    /// program's own policy leaves down is accepted, as its delivery would
    /// have ruled; any other fault stays unrecovered.
    fn discard(self) {
        let ruling = match self {
            Self::Actor(ChildEvent { declared: true, .. })
            | Self::Escalated(ChildSupervisorEscalation { declared: true, .. }) => {
                FaultRuling::Accepted
            }
            _ => FaultRuling::Unrecovered,
        };
        crate::exit_status::settle_supervised_fault(self.record(), ruling);
    }

    /// The caller keeps the parent actor live through mailbox admission.
    unsafe fn send(self, target: *mut HewActor) -> bool {
        match self {
            Self::Actor(event) => {
                let kind = if event.exit_state == HewActorState::Crashed as c_int {
                    HewSysMsg::ChildCrashed
                } else {
                    HewSysMsg::ChildStopped
                };
                // SAFETY: the target is live and admission copies this typed payload.
                unsafe {
                    actor::send_system_message(
                        target,
                        kind,
                        (&raw const event).cast_mut().cast(),
                        std::mem::size_of::<ChildEvent>(),
                    )
                }
            }
            Self::Escalated(event) => {
                // SAFETY: the target is live and admission copies this typed payload.
                unsafe {
                    actor::send_system_message(
                        target,
                        HewSysMsg::ChildSupervisorEscalated,
                        (&raw const event).cast_mut().cast(),
                        std::mem::size_of::<ChildSupervisorEscalation>(),
                    )
                }
            }
            Self::Delayed(event) => {
                // SAFETY: admission copies this typed payload into the mailbox.
                unsafe {
                    actor::send_system_message(
                        target,
                        HewSysMsg::DelayedRestart,
                        (&raw const event).cast_mut().cast(),
                        std::mem::size_of::<DelayedRestartEvent>(),
                    )
                }
            }
            Self::Stopped(event) => {
                // SAFETY: the target is live and admission copies this typed payload.
                unsafe {
                    actor::send_system_message(
                        target,
                        HewSysMsg::ChildSupervisorStopped,
                        (&raw const event).cast_mut().cast(),
                        std::mem::size_of::<ChildSupervisorStopped>(),
                    )
                }
            }
        }
    }
}

/// Admit an ordinary lifecycle event without dispatching beside constructors.
/// The caller retains the parent until this synchronous handoff completes.
unsafe fn admit_child_event(sup: *mut HewSupervisor, event: ConstructionEvent) -> bool {
    // SAFETY: the caller keeps the supervisor live for this phase observation.
    if unsafe { (*sup).constructing.load(Ordering::Acquire) } {
        // SAFETY: the caller keeps the supervisor live through this admission.
        let mut roster = unsafe { &(*sup).roster }.lock_or_recover();
        // The phase closes under this same lock, after its mailbox handoff.
        // SAFETY: the caller keeps both atomic fields live.
        if unsafe { (*sup).constructing.load(Ordering::Acquire) } {
            // SAFETY: cancellation closes admission before draining this buffer.
            if unsafe { (*sup).cancelled.load(Ordering::Acquire) } {
                return false;
            }
            roster.construction_events.push(event);
            return true;
        }
    }
    // Construction publishes self_actor before its release of constructing.
    // SAFETY: the caller retains the parent and its child-notification target.
    let target = unsafe { (*sup).self_actor() };
    if target.is_null() {
        return false;
    }
    // SAFETY: the parent retains its dispatch actor through this admission.
    unsafe { event.send(target) }
}

/// Complete construction's event handoff before enabling direct notifications.
unsafe fn flush_construction_events(sup: *mut HewSupervisor, target: *mut HewActor) {
    loop {
        let events = {
            // SAFETY: start retains the parent through this phase transition.
            let mut roster = unsafe { &(*sup).roster }.lock_or_recover();
            if roster.construction_events.is_empty() {
                // SAFETY: release publishes self_actor to later direct senders.
                unsafe { (*sup).constructing.store(false, Ordering::Release) };
                // A member start waits for the serialized section to publish.
                let starts = Arc::clone(&roster.starts);
                drop(roster);
                starts.notify();
                return;
            }
            std::mem::take(&mut roster.construction_events)
        };
        for event in events {
            // SAFETY: start retains the parent and its initialized dispatch actor.
            if unsafe { (*sup).cancelled.load(Ordering::Acquire) || !event.send(target) } {
                event.discard();
            }
        }
    }
}

// ---------------------------------------------------------------------------
// Supervisor init function type (for nested supervisor restart)
// ---------------------------------------------------------------------------

/// Init function pointer type for child supervisors.
/// Called to create and start a fresh supervisor instance.
/// Returns a pointer to the new `HewSupervisor`.
pub type SupervisorInitFn = unsafe extern "C" fn() -> *mut HewSupervisor;

/// Result of a child init thunk: a freshly-produced, independently-owned actor
/// state wrapper and its size.
///
/// `#[repr(C)]`, two-field — the codegen-emitted thunk returns this by value.
/// `state` is a `malloc`-compatible heap allocation of exactly `size` bytes
/// whose owned fields (`Vec`/`String` heap) are independent deep clones, NOT
/// aliases of any template or config field. Ownership transfers to the caller;
/// `state` is `null` on allocation failure (fail-closed — the thunk could not
/// produce a fresh state).
#[repr(C)]
#[derive(Debug, Clone, Copy)]
pub struct HewChildInitResult {
    /// The fresh, owned actor state wrapper (or `null` on OOM).
    pub state: *mut c_void,
    /// Size in bytes of `state`.
    pub size: usize,
}

/// Per-child init thunk type — the init-closure restart model for ACTOR
/// children (the analogue of [`SupervisorInitFn`] for child supervisors).
///
/// Produces a fresh, independently-owned actor state wrapper for a supervised
/// child by re-running every init-arg expression (literal const, `config.field`
/// load, or owned deep-clone) in the supervisor's config context. Called once
/// at the initial spawn and again on EVERY restart, so each incarnation gets
/// fresh, unaliased owned values — the structural fix the byte-copy template
/// could not provide. Returns [`HewChildInitResult`]; `state == null` signals
/// allocation failure (the restart path then fails closed: backoff, null slot,
/// no circuit-breaker advance — mirroring the clone-OOM policy).
///
/// `config` is a borrow of the supervisor-owned config buffer (or `null` for a
/// const-only thunk). The thunk only READS it.
pub type HewChildInitFn = unsafe extern "C" fn(config: *const c_void) -> HewChildInitResult;

/// Specification for a child supervisor so the parent can restart it.
#[derive(Clone, Copy, Debug)]
enum SupervisorChildSpawn {
    Legacy(SupervisorInitFn),
    Native {
        spawn: HewNativeChildSpawnFn,
        config: *const c_void,
    },
}

#[derive(Debug)]
pub(crate) struct SupervisorChildSpec {
    spawn: SupervisorChildSpawn,
    identity: u64,
    restart_policy: c_int,
    /// Nested supervisors carry no separate deadline; their children do.
    stop_ns: i64,
    spent: bool,
    backoff: RestartBackoff,
}

/// All mutable child, nested-supervisor, set, restart-budget, and child-config
/// state. Keeping this data inside the mutex makes unlocked roster mutation
/// unrepresentable and prevents a whole-`HewSupervisor` reference from
/// aliasing concurrent raw roster updates.
pub(crate) struct SupervisorRoster {
    children: Vec<*mut HewActor>,
    child_specs: Vec<InternalChildSpec>,
    child_count: usize,
    next_child_spec_identity: u64,
    construction_events: Vec<ConstructionEvent>,
    child_supervisors: Vec<*mut HewSupervisor>,
    child_supervisor_tokens: Vec<crate::lifetime::local_handles::HewLocalPidId>,
    child_supervisor_specs: Vec<Option<SupervisorChildSpec>>,
    retiring_children: Vec<Arc<crate::actor_native::NativeActorCompletion>>,
    pending_group_restart: Option<PendingGroupRestart>,
    /// The roles of the group restart still stopping them, published apart
    /// from `pending_group_restart` so a crash ruled while a dispatch holds
    /// the group still finds its role taken (spec 5.3, 5.4). Set as the group
    /// records its roles, and cleared, under the same lock, before it starts
    /// replacements, when it gives up and when the supervisor stops.
    taking: Option<Arc<GroupStop>>,
    /// Crash-hook answers of incarnations a group restart took while their
    /// hook ran, by actor id: the event that reports the crash, which finds
    /// no slot, rules by them (spec 5.3).
    taken_answers: Vec<(u64, c_int)>,
    /// A stop of this top-level supervisor that waits for the restart it
    /// met to settle (spec 5.3), with the program end it was held after: a
    /// later end applies it at once.
    stop_held: Option<u64>,
    restart_times: restart_history::RestartHistory,
    declarations: Vec<declaration::NativeDeclaration>,
    /// Only the initial invocation of a restartable set member may
    /// transfer its evaluated template keys to this actor slot.
    initial_member: Option<usize>,
    dispatching: bool,
    /// Wake queued member starts when the supervisor turn releases construction.
    starts: Arc<crate::wake::ReadinessRegistrations>,
    config_buf: *mut c_void,
    config_size: usize,
    config_drop_fn: Option<unsafe extern "C" fn(*mut c_void)>,
    native_code: Option<crate::code_owner::CodeRoot>,
}

// SAFETY: raw roster pointers are allocation identities, not transferable
// borrows. Every access occurs while the owning supervisor's mutex is held;
// destruction first closes external access and drains admitted operations.
unsafe impl Send for SupervisorRoster {}

impl SupervisorRoster {
    /// Append a nested role held by `child`.
    ///
    /// # Safety
    ///
    /// `child` is null or a live supervisor allocation.
    unsafe fn push_nested(
        &mut self,
        book: &RoleBook,
        child: *mut HewSupervisor,
        token: crate::lifetime::local_handles::HewLocalPidId,
        spec: Option<SupervisorChildSpec>,
    ) -> usize {
        let index = self.child_supervisors.len();
        book.declare(true, role_state(nested_policy(spec.as_ref())));
        self.child_supervisors.push(ptr::null_mut());
        self.child_supervisor_tokens
            .push(crate::lifetime::local_handles::HewLocalPidId::INVALID);
        self.child_supervisor_specs.push(spec);
        if !child.is_null() {
            // SAFETY: forwarded from this function's contract.
            // A new role holds no request to apply.
            // SAFETY: forwarded from this function's contract.
            let _ = unsafe { self.publish_nested(book, index, child, token) };
        }
        index
    }

    /// Whether nested role `index` is booked `temporary`, as one with no
    /// spec to rebuild it from is.
    fn nested_is_temporary(&self, index: usize) -> bool {
        self.child_supervisor_specs
            .get(index)
            .is_some_and(|spec| nested_policy(spec.as_ref()) == RESTART_TEMPORARY)
    }

    /// Publish `child` as the current incarnation of nested role `index`.
    ///
    /// # Safety
    ///
    /// `child` is a live supervisor allocation.
    #[must_use]
    unsafe fn publish_nested(
        &mut self,
        book: &RoleBook,
        index: usize,
        child: *mut HewSupervisor,
        token: crate::lifetime::local_handles::HewLocalPidId,
    ) -> role_book::Effects {
        self.child_supervisors[index] = child;
        self.child_supervisor_tokens[index] = token;
        let occupant = role_book::Occupant::Nested {
            token,
            // SAFETY: forwarded from this function's contract.
            book: Arc::clone(unsafe { &(*child).book }),
            // The completion `stopped` waits for, so a held request that
            // applies here names the end it waits on.
            target: crate::lifetime::local_handles::current_supervisor_completion(token).map(
                |completion| crate::actor_native::NativeWaitTarget {
                    completion,
                    actor: crate::lifetime::live_actors::ActorIncarnation::NONE,
                },
            ),
        };
        let slot = role_book::Slot::nested(u32::try_from(index).unwrap_or(u32::MAX));
        // A held role request applies to the incarnation installed here; the
        // caller ends it once the roster is unlocked.
        book.write(slot, role_book::Event::Installed(occupant))
    }

    /// Declare actor role `index` in `book`, with its restart kind and its
    /// child's `stop:` bound.
    fn declare_actor(book: &RoleBook, policy: c_int, stop_ns: i64) {
        book.declare(false, role_state(policy).with_stop_bound(stop_ns));
    }
}

// ---------------------------------------------------------------------------
// Supervisor struct
// ---------------------------------------------------------------------------

/// Supervisor managing a set of child actors.
pub struct HewSupervisor {
    /// Exact local-handle authority retained until supervisor teardown drains.
    handles: *const crate::lifetime::local_handles::LocalHandles,
    /// Direct stable identity for this exact supervisor allocation.
    local_pid_id: crate::lifetime::local_handles::HewLocalPidId,
    /// Source-declared supervisor type name when spawned natively (`Tree`, `Cache`).
    type_name: Option<String>,
    /// Gives reports that name for `self_actor`.
    actor_name: Option<crate::actor_names::SupervisorName>,
    strategy: c_int,
    max_restarts: u64,
    window_ns: u64,

    running: AtomicI32,
    /// Only the stable token reaches the program: the native construction
    /// owns this allocation, so a spent root may retire itself. A raw-ABI
    /// caller holds the pointer and keeps teardown authority.
    token_owned: bool,
    /// Private native construction permits calls through already started roles.
    /// This does not make the supervisor running for lifecycle observations.
    constructing: AtomicBool,
    /// Whether the body of a nested role made this supervisor, for the parent
    /// that ran it to adopt.
    built_in_nested_body: bool,
    /// Wait-free cancellation observation for public/hot read paths. The
    /// restart-timer control mirrors this state under its mutex only for timer
    /// wakeup and raw-borrow exclusion.
    cancelled: AtomicBool,
    /// Whether a group restart signal is queued for the self actor and not
    /// yet taken; see [`signal_group_restart`].
    group_signal_queued: AtomicBool,
    /// Shared cancellation and lifetime authority for delayed-restart threads.
    /// A timer holds an `Arc` lease from before spawn until its final raw
    /// supervisor access is complete; teardown cancels/wakes the control and
    /// waits for every lease to drain before reclaiming this allocation.
    restart_timers: Arc<RestartTimerControl>,
    /// Published once, by a start whose children may already be running.
    self_actor: AtomicPtr<HewActor>,
    /// Owns every mutable roster collection and its related count/config state.
    /// Any raw template read is converted to an owned restart snapshot while
    /// this lock is held; no spec-owned pointer crosses the guard boundary.
    roster: Mutex<SupervisorRoster>,

    /// Parent supervisor (set by `hew_supervisor_add_child_supervisor`).
    /// Children run, and read it, before the adoption that names it.
    parent: AtomicPtr<HewSupervisor>,
    /// Index of this supervisor in parent's `child_supervisors` vec.
    index_in_parent: AtomicUsize,
    /// Whether the role this supervisor holds in its parent is `temporary`,
    /// recorded when the parent adopts it so that a ruling made while the
    /// parent detaches or tears down the subtree never reads the parent.
    holds_temporary_role: AtomicBool,

    /// Completed restart cycles for Rust test observers and
    /// `hew_supervisor_get_child_wait`. Native role observers use retained
    /// wakers and re-check their selected slot after each notification.
    restart_epoch: (Mutex<u64>, Condvar),

    /// The ruling of every role this incarnation owns, shared with its
    /// identity and with the parent role that holds it. Role observers wait on
    /// its wakers.
    book: Arc<role_book::RoleBook>,
}

impl HewSupervisor {
    pub(crate) fn self_actor(&self) -> *mut HewActor {
        self.self_actor.load(Ordering::Acquire)
    }

    fn set_self_actor(&self, actor: *mut HewActor) {
        self.self_actor.store(actor, Ordering::Release);
    }

    fn parent(&self) -> *mut HewSupervisor {
        self.parent.load(Ordering::Acquire)
    }

    fn set_parent(&self, parent: *mut HewSupervisor) {
        self.parent.store(parent, Ordering::Release);
    }

    /// The role this supervisor holds in its parent. Read the parent first.
    fn index_in_parent(&self) -> usize {
        self.index_in_parent.load(Ordering::Acquire)
    }

    /// Whether a parent is still to adopt this supervisor, which until then
    /// looks like a root: a nested role's body is constructing it, or its own actor
    /// is held for the adoption. Read [`parent`](Self::parent) after this
    /// says no.
    fn awaits_adoption(&self) -> bool {
        // SAFETY: a live supervisor owns its published actor.
        match unsafe { self.self_actor().as_ref() } {
            None => self.built_in_nested_body,
            Some(actor) => {
                actor.actor_state.load(Ordering::Acquire) == HewActorState::Constructing as i32
            }
        }
    }

    #[cfg(test)]
    pub(crate) fn token(&self) -> crate::lifetime::local_handles::HewLocalPidId {
        self.local_pid_id
    }
}

#[derive(Default)]
struct RestartTimerState {
    cancelled: bool,
    /// Every restart armed and not yet taken: waiting on the wheel, or fired
    /// with its restart on the way to the supervisor.
    armed: Vec<ArmedRestart>,
    /// The arming the next restart takes. Each arming names one restart, so
    /// a restart a later ruling overtook finds nothing to take.
    next_arming: u64,
}

/// One armed restart: the crash record it owns, and the wheel entry that
/// fires it. The entry's pointer values are only passed back to the wheel's
/// generation-checked removal; they are never dereferenced.
struct ArmedRestart {
    record: FaultRecord,
    /// The spec identity of the role the restart brings back.
    identity: u64,
    arming: u64,
    /// The timer fired: its restart is in the supervisor's mailbox or
    /// construction buffer, or on the way there.
    fired: bool,
    wheel: usize,
    entry: usize,
    generation: u64,
}

/// The delayed restarts a supervisor has armed on the process wheel.
///
/// A timer carries the supervisor's token, not its address, and pins it when
/// it fires, so nothing a timer holds outlives the supervisor and teardown
/// never waits for one. The control alone owns each armed crash record until
/// one owner takes it under its lock: the restart the timer sends, or the
/// stop, group restart, retirement or cancellation that overtakes it. A
/// restart that was overtaken finds nothing to take.
pub(crate) struct RestartTimerControl {
    state: Mutex<RestartTimerState>,
}

impl RestartTimerControl {
    fn new() -> Self {
        Self {
            state: Mutex::new(RestartTimerState::default()),
        }
    }

    /// Cancel the armed restart of the role whose spec has `identity`: its
    /// crash stays unrecovered.
    fn cancel_role(&self, identity: u64) {
        self.settle_where(|armed| armed.identity == identity, FaultRuling::Unrecovered);
    }

    /// A group restart takes the role whose spec has `identity` over, and its
    /// return answers the armed crash: the timer neither restarts the role nor
    /// charges the budget, even once it has fired (spec 5.4).
    pub(super) fn absorb_role(&self, identity: u64) {
        self.settle_where(|armed| armed.identity == identity, FaultRuling::Handled);
    }

    /// Cancel every armed restart: no timer sends one after this returns, and
    /// each crash stays unrecovered.
    fn cancel(&self) {
        self.state.lock_or_recover().cancelled = true;
        self.settle_where(|_| true, FaultRuling::Unrecovered);
    }

    /// Take the restarts `matches` selects under the lock, settle their
    /// records after it, since a settlement may end a role whose stop takes a
    /// roster, and remove the wheel entries of those that had not fired.
    fn settle_where(&self, matches: impl Fn(&ArmedRestart) -> bool, ruling: FaultRuling) {
        let mut state = self.state.lock_or_recover();
        let (taken, kept): (Vec<_>, Vec<_>) = std::mem::take(&mut state.armed)
            .into_iter()
            .partition(matches);
        state.armed = kept;
        drop(state);
        for armed in taken {
            crate::exit_status::settle_supervised_fault(armed.record, ruling);
            if !armed.fired {
                armed.remove_from_wheel();
            }
        }
    }

    /// Mark the restart `arming` fired: true when it is still armed, so its
    /// timer sends it.
    fn fire(&self, arming: u64) -> bool {
        let mut state = self.state.lock_or_recover();
        if state.cancelled {
            return false;
        }
        state
            .armed
            .iter_mut()
            .find(|armed| armed.arming == arming)
            .is_some_and(|armed| !std::mem::replace(&mut armed.fired, true))
    }

    /// Take the fired restart `arming` of the role whose spec has `identity`,
    /// with the crash record it owns; `None` when something overtook it and
    /// settled that record.
    fn take(&self, identity: u64, arming: u64) -> Option<FaultRecord> {
        let mut state = self.state.lock_or_recover();
        let position = state.armed.iter().position(|armed| {
            armed.arming == arming && armed.identity == identity && armed.fired
        })?;
        Some(state.armed.swap_remove(position).record)
    }

    #[cfg(target_arch = "wasm32")]
    fn has_armed(&self) -> bool {
        self.state
            .lock_or_recover()
            .armed
            .iter()
            .any(|armed| !armed.fired)
    }

    #[cfg(test)]
    fn armed_for_test(&self) -> usize {
        self.state.lock_or_recover().armed.len()
    }

    /// Fire every armed restart now, as the wheel does when its delay passes.
    #[cfg(test)]
    fn elapse_for_test(&self) {
        let unfired: Vec<_> = self
            .state
            .lock_or_recover()
            .armed
            .iter()
            .filter(|armed| !armed.fired)
            .map(|armed| (armed.wheel, armed.entry, armed.generation))
            .collect();
        for (wheel, entry, generation) in unfired {
            // SAFETY: as in `ArmedRestart::remove_from_wheel`; removal hands
            // back the Box the wheel would pass to the callback.
            let data = unsafe {
                hew_timer_wheel_remove(
                    wheel as *mut HewTimerWheel,
                    entry as *mut HewTimerEntry,
                    generation,
                )
            };
            assert!(!data.is_null(), "the timer had not fired");
            // SAFETY: the removed Box is passed to the callback the wheel runs.
            unsafe { restart_wheel_elapsed(data) };
        }
    }

    /// Fire the one armed restart as far as its timer's claim, and return
    /// the rest of the firing: the send of the restart it now owes.
    #[cfg(test)]
    fn fire_unsent_for_test(&self) -> impl FnOnce() {
        let (wheel, entry, generation) = {
            let state = self.state.lock_or_recover();
            assert_eq!(state.armed.len(), 1, "one armed restart");
            let armed = &state.armed[0];
            (armed.wheel, armed.entry, armed.generation)
        };
        // SAFETY: as in `elapse_for_test`.
        let data = unsafe {
            hew_timer_wheel_remove(
                wheel as *mut HewTimerWheel,
                entry as *mut HewTimerEntry,
                generation,
            )
        };
        assert!(!data.is_null(), "the timer had not fired");
        // SAFETY: removal transferred the unique wheel-owned Box.
        let timer = unsafe { Box::from_raw(data.cast::<RestartWheelTimer>()) };
        assert!(
            timer.control.fire(timer.arming),
            "the restart was still armed"
        );
        move || send_fired_restart(&timer)
    }
}

impl ArmedRestart {
    fn remove_from_wheel(&self) {
        // SAFETY: the wheel lives for the process; the entry and generation
        // came from its schedule handle. The returned pointer is the boxed
        // payload only when removal won the race with firing.
        let data = unsafe {
            hew_timer_wheel_remove(
                self.wheel as *mut HewTimerWheel,
                self.entry as *mut HewTimerEntry,
                self.generation,
            )
        };
        if !data.is_null() {
            // SAFETY: removal transferred the unique wheel-owned Box.
            drop(unsafe { Box::from_raw(data.cast::<RestartWheelTimer>()) });
        }
    }
}

struct ClosedSupervisorAccess {
    control: Arc<crate::lifetime::local_handles::SupervisorControl>,
    handles: *const crate::lifetime::local_handles::LocalHandles,
}

#[cfg(all(test, not(target_arch = "wasm32")))]
mod native_test_hooks {
    use super::*;
    use std::cell::Cell;

    type SupervisorTestHook = Option<Arc<dyn Fn() + Send + Sync>>;

    static SUPERVISOR_ACCESS_HOOK: std::sync::OnceLock<Mutex<SupervisorTestHook>> =
        std::sync::OnceLock::new();
    static SUPERVISOR_CLOSE_HOOK: std::sync::OnceLock<Mutex<SupervisorTestHook>> =
        std::sync::OnceLock::new();
    static SUPERVISOR_TEARDOWN_HOOK: std::sync::OnceLock<Mutex<SupervisorTestHook>> =
        std::sync::OnceLock::new();
    static RESTART_SPEC_SNAPSHOT_HOOK: std::sync::OnceLock<Mutex<SupervisorTestHook>> =
        std::sync::OnceLock::new();
    static DYNAMIC_CHILD_RESERVED_HOOK: std::sync::OnceLock<Mutex<SupervisorTestHook>> =
        std::sync::OnceLock::new();

    pub(super) struct SupervisorTestHookGuard(
        &'static std::sync::OnceLock<Mutex<SupervisorTestHook>>,
    );

    impl Drop for SupervisorTestHookGuard {
        fn drop(&mut self) {
            *self.0.get_or_init(|| Mutex::new(None)).lock_or_recover() = None;
        }
    }

    pub(super) fn install_supervisor_access_hook_for_test(
        hook: Arc<dyn Fn() + Send + Sync>,
    ) -> SupervisorTestHookGuard {
        *SUPERVISOR_ACCESS_HOOK
            .get_or_init(|| Mutex::new(None))
            .lock_or_recover() = Some(hook);
        SupervisorTestHookGuard(&SUPERVISOR_ACCESS_HOOK)
    }

    pub(super) fn install_supervisor_close_hook_for_test(
        hook: Arc<dyn Fn() + Send + Sync>,
    ) -> SupervisorTestHookGuard {
        *SUPERVISOR_CLOSE_HOOK
            .get_or_init(|| Mutex::new(None))
            .lock_or_recover() = Some(hook);
        SupervisorTestHookGuard(&SUPERVISOR_CLOSE_HOOK)
    }

    pub(super) fn install_supervisor_teardown_hook_for_test(
        hook: Arc<dyn Fn() + Send + Sync>,
    ) -> SupervisorTestHookGuard {
        *SUPERVISOR_TEARDOWN_HOOK
            .get_or_init(|| Mutex::new(None))
            .lock_or_recover() = Some(hook);
        SupervisorTestHookGuard(&SUPERVISOR_TEARDOWN_HOOK)
    }

    pub(super) fn install_restart_spec_snapshot_hook_for_test(
        hook: Arc<dyn Fn() + Send + Sync>,
    ) -> SupervisorTestHookGuard {
        *RESTART_SPEC_SNAPSHOT_HOOK
            .get_or_init(|| Mutex::new(None))
            .lock_or_recover() = Some(hook);
        SupervisorTestHookGuard(&RESTART_SPEC_SNAPSHOT_HOOK)
    }

    pub(super) fn install_dynamic_child_reserved_hook_for_test(
        hook: Arc<dyn Fn() + Send + Sync>,
    ) -> SupervisorTestHookGuard {
        *DYNAMIC_CHILD_RESERVED_HOOK
            .get_or_init(|| Mutex::new(None))
            .lock_or_recover() = Some(hook);
        SupervisorTestHookGuard(&DYNAMIC_CHILD_RESERVED_HOOK)
    }

    pub(super) fn run_supervisor_access_hook_for_test() {
        if let Some(hook) = SUPERVISOR_ACCESS_HOOK
            .get_or_init(|| Mutex::new(None))
            .lock_or_recover()
            .clone()
        {
            hook();
        }
    }

    pub(super) fn run_supervisor_close_hook_for_test() {
        if let Some(hook) = SUPERVISOR_CLOSE_HOOK
            .get_or_init(|| Mutex::new(None))
            .lock_or_recover()
            .clone()
        {
            hook();
        }
    }

    pub(super) fn run_supervisor_teardown_hook_for_test() {
        if let Some(hook) = SUPERVISOR_TEARDOWN_HOOK
            .get_or_init(|| Mutex::new(None))
            .lock_or_recover()
            .clone()
        {
            hook();
        }
    }

    pub(super) fn run_restart_spec_snapshot_hook_for_test() {
        if let Some(hook) = RESTART_SPEC_SNAPSHOT_HOOK
            .get_or_init(|| Mutex::new(None))
            .lock_or_recover()
            .clone()
        {
            hook();
        }
    }

    pub(super) fn run_dynamic_child_reserved_hook_for_test() {
        if let Some(hook) = DYNAMIC_CHILD_RESERVED_HOOK
            .get_or_init(|| Mutex::new(None))
            .lock_or_recover()
            .clone()
        {
            hook();
        }
    }

    thread_local! {
        pub(super) static FAIL_NEXT_SUPERVISOR_ACCESS_CLOSE: Cell<bool> = const { Cell::new(false) };
    }

    pub(super) fn take_fail_next_supervisor_access_close() -> bool {
        FAIL_NEXT_SUPERVISOR_ACCESS_CLOSE.with(|slot| slot.replace(false))
    }

    /// Test-only: make the next delayed-restart arm refuse, as a failed timer
    /// thread spawn does. Process-global, unlike the thread-local hooks above: the
    /// arm runs on the scheduler worker that dispatched the crash.
    pub(super) static FAIL_DELAYED_RESTART_ARM: AtomicBool = AtomicBool::new(false);

    pub(super) fn should_fail_delayed_restart_arm() -> bool {
        FAIL_DELAYED_RESTART_ARM.load(Ordering::Acquire)
    }
}

#[cfg(any(not(test), target_arch = "wasm32"))]
mod native_test_hooks {
    #[inline]
    pub(super) fn run_supervisor_close_hook_for_test() {}
    #[inline]
    pub(super) fn run_supervisor_teardown_hook_for_test() {}
    #[inline]
    pub(super) fn run_restart_spec_snapshot_hook_for_test() {}
    #[inline]
    pub(super) fn run_dynamic_child_reserved_hook_for_test() {}
    #[inline]
    pub(super) fn take_fail_next_supervisor_access_close() -> bool {
        false
    }
    #[inline]
    pub(super) fn should_fail_delayed_restart_arm() -> bool {
        false
    }
}

#[cfg(all(test, not(target_arch = "wasm32")))]
use native_test_hooks::run_supervisor_access_hook_for_test;
#[cfg(all(test, not(target_arch = "wasm32")))]
use native_test_hooks::{
    install_dynamic_child_reserved_hook_for_test, install_restart_spec_snapshot_hook_for_test,
    install_supervisor_access_hook_for_test, install_supervisor_close_hook_for_test,
    install_supervisor_teardown_hook_for_test, SupervisorTestHookGuard, FAIL_DELAYED_RESTART_ARM,
    FAIL_NEXT_SUPERVISOR_ACCESS_CLOSE,
};
use native_test_hooks::{
    run_dynamic_child_reserved_hook_for_test, run_restart_spec_snapshot_hook_for_test,
    run_supervisor_close_hook_for_test, run_supervisor_teardown_hook_for_test,
    should_fail_delayed_restart_arm, take_fail_next_supervisor_access_close,
};

/// Close admission immediately; the teardown claim retains allocation ownership
/// while its suspended constructor releases pins before their final drain.
unsafe fn begin_supervisor_access_close(
    sup: *mut HewSupervisor,
) -> Option<(
    Arc<crate::lifetime::local_handles::SupervisorControl>,
    *const crate::lifetime::local_handles::LocalHandles,
)> {
    // SAFETY: callers provide a live allocation created by `hew_supervisor_new`;
    // copy scalars without creating a whole-supervisor reference.
    let (handles, token) = unsafe { ((*sup).handles, (*sup).local_pid_id) };
    // SAFETY: the handle authority outlives every registered supervisor control.
    let handles = unsafe { handles.as_ref() }?;
    let control = handles.supervisor_control_for_raw(token, sup)?;
    // Cancellation waits behind any roster publisher that acquired its lock
    // first. Later publishers refuse it, so this observer snapshot is final.
    request_supervisor_shutdown(sup);
    let won_close = control.begin_close();
    handles.retire_supervisor_route(&control);
    if won_close {
        run_supervisor_close_hook_for_test();
    }
    Some((control, std::ptr::from_ref(handles)))
}

#[cfg(not(target_arch = "wasm32"))]
unsafe fn close_supervisor_access(sup: *mut HewSupervisor) -> Option<ClosedSupervisorAccess> {
    if take_fail_next_supervisor_access_close() {
        return None;
    }
    // SAFETY: the caller retains the allocation through admission closure/drain.
    let (control, handles) = unsafe { begin_supervisor_access_close(sup) }?;
    control.wait_for_pins();
    Some(ClosedSupervisorAccess { control, handles })
}

unsafe fn begin_supervisor_teardown(
    sup: *mut HewSupervisor,
) -> Option<crate::lifetime::local_handles::SupervisorTeardownLease> {
    // SAFETY: callers provide a live allocation created by `hew_supervisor_new`.
    let handles = unsafe { (*sup).handles };
    // SAFETY: cleanup retains this authority until admitted teardown leases drain.
    unsafe { handles.as_ref() }?.begin_supervisor_teardown()
}

fn finish_supervisor_reclamation(access: &ClosedSupervisorAccess) {
    access.control.finish_terminal();
    // SAFETY: the runtime remains installed while supervisor reclamation runs.
    unsafe { &*access.handles }.remove_supervisor_control(&access.control);
}

/// Circuit breaker configuration and state for a child.
#[derive(Debug)]
struct CircuitBreakerState {
    /// Circuit breaker state: CLOSED, OPEN, or `HALF_OPEN`.
    state: c_int,
    /// Maximum crashes allowed within `window_secs` before opening.
    max_crashes: u32,
    /// Time window in seconds for tracking crashes.
    window_secs: u32,
    /// Cooldown period in seconds before transitioning from OPEN to `HALF_OPEN`.
    cooldown_secs: u32,
    /// Timestamp when circuit was opened (monotonic nanoseconds).
    opened_at_ns: u64,
    /// Crash statistics for this child.
    crash_stats: *mut crate::crash::CrashStats,
    /// Decision history, bounded by the configured threshold rather than the
    /// diagnostic crash log's fixed eight entries.
    crash_times: std::collections::VecDeque<u64>,
}

impl Default for CircuitBreakerState {
    fn default() -> Self {
        Self {
            state: 0, // HEW_CIRCUIT_BREAKER_CLOSED
            max_crashes: 0,
            window_secs: 0,
            cooldown_secs: 60,
            opened_at_ns: 0,
            // SAFETY: crash::hew_crash_stats_new returns valid pointer.
            crash_stats: unsafe { crate::crash::hew_crash_stats_new() },
            crash_times: std::collections::VecDeque::new(),
        }
    }
}

impl CircuitBreakerState {
    fn release_stats(&mut self) {
        if !self.crash_stats.is_null() {
            // SAFETY: crash_stats was created by hew_crash_stats_new.
            unsafe { crate::crash::hew_crash_stats_free(self.crash_stats) };
            self.crash_stats = ptr::null_mut();
        }
    }
}

impl Drop for CircuitBreakerState {
    fn drop(&mut self) {
        self.release_stats();
    }
}

/// Per-role restart delay state, shared by actors, sets and nested supervisors.
///
/// A role restarts without delay unless its own or its supervisor's `backoff`
/// selects a positive initial delay; a zero `initial_ns` never arms a deadline.
#[derive(Debug, Default)]
struct RestartBackoff {
    initial_ns: u64,
    maximum_ns: u64,
    delay_ns: u64,
    next_restart_time_ns: u64,
    published: bool,
}

impl RestartBackoff {
    /// A zero `initial_ns` restarts without delay.
    fn configured(initial_ns: u64, maximum_ns: u64) -> Self {
        Self {
            initial_ns,
            maximum_ns,
            ..Self::default()
        }
    }

    /// Whether this role delays its restarts.
    const fn selected(&self) -> bool {
        self.initial_ns > 0
    }

    fn advance(&mut self, now_ns: u64, window_ns: u64) {
        if !self.selected() {
            return;
        }
        // Publication replaces the pending deadline with the start of healthy
        // execution. Downtime must not reset the per-role exponent.
        let healthy = self.published
            && self.delay_ns > 0
            && now_ns.saturating_sub(self.next_restart_time_ns) >= window_ns;
        self.delay_ns = if self.delay_ns == 0 || healthy {
            self.initial_ns
        } else {
            self.delay_ns.saturating_mul(2).min(self.maximum_ns)
        };
        self.next_restart_time_ns = now_ns.saturating_add(self.delay_ns);
        self.published = false;
    }

    fn published(&mut self) {
        if self.selected() {
            self.next_restart_time_ns = monotonic_time_ns();
            self.published = true;
        }
    }
}

/// Internal owned copy of a child spec.
#[derive(Debug)]
struct InternalChildSpec {
    /// Monotonic identity for this exact roster entry. A restart snapshots it
    /// under `roster` and rechecks it before publishing, so a concurrent
    /// swap-remove cannot redirect a completed spawn into another child's slot.
    identity: u64,
    /// Metadata revision for non-template callback fields. Restarts validate
    /// it with `identity` so a lifecycle/init setter cannot be lost to a late
    /// publication from an earlier snapshot.
    revision: u64,
    /// This supervisor ruled against restarting the role: budget exhausted, a
    /// `temporary`/`transient` policy decline, a tripped breaker, or an
    /// on-crash hook answering `Kill`. Mirrors `SupervisorChildSpec::spent` for
    /// nested roles, and makes an empty slot classify Dead instead of
    /// Transient. Set only by `mark_child_spec_spent`.
    spent: bool,
    name: *mut c_char,
    /// Immutable, reference-counted template generation. Restart clones this
    /// Arc under `roster`, then may call the user/codegen clone callback
    /// without holding a supervisor lock. A concurrent setter installs a new
    /// generation, while the old allocation remains alive until every restart
    /// snapshot releases its lease.
    state_template: Arc<ChildStateTemplate>,
    dispatch: Option<HewDispatchFn>,
    sys_dispatch: Option<HewSysDispatchFn>,
    restart_policy: c_int,
    /// Graceful stop deadline in nanoseconds; zero terminates at once and
    /// `-1` has no bound.
    stop_ns: i64,
    mailbox_capacity: c_int,
    overflow: c_int,
    coalesce_match_fn: Option<mailbox::HewCoalesceMatchFn>,
    coalesce_fallback: c_int,
    message_drop_fn: Option<mailbox::HewMessageDropFn>,
    backoff: RestartBackoff,
    /// Circuit breaker state for this child.
    circuit_breaker: CircuitBreakerState,
    /// Copied from `HewChildSpec::cycle_capable` and forwarded into
    /// `HewActorOpts` for every restart.
    cycle_capable: c_int,
    /// Codegen-emitted lifecycle wrapper that runs the child actor's `init()` /
    /// `#[on(start)]` hooks. Copied from `HewChildSpec::lifecycle_fn` at spec
    /// registration (so the INITIAL supervised spawn fires it inside
    /// `add_child_spec`), and re-applied by every restart path. `None` means
    /// the actor has no lifecycle hook and the spawn fires no wrapper.
    lifecycle_fn: Option<HewLifecycleFn>,
    /// Per-child init thunk (the init-closure restart model). When `Some`,
    /// `restart_child_from_spec` calls `init_fn(config)` to PRODUCE a fresh,
    /// independently-owned actor state on the initial spawn and every restart,
    /// instead of cloning/byte-copying `init_state`. `init_state`/
    /// `init_state_size` are left NULL/0 in this mode. Copied from
    /// `HewChildSpec::init_fn` at spec registration so the initial supervised
    /// spawn (inside `add_child_spec`) uses the thunk.
    init_fn: Option<HewChildInitFn>,
    /// Borrowed pointer to the supervisor's `config_buf`, passed to `init_fn` on
    /// every call. The supervisor owns the allocation (freed once at teardown);
    /// this spec never frees it. `null` for a const-only thunk.
    config: *mut c_void,
    /// The native declared-child incarnation source. When `Some`, the adapter
    /// re-runs the child's init arguments against `config` and publishes a
    /// complete actor itself, so this restart path registers no state, no
    /// dispatch and no lifecycle wrapper of its own.
    native_spawn: Option<HewNativeChildSpawnFn>,
    /// The declaration owning a live set member, and its restart keys.
    member: Option<usize>,
    replay: Option<Arc<member::MemberConfig>>,
}

/// Begin one declared child invocation. The caller retains config and output
/// storage through final suspension and destroys the returned LLVM frame before
/// releasing the coroutine state. A synchronous adapter returns null after
/// publishing its ordinary private status into `state`.
pub type HewNativeChildSpawnFn = unsafe extern "C-unwind" fn(
    crate::lifetime::local_handles::HewLocalPidId,
    *const c_void,
    *mut crate::lifetime::local_handles::HewLocalPidId,
    *mut *mut crate::fault::HewFault,
    *mut crate::coro_state::HewCoroState,
) -> *mut c_void;

/// One state-drop descriptor shared by every immutable template generation.
/// The setter may arrive after the initial generation was constructed; an
/// atomic function word lets the eventual last allocation owner observe it
/// without mutating or replacing an Arc generation.
#[derive(Debug)]
struct ChildStateDropDescriptor {
    function: Mutex<Option<unsafe extern "C" fn(*mut c_void)>>,
}

impl ChildStateDropDescriptor {
    fn new() -> Self {
        Self {
            function: Mutex::new(None),
        }
    }

    fn store(&self, function: unsafe extern "C" fn(*mut c_void)) {
        *self.function.lock_or_recover() = Some(function);
    }

    fn load(&self) -> Option<unsafe extern "C" fn(*mut c_void)> {
        *self.function.lock_or_recover()
    }
}

/// The allocation retained by one or more immutable template generations.
#[derive(Debug)]
struct ChildStateTemplateAllocation {
    state: *mut c_void,
    size: usize,
    /// True only after a clone callback produced this allocation. Legacy
    /// byte-copy templates deliberately own wrapper bytes but not typed fields.
    owns_typed_fields: bool,
    state_drop: Arc<ChildStateDropDescriptor>,
}

// SAFETY: the allocation is immutable after construction. Clone callbacks
// receive only a const pointer; destruction occurs after the final Arc lease.
unsafe impl Send for ChildStateTemplateAllocation {}
// SAFETY: same immutable-allocation/final-Arc argument as the Send impl above.
unsafe impl Sync for ChildStateTemplateAllocation {}

impl Drop for ChildStateTemplateAllocation {
    fn drop(&mut self) {
        if self.state.is_null() {
            return;
        }
        if self.owns_typed_fields {
            if let Some(drop_fn) = self.state_drop.load() {
                // SAFETY: a successful state clone produced an independently
                // owned allocation for this exact actor-state layout.
                unsafe { drop_fn(self.state) };
            }
        }
        // SAFETY: every template wrapper is allocated by the sized-block
        // allocator or a clone callback whose contract requires sized-block
        // output.
        unsafe { crate::mem::buf_free(self.state) }; // ALLOCATOR-PAIRING: GlobalAlloc
        self.state = ptr::null_mut();
    }
}

/// Immutable template metadata published atomically under `roster`.
#[derive(Debug)]
struct ChildStateTemplate {
    /// Explicit unsafe caller contract: typed fields are externally owned and
    /// remain live for every alias, including deferred actor reclamation.
    /// Without this contract, a drop callback still requires clone/init.
    borrows_typed_fields: bool,
    allocation: Arc<ChildStateTemplateAllocation>,
    clone_fn: Option<actor::HewStateCloneFn>,
}

impl InternalChildSpec {
    fn release_name(&mut self) {
        if !self.name.is_null() {
            // SAFETY: the spec owns its name allocated with cstr_strdup.
            unsafe { crate::mem::buf_free(self.name.cast::<c_void>()) }; // ALLOCATOR-PAIRING: GlobalAlloc
            self.name = ptr::null_mut();
        }
    }
}

impl Drop for InternalChildSpec {
    fn drop(&mut self) {
        self.release_name();
    }
}

impl Default for InternalChildSpec {
    fn default() -> Self {
        Self {
            identity: 0,
            revision: 1,
            spent: false,
            name: ptr::null_mut(),
            state_template: Arc::new(ChildStateTemplate {
                borrows_typed_fields: false,
                allocation: Arc::new(ChildStateTemplateAllocation {
                    state: ptr::null_mut(),
                    size: 0,
                    owns_typed_fields: false,
                    state_drop: Arc::new(ChildStateDropDescriptor::new()),
                }),
                clone_fn: None,
            }),
            dispatch: None,
            sys_dispatch: None,
            restart_policy: RESTART_PERMANENT,
            stop_ns: -1,
            mailbox_capacity: -1,
            overflow: OVERFLOW_DROP_NEW,
            coalesce_match_fn: None,
            coalesce_fallback: OVERFLOW_DROP_NEW,
            message_drop_fn: None,
            native_spawn: None,
            member: None,
            replay: None,
            backoff: RestartBackoff::default(),
            circuit_breaker: CircuitBreakerState::default(),
            cycle_capable: 0,
            lifecycle_fn: None,
            init_fn: None,
            config: ptr::null_mut(),
        }
    }
}

impl std::fmt::Debug for HewSupervisor {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("HewSupervisor")
            .field("strategy", &self.strategy)
            .finish_non_exhaustive()
    }
}

// SAFETY: runtime-callable roster access is serialized by `roster`;
// remaining mutable fields are either atomic, supervisor-actor-owned, or used
// only during exclusive construction/teardown.
unsafe impl Send for HewSupervisor {}
// SAFETY: shared runtime access follows the same field-level authority model;
// no roster reference is created before acquiring `roster`.
unsafe impl Sync for HewSupervisor {}

// ---------------------------------------------------------------------------
// Internal helpers
// ---------------------------------------------------------------------------

/// Get supervisor time in nanoseconds from the virtual driver clock or the
/// threaded process's shared monotonic epoch.
fn monotonic_time_ns() -> u64 {
    if crate::driver::hew_test_driver_active() {
        // Supervisor backoff must share the driver's virtual clock. The
        // process-wide host monotonic epoch remains the threaded-mode clock.
        // SAFETY: the runtime clock entrypoint has no preconditions.
        unsafe { hew_now_ms() }.saturating_mul(1_000_000)
    } else {
        crate::monotonic::monotonic_ns()
    }
}

/// Count restarts within the sliding window.
fn restart_within_window(window_ns: u64, history: &restart_history::RestartHistory) -> u64 {
    history.recent(crate::clock::runtime_now_ns(), window_ns)
}
fn record_restart(history: &mut restart_history::RestartHistory, max_restarts: u64) {
    history.record(crate::clock::runtime_now_ns(), max_restarts);
}

/// Resolve the supervisor's own actor id for trace attribution. Returns `0`
/// when the supervisor has no backing actor yet (pre-start). Read-only; used
/// only to tag emitted supervisor lifecycle events.
fn supervisor_actor_id(sup: *mut HewSupervisor) -> u64 {
    // SAFETY: callers keep the supervisor live for this scalar read.
    let self_actor = unsafe { (*sup).self_actor() };
    if self_actor.is_null() {
        0
    } else {
        // SAFETY: self_actor belongs to the live supervisor for the duration
        // of this dispatch.
        unsafe { (*self_actor).id }
    }
}

/// Escalate a failure to the parent supervisor, transferring `record` to it.
///
/// Sends a [`HewSysMsg::ChildSupervisorEscalated`] signal carrying this
/// supervisor's index in the parent's `child_supervisors` vec. Its own typed
/// variant, not a `ChildCrashed` retagged by a negative index.
///
/// Returns whether the parent ACCEPTED the escalation. A null parent actor, an
/// un-representable index, or a refused send all mean the record reached no new
/// authority — the caller must settle it `Unrecovered` rather than treat the
/// attempt as a recovery.
///
/// # Safety
///
/// `sup.parent` must be non-null and point to a valid `HewSupervisor`.
fn escalate_to_parent(sup: *mut HewSupervisor, record: FaultRecord) -> bool {
    // SAFETY: caller guarantees the child and its non-null parent edge remain
    // live through this synchronous notification; copy only scalar fields.
    let (parent, index_in_parent) = unsafe { ((*sup).parent(), (*sup).index_in_parent()) };
    let Ok(supervisor_index) = u32::try_from(index_in_parent) else {
        eprintln!(
            "[supervisor] refusing to escalate: child-supervisor index {index_in_parent} exceeds u32"
        );
        return false;
    };
    let event = ChildSupervisorEscalation {
        supervisor_index,
        // SAFETY: the child remains live throughout escalation.
        child_token: unsafe { (*sup).local_pid_id },
        fault_record: record.as_raw(),
        declared: escalation_is_declared(sup),
        exit_state: HewActorState::Crashed as c_int,
        // Child-supervisor escalation: no single trap code applies to the
        // subtree-restart-budget exhaustion that triggered this escalation.
        // Use the honest unknown value rather than fabricating a signal number.
        crash_code: 0,
    };
    // SAFETY: caller keeps `sup` live while this scalar tracing id is copied.
    let sup_actor_id = supervisor_actor_id(sup);
    // SAFETY: the child retains its parent through this synchronous handoff.
    let accepted = unsafe { admit_child_event(parent, ConstructionEvent::Escalated(event)) };
    #[cfg(test)]
    order_hooks::hit(order_hooks::Point::EscalationSent, parent as usize);

    // Observability (read-only side effect, AFTER the escalation decision and
    // dispatch): record that this supervisor escalated to its parent. Never
    // gates control flow.
    crate::tracing::record_supervisor_event(
        sup_actor_id,
        crate::tracing::SPAN_SUPERVISOR_ESCALATE,
        i32::try_from(index_in_parent).unwrap_or(i32::MAX),
    );
    accepted
}

/// Check if circuit breaker allows restart for a child.
#[expect(
    clippy::match_same_arms,
    reason = "CLOSED and HALF_OPEN have same logic but different semantic meaning"
)]
fn circuit_breaker_should_restart(spec: &mut InternalChildSpec, sup_actor_id: u64) -> bool {
    // If circuit breaker is not configured (max_crashes == 0), always allow restart
    if spec.circuit_breaker.max_crashes == 0 {
        return true;
    }

    let now_ns = monotonic_time_ns();

    match spec.circuit_breaker.state {
        0 => {
            // HEW_CIRCUIT_BREAKER_CLOSED
            // Always allow restart when closed
            true
        }
        1 => {
            // HEW_CIRCUIT_BREAKER_OPEN
            let cooldown_ns =
                u64::from(spec.circuit_breaker.cooldown_secs).wrapping_mul(1_000_000_000);
            if now_ns.wrapping_sub(spec.circuit_breaker.opened_at_ns) >= cooldown_ns {
                // Transition to half-open for probe restart
                spec.circuit_breaker.state = 2; // HEW_CIRCUIT_BREAKER_HALF_OPEN
                                                // Observability (AFTER the OPEN → HALF_OPEN transition).
                crate::tracing::record_supervisor_event(
                    sup_actor_id,
                    crate::tracing::SPAN_SUPERVISOR_CIRCUIT_HALF_OPEN,
                    0,
                );
                true
            } else {
                false
            }
        }
        2 => {
            // HEW_CIRCUIT_BREAKER_HALF_OPEN
            // Allow one probe restart
            true
        }
        _ => false,
    }
}

/// Update circuit breaker state after a crash.
fn circuit_breaker_record_crash(spec: &mut InternalChildSpec, signal: i32, sup_actor_id: u64) {
    let now_ns = monotonic_time_ns();
    circuit_breaker_record_crash_at(&mut spec.circuit_breaker, signal, sup_actor_id, now_ns);
}

fn circuit_breaker_record_crash_at(
    breaker: &mut CircuitBreakerState,
    signal: i32,
    sup_actor_id: u64,
    now_ns: u64,
) {
    // Record crash in statistics
    if !breaker.crash_stats.is_null() {
        // SAFETY: crash_stats was created by hew_crash_stats_new.
        unsafe {
            crate::crash::hew_crash_stats_record(breaker.crash_stats, signal, now_ns);
        }
    }

    if breaker.max_crashes == 0 {
        return;
    }

    let threshold = usize::try_from(breaker.max_crashes).unwrap_or(usize::MAX);
    let window_ns = u64::from(breaker.window_secs) * 1_000_000_000;
    while breaker
        .crash_times
        .front()
        .is_some_and(|stamp| now_ns.wrapping_sub(*stamp) > window_ns)
        || breaker.crash_times.len() >= threshold
    {
        breaker.crash_times.pop_front();
    }
    breaker.crash_times.push_back(now_ns);

    match breaker.state {
        0 => {
            // HEW_CIRCUIT_BREAKER_CLOSED
            let recent_count = breaker.crash_times.len();
            if recent_count >= threshold {
                breaker.state = 1; // HEW_CIRCUIT_BREAKER_OPEN
                breaker.opened_at_ns = now_ns;
                // Observability (AFTER the CLOSED → OPEN transition).
                crate::tracing::record_supervisor_event(
                    sup_actor_id,
                    crate::tracing::SPAN_SUPERVISOR_CIRCUIT_OPEN,
                    i32::try_from(recent_count).unwrap_or(i32::MAX),
                );
            }
        }
        2 => {
            // HEW_CIRCUIT_BREAKER_HALF_OPEN
            // Probe restart failed, go back to open
            breaker.state = 1; // HEW_CIRCUIT_BREAKER_OPEN
            breaker.opened_at_ns = now_ns;
            // Observability (AFTER the HALF_OPEN → OPEN transition).
            crate::tracing::record_supervisor_event(
                sup_actor_id,
                crate::tracing::SPAN_SUPERVISOR_CIRCUIT_OPEN,
                0,
            );
        }
        _ => {
            // Already open, no state change needed
        }
    }
}

#[cfg(all(test, not(target_arch = "wasm32")))]
#[path = "../../../proofs/runtime_protocols/src/circuit_breaker_properties.rs"]
mod failure_properties;

/// Update circuit breaker state after a successful restart.
fn circuit_breaker_record_success(spec: &mut InternalChildSpec, sup_actor_id: u64) {
    if spec.circuit_breaker.state == 2 {
        // HEW_CIRCUIT_BREAKER_HALF_OPEN
        // Probe restart succeeded, close the circuit
        spec.circuit_breaker.state = 0; // HEW_CIRCUIT_BREAKER_CLOSED
                                        // Observability (AFTER the HALF_OPEN → CLOSED transition).
        crate::tracing::record_supervisor_event(
            sup_actor_id,
            crate::tracing::SPAN_SUPERVISOR_CIRCUIT_CLOSE,
            0,
        );
    }
}

/// Check if enough time has passed for a delayed restart.
fn restart_delay_allows_restart(spec: &InternalChildSpec) -> bool {
    if spec.backoff.next_restart_time_ns == 0 {
        return true;
    }
    let now_ns = monotonic_time_ns();
    now_ns >= spec.backoff.next_restart_time_ns
}

/// Advance a declared restart delay after a failed replacement spawn.
fn apply_restart_backoff(spec: &mut InternalChildSpec) {
    spec.backoff.advance(monotonic_time_ns(), u64::MAX);
}

struct RestartWheelTimer {
    control: Arc<RestartTimerControl>,
    identity: u64,
    arming: u64,
    supervisor: crate::lifetime::local_handles::HewLocalPidId,
}

/// Send the fired restart `arming` to `sup`; false when it no longer takes one.
fn send_delayed_restart(sup: *mut HewSupervisor, child_identity: u64, arming: u64) -> bool {
    // SAFETY: the caller's supervisor pin keeps `sup` live.
    unsafe {
        let self_actor = (*sup).self_actor();
        if (*sup).cancelled.load(Ordering::Acquire)
            || (*sup).running.load(Ordering::Acquire) == 0
            || self_actor.is_null()
        {
            return false;
        }
        let event = DelayedRestartEvent {
            child_identity,
            arming,
        };
        actor::send_system_message(
            self_actor,
            HewSysMsg::DelayedRestart,
            (&raw const event).cast::<c_void>().cast_mut(),
            std::mem::size_of::<DelayedRestartEvent>(),
        )
    }
}

/// Send a restart its timer marked fired. A refused send attempts no
/// restart: the crash stays unrecovered, unless something overtook the
/// restart first and settled it.
fn send_fired_restart(timer: &RestartWheelTimer) {
    let sent = crate::lifetime::local_handles::pin_current_supervisor(timer.supervisor)
        .is_some_and(|pin| send_delayed_restart(pin.supervisor(), timer.identity, timer.arming));
    if !sent {
        if let Some(record) = timer.control.take(timer.identity, timer.arming) {
            crate::exit_status::settle_supervised_fault(record, FaultRuling::Unrecovered);
        }
    }
}

unsafe extern "C" fn restart_wheel_elapsed(data: *mut c_void) {
    // SAFETY: the wheel owns exactly one Box while linked or collected for
    // firing; cancellation reclaims it only by removing a linked entry.
    let timer = unsafe { Box::from_raw(data.cast::<RestartWheelTimer>()) };
    if timer.control.fire(timer.arming) {
        send_fired_restart(&timer);
    }
}

/// Arm a delayed restart on `wheel`, transferring `record` to the timer. A
/// role is armed only while it has no restart armed: the role must have come
/// back, through the restart a stop, a group or the take settled, to crash
/// again.
fn arm_restart_timer(
    control: &Arc<RestartTimerControl>,
    wheel: *mut HewTimerWheel,
    supervisor: crate::lifetime::local_handles::HewLocalPidId,
    child_identity: u64,
    delay: Duration,
    record: FaultRecord,
) -> bool {
    if wheel.is_null() {
        return false;
    }
    // The entry is recorded under the lock, so a timer that fires at once
    // finds it, and a cancellation cannot pass between the arm and the record.
    let mut state = control.state.lock_or_recover();
    if state.cancelled {
        return false;
    }
    let arming = state.next_arming;
    state.next_arming += 1;
    let data = Box::into_raw(Box::new(RestartWheelTimer {
        control: Arc::clone(control),
        identity: child_identity,
        arming,
        supervisor,
    }));
    let delay_ms = u64::try_from(delay.as_millis()).unwrap_or(u64::MAX - 1);
    // SAFETY: the process wheel outlives this timer; `data` stays owned by
    // the wheel until firing or generation-checked removal.
    let handle = unsafe {
        hew_timer_wheel_schedule_handle(wheel, delay_ms, restart_wheel_elapsed, data.cast())
    };
    if handle.entry.is_null() {
        drop(state);
        // SAFETY: no wheel entry took ownership.
        drop(unsafe { Box::from_raw(data) });
        return false;
    }
    debug_assert!(
        !state
            .armed
            .iter()
            .any(|armed| armed.identity == child_identity),
        "role {child_identity} is armed twice"
    );
    state.armed.push(ArmedRestart {
        record,
        identity: child_identity,
        arming,
        fired: false,
        wheel: wheel as usize,
        entry: handle.entry as usize,
        generation: handle.generation,
    });
    drop(state);
    true
}

/// Arm a delayed restart on the process wheel, transferring `record` to the
/// supervisor's timer control. A refused arm means no restart will be
/// attempted, so the caller settles the record `Unrecovered`. Once armed, the
/// record is settled by whichever takes the restart first: the
/// `DelayedRestart` its timer sends, or what overtakes it.
fn schedule_delayed_restart(
    sup: *mut HewSupervisor,
    child_identity: u64,
    delay: Duration,
    record: FaultRecord,
) -> bool {
    // Test-only: refuse the arm, the state a refusing wheel leaves behind.
    if should_fail_delayed_restart_arm() {
        return false;
    }
    // SAFETY: the caller keeps `sup` live through the arm.
    let (control, token) = unsafe { (Arc::clone(&(*sup).restart_timers), (*sup).local_pid_id) };
    arm_restart_timer(
        &control,
        crate::timer_periodic::global_wheel(),
        token,
        child_identity,
        delay,
        record,
    )
}

/// Publish a completed restart after the new child is stored in its slot.
fn notify_restart(sup: *mut HewSupervisor) {
    {
        // SAFETY: callers keep `sup` live through this inline-field access.
        let (lock, cv) = unsafe { &(*sup).restart_epoch };
        let mut count = lock.lock_or_recover();
        *count += 1;
        cv.notify_all();
    }
    // SAFETY: callers keep the supervisor live through the notification.
    unsafe { &(*sup).book }.wake();
}

/// Wake observers when a role becomes terminal without a completed restart.
fn wake_restart_waiters(sup: *mut HewSupervisor) {
    {
        // SAFETY: callers keep `sup` live through this inline-field access.
        let (lock, cv) = unsafe { &(*sup).restart_epoch };
        let _epoch = lock.lock_or_recover();
        cv.notify_all();
    }
    // SAFETY: callers keep the supervisor live through the notification.
    unsafe { &(*sup).book }.wake();
}

fn load_child_slot(sup: *mut HewSupervisor, index: usize) -> *mut HewActor {
    // SAFETY: callers keep `sup` live for this synchronous lookup.
    let roster = unsafe { &(*sup).roster }.lock_or_recover();
    roster
        .children
        .get(index)
        .copied()
        .unwrap_or(ptr::null_mut())
}

/// Store `child` in actor role `index`, or empty the role for a null `child`.
fn store_child_slot(sup: *mut HewSupervisor, index: usize, child: *mut HewActor) {
    // SAFETY: callers keep the supervisor allocation live.
    let mut roster = unsafe { &(*sup).roster }.lock_or_recover();
    let Some(slot) = roster.children.get_mut(index) else {
        return;
    };
    let previous = std::mem::replace(slot, child);
    let role = role_book::Slot::actor(u32::try_from(index).unwrap_or(u32::MAX));
    // SAFETY: as above; the roster kept `previous` live until now, and the
    // caller keeps `child` live.
    let book = unsafe { &(*sup).book };
    if !previous.is_null() && previous != child {
        // SAFETY: as above.
        book.write(
            role,
            role_book::Event::Vacated(unsafe { actor_occupant(previous) }, None),
        );
    }
    if !child.is_null() && previous != child {
        // SAFETY: as above.
        let _ = unsafe { publish_actor(book, role, child) };
    }
}

/// Take the child actor role `index` holds, emptying the role.
fn take_child_slot(sup: *mut HewSupervisor, index: usize) -> *mut HewActor {
    let child = load_child_slot(sup, index);
    store_child_slot(sup, index, ptr::null_mut());
    child
}

/// Detach the current slot for one stable spec identity, with the child's
/// stop bound. The identity lookup and null publication are indivisible with
/// dynamic swap-remove. A vacant slot yields a null child. `None` leaves
/// the slot to a terminal crash already reported to this supervisor.
fn take_child_slot_by_identity(
    sup: *mut HewSupervisor,
    identity: u64,
) -> Option<(*mut HewActor, i64, Option<child_stop::StopBound>)> {
    // SAFETY: every caller keeps the supervisor live for this synchronous
    // operation; `roster` is the roster authority.
    let mut roster = unsafe { &(*sup).roster }.lock_or_recover();
    let Some(index) = roster
        .child_specs
        .iter()
        .position(|candidate| candidate.identity == identity)
    else {
        return Some((ptr::null_mut(), 0, None));
    };
    let child = roster.children[index];
    let mut taken = None;
    if !child.is_null() {
        // The group restarts this role: it returns until its replacement is
        // installed, and `stopped` follows the child it stops. A temporary
        // role, one whose requested stop its restart kind does not bring
        // back, or one whose crash hook answered GiveUp, is stopped with the
        // group and not started again (spec 5.2, 5.3).
        let slot = role_book::Slot::actor(u32::try_from(index).unwrap_or(u32::MAX));
        // SAFETY: callers keep `sup` live; the roster keeps `child` live.
        let book = unsafe { &(*sup).book };
        // A completed incarnation has already sent its end event. If its own
        // crash is still pending, that event must take the slot and charge
        // the budget. A crash hook still running can join this stop (spec 5.3).
        // SAFETY: the roster retains this incarnation until we detach it.
        let actor = unsafe { &*child };
        if actor
            .native_completion()
            .is_some_and(|end| end.is_finished())
            && book.read(|roles| {
                roles
                    .get(slot)
                    .is_some_and(role_book::RoleState::fault_pending)
            })
        {
            return None;
        }
        let child_id = actor.id;
        let gave_up = roster
            .taken_answers
            .iter()
            .any(|&(id, action)| id == child_id && action == CRASH_ACTION_GIVE_UP);
        let stays_down = roster.child_specs[index].restart_policy == RESTART_TEMPORARY
            || gave_up
            || book.read(|roles| roles.get(slot).is_some_and(role_book::RoleState::declined));
        let outcome = if stays_down {
            roster.child_specs[index].spent = true;
            role_book::Outcome::Declined
        } else {
            role_book::Outcome::Restart
        };
        taken = book.write(slot, role_book::Event::GroupStop(outcome)).stop;
        // SAFETY: as above.
        book.write(
            slot,
            role_book::Event::Vacated(unsafe { actor_occupant(child) }, None),
        );
    }
    roster.children[index] = ptr::null_mut();
    let stop_ns = roster.child_specs[index].stop_ns;
    if roster.child_specs[index].spent {
        let replay = roster.retire_member(index);
        drop(roster);
        drop(replay);
    }
    Some((child, stop_ns, taken))
}

/// Take over the bound of a stop of actor role `index`'s occupant already
/// under way, before a teardown detaches it.
fn take_role_stop(sup: *mut HewSupervisor, index: usize) -> Option<child_stop::StopBound> {
    // SAFETY: callers keep `sup` live.
    unsafe { &(*sup).book }
        .write(
            role_book::Slot::actor(u32::try_from(index).ok()?),
            role_book::Event::StopTaken,
        )
        .stop
}

/// The `stop:` bound of actor role `index`'s declaration, in nanoseconds;
/// negative for none.
fn child_stop_ns(sup: *mut HewSupervisor, index: usize) -> i64 {
    // SAFETY: callers keep `sup` live.
    unsafe { &(*sup).roster }
        .lock_or_recover()
        .child_specs
        .get(index)
        .map_or(-1, |spec| spec.stop_ns)
}

/// Cancel the armed restart of actor role `index`: a role request settled it
/// (QL2), so the role is spent and its crash stays unrecovered.
///
/// # Safety
///
/// `sup` is live.
pub(super) unsafe fn cancel_armed_restart(sup: *mut HewSupervisor, slot: Slot) {
    // SAFETY: forwarded from this function's contract.
    let owner = unsafe { &*sup };
    let identity = {
        let roster = owner.roster.lock_or_recover();
        // A member may have retired since the request was ruled.
        owner.book.read(|roles| {
            roles.get(slot)?;
            if slot.nested {
                let spec = roster.child_supervisor_specs.get(slot.index as usize)?;
                Some(spec.as_ref()?.identity)
            } else {
                Some(roster.child_specs.get(slot.index as usize)?.identity)
            }
        })
    };
    if let Some(identity) = identity {
        mark_child_spec_spent(sup, identity);
        // SAFETY: as above.
        unsafe { &(*sup).restart_timers }.cancel_role(identity);
    }
}

/// Write `event` to the actor or nested supervisor role whose spec has
/// `identity`, if it is still declared. A request the role held for this
/// ruling is applied with it: a stop that met the crash before its restart
/// delay was armed cancels that restart.
pub(super) fn rule_spec(sup: *mut HewSupervisor, identity: u64, event: role_book::Event) {
    // SAFETY: callers keep `sup` live; roster then book.
    let roster = unsafe { &(*sup).roster }.lock_or_recover();
    let slot = roster
        .child_specs
        .iter()
        .position(|candidate| candidate.identity == identity)
        .map(|index| role_book::Slot::actor(u32::try_from(index).unwrap_or(u32::MAX)))
        .or_else(|| {
            roster
                .child_supervisor_specs
                .iter()
                .position(|spec| spec.as_ref().is_some_and(|spec| spec.identity == identity))
                .map(|index| role_book::Slot::nested(u32::try_from(index).unwrap_or(u32::MAX)))
        });
    let Some(slot) = slot else {
        return;
    };
    // SAFETY: as above.
    let effects = unsafe { &(*sup).book }.write(slot, event);
    drop(roster);
    role::apply_effects(sup, slot, effects);
}

/// Attach admission to the same end the role observes before exposing the actor.
///
/// # Safety
///
/// The caller holds the roster lock and keeps `child` live.
unsafe fn publish_actor(
    book: &RoleBook,
    slot: role_book::Slot,
    child: *mut HewActor,
) -> role_book::Effects {
    // SAFETY: the roster protects the actor and its mailbox.
    if let Some(mailbox) = unsafe {
        (*child)
            .mailbox
            .cast::<crate::mailbox::HewMailbox>()
            .as_ref()
    } {
        mailbox.attach_supervisor(&book.end);
    }
    // SAFETY: the actor is still live under the same guard.
    book.write(
        slot,
        role_book::Event::Installed(unsafe { actor_occupant(child) }),
    )
}

/// The incarnation `child` is, as a role book records it.
///
/// # Safety
///
/// The caller keeps `child` live.
pub(super) unsafe fn actor_occupant(child: *mut HewActor) -> role_book::Occupant {
    // SAFETY: forwarded from this function's contract.
    let actor = unsafe { crate::lifetime::live_actors::ActorIncarnation::of(child) };
    role_book::Occupant::Actor {
        actor,
        // SAFETY: as above.
        target: unsafe { &*child }
            .native_completion()
            .cloned()
            .map(|completion| crate::actor_native::NativeWaitTarget { completion, actor }),
    }
}

/// The child an end event took from its slot, with the native hook's ruling
/// and whether its role's book ruled it gone.
struct TakenChild {
    child: *mut HewActor,
    identity: u64,
    native_action: Option<i32>,
    gone: bool,
}

/// Detach the incarnation an end event names, in one roster transaction with
/// the role's `Vacated` write.
fn take_child_slot_for_event(
    sup: *mut HewSupervisor,
    index: usize,
    actor_id: u64,
    end: crate::internal::types::ActorEndReason,
    crash_code: c_int,
) -> Option<TakenChild> {
    // SAFETY: dispatcher keeps `sup` live; the guard makes event validation,
    // stable-spec capture, and slot detachment one roster transaction.
    let mut guard = unsafe { &(*sup).roster }.lock_or_recover();
    let roster = &mut *guard;
    let child = roster.children.get(index).copied()?;
    if child.is_null() {
        return None;
    }
    // SAFETY: the non-null roster slot owns the actor for this critical section.
    let child_ref = unsafe { &*child };
    if child_ref.id != actor_id {
        return None;
    }
    let native_action = child_ref
        .native
        .as_ref()
        .and_then(crate::actor_native::NativeActor::crash_action);
    let identity = roster.child_specs.get(index)?.identity;
    let slot = role_book::Slot::actor(u32::try_from(index).ok()?);
    // SAFETY: the dispatcher keeps `sup` live.
    let book = unsafe { &(*sup).book };
    // The role is ruled by the request its end began with, not by a fault
    // that followed it (spec 5.10.3, rule 1): its book holds that ruling.
    let gone = book.read(|roles| roles.get(slot).is_some_and(role_book::RoleState::declined));
    let ended = crate::monitor::TerminalMonitorReason::new(end, crash_code);
    // SAFETY: the roster keeps `child` live.
    book.write(
        slot,
        role_book::Event::Vacated(unsafe { actor_occupant(child) }, Some(ended)),
    );
    roster.children[index] = ptr::null_mut();
    Some(TakenChild {
        child,
        identity,
        native_action,
        gone,
    })
}

/// Stop this supervisor, notify waiters, and escalate `record` to the parent if
/// there is one.
///
/// Every caller reaches here because this supervisor could NOT recover a child
/// fault: restart budget exhausted, the child was not restartable, or the
/// restart itself returned no child.
///
/// The returned ruling distinguishes the two outcomes that look alike from
/// here. With a parent that ACCEPTS the escalation, recovery authority moves up
/// the tree and the record is provisional — the parent's ruling settles it. A
/// parent that is stopped, closed, or absent accepted nothing, so the record
/// reached no new authority and is `Unrecovered`. A non-null parent POINTER is
/// not a recovery; a delivered escalation is a transfer.
fn stop_and_maybe_escalate(sup: *mut HewSupervisor, record: FaultRecord) -> FaultRuling {
    // The subtree is the parent's to rule on from here: a crash below that
    // this stopping supervisor can no longer rule on, a pending restart's
    // among them, joins the escalation.
    // SAFETY: callers keep the allocation live for these scalar reads.
    if unsafe { !(*sup).parent().is_null() } {
        // SAFETY: as above.
        crate::exit_status::hand_over_subtree(unsafe { (*sup).local_pid_id }, record);
    }
    // A tree whose owner already asked it to stop failed its recovery because
    // of that stop, as when `stop(sup)` cancels a restart's construction. The
    // fault stays unrecovered, but the tree did not fail the program.
    // SAFETY: callers keep the allocation live.
    let stop_requested = unsafe { &(*sup).book }.ending().is_some();
    // A supervisor that gives up ends as a crash: its role is ruled so.
    begin_supervisor_end(sup, crate::actor_native::EndCause::Crash);
    // SAFETY: callers keep the allocation live through cancellation.
    publish_supervisor_cancellation(sup);
    // SAFETY: callers keep the allocation live through these field operations.
    unsafe { (*sup).running.store(0, Ordering::Release) };
    notify_restart(sup);
    // SAFETY: callers keep the supervisor allocation live through escalation.
    if unsafe { (*sup).parent().is_null() } {
        // A supervisor detached from a `temporary` role is stopped by the
        // parent that detached it, and its give-up was declared: it neither
        // stops itself nor fails the program.
        if !escalation_is_declared(sup) {
            // A token-owned root has no parent to retire it, so it starts its
            // own teardown, as `stop(sup)` would. Otherwise nothing closes the
            // tree before process shutdown, and `stopped(sup)` and the final
            // drain wait on each other. A raw-ABI owner still holds the
            // pointer and releases it with `hew_supervisor_stop`.
            // SAFETY: callers keep the allocation live for these scalar reads.
            let (token_owned, token) = unsafe { ((*sup).token_owned, (*sup).local_pid_id) };
            if token_owned {
                let _ = stop_local_supervisor(token);
                // A failed top-level tree is a failed program (HEW-SPEC-2026
                // §5.9.2): it asks to stop, as a failed `main` does.
                if !stop_requested {
                    crate::program_end::request_for_failed_tree();
                }
            }
        }
        return escalation_ruling(sup, false);
    }
    escalation_ruling(sup, escalate_to_parent(sup, record))
}

/// The ruling on `sup`'s escalation, which a parent took when `delivered`.
/// One that no parent took is accepted when `sup`'s role was declared to stay
/// down, as that parent's ruling would have been, and is otherwise
/// unrecovered.
fn escalation_ruling(sup: *mut HewSupervisor, delivered: bool) -> FaultRuling {
    if delivered {
        FaultRuling::Escalated
    } else if escalation_is_declared(sup) {
        FaultRuling::Accepted
    } else {
        FaultRuling::Unrecovered
    }
}

/// Whether `sup` holds a `temporary` role, which the program declared never
/// comes back. Recorded at adoption, so it holds after a detach too.
pub(super) fn escalation_is_declared(sup: *mut HewSupervisor) -> bool {
    // SAFETY: callers keep `sup` live; the flag is its own atomic field.
    unsafe { (*sup).holds_temporary_role.load(Ordering::Acquire) }
}

/// Make `parent` the owner of `child`'s role `index`, and record whether that
/// role is `temporary`.
///
/// # Safety
///
/// Both are live, and the caller holds `parent`'s roster, from which it read
/// `temporary`, so no other adoption of `child` races this one.
pub(super) unsafe fn adopt_nested_edge(
    child: *mut HewSupervisor,
    parent: *mut HewSupervisor,
    index: usize,
    temporary: bool,
) {
    // SAFETY: forwarded from this function's contract.
    unsafe {
        (*child)
            .holds_temporary_role
            .store(temporary, Ordering::Release);
        // The index is in place before the parent that gives it a meaning.
        (*child).index_in_parent.store(index, Ordering::Release);
        (*child).set_parent(parent);
    }
}

/// Retain a nested supervisor's completion among `sup`'s retiring children,
/// and return it.
fn retain_nested_completion(
    sup: *mut HewSupervisor,
    token: crate::lifetime::local_handles::HewLocalPidId,
) -> Option<Arc<crate::actor_native::NativeActorCompletion>> {
    let completion = crate::lifetime::local_handles::current_supervisor_completion(token)?;
    retain_child_completion(sup, Arc::clone(&completion));
    Some(completion)
}

fn retain_child_completion(
    sup: *mut HewSupervisor,
    completion: Arc<crate::actor_native::NativeActorCompletion>,
) {
    // SAFETY: the caller owns a live parent throughout its roster update.
    let mut roster = unsafe { &(*sup).roster }.lock_or_recover();
    roster
        .retiring_children
        .retain(|pending| !pending.is_finished());
    if !completion.is_finished()
        && !roster
            .retiring_children
            .iter()
            .any(|pending| Arc::ptr_eq(pending, &completion))
    {
        roster.retiring_children.push(completion);
    }
}

mod child;
mod child_stop;
mod crash;
mod declaration;
#[cfg(all(test, not(target_arch = "wasm32")))]
mod escalation_order_tests;
mod lifecycle;
mod member;
#[cfg(all(test, not(target_arch = "wasm32")))]
mod member_order_tests;
mod native;
#[cfg(test)]
pub(crate) mod order_hooks;
mod restart;
mod role;
mod role_book;
#[cfg(all(test, not(target_arch = "wasm32")))]
mod taken_role_order_tests;
#[cfg(all(test, not(target_arch = "wasm32")))]
mod temporary_role_order_tests;
pub(crate) use role_book::{Event, Occupant, RoleBook, RoleView, Slot, TreeEnd};
pub(crate) mod roots;
mod teardown;

pub use child::*;
#[cfg(not(target_arch = "wasm32"))]
pub(crate) use crash::free_supervisor_resources;
pub use crash::hew_supervisor_handle_crash;
pub use declaration::*;
pub use lifecycle::*;
pub use member::*;
pub use native::*;
pub(crate) use restart::*;
pub use role::*;
pub(crate) use teardown::*;
