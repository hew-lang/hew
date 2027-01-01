//! Supervisor tree for Hew actors.
//!
//! Implements event-driven supervision with three restart strategies
//! (one-for-one, one-for-all, rest-for-one) and sliding-window restart
//! tracking.

use std::ffi::{c_char, c_int, c_void};
use std::ptr;
use std::sync::atomic::{AtomicBool, AtomicPtr, Ordering};
use std::sync::{Arc, Condvar, Mutex};

use crate::actor::{self, HewActor};
use crate::internal::types::{HewActorState, HewDispatchFn};
use crate::mailbox_header::HewSysMsg;
use crate::set_last_error;
#[cfg(not(target_arch = "wasm32"))]
use crate::util::CondvarExt;
use crate::util::MutexExt;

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
            .enumerate()
            .filter(|(index, _)| {
                let spec = &roster.child_specs[*index];
                !(spec.spent && spec.member.is_some())
            })
            .map(|(index, child)| {
                let spec = &roster.child_specs[index];
                let name = child_name(spec.name, &format!("child[{index}]"));
                let restarts = spec.crashes;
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
            .nested
            .iter()
            .filter_map(|nested| {
                crate::lifetime::local_handles::pin_current_supervisor(nested.token)
            })
            .collect::<Vec<_>>();
        (child_rows, nested)
    };

    rows.extend(child_rows);
    for child in nested {
        append_supervisor_rows(rows, child.supervisor(), depth + 1);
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
/// `restarts` is the lifetime count `append_supervisor_rows` shows too, not the
/// restarts its budget counts.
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
            .enumerate()
            .filter(|(index, _)| {
                let spec = &roster.child_specs[*index];
                !(spec.spent && spec.member.is_some())
            })
            .map(|(index, _child)| {
                let spec = &roster.child_specs[index];
                let name = child_name(spec.name, &format!("child[{index}]"));
                let restarts = u64::from(spec.crashes);
                (name, restarts)
            })
            .collect::<Vec<_>>();
        let nested = roster
            .nested
            .iter()
            .filter_map(|nested| {
                crate::lifetime::local_handles::pin_current_supervisor(nested.token)
            })
            .collect::<Vec<_>>();
        (child_rows, nested)
    };

    for (child, restarts) in child_rows {
        rows.push((supervisor_label.clone(), child, restarts));
    }
    for child in nested {
        append_restart_rows(rows, child.supervisor());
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
/// C ABI: `u8`.
#[repr(u8)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ChildSlotReason {
    /// `tag = Live`; reason field unused.
    Ok = 0,
    /// Slot transiently null mid-restart.
    Restarting = 1,
    /// Exponential-backoff window not yet elapsed.
    BackoffDelay = 2,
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

/// Restart strategies: which children a failure restarts.
pub const STRATEGY_ONE_FOR_ONE: c_int = 0;
pub const STRATEGY_ONE_FOR_ALL: c_int = 1;
pub const STRATEGY_REST_FOR_ONE: c_int = 2;

/// Restart policies. `pub` for the same reason as the strategy constants:
/// codegen names them when emitting `HewNativeChildSpec.restart_policy` from a
/// supervisor bootstrap.
pub const RESTART_PERMANENT: c_int = 0;
pub const RESTART_TRANSIENT: c_int = 1;
pub const RESTART_TEMPORARY: c_int = 2;

/// Which ends bring back a child declared with `policy` (spec 5.2): a
/// permanent child always, a transient one unless it stopped, and a temporary
/// one never. A transient set member that is terminated retires too (§5.1).
fn returns(policy: c_int, member: bool) -> crate::supervision::Returns {
    use crate::supervision::Returns;
    match policy {
        RESTART_PERMANENT => Returns {
            stopped: true,
            terminated: true,
            crashed: true,
        },
        RESTART_TRANSIENT => Returns {
            stopped: false,
            terminated: !member,
            crashed: true,
        },
        _ => Returns::NEVER,
    }
}

// ── CrashAction return tags (M-4) ─────────────────────────────────────────
//
// The child's drained native hook returns a tag in `std.failure.CrashAction`
// declaration order. GiveUp spends the role; Escalate transfers the failure;
// Restart applies the ordinary child policy and budget.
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

/// Readiness survives mailbox closure so the unique teardown owner can drain
/// a cancelled constructor without relying on another supervisor dispatch.
#[derive(Default)]
struct ConstructionReadiness {
    ready: Mutex<bool>,
    changed: Condvar,
}

impl ConstructionReadiness {
    fn raise(&self) {
        *self.ready.lock_or_recover() = true;
        self.changed.notify_one();
    }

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
        let sup = unsafe { &*sup };
        let _ = writeln!(
            out,
            "{label}: cancelled={} constructing={} building={}; its tree and roster follow",
            sup.cancelled.load(Ordering::Acquire),
            sup.constructing.load(Ordering::Acquire),
            sup.builder.is_busy(),
        );
        emit(std::mem::take(&mut out));
        // A thread that stopped with one of these locks held is what the dump
        // is for: the caller gives up on this reader rather than wait with it.
        emit(
            sup.book
                .tree
                .read(|forest| format!("{label}: {forest:?}\n")),
        );
        let roster = sup.roster.lock_or_recover();
        let _ = writeln!(
            out,
            "{label}: retiring={} retiring_settled={}",
            roster.retiring_children.len(),
            roster
                .retiring_children
                .iter()
                .filter(|child| child.completion.is_settled())
                .count(),
        );
        drop(roster);
        emit(out);
    }
}

// ---------------------------------------------------------------------------
// Child spec
// ---------------------------------------------------------------------------

/// What a nested role is built from.
pub(crate) struct SupervisorChildSpec {
    spawn: HewNativeChildSpawnFn,
    config: *const c_void,
    identity: u64,
    /// Nested supervisors carry no separate deadline; their children do.
    stop_ns: i64,
    spent: bool,
}

/// One nested supervisor's role.
pub(crate) struct NestedRole {
    /// The supervisor in the role, or `INVALID` while it is empty.
    token: crate::lifetime::local_handles::HewLocalPidId,
    spec: SupervisorChildSpec,
}

/// All mutable child, nested-supervisor, set, restart-budget, and child-config
/// state. Keeping this data inside the mutex makes unlocked roster mutation
/// unrepresentable and prevents a whole-`HewSupervisor` reference from
/// aliasing concurrent raw roster updates.
pub(crate) struct SupervisorRoster {
    /// The actor in each role. An actor leaves its slot under this lock before
    /// it can be freed, so a pointer in one is always live.
    children: Vec<*mut HewActor>,
    child_specs: Vec<InternalChildSpec>,
    last_identity: u64,
    nested: Vec<NestedRole>,
    /// Children no role holds that have yet to finish.
    retiring_children: Vec<RetiringChild>,
    declarations: Vec<declaration::NativeDeclaration>,
    /// Only the initial invocation of a restartable set member may
    /// transfer its evaluated template keys to this actor slot.
    initial_member: Option<usize>,
    config_buf: *mut c_void,
    config_drop_fn: Option<unsafe extern "C" fn(*mut c_void)>,
    native_code: Option<crate::code_owner::CodeRoot>,
}

impl Default for SupervisorRoster {
    fn default() -> Self {
        Self {
            children: Vec::new(),
            child_specs: Vec::new(),
            last_identity: 0,
            nested: Vec::new(),
            retiring_children: Vec::new(),
            declarations: Vec::new(),
            initial_member: None,
            config_buf: ptr::null_mut(),
            config_drop_fn: None,
            native_code: None,
        }
    }
}

// SAFETY: raw roster pointers are allocation identities, not transferable
// borrows. Every access occurs while the owning supervisor's mutex is held;
// destruction first closes external access and drains admitted operations.
unsafe impl Send for SupervisorRoster {}

/// A child no role holds that has yet to finish: one that has ended, or a
/// replacement that came too late for its role and is stopping.
#[derive(Clone)]
struct RetiringChild {
    token: crate::lifetime::local_handles::HewLocalPidId,
    completion: Arc<crate::actor_native::NativeActorCompletion>,
}

impl SupervisorRoster {
    /// Empty `slot` when it still holds the incarnation `token`.
    fn vacate(&mut self, slot: Slot, token: crate::lifetime::local_handles::HewLocalPidId) {
        let index = slot.index as usize;
        if slot.nested {
            if let Some(nested) = self.nested.get_mut(index) {
                if nested.token == token {
                    nested.token = crate::lifetime::local_handles::HewLocalPidId::INVALID;
                }
            }
        } else if let Some(child) = self.children.get_mut(index) {
            // SAFETY: a pointer in a slot is live.
            if unsafe { child.as_ref() }.is_some_and(|child| child.local_pid_id == token) {
                *child = ptr::null_mut();
            }
        }
    }

    /// Have the supervisor's teardown see `token`, a child no role holds, to
    /// its end.
    fn retire(
        &mut self,
        token: crate::lifetime::local_handles::HewLocalPidId,
        completion: &Arc<crate::actor_native::NativeActorCompletion>,
    ) {
        self.retiring_children
            .retain(|pending| !pending.completion.is_finished());
        if !completion.is_finished()
            && !self
                .retiring_children
                .iter()
                .any(|pending| Arc::ptr_eq(&pending.completion, completion))
        {
            self.retiring_children.push(RetiringChild {
                token,
                completion: Arc::clone(completion),
            });
        }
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
    window_ns: u64,
    /// Its construction still owns it. Changed under the roster lock.
    constructing: AtomicBool,
    /// Its end was decided: nothing more is built. Set under the roster lock
    /// while it is being constructed.
    cancelled: AtomicBool,
    /// The replacements its restarts asked for.
    builder: builder::Builder,
    /// Published once, by a start whose children may already be running.
    self_actor: AtomicPtr<HewActor>,
    /// Owns every mutable roster collection and its related count/config state.
    /// Any raw template read is converted to an owned restart snapshot while
    /// this lock is held; no spec-owned pointer crosses the guard boundary.
    roster: Mutex<SupervisorRoster>,

    /// Its own end, which carries its place in the supervisor above it.
    completion: Arc<crate::actor_native::NativeActorCompletion>,
    /// The roles this incarnation owns, shared with its identity and with the
    /// parent role that holds it.
    book: Arc<role_book::RoleBook>,
}

impl HewSupervisor {
    pub(crate) fn self_actor(&self) -> *mut HewActor {
        self.self_actor.load(Ordering::Acquire)
    }

    fn set_self_actor(&self, actor: *mut HewActor) {
        self.self_actor.store(actor, Ordering::Release);
    }

    /// Its role in the supervisor above it, or `None` for a top-level one.
    fn place(&self) -> Option<&Seat> {
        self.completion.seat.get()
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

    thread_local! {
        pub(super) static FAIL_NEXT_SUPERVISOR_ACCESS_CLOSE: Cell<bool> = const { Cell::new(false) };
    }

    pub(super) fn take_fail_next_supervisor_access_close() -> bool {
        FAIL_NEXT_SUPERVISOR_ACCESS_CLOSE.with(|slot| slot.replace(false))
    }
}

#[cfg(any(not(test), target_arch = "wasm32"))]
mod native_test_hooks {
    #[inline]
    pub(super) fn run_supervisor_close_hook_for_test() {}
    #[inline]
    pub(super) fn run_supervisor_teardown_hook_for_test() {}
    #[inline]
    pub(super) fn take_fail_next_supervisor_access_close() -> bool {
        false
    }
}

#[cfg(all(test, not(target_arch = "wasm32")))]
use native_test_hooks::run_supervisor_access_hook_for_test;
#[cfg(all(test, not(target_arch = "wasm32")))]
use native_test_hooks::{
    install_supervisor_access_hook_for_test, install_supervisor_close_hook_for_test,
    install_supervisor_teardown_hook_for_test, SupervisorTestHookGuard,
    FAIL_NEXT_SUPERVISOR_ACCESS_CLOSE,
};
use native_test_hooks::{
    run_supervisor_close_hook_for_test, run_supervisor_teardown_hook_for_test,
    take_fail_next_supervisor_access_close,
};

/// Close admission immediately; the teardown claim retains allocation ownership
/// while its suspended constructor releases pins before their final drain.
unsafe fn begin_supervisor_access_close(
    sup: *mut HewSupervisor,
) -> Option<(
    Arc<crate::lifetime::local_handles::SupervisorControl>,
    *const crate::lifetime::local_handles::LocalHandles,
)> {
    // SAFETY: callers provide a live supervisor allocation;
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

fn finish_supervisor_reclamation(access: &ClosedSupervisorAccess) {
    access.control.finish_terminal();
    // SAFETY: the runtime remains installed while supervisor reclamation runs.
    unsafe { &*access.handles }.remove_supervisor_control(&access.control);
}

/// One actor role's restart facts.
#[derive(Debug)]
struct InternalChildSpec {
    /// Monotonic identity for this exact roster entry. A restart snapshots it
    /// under `roster` and rechecks it before publishing, so a slot reused by a
    /// later set member never receives an earlier member's replacement.
    identity: u64,
    /// The role does not come back.
    spent: bool,
    name: *mut c_char,
    /// Crashes of this role so far, reported beside it in supervision dumps.
    crashes: u32,
    restart_policy: c_int,
    /// Graceful stop deadline in nanoseconds; zero terminates at once and
    /// `-1` has no bound.
    stop_ns: i64,
    /// Borrowed from the supervisor, which frees it once at teardown.
    config: *mut c_void,
    /// Re-runs the child's init arguments against `config` and returns a
    /// complete actor. Taken when a set member retires.
    native_spawn: Option<HewNativeChildSpawnFn>,
    /// The declared interface a remote service names, read while no
    /// incarnation runs.
    dispatch: Option<HewDispatchFn>,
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

mod builder;
mod child;
mod child_stop;
#[cfg(not(target_arch = "wasm32"))]
mod crash;
mod declaration;
mod executor;
#[cfg(all(test, not(target_arch = "wasm32")))]
mod executor_tests;
mod lifecycle;
mod member;
#[cfg(all(test, not(target_arch = "wasm32")))]
mod member_order_tests;
mod native;
#[cfg(test)]
pub(crate) mod order_hooks;
#[cfg(all(test, not(target_arch = "wasm32")))]
mod pin_order_tests;
mod role;
mod role_book;
pub(crate) mod roots;
mod seat;
mod teardown;
#[cfg(all(test, not(target_arch = "wasm32")))]
mod teardown_tests;
#[cfg(all(test, not(target_arch = "wasm32")))]
pub(crate) mod test_tree;
mod tree;

use builder::Builder;
pub(crate) use child_stop::StopBound;
pub(crate) use role_book::{Occupant, RoleBook, RoleView, Slot};
pub(crate) use seat::{
    actor_ended, answer_of, publish_crash, supervisor_ended, Arrivals, Berth, Seat,
};
use tree::Orders;
pub(crate) use tree::Tree;
pub(crate) use tree::{
    any_restart, cut_restarts, foreground_returns, orders_issued, orders_under_way, program_end,
    reset as reset_trees, restarting_faults, resume_restarts, write_reports, CutRestarts,
    Membership,
};

pub use child::*;
#[cfg(not(target_arch = "wasm32"))]
pub(crate) use crash::free_supervisor_resources;
pub use declaration::*;
pub use lifecycle::*;
pub use member::*;
pub use native::*;
pub use role::*;
pub(crate) use teardown::*;
