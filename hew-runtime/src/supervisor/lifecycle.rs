//! Supervisor creation, start/stop and crash-notification entry points.
#[allow(
    clippy::wildcard_imports,
    reason = "submodule split from a single large file; re-exports its parent scope"
)]
use super::*;

pub(crate) fn notify_child_supervisor_stopped(
    parent: crate::lifetime::local_handles::HewLocalPidId,
    slot: u32,
    child: crate::lifetime::local_handles::HewLocalPidId,
) {
    let Some(pin) = crate::lifetime::local_handles::pin_current_supervisor(parent) else {
        return;
    };
    let event = ChildSupervisorStopped {
        supervisor_index: slot,
        child_token: child,
    };
    // SAFETY: the parent pin retains the target through event admission.
    unsafe {
        admit_child_event(pin.supervisor(), ConstructionEvent::Stopped(event));
    }
}

/// Settle the exact record of a delivered event after cancellation.
unsafe fn settle_stopped_child_event(kind: HewSysMsg, data: *mut c_void, data_size: usize) {
    let mut ruling = FaultRuling::Unrecovered;
    let record = if data.is_null() {
        None
    } else {
        match kind {
            HewSysMsg::ChildStopped | HewSysMsg::ChildCrashed
                if data_size >= std::mem::size_of::<ChildEvent>() =>
            {
                // SAFETY: the privileged system envelope has this typed size.
                let event = unsafe { &*data.cast::<ChildEvent>() };
                if event.declared {
                    ruling = FaultRuling::Accepted;
                }
                Some(event.fault_record)
            }
            HewSysMsg::ChildSupervisorEscalated
                if data_size >= std::mem::size_of::<ChildSupervisorEscalation>() =>
            {
                // SAFETY: the privileged system envelope has this typed size.
                let event = unsafe { &*data.cast::<ChildSupervisorEscalation>() };
                if event.declared {
                    ruling = FaultRuling::Accepted;
                }
                Some(event.fault_record)
            }
            // A delayed restart's record stays with its supervisor's timer
            // control, which settles it when the supervisor is cancelled.
            _ => None,
        }
    };
    if let Some(record) = record
        .map(FaultRecord::from_raw)
        .filter(|record| record.is_some())
    {
        crate::exit_status::settle_supervised_fault(record, ruling);
    }
}

/// Release the recovery responsibility of a signal discarded before dispatch.
///
/// The message envelope clears this callback when its dispatch adapter takes
/// ownership; accepted transfers therefore keep their ordinary ruling path.
///
/// # Safety
/// `data` must be null or point to `data_size` readable bytes from the system
/// message producer. Typed payload reads check their required size.
pub(crate) unsafe extern "C" fn discard_child_event(
    kind: i32,
    data: *mut c_void,
    data_size: usize,
) {
    let Some(kind) = HewSysMsg::from_raw(kind) else {
        return;
    };
    // SAFETY: the exclusive envelope retains the copied payload for this call.
    unsafe { settle_stopped_child_event(kind, data, data_size) };
}

/// Apply the parent's ordinary ruling to one nested-supervisor escalation.
unsafe fn dispatch_child_supervisor_escalated(
    sup: *mut HewSupervisor,
    data: *mut c_void,
    data_size: usize,
) {
    if data.is_null() || data_size < std::mem::size_of::<ChildSupervisorEscalation>() {
        return;
    }
    // SAFETY: data is valid for at least sizeof(ChildSupervisorEscalation).
    let event = unsafe { &*data.cast::<ChildSupervisorEscalation>() };
    crate::tracing::ensure_supervisor_trace_root();
    let idx = event.supervisor_index as usize;
    let record = FaultRecord::from_raw(event.fault_record);
    // SAFETY: dispatch retains the parent while its slot identity is checked.
    let current = unsafe { &(*sup).roster }
        .lock_or_recover()
        .child_supervisor_tokens
        .get(idx)
        .copied()
        == Some(event.child_token);
    // A role whose stop was requested stays down (spec 5.2): its escalation
    // is not restarted and is not charged to this supervisor's budget.
    let declined = || {
        let slot = super::role_book::Slot::nested(event.supervisor_index);
        // SAFETY: dispatch retains the parent and its book.
        unsafe { &(*sup).book }.read(|roles| {
            roles
                .get(slot)
                .is_some_and(super::role_book::RoleState::stop_declined)
        })
    };
    if !current || declined() {
        let ruling = if event.declared {
            FaultRuling::Accepted
        } else {
            FaultRuling::Unrecovered
        };
        crate::exit_status::settle_supervised_fault(record, ruling);
        return;
    }
    // SAFETY: parent supervisor is valid for the lifetime of this dispatch.
    // This is the parent's RULING on the escalated record: it settles
    // the very record the child transferred, clearing it when the
    // subtree comes back.
    let ruling = unsafe { restart_child_supervisor_after_failure(sup, idx, record) };
    crate::exit_status::settle_supervised_fault(record, ruling);
    wake_restart_waiters(sup);
}

/// Keep the existing supervision policy serialized while a constructor waits.
unsafe fn defer_construction_event(
    sup: *mut HewSupervisor,
    kind: HewSysMsg,
    data: *mut c_void,
    data_size: usize,
) -> bool {
    // SAFETY: dispatch retains the parent and its envelope; every payload read
    // below checks the corresponding typed size before the copied handoff.
    unsafe {
        // A resumed constructor still owns this supervisor turn's policy. Events
        // queued before its first suspension join the same typed phase buffer.
        if (*sup).constructing.load(Ordering::Acquire) {
            let event = match kind {
                HewSysMsg::ChildStopped | HewSysMsg::ChildCrashed
                    if !data.is_null() && data_size >= std::mem::size_of::<ChildEvent>() =>
                {
                    Some(ConstructionEvent::Actor(*data.cast::<ChildEvent>()))
                }
                HewSysMsg::ChildSupervisorEscalated
                    if !data.is_null()
                        && data_size >= std::mem::size_of::<ChildSupervisorEscalation>() =>
                {
                    Some(ConstructionEvent::Escalated(
                        *data.cast::<ChildSupervisorEscalation>(),
                    ))
                }
                HewSysMsg::ChildSupervisorStopped
                    if !data.is_null()
                        && data_size >= std::mem::size_of::<ChildSupervisorStopped>() =>
                {
                    Some(ConstructionEvent::Stopped(
                        *data.cast::<ChildSupervisorStopped>(),
                    ))
                }
                HewSysMsg::DelayedRestart
                    if !data.is_null()
                        && data_size >= std::mem::size_of::<DelayedRestartEvent>() =>
                {
                    Some(ConstructionEvent::Delayed(
                        *data.cast::<DelayedRestartEvent>(),
                    ))
                }
                _ => None,
            };
            if let Some(event) = event {
                if !admit_child_event(sup, event) {
                    // Cancellation may close admission after dispatch observed
                    // running. This delivered envelope still owns its record.
                    event.discard();
                }
                return true;
            }
        }

        false
    }
}

/// Rule on an elapsed restart delay for one stable role. The restart is
/// taken only while its arming is still the role's: a stop, a group restart
/// or a retirement that overtook it already settled its crash record, and it
/// neither restarts the role nor charges the budget (spec 5.4, 5.10.3 rule 5).
///
/// # Safety
///
/// `sup` is the live supervisor retained by the current dispatch.
unsafe fn dispatch_delayed_restart(sup: *mut HewSupervisor, event: &DelayedRestartEvent) {
    // SAFETY: the dispatch retains `sup`.
    let Some(record) = (unsafe { &(*sup).restart_timers }).take(event.child_identity, event.arming)
    else {
        return;
    };
    // S3: establish a sampled root for the delayed-restart span too
    // (this dispatch was woken by a timer-thread sys-send, which may
    // carry a zero trace context).
    crate::tracing::ensure_supervisor_trace_root();
    // SAFETY: dispatch retains this parent while resolving the stable roster identity.
    let nested = unsafe { &(*sup).roster }
        .lock_or_recover()
        .child_supervisor_specs
        .iter()
        .position(|spec| {
            spec.as_ref()
                .is_some_and(|spec| spec.identity == event.child_identity)
        });
    let ruling = if let Some(index) = nested {
        // SAFETY: the captured identity belongs to this retained parent.
        unsafe { restart_child_supervisor_with_budget(sup, index, record) }
    } else {
        // SAFETY: actor restart resolves the stable identity under its roster
        // guard; a retired spec leaves the crash unrecovered.
        unsafe { restart_with_budget_and_strategy(sup, event.child_identity, record) }
    };
    crate::exit_status::settle_supervised_fault(record, ruling);
}

// A caller may acquire construction between supervisor dispatches.
// Serialize the decision with member starts before reading the phase.
struct SupervisorDispatch<'a>(&'a HewSupervisor);
impl Drop for SupervisorDispatch<'_> {
    fn drop(&mut self) {
        let mut roster = self.0.roster.lock_or_recover();
        roster.dispatching = false;
        let starts = Arc::clone(&roster.starts);
        drop(roster);
        starts.notify();
    }
}

pub(crate) unsafe fn supervisor_sys_dispatch_impl(
    _ctx: *mut crate::execution_context::HewExecutionContext,
    state: *mut c_void,
    sys_msg: i32,
    data: *mut c_void,
    data_size: usize,
) {
    if state.is_null() {
        return;
    }
    let sup = state.cast::<HewSupervisor>();

    // Fail-closed decode. The scheduler already validated this value against
    // the closed set; re-decoding here keeps the callee independent of that
    // guarantee rather than trusting a raw integer.
    let Some(kind) = HewSysMsg::from_raw(sys_msg) else {
        eprintln!("[supervisor] refusing system signal with unknown kind {sys_msg}");
        return;
    };

    if kind == HewSysMsg::GroupRestart {
        // The signal is taken: a change from here on sends its own, and the
        // look below finds every change before it.
        // SAFETY: state points to the live supervisor backing this dispatch.
        unsafe { (*sup).group_signal_queued.swap(false, Ordering::AcqRel) };
    }

    // A queued lifecycle event can outlive its parent's restart budget or
    // the program's deadline. In either case teardown owns the remaining
    // roster, and this envelope still owns its fault record. A pending group
    // restart settles its own failures once a cut forbids it.
    // SAFETY: state points to the live supervisor backing this dispatch.
    if unsafe { (*sup).running.load(Ordering::Acquire) } == 0
        || (kind != HewSysMsg::GroupRestart && !crate::program_end::permits_restart())
    {
        stall_note!(
            "{} drops {kind:?}: stopped or past the cut",
            supervisor_label(sup)
        );
        // SAFETY: this dispatch owns the validated system envelope.
        unsafe { settle_stopped_child_event(kind, data, data_size) };
        if kind == HewSysMsg::DelayedRestart
            && !data.is_null()
            && data_size >= std::mem::size_of::<DelayedRestartEvent>()
        {
            // SAFETY: the envelope has this typed size; the dispatch retains `sup`.
            let event = unsafe { &*data.cast::<DelayedRestartEvent>() };
            // SAFETY: as above.
            let timers = unsafe { &(*sup).restart_timers };
            if let Some(record) = timers.take(event.child_identity, event.arming) {
                crate::exit_status::settle_supervised_fault(record, FaultRuling::Unrecovered);
            }
        }
        return;
    }
    stall_note!("{} takes {kind:?}", supervisor_label(sup));

    // SAFETY: the self actor retains its parent for this dispatch.
    let dispatch = SupervisorDispatch(unsafe { &*sup });
    dispatch.0.roster.lock_or_recover().dispatching = true;
    // SAFETY: this dispatch retains both parent and validated typed envelope.
    if unsafe { defer_construction_event(sup, kind, data, data_size) } {
        stall_note!(
            "{} defers {kind:?} to its construction",
            supervisor_label(sup)
        );
        return;
    }

    match kind {
        HewSysMsg::ChildStopped | HewSysMsg::ChildCrashed => {
            // SAFETY: this dispatch keeps the supervisor live.
            unsafe { dispatch_child_lifecycle_event(sup, data, data_size) };
        }
        HewSysMsg::ChildSupervisorEscalated => {
            // SAFETY: this dispatch retains the parent and its typed envelope.
            unsafe { dispatch_child_supervisor_escalated(sup, data, data_size) };
        }
        HewSysMsg::ChildSupervisorStopped => {
            if data.is_null() || data_size < std::mem::size_of::<ChildSupervisorStopped>() {
                return;
            }
            // SAFETY: the envelope contains this typed notification.
            let event = unsafe { &*data.cast::<ChildSupervisorStopped>() };
            // SAFETY: this dispatch retains the supervisor across its child transition.
            unsafe { dispatch_child_supervisor_stopped(sup, event) };
        }
        HewSysMsg::DelayedRestart => {
            if data.is_null() || data_size < std::mem::size_of::<DelayedRestartEvent>() {
                return;
            }
            // SAFETY: data is valid for at least sizeof(DelayedRestartEvent),
            // and this dispatch retains `sup`.
            unsafe { dispatch_delayed_restart(sup, &*data.cast::<DelayedRestartEvent>()) };
            wake_restart_waiters(sup);
        }
        HewSysMsg::GroupRestart => {
            // SAFETY: forwards this dispatch's live supervisor.
            unsafe { dispatch_group_restart(sup) };
        }
        // A supervisor's own actor is never linked or monitored by the runtime.
        HewSysMsg::Exit | HewSysMsg::Down => {}
    }
    // SAFETY: this dispatch keeps the supervisor live.
    unsafe { apply_held_stop(sup) };
}

/// Whether `sup` is restarting children to answer a crash: a crash's mark
/// is still pending on one of its roles, or a group restart is in flight.
///
/// # Safety
/// `sup` is live and `roster` is its locked roster.
unsafe fn restarting(sup: *mut HewSupervisor, roster: &SupervisorRoster) -> bool {
    // SAFETY: forwarded from this function's contract.
    roster.pending_group_restart.is_some()
        || unsafe { &(*sup).book }.read(role_book::Roles::restarting)
}

/// Hold a stop of the top-level supervisor `token` that meets a restart
/// answering a crash: it applies once that restart settles, so the crash
/// counts as recovered (spec 5.3). The program's end does not wait: an end
/// that arrives later applies it at once.
fn hold_stop_for_restart(token: crate::lifetime::local_handles::HewLocalPidId) -> bool {
    let Some(pin) = crate::lifetime::local_handles::pin_current_supervisor(token) else {
        return false;
    };
    let sup = pin.supervisor();
    if !crate::program_end::permits_restart() {
        return false;
    }
    // SAFETY: the pin keeps the supervisor and its roster live.
    unsafe {
        // A nested supervisor's stop is held by its parent's role book.
        if !(*sup).parent().is_null()
            || (*sup).running.load(Ordering::Acquire) == 0
            || (*sup).cancelled.load(Ordering::Acquire)
        {
            return false;
        }
        // The roster records the hold before the book can signal it applied.
        let group = {
            let mut roster = (*sup).roster.lock_or_recover();
            roster.stop_held = Some(crate::program_end::end_epoch());
            roster.pending_group_restart.is_some()
        };
        if (*sup).book.hold_stop(token) || group {
            return true;
        }
        // Nothing settles: stop now, unless a turn of the owner already
        // applied the hold.
        (*sup).roster.lock_or_recover().stop_held.take().is_none()
    }
}

/// Apply a held stop once no restart is settling, or once the program's end
/// arrived after it was held. A group restart resumes as a turn of the
/// supervisor, and the book write that settles a role's last crash mark
/// signals one, so the turn that follows the last applies it.
///
/// # Safety
/// `sup` is live and this is its own turn.
unsafe fn apply_held_stop(sup: *mut HewSupervisor) {
    // SAFETY: forwarded from this function's contract.
    let token = unsafe {
        let mut roster = (*sup).roster.lock_or_recover();
        let Some(held) = roster.stop_held else {
            return;
        };
        if held == crate::program_end::end_epoch() && restarting(sup, &roster) {
            return;
        }
        roster.stop_held = None;
        (*sup).local_pid_id
    };
    // SAFETY: as above.
    unsafe { &(*sup).book }.release_stop();
    #[cfg(test)]
    super::order_hooks::hit(super::order_hooks::Point::HeldStopTaken, sup as usize);
    let _ = stop_local_supervisor(token);
}

/// Forget a stop held behind a restart: a terminate cuts the restart instead.
fn drop_held_stop(token: crate::lifetime::local_handles::HewLocalPidId) {
    if let Some(pin) = crate::lifetime::local_handles::pin_current_supervisor(token) {
        let sup = pin.supervisor();
        // SAFETY: the pin keeps the supervisor, its roster and its book live.
        unsafe {
            (*sup).roster.lock_or_recover().stop_held = None;
            (*sup).book.release_stop();
        }
    }
}

// ---------------------------------------------------------------------------
// Public C ABI
// ---------------------------------------------------------------------------

pub(super) fn new_supervisor(
    strategy: c_int,
    max_restarts: u64,
    window_ns: u64,
) -> *mut HewSupervisor {
    if !matches!(
        strategy,
        STRATEGY_ONE_FOR_ONE | STRATEGY_ONE_FOR_ALL | STRATEGY_REST_FOR_ONE
    ) {
        set_last_error("unknown supervisor strategy");
        return ptr::null_mut();
    }
    let Some(handles) = crate::lifetime::local_handles::current_handles() else {
        set_last_error("supervisor construction requires a local handle authority");
        return ptr::null_mut();
    };
    let runtime_id = crate::platform::executor::current_runtime_id_or_default();
    let sup = Box::new(HewSupervisor {
        handles: std::ptr::from_ref(&*handles),
        local_pid_id: crate::lifetime::local_handles::HewLocalPidId::INVALID,
        type_name: None,
        actor_name: None,
        strategy,
        max_restarts,
        window_ns,
        parent: AtomicPtr::new(ptr::null_mut()),
        index_in_parent: AtomicUsize::new(0),
        holds_temporary_role: AtomicBool::new(false),
        running: AtomicI32::new(0),
        token_owned: false,
        constructing: AtomicBool::new(false),
        built_in_nested_body: actor::AdoptionHold::in_nested_body(),
        cancelled: AtomicBool::new(false),
        group_signal_queued: AtomicBool::new(false),
        restart_timers: Arc::new(RestartTimerControl::new()),
        self_actor: AtomicPtr::new(ptr::null_mut()),
        roster: Mutex::new(SupervisorRoster {
            children: Vec::with_capacity(SUP_INITIAL_CAPACITY),
            child_specs: Vec::with_capacity(SUP_INITIAL_CAPACITY),
            child_count: 0,
            next_child_spec_identity: 1,
            construction_events: Vec::new(),
            child_supervisors: Vec::new(),
            child_supervisor_tokens: Vec::new(),
            child_supervisor_specs: Vec::new(),
            retiring_children: Vec::new(),
            pending_group_restart: None,
            taking: None,
            taken_answers: Vec::new(),
            stop_held: None,
            restart_times: restart_history::RestartHistory::default(),
            declarations: Vec::new(),
            initial_member: None,
            dispatching: false,
            starts: Arc::default(),
            config_buf: ptr::null_mut(),
            config_drop_fn: None,
            native_code: None,
        }),
        book: Arc::default(),
    });
    let book = Arc::clone(&sup.book);
    let raw = Box::into_raw(sup); // ALLOCATOR-PAIRING: GlobalAlloc
    let publication =
        match crate::lifetime::local_handles::begin_supervisor_publication_in(&handles) {
            Ok(publication) => publication,
            Err(error) => {
                set_last_error(format!("supervisor handle admission failed: {error:?}"));
                // SAFETY: publication failed before any control or route was stored.
                drop(unsafe { Box::from_raw(raw) });
                return ptr::null_mut();
            }
        };
    match publication.register_supervisor(runtime_id, raw, book) {
        Ok(token) => {
            // SAFETY: `raw` remains exclusively construction-owned here.
            unsafe { (*raw).local_pid_id = token };
            raw
        }
        Err(error) => {
            set_last_error(format!("supervisor handle registration failed: {error:?}"));
            // SAFETY: registration rolled back without publishing this pointer.
            drop(unsafe { Box::from_raw(raw) });
            ptr::null_mut()
        }
    }
}

/// Start the supervisor (create its own actor).
///
/// # Safety
///
/// `sup` must be a live supervisor.
pub unsafe extern "C" fn hew_supervisor_start(sup: *mut HewSupervisor) -> c_int {
    cabi_guard!(sup.is_null(), -1);
    // Cancellation that wins before this publication point refuses start.
    // Later cancellation is an ordinary stop of the published supervisor.
    // SAFETY: the caller retains the fresh parent through publication.
    if unsafe { (*sup).cancelled.load(Ordering::Acquire) } {
        return -1;
    }
    // SAFETY: caller guarantees sup is valid and start is a construction edge.
    unsafe { (*sup).running.store(1, Ordering::Release) };

    // Create the supervisor's own actor, whose state is this supervisor itself
    // rather than a copy.
    // SAFETY: spawning with the supervisor dispatch function.
    // The supervisor actor has NO application handlers: its entire protocol is
    // lifecycle signals, so it registers only the SYSTEM entry point. With
    // `dispatch` left `None`, any message a program sends to the supervisor's
    // actor handle is freed unread instead of reaching supervision logic.
    let self_actor = unsafe { actor::hew_actor_spawn(ptr::null_mut(), 0, None) };
    if self_actor.is_null() {
        // SAFETY: caller keeps `sup` live through start failure rollback.
        unsafe { (*sup).running.store(0, Ordering::Release) };
        return -1;
    }
    // SAFETY: `self_actor` is the freshly spawned supervisor actor; no other
    // thread can observe it before this call returns because the supervisor's
    // `self_actor` slot is still null.
    unsafe {
        actor::hew_actor_set_sys_dispatch(self_actor, Some(supervisor_sys_dispatch));
    }

    // The zero size marks the state as non-owned.
    // SAFETY: self_actor is valid and no sender has its address yet.
    unsafe { (*self_actor).state = sup.cast::<c_void>() };

    // A nested supervisor rules only under its parent: its buffered child
    // events wait for the adoption that names the parent.
    // SAFETY: the fresh actor is live and no sender has its address yet.
    actor::AdoptionHold::hold_started_supervisor(unsafe { &*self_actor });

    // SAFETY: construction has exclusive authority over the self-actor slot.
    unsafe {
        (*sup).actor_name = (*sup)
            .type_name
            .clone()
            .map(|name| crate::actor_names::SupervisorName::register((*self_actor).id, name));
        // A child can already crash and name its supervisor in the report.
        (*sup).set_self_actor(self_actor);
    }

    // Auto-register top-level supervisors for graceful shutdown so they
    // are cleaned up even if the generated code omits an explicit stop.
    // SAFETY: construction has exclusive authority over the parent edge.
    if unsafe { (*sup).parent().is_null() } {
        // SAFETY: sup is valid and will remain valid until shutdown.
        unsafe { roots::hew_shutdown_register_supervisor(sup) };
    }

    // SAFETY: start retains both allocations until buffered admission finishes.
    unsafe { flush_construction_events(sup, self_actor) };
    0
}

/// Publish the checker-independent semantic end reason selected at the actor
/// terminal edge, including forceful termination after a stop request.
///
/// # Safety
/// `sup` must be a live started supervisor and the child identity must name
/// the incarnation whose terminal result is being published.
pub(crate) unsafe fn notify_child_actor_end_event(
    sup: *mut HewSupervisor,
    child_index: u32,
    child_id: u64,
    exit_state: c_int,
    end_reason: crate::internal::types::ActorEndReason,
    crash_code: c_int,
    fault_record: u64,
) -> bool {
    cabi_guard!(sup.is_null(), false);
    let declared = fault_record != 0
        && end_reason == crate::internal::types::ActorEndReason::Crashed
        // SAFETY: the caller retains the parent through event admission.
        && unsafe { crash_is_declared(sup, child_index, child_id) };
    let event = ChildEvent {
        child_index,
        child_id,
        exit_state,
        end_reason,
        crash_code,
        fault_record,
        declared,
    };

    // SAFETY: the caller retains the parent through event admission.
    unsafe { admit_child_event(sup, ConstructionEvent::Actor(event)) }
}

/// Whether the program's own policy leaves the crashed child in `index` down,
/// as the supervisor's ruling will find: its crash hook answered `GiveUp`, it
/// answered `Escalate` from a supervisor whose own role is `temporary`, or it
/// answered nothing that escalates and the child is `temporary`.
///
/// # Safety
/// `sup` is live.
unsafe fn crash_is_declared(sup: *mut HewSupervisor, index: u32, child_id: u64) -> bool {
    // SAFETY: forwarded from this function's contract.
    match unsafe { declared_crash_answer(sup, index, child_id) } {
        // The role's policy is the escalating supervisor's own field.
        Some(true) => escalation_is_declared(sup),
        Some(false) => true,
        None => false,
    }
}

/// `None` when the crash comes back, `Some(false)` when the policy leaves the
/// child down, and `Some(true)` when the crash hook escalates it.
///
/// # Safety
/// `sup` is live.
unsafe fn declared_crash_answer(
    sup: *mut HewSupervisor,
    index: u32,
    child_id: u64,
) -> Option<bool> {
    // SAFETY: forwarded from this function's contract.
    let roster = unsafe { &(*sup).roster }.lock_or_recover();
    let spec = roster.child_specs.get(index as usize)?;
    let taken = roster
        .taken_answers
        .iter()
        .find(|(id, _)| *id == child_id)
        .map(|&(_, action)| action);
    let action = taken.or_else(|| {
        roster
            .children
            .get(index as usize)
            .copied()
            .filter(|child| !child.is_null())
            // SAFETY: a non-null roster slot owns its actor while the roster is held.
            .map(|child| unsafe { &*child })
            .filter(|child| child.id == child_id)
            .and_then(|child| child.native.as_ref())
            .and_then(crate::actor_native::NativeActor::crash_action)
    });
    match action {
        Some(CRASH_ACTION_GIVE_UP) => Some(false),
        Some(CRASH_ACTION_ESCALATE) => Some(true),
        _ => (!restart_policy_restarts(
            spec.restart_policy,
            crate::internal::types::ActorEndReason::Crashed,
        ))
        .then_some(false),
    }
}

/// Publish the claimed supervisor's teardown and return: it runs as
/// scheduled work, and whatever waits for the stop waits on the tree's
/// completion.
///
/// # Safety
///
/// The caller holds `sup`'s unique teardown claim; the pointer must not be
/// used after this call.
pub(crate) unsafe fn finish_claimed_supervisor(
    sup: *mut HewSupervisor,
    root_unregistered: bool,
    teardown: crate::lifetime::local_handles::SupervisorTeardownLease,
) {
    if !root_unregistered {
        // Unregister before handing the raw pointer on, so shutdown cannot
        // race this exact-once teardown owner.
        // SAFETY: `sup` is live and was registered when started.
        unsafe { roots::hew_shutdown_unregister_supervisor(sup) };
    }
    run_supervisor_teardown_hook_for_test();
    // SAFETY: teardown ownership is uniquely claimed by the caller.
    unsafe { teardown::publish_teardown(sup, teardown) };
}

/// Stop `sup` according to the outcome of its teardown claim.
///
/// The caller claims before cancelling: cancellation can complete a pending
/// restart construction as declined, and the declined restart starts a
/// token-owned root's own stop; claiming first leaves that stop nothing to win.
///
/// Returns false when the tree was handed back to runtime cleanup before, so
/// this stop leaves it there.
///
/// # Safety
///
/// `sup` must have been live when `claim` was taken. Only a won claim lets
/// this function touch it.
pub(crate) unsafe fn stop_supervisor_with_teardown_authority(
    sup: *mut HewSupervisor,
    teardown: crate::lifetime::local_handles::SupervisorTeardownLease,
    claim: crate::lifetime::local_handles::TeardownClaim,
) -> bool {
    use crate::lifetime::local_handles::TeardownClaim;
    match claim {
        TeardownClaim::Won => {}
        // A live owner may free the allocation at any moment; leave it alone.
        TeardownClaim::Held => return true,
        TeardownClaim::HandedBack => {
            // The owner gave the live top-level allocation back to canonical
            // cleanup and keeps its claim; the caller may have taken it from
            // the root set to get here. Restore the root, or nothing reclaims
            // it and the final actor sweep frees the self actor's borrowed
            // state as its own. Registration only records the pointer.
            // SAFETY: canonical cleanup owns the live allocation until it
            // consumes the restored root.
            unsafe { roots::hew_shutdown_register_supervisor(sup) };
            return false;
        }
    }
    request_supervisor_shutdown(sup);
    // Retire the public route before the teardown handoff, while leaving pin
    // reclamation to the owner after its constructor cleanup has completed.
    // SAFETY: the claimed teardown owner retains this parent through closure.
    if unsafe { begin_supervisor_access_close(sup) }.is_none() {
        // SAFETY: closure failed without consuming this claimed allocation.
        unsafe { return_supervisor_to_runtime_cleanup(sup) };
        return true;
    }
    // SAFETY: teardown ownership was claimed above and remains unique.
    unsafe { finish_claimed_supervisor(sup, false, teardown) };
    true
}

/// Stop the supervisor and all its children.
///
/// # Safety
///
/// `sup` must be a live supervisor. The
/// pointer must not be used after this call.
#[no_mangle]
pub unsafe extern "C" fn hew_supervisor_stop(sup: *mut HewSupervisor) {
    cabi_guard!(sup.is_null());

    // SAFETY: the public raw-pointer contract guarantees a live supervisor.
    let Some(teardown) = (unsafe { begin_supervisor_teardown(sup) }) else {
        return;
    };

    let claim = claim_supervisor_teardown(sup);
    // SAFETY: the public raw-pointer contract guarantees a live supervisor at
    // the claim; the acquired lease remains visible to cleanup through final
    // reclamation.
    let _ = unsafe { stop_supervisor_with_teardown_authority(sup, teardown, claim) };
}

/// Return the stable direct identity for one supervisor allocation.
///
/// # Safety
///
/// `sup` must be a live supervisor.
#[no_mangle]
pub unsafe extern "C" fn hew_supervisor_direct_id(
    sup: *mut HewSupervisor,
) -> crate::lifetime::local_handles::HewLocalPidId {
    if sup.is_null() {
        return crate::lifetime::local_handles::HewLocalPidId::INVALID;
    }
    // SAFETY: guaranteed by the caller.
    unsafe { (*sup).local_pid_id }
}

/// Stop a supervisor through its stable local identity.
#[must_use]
pub extern "C" fn hew_local_pid_supervisor_stop(
    token: crate::lifetime::local_handles::HewLocalPidId,
) -> c_int {
    stop_local_supervisor(token)
}

/// Request a graceful supervisor stop without waiting for whole-tree release.
#[no_mangle]
pub extern "C" fn hew_supervisor_stop_native(token: crate::lifetime::local_handles::HewLocalPidId) {
    if let Some((owner, slot)) =
        crate::lifetime::local_handles::current_actor_role_owner_slot(token)
            .filter(|(_, slot)| slot.nested)
    {
        hew_supervisor_native_role_request(owner, slot.index, 0);
        return;
    }
    if hold_stop_for_restart(token) {
        return;
    }
    let _ = stop_local_supervisor(token);
}

/// Escalate a supervisor stop to forceful teardown without waiting.
#[no_mangle]
pub extern "C" fn hew_supervisor_terminate_native(
    token: crate::lifetime::local_handles::HewLocalPidId,
) {
    if let Some((owner, slot)) =
        crate::lifetime::local_handles::current_actor_role_owner_slot(token)
            .filter(|(_, slot)| slot.nested)
    {
        hew_supervisor_native_role_request(owner, slot.index, 1);
        return;
    }
    // A terminate is never held: it cuts the restart it meets (spec 5.3).
    drop_held_stop(token);
    if let Some(control) =
        crate::lifetime::local_handles::pin_current_supervisor(token).map(|pin| pin.control())
    {
        control.request_terminate();
    }
    // A forced end reads as `Terminated` to `stopped`; the roles below are
    // still ruled by the stop that carries it out.
    if let Some(completion) = crate::lifetime::local_handles::current_supervisor_completion(token)
        .filter(|completion| !completion.is_finished())
    {
        completion.begin(crate::actor_native::EndCause::Terminate);
    }
    let _ = stop_local_supervisor(token);
}

pub(crate) fn stop_local_supervisor(token: crate::lifetime::local_handles::HewLocalPidId) -> c_int {
    let Some(pin) = crate::lifetime::local_handles::pin_current_supervisor(token) else {
        return 1;
    };
    let Some(teardown) = crate::lifetime::local_handles::begin_current_supervisor_teardown() else {
        drop(pin);
        return 1;
    };
    let sup = pin.supervisor();
    let control = pin.control();
    // Cancel before freezing the roster. A restart that already owns its
    // publish lock finishes first; later publications refuse cancellation.
    request_supervisor_shutdown(sup);
    // Close the direct route while the allocation is
    // still protected by this operation's pin. Dropping the pin then permits
    // the raw destructor path to drain without self-deadlock.
    let won_close = crate::lifetime::local_handles::close_current_supervisor(&control);
    if won_close {
        run_supervisor_close_hook_for_test();
    }
    if claim_supervisor_teardown(sup) != crate::lifetime::local_handles::TeardownClaim::Won {
        drop(pin);
        return 1;
    }
    // SAFETY: the operation pin keeps the allocation live for this field read.
    let top_level = unsafe { (*sup).parent().is_null() };
    // Remove the root while the pin still protects this allocation. Runtime
    // cleanup can no longer select it for a competing canonical destructor.
    if top_level {
        // SAFETY: the pin proves that `sup` remains live through unregister.
        unsafe { roots::hew_shutdown_unregister_supervisor(sup) };
    }
    drop(pin);
    // Reclamation removes the registry's final control reference. Do not keep
    // the token-stop owner's local reference alive across the teardown lease:
    // runtime cleanup may proceed as soon as that lease is relinquished and
    // must observe the control registry fully drained.
    drop(control);
    // SAFETY: this token operation claimed teardown while pinned and already
    // removed the supervisor from the runtime cleanup root set.
    unsafe { finish_claimed_supervisor(sup, top_level, teardown) };
    0
}

#[cfg(all(test, not(target_arch = "wasm32")))]
#[allow(
    unused_unsafe,
    reason = "test-owned raw supervisors often group several unsafe operations"
)]
pub(crate) mod tests {
    use super::super::test_tree::{
        attach_nested, child_constructor, make_supervisor_with_child, noop_child_dispatch, role,
        spawn_plain, spawn_tree,
    };
    use super::*;
    use crate::execution_context::{HewExecutionContext, TestExecutionContext};
    use crate::scheduler;

    /// A restart backoff nothing should wait out: a test that does hangs, and
    /// its runner reports it.
    const LONG_BACKOFF: Duration = Duration::from_hours(1);

    #[test]
    fn supervisor_cancelled_construction_settles_refused_delivered_events() {
        let _runtime = crate::runtime_test_guard();
        // SAFETY: this test exclusively owns the supervisor and typed envelopes
        // through the forced dispatch/cancellation/admission interleaving.
        unsafe {
            let sup = new_supervisor(STRATEGY_ONE_FOR_ONE, 3, 5_000_000_000);
            (*sup).constructing.store(true, Ordering::Release);
            (*sup).running.store(1, Ordering::Release);
            let records =
                std::array::from_fn::<_, 2, _>(|_| crate::exit_status::open_supervised_fault());
            for record in records {
                crate::exit_status::mark_supervised_fault(
                    record,
                    crate::exit_status::RoleLabel::default(),
                    Vec::new(),
                    Vec::new(),
                );
            }
            let mut events = [
                ConstructionEvent::Actor(ChildEvent {
                    child_index: 0,
                    child_id: 123,
                    exit_state: HewActorState::Crashed as i32,
                    end_reason: crate::internal::types::ActorEndReason::from_terminal(
                        HewActorState::Crashed as i32,
                        false,
                    ),
                    crash_code: 212,
                    fault_record: records[0].as_raw(),
                    declared: false,
                }),
                ConstructionEvent::Escalated(ChildSupervisorEscalation {
                    supervisor_index: 0,
                    child_token: (*sup).local_pid_id,
                    exit_state: HewActorState::Crashed as i32,
                    crash_code: 212,
                    fault_record: records[1].as_raw(),
                    declared: false,
                }),
            ];
            // Dispatch has passed its running check when stop publishes
            // cancellation and drains the phase buffer before event admission.
            assert_eq!((*sup).running.load(Ordering::Acquire), 1);
            publish_supervisor_cancellation(sup);
            assert!((*sup)
                .roster
                .lock_or_recover()
                .construction_events
                .is_empty());
            for (event, record) in events.iter_mut().zip(records) {
                assert!(crate::exit_status::supervised_fault_is_open(record));
                let (kind, data, size) = match event {
                    ConstructionEvent::Actor(payload) => (
                        HewSysMsg::ChildCrashed,
                        std::ptr::from_mut(payload).cast(),
                        std::mem::size_of_val(payload),
                    ),
                    ConstructionEvent::Escalated(payload) => (
                        HewSysMsg::ChildSupervisorEscalated,
                        std::ptr::from_mut(payload).cast(),
                        std::mem::size_of_val(payload),
                    ),
                    ConstructionEvent::Delayed(_) | ConstructionEvent::Stopped(_) => {
                        unreachable!("fixture covers only fault-bearing events")
                    }
                };
                assert!(defer_construction_event(sup, kind, data, size));
                assert!(!crate::exit_status::supervised_fault_is_open(record));
                assert!((*sup)
                    .roster
                    .lock_or_recover()
                    .construction_events
                    .is_empty());
            }
            assert!(!records
                .iter()
                .any(|record| crate::exit_status::fault_is_marked(*record)));
            hew_supervisor_stop(sup);
        }
    }

    /// A crash the program's own policy leaves down is accepted when its
    /// event is discarded. That holds whichever way a stopping supervisor
    /// discards it: refused at admission, drained with the constructor, or
    /// flushed after cancellation.
    #[test]
    fn a_declared_crash_discarded_beside_a_constructor_is_accepted() {
        let _runtime = crate::runtime_test_guard();
        let declared_crash = || {
            let record = crate::exit_status::open_supervised_fault();
            let event = ChildEvent {
                child_index: 0,
                child_id: 123,
                exit_state: HewActorState::Crashed as i32,
                end_reason: crate::internal::types::ActorEndReason::from_terminal(
                    HewActorState::Crashed as i32,
                    false,
                ),
                crash_code: 212,
                fault_record: record.as_raw(),
                declared: true,
            };
            (record, event)
        };
        let mut outcomes = Vec::new();
        for path in ["refused", "drained", "flushed"] {
            crate::exit_status::reset_process_exit_status();
            // SAFETY: the test owns the supervisor and its typed event.
            unsafe {
                let sup = new_supervisor(STRATEGY_ONE_FOR_ONE, 3, 5_000_000_000);
                (*sup).constructing.store(true, Ordering::Release);
                (*sup).running.store(1, Ordering::Release);
                let (record, mut event) = declared_crash();
                match path {
                    "refused" => {
                        publish_supervisor_cancellation(sup);
                        assert!(defer_construction_event(
                            sup,
                            HewSysMsg::ChildCrashed,
                            std::ptr::from_mut(&mut event).cast(),
                            std::mem::size_of_val(&event),
                        ));
                    }
                    "drained" => {
                        assert!(admit_child_event(sup, ConstructionEvent::Actor(event)));
                        publish_supervisor_cancellation(sup);
                    }
                    _ => {
                        assert!(admit_child_event(sup, ConstructionEvent::Actor(event)));
                        (*sup).cancelled.store(true, Ordering::Release);
                        flush_construction_events(sup, std::ptr::null_mut());
                    }
                }
                outcomes.push((
                    path,
                    crate::exit_status::supervised_fault_is_open(record),
                    crate::exit_status::final_exit_code(0),
                ));
                hew_supervisor_stop(sup);
            }
        }
        crate::exit_status::reset_process_exit_status();
        assert_eq!(
            outcomes,
            [
                ("refused", false, 0),
                ("drained", false, 0),
                ("flushed", false, 0)
            ],
            "each path settles the record and leaves the program's exit alone"
        );
    }

    /// A stopping parent that discards the escalation of a `temporary`
    /// nested role leaves it down, as its ruling would have: the program
    /// declared that, so the run does not fail. Any other discarded
    /// escalation stays unrecovered.
    #[test]
    fn a_discarded_escalation_of_a_temporary_role_is_accepted() {
        let _runtime = crate::runtime_test_guard();
        let mut exits = Vec::new();
        for declared in [true, false] {
            crate::exit_status::reset_process_exit_status();
            let record = crate::exit_status::open_supervised_fault();
            let mut event = ChildSupervisorEscalation {
                supervisor_index: 0,
                child_token: crate::lifetime::local_handles::HewLocalPidId::INVALID,
                exit_state: HewActorState::Crashed as c_int,
                crash_code: 0,
                fault_record: record.as_raw(),
                declared,
            };
            // SAFETY: the payload is a live typed escalation of its own size.
            unsafe {
                discard_child_event(
                    HewSysMsg::ChildSupervisorEscalated as i32,
                    (&raw mut event).cast(),
                    std::mem::size_of_val(&event),
                );
            }
            exits.push((declared, crate::exit_status::final_exit_code(0)));
        }
        crate::exit_status::reset_process_exit_status();
        assert_eq!(exits, [(true, 0), (false, 1)]);
    }

    #[test]
    fn supervisor_discarded_clean_stop_preserves_successful_exit() {
        let _runtime = crate::runtime_test_guard();
        crate::exit_status::reset_process_exit_status();
        // SAFETY: the test owns each mailbox and its copied lifecycle payload.
        unsafe {
            for reclaim_before_free in [false, true] {
                let mut event = ChildEvent {
                    child_index: 0,
                    child_id: 123,
                    exit_state: HewActorState::Stopped as i32,
                    end_reason: crate::internal::types::ActorEndReason::from_terminal(
                        HewActorState::Stopped as i32,
                        false,
                    ),
                    crash_code: 0,
                    fault_record: FaultRecord::NONE.as_raw(),
                    declared: false,
                };
                let mailbox = crate::mailbox::hew_mailbox_new();
                assert!(!mailbox.is_null());
                assert!(crate::mailbox::mailbox_send_sys_checked(
                    mailbox,
                    HewSysMsg::ChildStopped,
                    std::ptr::from_mut(&mut event).cast(),
                    std::mem::size_of_val(&event),
                ));
                crate::mailbox::mailbox_close(mailbox);
                if reclaim_before_free {
                    crate::mailbox::mailbox_reclaim_queued_terminal(mailbox);
                }
                crate::mailbox::hew_mailbox_free(mailbox);
                assert_eq!(crate::exit_status::final_exit_code(0), 0);
            }
        }
    }

    #[test]
    fn supervisor_discarded_notifications_settle_owned_faults() {
        let _runtime = crate::runtime_test_guard();
        // SAFETY: the test owns every supervisor, typed payload and mailbox;
        // no activation can consume a notification before its terminal drain.
        unsafe {
            for reclaim_before_free in [false, true] {
                crate::exit_status::reset_process_exit_status();
                let sup = new_supervisor(STRATEGY_ONE_FOR_ONE, 3, 5_000_000_000);
                let records = std::array::from_fn::<_, 2, _>(|_| {
                    let record = crate::exit_status::open_supervised_fault();
                    crate::exit_status::mark_supervised_fault(
                        record,
                        crate::exit_status::RoleLabel::default(),
                        Vec::new(),
                        Vec::new(),
                    );
                    record
                });
                let mut events = [
                    ConstructionEvent::Actor(ChildEvent {
                        child_index: 0,
                        child_id: 123,
                        exit_state: HewActorState::Crashed as i32,
                        end_reason: crate::internal::types::ActorEndReason::from_terminal(
                            HewActorState::Crashed as i32,
                            false,
                        ),
                        crash_code: 212,
                        fault_record: records[0].as_raw(),
                        declared: false,
                    }),
                    ConstructionEvent::Escalated(ChildSupervisorEscalation {
                        supervisor_index: 0,
                        child_token: (*sup).local_pid_id,
                        exit_state: HewActorState::Crashed as i32,
                        crash_code: 212,
                        fault_record: records[1].as_raw(),
                        declared: false,
                    }),
                ];
                let mailbox = crate::mailbox::hew_mailbox_new();
                assert!(!mailbox.is_null());
                for event in &mut events {
                    let (kind, payload, size) = match event {
                        ConstructionEvent::Actor(payload) => (
                            HewSysMsg::ChildCrashed,
                            std::ptr::from_mut(payload).cast(),
                            std::mem::size_of_val(payload),
                        ),
                        ConstructionEvent::Escalated(payload) => (
                            HewSysMsg::ChildSupervisorEscalated,
                            std::ptr::from_mut(payload).cast(),
                            std::mem::size_of_val(payload),
                        ),
                        ConstructionEvent::Delayed(_) | ConstructionEvent::Stopped(_) => {
                            unreachable!()
                        }
                    };
                    assert!(crate::mailbox::mailbox_send_sys_checked(
                        mailbox, kind, payload, size
                    ));
                }
                assert!(records
                    .iter()
                    .all(|record| crate::exit_status::supervised_fault_is_open(*record)));
                assert!(records
                    .iter()
                    .all(|record| crate::exit_status::fault_is_marked(*record)));
                crate::mailbox::mailbox_close(mailbox);
                if reclaim_before_free {
                    crate::mailbox::mailbox_reclaim_queued_terminal(mailbox);
                    assert!(records
                        .iter()
                        .all(|record| !crate::exit_status::supervised_fault_is_open(*record)));
                }
                crate::mailbox::hew_mailbox_free(mailbox);
                assert!(records
                    .iter()
                    .all(|record| !crate::exit_status::supervised_fault_is_open(*record)));
                assert!(!records
                    .iter()
                    .any(|record| crate::exit_status::fault_is_marked(*record)));
                assert_eq!(crate::exit_status::final_exit_code(0), 1);
                hew_supervisor_stop(sup);
                crate::exit_status::reset_process_exit_status();
            }
        }
    }

    static CHILD_STOP_ORDER: Mutex<Vec<u64>> = Mutex::new(Vec::new());

    unsafe extern "C-unwind" fn record_child_stop(state: *mut c_void) {
        // SAFETY: this test installs the callback only on children whose
        // initialized state is one copied u64 declaration label.
        let label = unsafe { *state.cast::<u64>() };
        CHILD_STOP_ORDER.lock_or_recover().push(label);
    }

    /// Test-only shorthand that still obtains the typed roster guard. Tests
    /// own each supervisor for the complete guard lifetime.
    macro_rules! locked_roster {
        ($sup:expr) => {{
            // SAFETY: each use is scoped to a test-owned live supervisor.
            unsafe { &(*$sup).roster }.lock_or_recover()
        }};
    }

    fn child_identity(sup: *mut HewSupervisor, index: usize) -> u64 {
        locked_roster!(sup).child_specs[index].identity
    }

    /// A child labelled with its declaration's number, which it reports when
    /// it stops, with a completion as compiled actors have.
    unsafe fn labelled_child(mut label: u64) -> *mut HewActor {
        // SAFETY: the spawn copies the label, and the fresh actor is still
        // unpublished.
        unsafe {
            let child = actor::hew_actor_spawn(
                (&raw mut label).cast(),
                std::mem::size_of::<u64>(),
                Some(noop_child_dispatch),
            );
            (*child).native = Some(crate::actor_native::NativeActor::default());
            actor::hew_actor_set_terminate(child, record_child_stop);
            child
        }
    }

    child_constructor!(spawn_first, labelled_child(1));
    child_constructor!(spawn_second, labelled_child(2));
    child_constructor!(spawn_third, labelled_child(3));
    child_constructor!(spawn_fourth, labelled_child(4));

    /// A started `one_for_all` supervisor whose permanent children report
    /// their stops, as `1`, `2` and on in declaration order.
    unsafe fn make_group(count: usize, max_restarts: i64) -> *mut HewSupervisor {
        let spawns: [HewNativeChildSpawnFn; 4] =
            [spawn_first, spawn_second, spawn_third, spawn_fourth];
        let roles: Vec<_> = spawns[..count]
            .iter()
            .zip(0..)
            .map(|(&spawn, rank)| role(ROLE_KIND_ACTOR, RESTART_PERMANENT, rank, spawn))
            .collect();
        // SAFETY: the constructors never wait, and the tree is the caller's.
        unsafe { spawn_tree(STRATEGY_ONE_FOR_ALL, max_restarts, &roles) }
    }

    unsafe fn nested_with_second_child() -> crate::lifetime::local_handles::HewLocalPidId {
        // SAFETY: the constructor never waits; the invocation that asked for
        // this tree takes it over with the token.
        unsafe {
            let nested = spawn_tree(
                STRATEGY_ONE_FOR_ONE,
                1,
                &[role(ROLE_KIND_ACTOR, RESTART_TEMPORARY, 0, spawn_second)],
            );
            crate::lifetime::local_handles::hew_actor_handle_retain((*nested).local_pid_id)
        }
    }

    unsafe extern "C-unwind" fn spawn_nested(
        owner: crate::lifetime::local_handles::HewLocalPidId,
        _config: *const c_void,
        result: *mut crate::lifetime::local_handles::HewLocalPidId,
        _fault: *mut *mut crate::fault::HewFault,
        state: *mut crate::coro_state::HewCoroState,
    ) -> *mut c_void {
        // SAFETY: forwarded from the constructor's contract.
        unsafe {
            super::super::test_tree::finish_construction(
                owner,
                nested_with_second_child(),
                result,
                state,
            )
        }
    }

    #[test]
    fn mixed_child_kinds_stop_in_reverse_declaration_order() {
        let _guard = crate::runtime_test_guard();
        CHILD_STOP_ORDER.lock_or_recover().clear();
        // SAFETY: the test owns the tree until it stops it.
        unsafe {
            let parent = spawn_tree(
                STRATEGY_ONE_FOR_ONE,
                1,
                &[
                    role(ROLE_KIND_ACTOR, RESTART_TEMPORARY, 0, spawn_first),
                    role(ROLE_KIND_SUPERVISOR, RESTART_TEMPORARY, 1, spawn_nested),
                    role(ROLE_KIND_ACTOR, RESTART_TEMPORARY, 2, spawn_third),
                ],
            );
            hew_supervisor_stop(parent);
        }
        assert_eq!(*CHILD_STOP_ORDER.lock_or_recover(), [3, 2, 1]);
    }

    #[test]
    fn worker_less_group_restart_stops_each_sibling_at_once() {
        let sched = crate::scheduler::NoWorkerSchedulerForTest::install();
        CHILD_STOP_ORDER.lock_or_recover().clear();
        // SAFETY: the test owns the tree and drives its restart as the
        // supervisor's dispatch would.
        unsafe {
            let sup = make_group(3, 5);
            let before: Vec<u64> = locked_roster!(sup)
                .children
                .iter()
                .map(|&child| (*child).id)
                .collect();
            let ruling = restart::restart_children_for_strategy(
                sup,
                STRATEGY_ONE_FOR_ALL,
                RestartChildRole::Actor(child_identity(sup, 0)),
                FaultRecord::NONE,
            );
            assert_eq!(ruling, FaultRuling::Handled);
            assert_eq!(*CHILD_STOP_ORDER.lock_or_recover(), [3, 2, 1]);
            let roster = locked_roster!(sup);
            assert!(roster.pending_group_restart.is_none());
            assert!(roster
                .children
                .iter()
                .zip(&before)
                .all(|(&now, &old)| !now.is_null() && (*now).id != old));
            drop(roster);
            // Each sibling that ended reported to the supervisor; run those
            // turns as a worker would before the stop.
            while sched.activate_one_global() {}
            hew_supervisor_stop(sup);
        }
        assert_eq!(*CHILD_STOP_ORDER.lock_or_recover(), [3, 2, 1, 3, 2, 1]);
    }

    #[test]
    fn group_restart_respects_a_siblings_queued_crash() {
        let sched = crate::scheduler::NoWorkerSchedulerForTest::install();
        crate::exit_status::reset_process_exit_status();
        CHILD_STOP_ORDER.lock_or_recover().clear();
        // SAFETY: the test owns the tree. With no workers, both children are
        // quiescent and publish their ends before the first supervisor turn.
        unsafe {
            let sup = make_group(4, 1);
            let children = locked_roster!(sup).children.clone();
            let before: Vec<u64> = children.iter().map(|&child| (*child).id).collect();
            for &child in &children[1..=2] {
                actor::hew_actor_trap_inner(child, 212, actor::TrapMailboxReclaim::IfQuiescent);
            }
            // The last sibling finishes its stop inline. The next sibling's
            // crash is ruled before any rebuild: its role is one the group
            // took, so it joins the group and charges nothing more (spec
            // 5.3, 5.4), and `intensity: 1` holds the one group restart.
            while sched.activate_one_global() {}
            let gave_up = (*sup).cancelled.load(Ordering::Acquire);
            let charged =
                restart_within_window((*sup).window_ns, &locked_roster!(sup).restart_times);
            let rebuilt = locked_roster!(sup)
                .children
                .iter()
                .zip(&before)
                .all(|(&now, &old)| !now.is_null() && (*now).id != old);
            let status = crate::exit_status::hew_runtime_exit_status();
            let stopped = CHILD_STOP_ORDER.lock_or_recover().clone();
            hew_supervisor_stop(sup);
            crate::exit_status::reset_process_exit_status();
            assert_eq!((status, gave_up, charged, rebuilt), (0, false, 1, true));
            assert_eq!(stopped, [4, 1]);
        }
    }

    unsafe fn teardown_is_claimed(sup: *mut HewSupervisor) -> bool {
        // SAFETY: callers pass a test-owned live supervisor.
        let token = unsafe { (*sup).local_pid_id };
        crate::lifetime::local_handles::current_supervisor_control_for_raw(token, sup)
            .is_some_and(|control| control.teardown_is_claimed())
    }

    /// A supervisor stop is published and runs as scheduled work: wait for
    /// every stop under way to finish.
    pub(crate) fn wait_for_published_stops() {
        crate::lifetime::local_handles::wait_for_current_supervisor_teardowns();
    }

    /// Poll `condition` until it holds. The pass condition is the event
    /// itself; the test runner's timeout is the only hang guard.
    fn wait_until(mut condition: impl FnMut() -> bool) {
        while !condition() {
            std::thread::sleep(std::time::Duration::from_millis(1));
        }
    }

    #[test]
    fn supervisor_teardown_waits_for_each_ownership_edge_without_a_limit() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: this test owns the fresh tree and hands it to the teardown.
        unsafe {
            let (sup, _child, self_actor) = make_supervisor_with_child();
            let teardown = begin_supervisor_teardown(sup).expect("teardown lease");
            assert_eq!(
                claim_supervisor_teardown(sup),
                crate::lifetime::local_handles::TeardownClaim::Won
            );
            // An operation that still holds the supervisor pinned.
            let pin = crate::lifetime::local_handles::pin_current_supervisor((*sup).local_pid_id)
                .expect("live supervisor pin");
            let mut stop = SupervisorTeardown::new(sup, teardown);
            // The self actor's last turn is still running.
            (*self_actor)
                .actor_state
                .store(HewActorState::Running as i32, Ordering::Release);
            assert!(matches!(
                stop.poll(),
                TeardownPoll::Waiting { moved: false }
            ));
            assert!(!stop.can_advance(), "a running turn holds the teardown");

            (*self_actor)
                .actor_state
                .store(HewActorState::Stopped as i32, Ordering::Release);
            assert!(stop.can_advance());
            assert!(matches!(stop.poll(), TeardownPoll::Waiting { moved: true }));
            assert!(
                !stop.can_advance(),
                "the operation's pin holds the teardown"
            );

            drop(pin);
            assert!(stop.can_advance());
            assert!(matches!(stop.poll(), TeardownPoll::Done(true)));
        }
        assert_eq!(
            crate::lifetime::local_handles::current_supervisor_counts_for_test(),
            (0, 0)
        );
    }

    #[test]
    fn runtime_cleanup_cancels_long_restart_timer_without_retry() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: the timer carries the supervisor's token; canonical cleanup
        // cancels it before reclaiming the tree.
        unsafe {
            let (sup, _child, _self_actor) = make_supervisor_with_child();
            let timers = Arc::clone(&(*sup).restart_timers);
            assert!(schedule_delayed_restart(
                sup,
                0,
                LONG_BACKOFF,
                FaultRecord::NONE
            ));
            assert_eq!(timers.armed_for_test(), 1);

            crate::scheduler::hew_runtime_cleanup();
            assert_eq!(timers.armed_for_test(), 0);
            assert!(
                crate::runtime::default_runtime_ptr(Ordering::Acquire).is_null(),
                "one cleanup call must reclaim the runtime"
            );
        }
    }

    /// A crash record marked as a supervised fault, as a crash opens one.
    fn marked_fault() -> FaultRecord {
        let record = crate::exit_status::open_supervised_fault();
        crate::exit_status::mark_supervised_fault(
            record,
            crate::exit_status::RoleLabel::default(),
            Vec::new(),
            Vec::new(),
        );
        record
    }

    /// Fire the restart `sup` armed and let its supervisor receive it: in
    /// its mailbox, or with `buffered` in its construction buffer.
    unsafe fn queue_fired_restart(
        sup: *mut HewSupervisor,
        sched: &crate::scheduler::NoWorkerSchedulerForTest,
        buffered: bool,
    ) {
        // SAFETY: forwarded from the caller, which keeps `sup` live.
        unsafe {
            if buffered {
                (*sup).constructing.store(true, Ordering::Release);
            }
            (*sup).restart_timers.elapse_for_test();
            if buffered {
                while sched.activate_one_global() {}
                assert_eq!(locked_roster!(sup).construction_events.len(), 1);
            }
        }
    }

    /// Cancelling a supervisor settles a restart whose timer has fired and
    /// whose event waits for it, once.
    fn check_cancellation_settles_a_fired_restart(buffered: bool) {
        let _rt = crate::runtime_test_guard();
        let sched = crate::scheduler::NoWorkerSchedulerForTest::install();
        crate::exit_status::reset_process_exit_status();
        // SAFETY: the test owns the fresh supervisor and drives its turns.
        unsafe {
            let (sup, _child, _self_actor) = make_supervisor_with_child();
            let record = marked_fault();
            assert!(schedule_delayed_restart(sup, 0, LONG_BACKOFF, record));
            queue_fired_restart(sup, &sched, buffered);
            let timers = Arc::clone(&(*sup).restart_timers);
            hew_supervisor_stop(sup);
            while sched.activate_one_global() || sched.poll_one_task() {}
            // A stop that finds the event still queued hands the tree back to
            // the program's final cleanup, which this runs as the runtime's
            // cleanup does.
            assert!(crate::shutdown::free_registered_supervisors());
            crate::actor::cleanup_all_actors();
            assert_eq!(
                (
                    timers.armed_for_test(),
                    crate::exit_status::supervised_fault_is_open(record),
                    crate::exit_status::final_exit_code(0),
                ),
                (0, false, 1),
                "(armed, record open, exit)"
            );
        }
        crate::exit_status::reset_process_exit_status();
    }

    #[test]
    fn cancellation_settles_a_fired_restart_in_the_mailbox() {
        check_cancellation_settles_a_fired_restart(false);
    }

    #[test]
    fn cancellation_settles_a_fired_restart_behind_a_construction() {
        check_cancellation_settles_a_fired_restart(true);
    }

    /// Shutdown cancels an armed timer, which then attempts no restart, so the
    /// record the arming transferred to it is settled at the cancel site.
    #[test]
    fn cancelling_an_armed_restart_timer_settles_its_record() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: the test owns the fresh supervisor.
        unsafe {
            let (sup, _child, _self_actor) = make_supervisor_with_child();
            let timers = Arc::clone(&(*sup).restart_timers);
            let record = crate::exit_status::open_supervised_fault();
            assert!(schedule_delayed_restart(
                sup,
                0,
                Duration::from_secs(30),
                record
            ));
            assert!(
                crate::exit_status::supervised_fault_is_open(record),
                "arming transfers the record to the timer; it does not settle it"
            );

            timers.cancel();
            assert_eq!(timers.armed_for_test(), 0);
            assert!(
                !crate::exit_status::supervised_fault_is_open(record),
                "a cancelled timer settles the record it owned"
            );
            hew_supervisor_stop(sup);
        }
    }

    #[test]
    fn wheel_cancellation_reclaims_restart_payload() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: the test owns the supervisor and wheel. Cancellation removes
        // the wheel entry before either is freed.
        unsafe {
            let (sup, _child, _self_actor) = make_supervisor_with_child();
            let timers = Arc::clone(&(*sup).restart_timers);
            let wheel = crate::timer_wheel::hew_timer_wheel_new();
            let record = crate::exit_status::open_supervised_fault();
            assert!(arm_restart_timer(
                &timers,
                wheel,
                (*sup).local_pid_id,
                0,
                Duration::from_secs(24),
                record,
            ));
            assert_eq!(timers.armed_for_test(), 1);

            timers.cancel();
            assert_eq!(timers.armed_for_test(), 0);
            assert!(!crate::exit_status::supervised_fault_is_open(record));
            assert_eq!(
                crate::timer_wheel::hew_timer_wheel_next_deadline_ms(wheel),
                -1,
            );
            crate::timer_wheel::hew_timer_wheel_free(wheel);
            hew_supervisor_stop(sup);
        }
    }

    #[test]
    fn public_stop_cancels_long_restart_timer_promptly() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: public stop owns and reclaims the fresh supervisor.
        unsafe {
            let (sup, _child, _self_actor) = make_supervisor_with_child();
            let timers = Arc::clone(&(*sup).restart_timers);
            assert!(schedule_delayed_restart(
                sup,
                0,
                LONG_BACKOFF,
                FaultRecord::NONE
            ));
            assert_eq!(timers.armed_for_test(), 1);

            hew_supervisor_stop(sup);
            assert_eq!(timers.armed_for_test(), 0);
        }
    }

    #[test]
    fn runtime_cleanup_cancels_nested_supervisor_timer_in_one_pass() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: the test builds one parent-owned nested tree, then canonical
        // cleanup recursively cancels every timer before reclaiming either Box.
        unsafe {
            let (parent, _parent_child, _parent_self) = make_supervisor_with_child();
            let (nested, _nested_child, _nested_self) = make_supervisor_with_child();
            attach_nested(parent, nested);
            let timers = Arc::clone(&(*nested).restart_timers);
            assert!(schedule_delayed_restart(
                nested,
                0,
                LONG_BACKOFF,
                FaultRecord::NONE
            ));
            assert_eq!(timers.armed_for_test(), 1);

            crate::scheduler::hew_runtime_cleanup();
            assert_eq!(timers.armed_for_test(), 0);
            assert!(
                crate::runtime::default_runtime_ptr(Ordering::Acquire).is_null(),
                "nested timer cancellation must finish in the initial cleanup pass"
            );
        }
    }

    /// A linked actor's exit is queued before the supervisor hears of the
    /// crash, so no restart can come between the two.
    #[test]
    fn a_crash_reaches_linked_actors_before_the_supervisor() {
        let sched = crate::scheduler::NoWorkerSchedulerForTest::install();
        // SAFETY: the test owns the tree and the linked actor, and runs their
        // turns itself.
        unsafe {
            let (sup, child, self_actor) = make_supervisor_with_child();
            while sched.activate_one_global() {}
            let linked = actor::hew_actor_spawn(ptr::null_mut(), 0, Some(noop_child_dispatch));
            crate::link::hew_actor_link(linked, child);
            actor::hew_actor_trap(child, 1);
            let mut woken = Vec::new();
            while let Some(next) = sched.take_global_with_queue_ref() {
                woken.push(next);
                crate::activation::activate_queued_actor(next, None);
            }
            assert_eq!(woken, [linked, self_actor]);
            hew_supervisor_stop(sup);
        }
    }

    /// A restart is exported as a trace event of its own, in a sampled trace.
    #[cfg(feature = "profiler")]
    #[test]
    fn a_restart_is_traced_in_a_sampled_trace() {
        let sched = crate::scheduler::NoWorkerSchedulerForTest::install();
        crate::tracing::hew_trace_reset();
        crate::tracing::hew_trace_enable(1);
        // SAFETY: the test owns the tree and runs its turns itself.
        unsafe {
            let sup = spawn_tree(
                STRATEGY_ONE_FOR_ONE,
                1,
                &[role(ROLE_KIND_ACTOR, RESTART_PERMANENT, 0, spawn_plain)],
            );
            let child = locked_roster!(sup).children[0];
            actor::hew_actor_trap(child, 1);
            while sched.activate_one_global() {}
            hew_supervisor_stop(sup);
        }
        let events: Vec<serde_json::Value> =
            serde_json::from_str(&crate::tracing::drain_events_json()).expect("valid JSON");
        crate::tracing::hew_trace_enable(0);
        crate::tracing::hew_trace_reset();
        let restarts: Vec<_> = events
            .iter()
            .filter(|event| event["event_type"] == "supervisor_restart")
            .collect();
        assert_eq!(restarts.len(), 1, "{events:?}");
        let trace = restarts[0]["trace_id"].as_str().expect("a trace id");
        assert!(trace.chars().any(|digit| digit != '0'), "{}", restarts[0]);
    }

    #[test]
    fn supervisor_restart_completes_while_metrics_reset_runs_in_parallel() {
        let _rt = crate::runtime_test_guard();
        let _scheduler = RealSchedulerGuard::new();
        // SAFETY: this test owns the supervisor and joins the concurrent
        // metrics caller before stopping it.
        unsafe {
            let (sup, child, _self_actor) = make_supervisor_with_child();
            locked_roster!(sup).child_specs[0].restart_policy = RESTART_PERMANENT;
            let child_id = (*child).id;

            let started = Arc::new(std::sync::Barrier::new(2));
            let reset_started = Arc::clone(&started);
            let resetter = std::thread::spawn(move || {
                reset_started.wait();
                for _ in 0..2_048 {
                    crate::scheduler::hew_sched_metrics_reset();
                }
            });

            started.wait();
            actor::hew_actor_trap(child, 1);
            wait_until(|| {
                // The supervisor frees a child only once it has left the
                // roster, so the lock keeps this one for the read.
                let roster = locked_roster!(sup);
                let now = roster.children[0];
                !now.is_null() && (*now).id != child_id
            });
            resetter.join().expect("metrics resetter must not panic");
            hew_supervisor_stop(sup);
        }
    }

    /// Installs a worker-backed scheduler for tests that need real dispatch,
    /// and tears it down symmetrically. `runtime_test_guard` alone installs a
    /// worker-LESS placeholder, so nothing would ever run a handler.
    struct RealSchedulerGuard;

    impl RealSchedulerGuard {
        fn new() -> Self {
            crate::scheduler::init_real_scheduler_for_test();
            Self
        }
    }

    impl Drop for RealSchedulerGuard {
        fn drop(&mut self) {
            crate::scheduler::hew_sched_shutdown();
            crate::scheduler::hew_runtime_cleanup();
        }
    }

    /// Byte-compatible replica of the internal supervision event payload, as
    /// an attacker holding a supervisor's actor handle would hand-build it.
    /// Declared independently of `ChildEvent` so the forgery test keeps its
    /// teeth even if the internal struct is retyped.
    #[repr(C)]
    struct ForgedChildEvent {
        child_index: c_int,
        child_id: u64,
        exit_state: c_int,
        crash_code: c_int,
    }

    /// A supervision event forged on the USER queue must never free a live
    /// child.
    ///
    /// `hew_actor_send` is public C ABI and routes to the USER queue. Before
    /// the sys/user channel split, `supervisor_dispatch_impl` matched on the
    /// raw `msg_type` VALUE with no provenance gate, so a forged `ChildEvent`
    /// delivered on the user queue drove `take_child_slot` +
    /// `hew_actor_free` on a live child — a use-after-free reachable with no
    /// hash collision. Supervision events now arrive only through the typed
    /// system dispatch entry point, which the user queue cannot reach.
    #[test]
    fn user_queue_supervision_value_does_not_free_a_live_child() {
        let _rt = crate::runtime_test_guard();
        let _sched = RealSchedulerGuard::new();
        // SAFETY: the test owns the supervisor tree for the whole body.
        unsafe {
            let (sup, child, self_actor) = make_supervisor_with_child();
            let child_id = (*child).id;
            assert!(
                actor::is_actor_live_with_id(child_id, child),
                "precondition: the child is live before the forged send"
            );

            // The forged payload an attacker holding the supervisor's actor
            // handle would build: index 0, the live child's id, Crashed.
            let forged = ForgedChildEvent {
                child_index: 0,
                child_id,
                exit_state: HewActorState::Crashed as c_int,
                crash_code: 0,
            };
            // Every value in the former reserved block, not just the
            // supervision one: none may reach the system handler.
            for forged_type in 100..=105_i32 {
                crate::actor::hew_actor_send(
                    self_actor,
                    forged_type,
                    (&raw const forged).cast::<c_void>().cast_mut(),
                    std::mem::size_of::<ForgedChildEvent>(),
                );
            }

            // The supervisor has dispatched every forged send once its mailbox
            // is empty and it is idle again.
            wait_until(|| {
                crate::mailbox::hew_mailbox_len((*self_actor).mailbox.cast()) == 0
                    && (*self_actor).actor_state.load(Ordering::Acquire)
                        == HewActorState::Idle as i32
            });
            assert!(
                actor::is_actor_live_with_id(child_id, child),
                "a user-queue send of a reserved system value freed a LIVE \
                 supervised child (use-after-free)"
            );
            assert_eq!(locked_roster!(sup).children, [child]);

            // The child's own end does reach the supervisor, so its survival
            // above was not a supervisor that hears nothing.
            actor::hew_actor_trap(child, 1);
            wait_until(|| !actor::is_actor_live_with_id(child_id, child));

            hew_supervisor_stop(sup);
        }
    }

    static TEARDOWN_RACE_STATE: u64 = 17;
    static TEARDOWN_RACE_DROP_COUNT: AtomicUsize = AtomicUsize::new(0);

    unsafe extern "C" fn count_teardown_race_state_drop(_state: *mut c_void) {
        TEARDOWN_RACE_DROP_COUNT.fetch_add(1, Ordering::SeqCst);
    }

    unsafe fn counted_child() -> *mut HewActor {
        // SAFETY: the spawn copies the state, and the fresh actor is still
        // unpublished.
        unsafe {
            let child = actor::hew_actor_spawn(
                (&raw const TEARDOWN_RACE_STATE).cast_mut().cast(),
                std::mem::size_of::<u64>(),
                Some(noop_child_dispatch),
            );
            actor::hew_actor_set_state_drop(child, count_teardown_race_state_drop);
            child
        }
    }

    child_constructor!(spawn_counted, counted_child());

    unsafe fn make_supervisor_with_counted_child() -> *mut HewSupervisor {
        // SAFETY: the constructor never waits, and the tree is the caller's.
        unsafe {
            spawn_tree(
                STRATEGY_ONE_FOR_ONE,
                1,
                &[role(ROLE_KIND_ACTOR, RESTART_TEMPORARY, 0, spawn_counted)],
            )
        }
    }

    fn assert_cleanup_waits_for_synchronous_stop_owner(stop_by_token: bool) {
        let _rt = crate::runtime_test_guard();
        TEARDOWN_RACE_DROP_COUNT.store(0, Ordering::SeqCst);
        // SAFETY: the helper returns one live test-owned supervisor.
        let sup = unsafe { make_supervisor_with_counted_child() };
        if stop_by_token {
            // Exercise recursive supervisor destruction after cleanup has closed
            // new teardown admission. The child must share the parent's lease.
            // SAFETY: both fresh supervisors are test-owned and unparented.
            let child = unsafe { make_supervisor_with_counted_child() };
            // SAFETY: the pointers are live and distinct.
            unsafe { attach_nested(sup, child) };
        }
        // SAFETY: this top-level root remains live until the stop owner or
        // canonical cleanup consumes it.
        unsafe { roots::hew_shutdown_register_supervisor(sup) };
        // SAFETY: the supervisor remains live until one of the joined owners
        // reclaims it.
        let token = unsafe { hew_supervisor_direct_id(sup) };

        let teardown_entered = Arc::new(std::sync::Barrier::new(2));
        let teardown_release = Arc::new(std::sync::Barrier::new(2));
        let entered_hook = teardown_entered.clone();
        let release_hook = teardown_release.clone();
        let paused = Arc::new(AtomicBool::new(false));
        let paused_hook = paused.clone();
        let _hook = install_supervisor_teardown_hook_for_test(Arc::new(move || {
            if !paused_hook.swap(true, Ordering::AcqRel) {
                entered_hook.wait();
                release_hook.wait();
            }
        }));

        let sup_addr = sup as usize;
        let stop = std::thread::spawn(move || {
            if stop_by_token {
                hew_local_pid_supervisor_stop(token)
            } else {
                // SAFETY: the test keeps the registered allocation live until
                // this raw stop has acquired its teardown lease.
                unsafe { hew_supervisor_stop(sup_addr as *mut HewSupervisor) };
                0
            }
        });
        teardown_entered.wait();

        assert!(!crate::shutdown::is_supervisor_registered_for_test(sup));
        assert_eq!(
            crate::lifetime::local_handles::current_supervisor_counts_for_test(),
            if stop_by_token { (1, 2) } else { (0, 1) }
        );
        assert_eq!(
            crate::lifetime::local_handles::current_supervisor_teardown_state_for_test(),
            (true, 1)
        );

        let drain_entered = Arc::new(std::sync::Barrier::new(2));
        let drain_release = Arc::new(std::sync::Barrier::new(2));
        crate::lifetime::local_handles::install_current_supervisor_teardown_drain_hook_for_test(
            drain_entered.clone(),
            drain_release.clone(),
        );
        let (cleanup_done_tx, cleanup_done_rx) = std::sync::mpsc::channel();
        let cleanup = std::thread::spawn(move || {
            crate::scheduler::hew_runtime_cleanup();
            cleanup_done_tx
                .send(())
                .expect("cleanup completion receiver");
        });
        drain_entered.wait();
        assert_eq!(
            crate::lifetime::local_handles::current_supervisor_teardown_state_for_test(),
            (false, 1)
        );
        assert!(matches!(
            cleanup_done_rx.try_recv(),
            Err(std::sync::mpsc::TryRecvError::Empty)
        ));
        assert_eq!(TEARDOWN_RACE_DROP_COUNT.load(Ordering::SeqCst), 0);

        teardown_release.wait();
        assert_eq!(stop.join().expect("stop thread"), 0);
        drain_release.wait();
        cleanup.join().expect("cleanup thread");
        cleanup_done_rx.recv().expect("cleanup completion");
        assert_eq!(
            TEARDOWN_RACE_DROP_COUNT.load(Ordering::SeqCst),
            if stop_by_token { 2 } else { 1 }
        );
        assert_eq!(
            crate::lifetime::local_handles::current_supervisor_counts_for_test(),
            (0, 0)
        );
    }

    #[test]
    fn runtime_cleanup_waits_for_synchronous_token_stop_owner() {
        assert_cleanup_waits_for_synchronous_stop_owner(true);
    }

    #[test]
    fn runtime_cleanup_waits_for_synchronous_raw_stop_owner() {
        assert_cleanup_waits_for_synchronous_stop_owner(false);
    }

    /// Resolve a supervisor route through a pin, as a live caller does, and
    /// report whether it is running. The access hook runs while the pin is held.
    fn resolve_supervisor_running(token: crate::lifetime::local_handles::HewLocalPidId) -> c_int {
        let Some(pin) = crate::lifetime::local_handles::pin_current_supervisor(token) else {
            return 0;
        };
        run_supervisor_access_hook_for_test();
        let sup = pin.supervisor();
        // SAFETY: the pin keeps the supervisor allocation live.
        c_int::from(unsafe {
            (*sup).running.load(Ordering::Acquire) != 0 && !(*sup).cancelled.load(Ordering::Acquire)
        })
    }

    /// The stop request returns at once; the published teardown reclaims the
    /// tree only once the operation that pinned it has finished.
    #[test]
    fn direct_supervisor_pin_blocks_stop_reclamation_until_use_finishes() {
        let _rt = crate::runtime_test_guard();
        let _sched = RealSchedulerGuard::new();
        // SAFETY: this test owns the fresh supervisor.
        let sup = unsafe { new_supervisor(STRATEGY_ONE_FOR_ONE, 1, 1_000_000_000) };
        assert!(!sup.is_null());
        // SAFETY: the published teardown owns the allocation once stopped.
        unsafe { (*sup).running.store(1, Ordering::Release) };
        // SAFETY: sup is a live supervisor created above.
        let token = unsafe { hew_supervisor_direct_id(sup) };

        let entered = Arc::new(std::sync::Barrier::new(2));
        let release = Arc::new(std::sync::Barrier::new(2));
        let entered_hook = entered.clone();
        let release_hook = release.clone();
        let hook = install_supervisor_access_hook_for_test(Arc::new(move || {
            entered_hook.wait();
            release_hook.wait();
        }));
        let resolver = std::thread::spawn(move || resolve_supervisor_running(token));
        entered.wait();

        assert_eq!(hew_local_pid_supervisor_stop(token), 0);
        assert_eq!(
            crate::lifetime::local_handles::current_supervisor_counts_for_test().0,
            0,
            "the stop retires the route at once"
        );
        assert!(
            crate::lifetime::local_handles::current_supervisor_teardowns_in_flight(),
            "the teardown waits for the pinned use"
        );

        release.wait();
        assert_eq!(resolver.join().expect("resolver thread"), 0);
        drop(hook);
        wait_for_published_stops();
        assert_eq!(hew_local_pid_supervisor_stop(token), 1);
        assert_eq!(
            crate::lifetime::local_handles::current_supervisor_counts_for_test(),
            (0, 0)
        );
    }

    #[test]
    fn supervisor_close_wins_before_late_resolver_pin() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: this test owns the fresh supervisor.
        let sup = unsafe { new_supervisor(STRATEGY_ONE_FOR_ONE, 1, 1_000_000_000) };
        assert!(!sup.is_null());
        // SAFETY: sup is live.
        let token = unsafe { hew_supervisor_direct_id(sup) };

        let close_entered = Arc::new(std::sync::Barrier::new(2));
        let close_release = Arc::new(std::sync::Barrier::new(2));
        let entered_hook = close_entered.clone();
        let release_hook = close_release.clone();
        let _close_hook = install_supervisor_close_hook_for_test(Arc::new(move || {
            entered_hook.wait();
            release_hook.wait();
        }));
        let access_ran = Arc::new(AtomicBool::new(false));
        let access_ran_hook = access_ran.clone();
        let _access_hook = install_supervisor_access_hook_for_test(Arc::new(move || {
            access_ran_hook.store(true, Ordering::Release);
        }));

        let stop = std::thread::spawn(move || hew_local_pid_supervisor_stop(token));
        close_entered.wait();
        assert_eq!(resolve_supervisor_running(token), 0);
        assert!(!access_ran.load(Ordering::Acquire));
        close_release.wait();
        assert_eq!(stop.join().expect("stop thread"), 0);
        assert_eq!(
            crate::lifetime::local_handles::current_supervisor_counts_for_test(),
            (0, 0)
        );
    }

    #[test]
    fn runtime_cleanup_waits_for_supervisor_pin_then_empties_controls() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: this test owns the fresh supervisor.
        let sup = unsafe { new_supervisor(STRATEGY_ONE_FOR_ONE, 1, 1_000_000_000) };
        assert!(!sup.is_null());
        // SAFETY: sup is live and registered as a cleanup root below.
        let token = unsafe { hew_supervisor_direct_id(sup) };
        // SAFETY: this fresh supervisor remains live until cleanup consumes it.
        unsafe { roots::hew_shutdown_register_supervisor(sup) };

        let entered = Arc::new(std::sync::Barrier::new(2));
        let release = Arc::new(std::sync::Barrier::new(2));
        let entered_hook = entered.clone();
        let release_hook = release.clone();
        let _hook = install_supervisor_access_hook_for_test(Arc::new(move || {
            entered_hook.wait();
            release_hook.wait();
        }));
        // The resolver stands in for a running thread that holds the pin:
        // cleanup waits for it rather than finding the program stalled.
        let resolving = crate::shutdown::HostSource::register();
        let resolver = std::thread::spawn(move || resolve_supervisor_running(token));
        entered.wait();

        let (done_tx, done_rx) = std::sync::mpsc::channel();
        let cleanup = std::thread::spawn(move || {
            crate::scheduler::hew_runtime_cleanup();
            done_tx.send(()).expect("cleanup completion receiver");
        });
        // Cleanup retires the supervisor routes before it waits for the pin.
        wait_until(|| crate::lifetime::local_handles::current_supervisor_counts_for_test().0 == 0);
        assert!(matches!(
            done_rx.try_recv(),
            Err(std::sync::mpsc::TryRecvError::Empty)
        ));

        release.wait();
        assert_eq!(resolver.join().expect("resolver thread"), 0);
        drop(resolving);
        cleanup.join().expect("cleanup thread");
        done_rx.recv().expect("cleanup completion");
    }

    #[test]
    fn owned_stop_returns_root_to_cleanup_when_access_close_fails() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: this test owns the fresh top-level supervisor.
        let sup = unsafe { new_supervisor(STRATEGY_ONE_FOR_ONE, 1, 1_000_000_000) };
        assert!(!sup.is_null());
        // Mirror the deferred/token handoff: canonical cleanup ownership is
        // removed only after teardown admission and the exact owner claim.
        // SAFETY: `sup` remains live through this fail-closed handoff.
        unsafe { roots::hew_shutdown_register_supervisor(sup) };
        // SAFETY: `sup` is a live supervisor in the current runtime.
        let teardown = unsafe { begin_supervisor_teardown(sup) }.expect("teardown lease");
        assert_eq!(
            claim_supervisor_teardown(sup),
            crate::lifetime::local_handles::TeardownClaim::Won
        );
        // SAFETY: the teardown owner now holds the allocation exclusively.
        unsafe { roots::hew_shutdown_unregister_supervisor(sup) };

        FAIL_NEXT_SUPERVISOR_ACCESS_CLOSE.with(|slot| slot.set(true));
        // SAFETY: the exact teardown owner hands over the live allocation; a
        // worker-less runtime runs the teardown here.
        unsafe { teardown::publish_teardown(sup, teardown.clone()) };

        assert!(
            crate::shutdown::is_supervisor_registered_for_test(sup),
            "failed access close must return the top-level allocation to cleanup"
        );
        // The handoff remains claimed until canonical post-worker cleanup so a
        // racing worker cannot become a second destructor.
        // SAFETY: the restored root keeps `sup` live until cleanup below.
        assert!(unsafe { teardown_is_claimed(sup) });
        drop(teardown);
        crate::scheduler::hew_runtime_cleanup();
    }

    #[test]
    fn refused_stop_keeps_a_handed_back_root_for_cleanup() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: this test owns the fresh top-level supervisor.
        let sup = unsafe { new_supervisor(STRATEGY_ONE_FOR_ONE, 1, 1_000_000_000) };
        assert!(!sup.is_null());
        // A teardown owner that ran out of time hands the allocation back to
        // canonical cleanup as a root and keeps its claim.
        assert_eq!(
            claim_supervisor_teardown(sup),
            crate::lifetime::local_handles::TeardownClaim::Won
        );
        // SAFETY: the claimed allocation stays live through this handback.
        unsafe { return_supervisor_to_runtime_cleanup(sup) };
        // Shutdown takes each root before stopping it; the claim refuses.
        let taken = roots::take_supervisor_roots();
        assert_eq!(taken.len(), 1);
        assert!(!crate::shutdown::is_supervisor_registered_for_test(sup));
        for root in taken {
            root.stop();
        }
        assert!(
            crate::shutdown::is_supervisor_registered_for_test(sup),
            "a refused stop must leave the handed-back root to canonical cleanup"
        );
        // Cleanup asserts that no supervisor control survives it.
        crate::scheduler::hew_runtime_cleanup();
        assert!(
            crate::runtime::default_runtime_ptr(Ordering::Acquire).is_null(),
            "cleanup must reclaim the handed-back supervisor and the runtime"
        );
    }

    /// A stop request returns at once, even from the dispatch of a child it
    /// stops. A runtime without workers runs the teardown to the wait it can
    /// never leave and hands the tree back to runtime cleanup, which
    /// reclaims it.
    #[test]
    fn worker_less_stop_hands_a_tree_it_cannot_finish_back_to_cleanup() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: this test owns the supervisor tree and only mutates the
        // current actor context within the test thread.
        unsafe {
            let (sup, child, _self_actor) = make_supervisor_with_child();
            roots::hew_shutdown_register_supervisor(sup);
            let child_id = (*child).id;
            (*child)
                .actor_state
                .store(HewActorState::Running as i32, Ordering::Release);

            let ctx = TestExecutionContext::install(HewExecutionContext {
                actor: child,
                actor_id: child_id,
                ..HewExecutionContext::default()
            });
            hew_supervisor_stop(sup);
            assert!(
                actor::is_actor_live_with_id(child_id, child),
                "the stop returns while the child's turn still runs"
            );
            assert!(
                crate::shutdown::is_supervisor_registered_for_test(sup),
                "the tree no worker can finish goes back to runtime cleanup"
            );
            assert!(teardown_is_claimed(sup), "cleanup is its only destructor");

            drop(ctx);
            (*child)
                .actor_state
                .store(HewActorState::Stopped as i32, Ordering::Release);
            crate::scheduler::hew_runtime_cleanup();
            assert!(crate::runtime::default_runtime_ptr(Ordering::Acquire).is_null());
        }
    }

    #[test]
    fn stop_supervisor_from_child_terminate_returns_at_once() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: the unfinished terminate keeps the child allocated until its
        // owner releases the gate after observing the reentrant stop return.
        unsafe {
            let (sup, child, _self_actor) = make_supervisor_with_child();
            roots::hew_shutdown_register_supervisor(sup);
            let child_id = (*child).id;
            (*child)
                .actor_state
                .store(HewActorState::Stopped as i32, Ordering::Release);
            (*child).terminate_called.store(true, Ordering::Release);
            (*child).terminate_finished.store(false, Ordering::Release);

            let (returned_tx, returned_rx) = std::sync::mpsc::channel();
            let supervisor_addr = sup as usize;
            let child_addr = child as usize;
            let callback = std::thread::spawn(move || {
                let _ctx = TestExecutionContext::install(HewExecutionContext {
                    actor: child_addr as *mut HewActor,
                    actor_id: child_id,
                    ..HewExecutionContext::default()
                });
                hew_supervisor_stop(supervisor_addr as *mut HewSupervisor);
                returned_tx.send(()).unwrap();
            });
            let returned = returned_rx.recv_timeout(Duration::from_secs(2));
            (*child).terminate_finished.store(true, Ordering::Release);
            callback.join().unwrap();
            assert!(
                returned.is_ok(),
                "reentrant supervisor stop must return before terminate completes"
            );
            // No worker runs the rest: the tree went back to runtime cleanup.
            assert!(crate::shutdown::is_supervisor_registered_for_test(sup));
            crate::scheduler::hew_runtime_cleanup();
            assert!(crate::runtime::default_runtime_ptr(Ordering::Acquire).is_null());
        }
    }

    #[test]
    fn group_restart_frees_a_silent_sibling_once_its_stop_finishes() {
        let _rt = crate::runtime_test_guard();
        // A raw-spawn sibling has no completion to report its end, so the group
        // looks again at the next idle edge. While its terminate runs the
        // group holds it; once terminate finishes, the group's next look
        // frees it on the supervisor's turn, with no thread of its own.
        // SAFETY: this test owns the supervisor tree and gates the sibling's
        // terminate through test-controlled atomics.
        unsafe {
            let (sup, child, _self_actor) = make_supervisor_with_child();
            let child_id = (*child).id;
            let taken = take_child_slot(&raw mut *sup, 0);
            assert_eq!(taken, child);
            let child_ref = &*child;
            child_ref
                .actor_state
                .store(HewActorState::Stopped as i32, Ordering::Release);
            child_ref.terminate_called.store(true, Ordering::Release);
            child_ref.terminate_finished.store(false, Ordering::Release);

            let mut group = PendingGroupRestart::new(&raw mut *sup);
            group.stopping.push(child_stop::ChildStop::begin(
                child, -1, None, None, None, None,
            ));
            assert!(
                !group.advance_stops(),
                "a running terminate holds the group"
            );
            assert!(actor::is_actor_live_with_id(child_id, child));

            child_ref.terminate_finished.store(true, Ordering::Release);
            assert!(
                group.advance_stops(),
                "the finished sibling leaves the group"
            );
            assert!(
                !actor::is_actor_live_with_id(child_id, child),
                "the group frees the sibling once its stop finishes"
            );
            drop(group);
            hew_supervisor_stop(sup);
        }
    }

    /// A group restart whose one sibling has stopped, held out of `sup`'s
    /// roster. The sibling has no completion, so nothing signals its end
    /// but the test.
    ///
    /// # Safety
    /// `sup` is a live tree from [`make_supervisor_with_child`].
    unsafe fn group_with_a_stopped_sibling(sup: *mut HewSupervisor) -> PendingGroupRestart {
        // SAFETY: forwarded from this function's contract.
        unsafe {
            let child = take_child_slot(sup, 0);
            (*child)
                .actor_state
                .store(HewActorState::Stopped as i32, Ordering::Release);
            let mut group = PendingGroupRestart::new(sup);
            group.stopping.push(child_stop::ChildStop::begin(
                child, -1, None, None, None, None,
            ));
            group
        }
    }

    /// Whether `sup`'s self actor has taken every signal sent to it and
    /// finished the turn that took the last.
    ///
    /// # Safety
    /// `sup` is live.
    unsafe fn self_actor_is_idle(sup: *mut HewSupervisor) -> bool {
        // SAFETY: forwarded from this function's contract.
        unsafe {
            let self_actor = (*sup).self_actor();
            let mailbox = (*self_actor).mailbox.cast::<crate::mailbox::HewMailbox>();
            crate::mailbox::hew_mailbox_sys_len(mailbox) == 0
                && (*self_actor).actor_state.load(Ordering::Acquire) == HewActorState::Idle as i32
                && !(*self_actor).dispatch_active.load(Ordering::Acquire)
        }
    }

    /// # Safety
    /// `sup` is live.
    unsafe fn group_restart_pending(sup: *mut HewSupervisor) -> bool {
        // SAFETY: forwarded from this function's contract.
        unsafe { &(*sup).roster }
            .lock_or_recover()
            .pending_group_restart
            .is_some()
    }

    #[test]
    fn a_group_restart_signal_spent_on_a_held_group_is_sent_again_on_its_return() {
        let _rt = crate::runtime_test_guard();
        let _scheduler = crate::scheduler::RealSchedulerForTest::install();
        // A restart begun off the supervisor's own turn holds the group while
        // the stop it waits on finishes. The signal for that end reaches the
        // supervisor first and finds no group. Once the group is back, the
        // supervisor has to look again, or the restart waits for good.
        // SAFETY: this test owns the supervisor tree.
        unsafe {
            let (sup, _child, _self_actor) = make_supervisor_with_child();
            let group = group_with_a_stopped_sibling(sup);
            group.waker.wake();
            wait_until(|| self_actor_is_idle(sup));
            assert!(!group_restart_pending(sup));

            restart::return_group_restart(sup, group);
            wait_until(|| self_actor_is_idle(sup) && !group_restart_pending(sup));
            hew_supervisor_stop(sup);
        }
        wait_for_published_stops();
    }

    #[test]
    fn a_refused_group_restart_signal_is_sent_again_at_the_next_idle_edge() {
        let _rt = crate::runtime_test_guard();
        let _scheduler = crate::scheduler::RealSchedulerForTest::install();
        // The mailbox refuses a signal it cannot allocate. The group waits on
        // nothing else, so the signal is owed until the mailbox takes it.
        // SAFETY: this test owns the supervisor tree.
        unsafe {
            let (sup, _child, _self_actor) = make_supervisor_with_child();
            let group = group_with_a_stopped_sibling(sup);
            (*sup).roster.lock_or_recover().pending_group_restart = Some(group);

            REFUSE_GROUP_RESTART_SIGNALS.set(1);
            signal_group_restart((*sup).local_pid_id);
            assert_eq!(REFUSE_GROUP_RESTART_SIGNALS.get(), 0);

            crate::program_end::idle_edge();
            wait_until(|| self_actor_is_idle(sup) && !group_restart_pending(sup));
            hew_supervisor_stop(sup);
        }
        wait_for_published_stops();
    }

    // The report is written once for a program, so the stall is forced in a
    // process of its own.
    #[cfg(all(feature = "stall-dump", not(miri)))]
    #[test]
    fn a_stall_report_is_followed_by_the_stall_dump() {
        const CHILD: &str = "HEW_TEST_STALL_DUMP";
        let _rt = crate::runtime_test_guard();
        if std::env::var_os(CHILD).is_some() {
            // SAFETY: this process owns the supervisor tree and exits with it.
            unsafe {
                let (sup, _child, _self_actor) = make_supervisor_with_child();
                let group = group_with_a_stopped_sibling(sup);
                (*sup).roster.lock_or_recover().pending_group_restart = Some(group);
            }
            let _ = crate::program_end::recover_stall(|| true);
            crate::output::flush();
            std::process::exit(0);
        }
        let child = std::process::Command::new(std::env::current_exe().unwrap())
            .args([
                "--exact",
                "supervisor::lifecycle::tests::a_stall_report_is_followed_by_the_stall_dump",
                "--nocapture",
            ])
            .env(CHILD, "1")
            .output()
            .unwrap();
        assert!(child.status.success(), "child exited with {}", child.status);
        let stderr = String::from_utf8_lossy(&child.stderr);
        let report = stderr
            .find("hew: program cannot finish")
            .unwrap_or_else(|| panic!("no stall report in {stderr}"));
        let dump = &stderr[report..];
        assert!(
            dump.contains("stall-dump: ") && dump.contains(": group failures=0 stopping=1 "),
            "the dump shows the group the supervisor holds: {stderr}"
        );
    }

    #[test]
    fn child_get_live_returns_handle() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: test owns the supervisor tree; cleans up after assertions.
        unsafe {
            let (sup, child, _self_actor) = make_supervisor_with_child();

            let result = hew_supervisor_child_get(sup, 0);
            assert_eq!(result.tag, 0, "expected Live (tag=0)");
            assert_eq!(result.reason, ChildSlotReason::Ok as u8);
            assert_eq!(result.handle, child);

            hew_supervisor_stop(sup);
        }
    }

    /// Stable role lookup returns the child's semantic identity, never its
    /// allocation address, and the supervisor token fails closed after stop.
    #[test]
    fn local_pid_child_get_returns_token_and_rejects_retired_supervisor() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: the test owns the complete tree and retains only stable scalar
        // identities after stop reclaims the raw allocations.
        unsafe {
            let (sup, child, _self_actor) = make_supervisor_with_child();
            let supervisor_token = (*sup).local_pid_id;
            let child_token = (*child).local_pid_id;

            let live = hew_local_pid_supervisor_child_get(supervisor_token, 0);
            assert_eq!(live.tag, 0);
            assert_eq!(live.reason, ChildSlotReason::Ok as u8);
            assert_eq!(live.handle as usize, usize::from(child_token));
            assert_ne!(
                live.handle, child,
                "stable lookup exposed a raw child pointer"
            );

            let unknown = hew_local_pid_supervisor_child_get(supervisor_token, 1);
            assert_eq!(unknown.tag, 2);
            assert_eq!(unknown.reason, ChildSlotReason::UnknownSlot as u8);
            assert!(unknown.handle.is_null());

            hew_supervisor_stop(sup);
            let retired = hew_local_pid_supervisor_child_get(supervisor_token, 0);
            assert_eq!(retired.tag, 2);
            assert_eq!(retired.reason, ChildSlotReason::SupervisorShutdown as u8);
            assert!(retired.handle.is_null());
        }
    }

    /// A transient restart slot remains classified and never leaks a stale
    /// incarnation token through the stable lookup ABI.
    #[test]
    fn local_pid_child_get_null_restart_slot_is_transient() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: the test owns the tree and restores the child before teardown.
        unsafe {
            let (sup, child, _self_actor) = make_supervisor_with_child();
            let supervisor_token = (*sup).local_pid_id;
            store_child_slot(&raw mut *sup, 0, ptr::null_mut());

            let transient = hew_local_pid_supervisor_child_get(supervisor_token, 0);
            assert_eq!(transient.tag, 1);
            assert_eq!(transient.reason, ChildSlotReason::Restarting as u8);
            assert!(transient.handle.is_null());

            store_child_slot(&raw mut *sup, 0, child);
            hew_supervisor_stop(sup);
        }
    }

    unsafe fn bounded_child() -> *mut HewActor {
        // SAFETY: the options are live for the call and name no state.
        unsafe {
            let opts = actor::HewActorOpts {
                init_state: ptr::null_mut(),
                state_size: 0,
                dispatch: Some(noop_child_dispatch),
                mailbox_capacity: 1,
                overflow: crate::internal::types::HewOverflowPolicy::Block as i32,
                coalesce_match_fn: None,
                coalesce_fallback: 0,
                budget: 0,
                cycle_capable: 0,
                message_drop_fn: None,
            };
            actor::hew_actor_spawn_opts(&raw const opts)
        }
    }

    child_constructor!(spawn_bounded, bounded_child());

    #[test]
    fn native_capacity_wait_follows_a_replaced_supervised_role() {
        use crate::mailbox::native::{
            hew_actor_send_wait_free, hew_actor_send_wait_new, hew_actor_send_wait_poll,
        };
        use crate::wake::blocking::Readiness;
        unsafe extern "C" fn drop_empty(_payload: *mut c_void) {}
        let _rt = crate::runtime_test_guard();
        let sched = crate::scheduler::NoWorkerSchedulerForTest::install();
        let (ready, waker) = Readiness::new();
        // SAFETY: the worker-less fixture owns the supervisor and both incarnations.
        unsafe {
            let sup = spawn_tree(
                STRATEGY_ONE_FOR_ONE,
                1,
                &[role(ROLE_KIND_ACTOR, RESTART_PERMANENT, 0, spawn_bounded)],
            );
            let old_child = locked_roster!(sup).children[0];
            let old_id = (*old_child).id;
            let role = hew_supervisor_native_role_owner((*sup).local_pid_id, 0, false);
            let old_mailbox = (*old_child).mailbox.cast::<crate::mailbox::HewMailbox>();
            assert_eq!(
                crate::mailbox::hew_mailbox_send(old_mailbox, 1, ptr::null_mut(), 0),
                0
            );
            let caller = crate::actor_caller::HewSender::local();
            let wait = hew_actor_send_wait_new(
                role,
                7,
                ptr::null_mut(),
                0,
                drop_empty,
                waker.descriptor(),
                None,
                1,
                &raw const caller,
                core::ptr::null(),
            );
            assert_eq!(
                hew_actor_send_wait_poll(wait),
                crate::actor_native::HewSubmitStatus::Pending as i32
            );
            assert!(!ready.take_ready());
            actor::hew_actor_trap(old_child, 1);
            while sched.activate_one_global() {}
            assert!(
                ready.take_ready(),
                "retiring the old mailbox wakes its waiter"
            );
            let replacement = locked_roster!(sup).children[0];
            assert_ne!((*replacement).id, old_id);
            let replacement_mailbox = (*replacement).mailbox.cast::<crate::mailbox::HewMailbox>();
            assert_eq!(
                crate::mailbox::hew_mailbox_send(replacement_mailbox, 2, ptr::null_mut(), 0),
                0
            );
            assert_eq!(
                hew_actor_send_wait_poll(wait),
                crate::actor_native::HewSubmitStatus::Pending as i32
            );
            assert!(!ready.take_ready());
            let filler = crate::mailbox::hew_mailbox_try_recv(replacement_mailbox);
            assert!(!filler.is_null());
            crate::mailbox::hew_msg_node_free(filler);
            assert!(
                ready.take_ready(),
                "the same role waiter must subscribe to its new mailbox"
            );
            assert_eq!(
                hew_actor_send_wait_poll(wait),
                crate::actor_native::HewSubmitStatus::Accepted as i32
            );
            let request = crate::mailbox::hew_mailbox_try_recv(replacement_mailbox);
            assert!(!request.is_null());
            assert_eq!((*request).msg_type, 7);
            crate::mailbox::hew_msg_node_free(request);
            hew_actor_send_wait_free(wait);
            assert!(scheduler::discard_queued_actor_for_test(replacement));
            (*replacement)
                .actor_state
                .store(HewActorState::Idle as i32, Ordering::Release);
            hew_supervisor_stop(sup);
        }
        drop(waker);
        assert_eq!(Arc::strong_count(&ready), 1);
    }

    /// An out-of-range key returns Dead(UnknownSlot).
    #[test]
    fn child_get_unknown_key_returns_dead_unknown_slot() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: test owns the supervisor tree.
        unsafe {
            let (sup, _child, _self_actor) = make_supervisor_with_child();

            // Key 1 is out of range (only key 0 is declared).
            let result = hew_supervisor_child_get(sup, 1);
            assert_eq!(result.tag, 2, "expected Dead (tag=2)");
            assert_eq!(result.reason, ChildSlotReason::UnknownSlot as u8);
            assert!(result.handle.is_null());

            hew_supervisor_stop(sup);
        }
    }

    /// A null supervisor pointer returns Dead(SupervisorShutdown).
    #[test]
    fn child_get_null_sup_returns_dead_supervisor_shutdown() {
        // SAFETY: null pointer is the input we are testing; the function must
        // handle it gracefully and return Dead(SupervisorShutdown) without UB.
        let result = unsafe { hew_supervisor_child_get(ptr::null_mut(), 0) };
        assert_eq!(result.tag, 2, "expected Dead (tag=2)");
        assert_eq!(result.reason, ChildSlotReason::SupervisorShutdown as u8);
        assert!(result.handle.is_null());
    }

    /// A supervisor that has begun to stop does not end its children early:
    /// a child that still runs answers Live until its own end begins.
    #[test]
    fn child_get_under_a_stopping_supervisor_answers_live_while_the_child_runs() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: test owns the supervisor tree; stop is called before the
        // pointer is last used.
        unsafe {
            let (sup, _child, _self_actor) = make_supervisor_with_child();

            // Mark the supervisor stopping without running its teardown.
            (*sup).running.store(0, Ordering::Release);

            let result = hew_supervisor_child_get(sup, 0);
            assert_eq!(result.tag, 0, "expected Live (tag=0)");
            assert!(!result.handle.is_null());

            // Restore to allow normal stop.
            (*sup).running.store(1, Ordering::Release);
            hew_supervisor_stop(sup);
        }
    }

    /// While the slot is null (simulating mid-restart), the lookup returns
    /// Transient(Restarting).
    #[test]
    fn child_get_null_slot_returns_transient_restarting() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: test owns the supervisor tree; we manually null the slot to
        // simulate the restart-in-progress window, then restore it.
        unsafe {
            let (sup, child, _self_actor) = make_supervisor_with_child();

            // Simulate the restart-in-progress window: null the slot under lock.
            store_child_slot(&raw mut *sup, 0, ptr::null_mut());

            let result = hew_supervisor_child_get(sup, 0);
            assert_eq!(result.tag, 1, "expected Transient (tag=1)");
            assert_eq!(result.reason, ChildSlotReason::Restarting as u8);
            assert!(result.handle.is_null());

            // Restore the slot so teardown can reach the actor.
            store_child_slot(&raw mut *sup, 0, child);
            hew_supervisor_stop(sup);
        }
    }

    // ── Restart waits ────────────────────────────────────────────────────────

    #[test]
    fn native_restart_wait_returns_once_a_fault_rules_the_role_gone() {
        let _rt = crate::runtime_test_guard();
        let (ready, waker) = crate::wake::blocking::Readiness::new();
        // SAFETY: no workers run. The test owns the tree and publishes the
        // crash ruling the crash frame would, before the occupant leaves.
        let (healthy, ruled, notified) = unsafe {
            let (sup, child, _self_actor) = make_supervisor_with_child();
            let wait = role::restart_wait(
                (*sup).local_pid_id,
                role_book::Slot::actor(0),
                waker.descriptor(),
            );
            let healthy = hew_supervisor_native_restart_wait_poll(wait);
            let record = role::publish_crash_ruling(
                sup,
                0,
                crate::lifetime::live_actors::ActorIncarnation::of(child),
            );
            let notified = ready.take_ready();
            let ruled = hew_supervisor_native_restart_wait_poll(wait);
            crate::exit_status::settle_supervised_fault(record, FaultRuling::Unrecovered);
            hew_supervisor_native_restart_wait_free(wait);
            hew_supervisor_stop(sup);
            crate::exit_status::reset_process_exit_status();
            (healthy, ruled, notified)
        };
        assert_eq!(healthy, 1, "a healthy occupant needs no restart wait");
        assert!(notified, "the ruling's write wakes the registered observer");
        assert_eq!(
            ruled, 1,
            "a temporary role a fault rules gone is settled at once"
        );
    }

    #[test]
    fn native_restart_wait_survives_supervisor_reclamation() {
        let _rt = crate::runtime_test_guard();
        let (ready, waker) = crate::wake::blocking::Readiness::new();
        // SAFETY: the test owns the tree and observer. No worker runs, and the
        // observer must use its stable identity after teardown frees the tree.
        unsafe {
            let (sup, _, _) = make_supervisor_with_child();
            let wait = role::restart_wait(
                (*sup).local_pid_id,
                role_book::Slot::actor(0),
                waker.descriptor(),
            );
            // The supervisor has ruled a restart that has not landed.
            (*sup).book.write(
                role_book::Slot::actor(0),
                role_book::Event::Ruled(role_book::Outcome::Restart),
            );
            assert_eq!(hew_supervisor_native_restart_wait_poll(wait), 0);
            assert!(
                !crate::lifetime::local_handles::current_supervisor_control_for_raw(
                    (*sup).local_pid_id,
                    sup
                )
                .is_some_and(|control| control.has_pins()),
                "a suspended observer cannot retain an allocation pin"
            );
            hew_supervisor_stop(sup);
            assert!(ready.take_ready(), "shutdown wakes the restart observer");
            assert_eq!(hew_supervisor_native_restart_wait_poll(wait), 1);
            hew_supervisor_native_restart_wait_free(wait);
        }
    }

    /// A requested stop that cancels a nested supervisor's restart is not a
    /// failure of that supervisor: it neither gives up nor escalates, and its
    /// parent's budget is untouched (spec 5.10.3).
    #[test]
    fn a_restart_cancelled_by_a_requested_stop_does_not_escalate() {
        let _rt = crate::runtime_test_guard();
        crate::exit_status::reset_process_exit_status();
        // SAFETY: the test owns both trees; it publishes the cancellation
        // flag as a stop would, while no worker runs this supervisor's turn.
        unsafe {
            let (root, _, _) = make_supervisor_with_child();
            let (inner, _, _) = make_supervisor_with_child();
            attach_nested(root, inner);
            let record = crate::exit_status::open_supervised_fault();

            (*inner).cancelled.store(true, Ordering::Release);
            let ruling = restart::group_restart_ruling(inner, false, record);
            assert_eq!(ruling, FaultRuling::Unrecovered);
            assert_eq!(
                (*inner).running.load(Ordering::Acquire),
                1,
                "the stopping supervisor does not give up on its own"
            );
            assert!(
                locked_roster!(root)
                    .restart_times
                    .recent(crate::clock::runtime_now_ns(), (*root).window_ns)
                    == 0
            );
            crate::exit_status::settle_supervised_fault(record, ruling);

            (*inner).cancelled.store(false, Ordering::Release);
            hew_supervisor_stop(root);
        }
        crate::exit_status::reset_process_exit_status();
    }

    /// The ruling on the first child of `sup` once it was asked to stop.
    ///
    /// # Safety
    /// `sup` is live and holds an actor child in its first role.
    unsafe fn stopped_child_ruling(sup: *mut HewSupervisor) -> super::super::Ruling {
        // SAFETY: forwarded from this function's contract.
        unsafe {
            let child = locked_roster!(sup).children[0];
            super::super::role::record_end_request(child, crate::actor_native::EndCause::Stop);
            (*sup).book.read(|roles| {
                roles
                    .get(super::super::role_book::Slot::actor(0))
                    .expect("the child's role")
                    .own()
            })
        }
    }

    thread_local! {
        /// How the first child was ruled while its supervisor was still
        /// starting the second.
        static BUILDING_RULING: std::cell::Cell<Option<super::super::Ruling>> =
            const { std::cell::Cell::new(None) };
    }

    unsafe extern "C-unwind" fn spawn_after_a_stop(
        owner: crate::lifetime::local_handles::HewLocalPidId,
        config: *const c_void,
        result: *mut crate::lifetime::local_handles::HewLocalPidId,
        fault: *mut *mut crate::fault::HewFault,
        state: *mut crate::coro_state::HewCoroState,
    ) -> *mut c_void {
        let pin = crate::lifetime::local_handles::pin_current_supervisor(owner)
            .expect("the owner of a running constructor is live");
        // SAFETY: the pin keeps the owner live, and its first role started
        // before this one. The rest is the constructor's own contract.
        unsafe {
            BUILDING_RULING.set(Some(stopped_child_ruling(pin.supervisor())));
            drop(pin);
            spawn_plain(owner, config, result, fault, state)
        }
    }

    /// A nested supervisor whose budget is spent leaves its child's return to
    /// the parent, also before that parent has adopted it: until then it only
    /// looks like a root, which would rule the child gone for good.
    #[test]
    fn a_spent_budget_is_not_final_before_the_adoption() {
        let returning = super::super::Ruling::Returning(ChildSlotReason::Restarting);
        let gone = super::super::Ruling::Gone(ChildSlotReason::BudgetExhausted);
        let started = || {
            // SAFETY: the constructor never waits, and the test ends the tree.
            unsafe {
                let sup = spawn_tree(
                    STRATEGY_ONE_FOR_ONE,
                    0,
                    &[role(ROLE_KIND_ACTOR, RESTART_PERMANENT, 0, spawn_plain)],
                );
                (sup, stopped_child_ruling(sup))
            }
        };
        let building = || {
            // SAFETY: as above.
            let sup = unsafe {
                spawn_tree(
                    STRATEGY_ONE_FOR_ONE,
                    0,
                    &[
                        role(ROLE_KIND_ACTOR, RESTART_PERMANENT, 0, spawn_plain),
                        role(ROLE_KIND_ACTOR, RESTART_PERMANENT, 1, spawn_after_a_stop),
                    ],
                )
            };
            (
                sup,
                BUILDING_RULING.take().expect("the second role started"),
            )
        };

        let _rt = crate::runtime_test_guard();
        let (root, ruling) = started();
        assert_eq!(ruling, gone, "a root gives up on a spent budget");

        let nested = Arc::new(actor::AdoptionHold::new(true));
        let body = nested.enter();
        let (unstarted, ruling) = building();
        assert_eq!(ruling, returning, "while the child's body builds it");
        let (held, ruling) = started();
        assert_eq!(ruling, returning, "started, and held for the adoption");
        drop(body);

        let init = Arc::new(actor::AdoptionHold::new(false));
        let body = init.enter();
        let (own, ruling) = building();
        assert_eq!(ruling, gone, "one that an actor child starts for itself");
        drop(body);

        nested.release();
        init.release();
        let (unadopted, ruling) = started();
        assert_eq!(ruling, gone, "a supervisor no parent is to adopt");
        for sup in [root, unstarted, held, own, unadopted] {
            // SAFETY: the test owns every tree, which no worker runs.
            unsafe { hew_supervisor_stop(sup) };
        }
    }

    /// An escalation that reaches the parent after the nested role's stop
    /// was requested is declined: the role stays down, and the parent neither
    /// restarts it nor gives up over it (spec 5.2).
    #[test]
    fn an_escalation_from_a_stopped_nested_role_is_declined() {
        let _rt = crate::runtime_test_guard();
        crate::exit_status::reset_process_exit_status();
        // SAFETY: the test owns both trees and delivers the escalation as
        // the parent's dispatch would.
        unsafe {
            let (root, _, _) = make_supervisor_with_child();
            let (inner, _, _) = make_supervisor_with_child();
            attach_nested(root, inner);
            // The stop was requested; its effects are the test's to apply.
            let _ = (*root).book.write(
                super::super::role_book::Slot::nested(0),
                super::super::role_book::Event::Requested {
                    cause: crate::actor_native::EndCause::Stop,
                    budget: true,
                },
            );
            let record = crate::exit_status::open_supervised_fault();
            let mut event = ChildSupervisorEscalation {
                supervisor_index: 0,
                child_token: (*inner).local_pid_id,
                fault_record: record.as_raw(),
                exit_state: HewActorState::Crashed as c_int,
                crash_code: 0,
                declared: false,
            };
            dispatch_child_supervisor_escalated(
                root,
                (&raw mut event).cast(),
                std::mem::size_of::<ChildSupervisorEscalation>(),
            );
            assert!(!crate::exit_status::supervised_fault_is_open(record));
            assert_eq!((*root).running.load(Ordering::Acquire), 1);
            assert!(!(*root).cancelled.load(Ordering::Acquire));
            assert_eq!(locked_roster!(root).child_supervisors[0], inner);

            hew_supervisor_stop(root);
        }
        crate::exit_status::reset_process_exit_status();
    }

    /// A `temporary` child that crashes is never restarted: the decline spends
    /// the spec, so the empty slot classifies `Dead(BudgetExhausted)` instead of
    /// sitting on `Transient(Restarting)` for good.
    #[test]
    fn spent_temporary_child_slot_classifies_dead_budget_exhausted() {
        let _rt = crate::runtime_test_guard();
        let _scheduler = RealSchedulerGuard::new();
        // SAFETY: the test owns the supervisor tree.
        unsafe {
            // `make_supervisor_with_child` declares the child `temporary`.
            let (sup, child, _self_actor) = make_supervisor_with_child();

            actor::hew_actor_trap(child, 1);

            // A declined restart must settle the slot Dead.
            wait_until(|| hew_supervisor_child_get(sup, 0).tag == 2);
            let settled = hew_supervisor_child_get(sup, 0);
            assert_eq!(
                settled.reason,
                ChildSlotReason::BudgetExhausted as u8,
                "a declined restart is BudgetExhausted, not a shutdown"
            );

            hew_supervisor_stop(sup);
        }
    }

    /// A role whose nested owner has left its parent's slot answers for the
    /// actor that last held it: from that owner's live roster while its route
    /// is open, then from the ends it recorded as the route closed, which
    /// outlive both allocations while the role is named.
    #[test]
    fn a_role_past_a_vacant_nested_owner_answers_for_its_last_occupant() {
        use crate::lifetime::local_handles::{
            current_supervisor_role_owner, hew_actor_handle_release, hew_actor_handle_retain,
            HewLocalPidId, SupervisorRoleKind,
        };
        let _rt = crate::runtime_test_guard();
        let _scheduler = RealSchedulerGuard::new();
        // SAFETY: the test owns both trees and detaches the nested owner from
        // its parent's slot, as a parent restart does, before stopping it.
        unsafe {
            let (root, _, _) = make_supervisor_with_child();
            let (inner, child, _) = make_supervisor_with_child();
            attach_nested(root, inner);
            hew_actor_handle_retain((*root).local_pid_id);
            let owner = current_supervisor_role_owner(
                (*root).local_pid_id,
                0,
                SupervisorRoleKind::Supervisor,
            );
            let leaf = current_supervisor_role_owner(owner, 0, SupervisorRoleKind::Actor);
            let answer = || super::current_actor_role(leaf);

            actor::hew_actor_trap(child, 1);
            // The lookup answers Dead from the ruling as soon as the crash
            // begins; the role is read once the slot has emptied.
            wait_until(|| matches!(answer(), RoleOccupant::Vacant(_)));
            let crashed = answer();
            assert!(
                matches!(crashed, RoleOccupant::Vacant(end) if end.code == 1 && end.link_crash().is_some()),
                "the temporary leaf crashed out of its slot: {crashed:?}"
            );

            {
                let mut roster = locked_roster!(root);
                roster.child_supervisors[0] = ptr::null_mut();
                roster.child_supervisor_tokens[0] = HewLocalPidId::INVALID;
            }
            // A detached owner no longer reaches its parent, as the restart's
            // detach claim leaves it: its stop runs off the root's lifetime,
            // and the root may be freed before that stop writes anything.
            (*inner).set_parent(ptr::null_mut());
            assert_eq!(answer(), crashed, "read from the departed owner's roster");
            let inner_end = crate::lifetime::local_handles::current_supervisor_completion(
                (*inner).local_pid_id,
            )
            .expect("the nested owner has a completion");
            hew_supervisor_stop(inner);
            // A parent outlives the nested supervisor it retires: root stops
            // only once the detached owner's teardown has finished with it.
            wait_until(|| inner_end.is_finished());
            assert_eq!(answer(), crashed, "read from the ends it recorded");
            hew_supervisor_stop(root);
            assert_eq!(answer(), crashed, "the named role keeps both owners' ends");
            hew_actor_handle_release(leaf);
        }
    }

    #[test]
    fn group_decline_closes_occupied_roles_before_detach() {
        use super::role_book::{Event, Outcome, Slot};
        use crate::internal::types::HewError;

        let _rt = crate::runtime_test_guard();
        let _scheduler = RealSchedulerGuard::new();
        // SAFETY: both trees are test-owned until the final stop.
        unsafe {
            let (root, direct, _) = make_supervisor_with_child();
            let (inner, nested, _) = make_supervisor_with_child();
            attach_nested(root, inner);

            let send = |child: *mut HewActor| {
                crate::mailbox::hew_mailbox_try_send((*child).mailbox.cast(), 1, ptr::null_mut(), 0)
            };
            let book = &(*root).book;
            book.write(Slot::nested(0), Event::Ruled(Outcome::Declined));
            let nested_result = send(nested);
            let sibling = send(direct);
            book.write(Slot::actor(0), Event::GroupStop(Outcome::Declined));
            let direct_result = send(direct);
            hew_supervisor_stop(root);
            wait_for_published_stops();
            assert_eq!(nested_result, HewError::ErrClosed as i32);
            assert_eq!(sibling, HewError::Ok as i32);
            assert_eq!(direct_result, HewError::ErrClosed as i32);
        }
    }

    #[test]
    fn an_ending_tree_refuses_cooperative_admission_before_waiter_registration() {
        use crate::internal::types::{HewError, HewOverflowPolicy};
        let _rt = crate::runtime_test_guard();
        // SAFETY: this test owns the empty mailbox and both endpoint
        // references. A refusal transfers neither to the mailbox.
        unsafe {
            let mb = crate::mailbox::hew_mailbox_new_with_policy(1, HewOverflowPolicy::Block);
            let slot = crate::read_slot::hew_read_slot_new();
            let reply = crate::reply_channel::hew_reply_channel_new();
            let book = super::RoleBook::default();
            (*mb).attach_supervisor(&book.end);
            book.begin_ending(super::role::Ruling::Gone(
                ChildSlotReason::SupervisorShutdown,
            ));
            let one_way = crate::mailbox::mailbox_await_send(
                mb,
                1,
                ptr::null_mut(),
                0,
                ptr::null_mut(),
                slot,
            );
            let ask = crate::mailbox::mailbox_send_with_reply_cooperative(
                mb,
                2,
                ptr::null_mut(),
                0,
                reply.cast(),
                crate::actor_caller::local_sender(),
            );
            assert_eq!(one_way, (HewError::ErrActorStopped as i32, 0));
            assert_eq!(ask, HewError::ErrActorStopped as i32);
            assert!(crate::mailbox::hew_mailbox_try_recv(mb).is_null());
            crate::read_slot::hew_read_slot_free(slot);
            crate::reply_channel::hew_reply_channel_free(reply);
            crate::mailbox::hew_mailbox_free(mb);
        }
    }

    #[test]
    fn ending_ruling_closes_nested_mailboxes_before_waking_waiters() {
        use crate::internal::types::HewError;
        use crate::lifetime::local_handles::{
            current_supervisor_role_owner, hew_actor_handle_release, hew_actor_handle_retain,
            SupervisorRoleKind,
        };

        let _rt = crate::runtime_test_guard();
        let _scheduler = RealSchedulerGuard::new();
        // SAFETY: the test owns this live tree until the final stop. No
        // worker can retire either actor during these direct mailbox calls.
        unsafe {
            let (root, direct, _) = make_supervisor_with_child();
            let (inner, nested, _) = make_supervisor_with_child();
            attach_nested(root, inner);
            let token = (*root).local_pid_id;
            hew_actor_handle_retain(token);
            let owner = current_supervisor_role_owner(token, 0, SupervisorRoleKind::Supervisor);
            let send = |child: *mut HewActor| {
                crate::mailbox::hew_mailbox_try_send((*child).mailbox.cast(), 1, ptr::null_mut(), 0)
            };
            assert_eq!(send(nested), HewError::Ok as i32);
            // Stop exactly where an already running reader can see the
            // ruling, before any notification or child teardown.
            let gone = super::role::Ruling::Gone(ChildSlotReason::SupervisorShutdown);
            (*root).book.begin_ending(gone);
            let ruling = super::role::role_ruling(owner, 0, false);
            let attempts = [send(direct), send(nested)];
            hew_actor_handle_release(owner);
            hew_supervisor_stop(root);
            wait_for_published_stops();
            assert_eq!(ruling, gone);
            assert_eq!(attempts, [HewError::ErrClosed as i32; 2]);
        }
    }

    /// A nested branch whose stop has finished has closed its route before
    /// its parent rules the role it held. Until the parent does, a role below
    /// the branch answers by how the branch's end began: a temporary branch
    /// that was stopped is gone, not coming back.
    #[test]
    fn a_role_below_an_ended_branch_answers_before_its_parent_rules() {
        use crate::lifetime::local_handles::{
            current_supervisor_role_owner, hew_actor_handle_release, hew_actor_handle_retain,
            HewLocalPidId, SupervisorRoleKind,
        };
        let _rt = crate::runtime_test_guard();
        let _scheduler = RealSchedulerGuard::new();
        // SAFETY: the test owns both trees. The legacy attachment installs no
        // stop notification, so the parent never rules the branch's role and
        // the window stays open; the test empties the slot itself before the
        // root stops.
        unsafe {
            let (root, _, _) = make_supervisor_with_child();
            let (inner, _, _) = make_supervisor_with_child();
            attach_nested(root, inner);
            hew_actor_handle_retain((*root).local_pid_id);
            let owner = current_supervisor_role_owner(
                (*root).local_pid_id,
                0,
                SupervisorRoleKind::Supervisor,
            );
            assert_eq!(
                super::role::role_ruling(owner, 0, false),
                super::role::Ruling::Live
            );

            hew_supervisor_stop(inner);
            wait_for_published_stops();
            let ended = super::role::role_ruling(owner, 0, false);

            {
                let mut roster = locked_roster!(root);
                roster.child_supervisors[0] = ptr::null_mut();
                roster.child_supervisor_tokens[0] = HewLocalPidId::INVALID;
            }
            hew_supervisor_stop(root);
            hew_actor_handle_release(owner);
            assert_eq!(
                ended,
                super::role::Ruling::Gone(ChildSlotReason::SupervisorShutdown),
                "the stopped temporary branch is not coming back"
            );
        }
    }

    /// Restores the delayed-restart arm on the way out, so one test's injected
    /// failure cannot leak into another.
    struct FailDelayedRestartArmGuard;

    impl FailDelayedRestartArmGuard {
        fn new() -> Self {
            FAIL_DELAYED_RESTART_ARM.store(true, Ordering::Release);
            Self
        }
    }

    impl Drop for FailDelayedRestartArmGuard {
        fn drop(&mut self) {
            FAIL_DELAYED_RESTART_ARM.store(false, Ordering::Release);
        }
    }

    /// A delayed restart whose timer could not be armed retires the role.
    ///
    /// `schedule_delayed_restart` returning false is the end of the line: no
    /// timer will fire, so nothing will ever refill the slot. Left unspent it
    /// classified `Transient(Restarting)` — a restart that is not coming —
    /// which every caller reads as "wait".
    ///
    /// The arm failure is injected at the seam because the real trigger is a
    /// thread spawn refused under memory or thread-limit pressure, which cannot
    /// be produced on demand.
    #[test]
    fn unarmable_delayed_restart_retires_the_role() {
        let _rt = crate::runtime_test_guard();
        let _scheduler = RealSchedulerGuard::new();
        let _arm = FailDelayedRestartArmGuard::new();
        // SAFETY: the test owns the supervisor tree.
        unsafe {
            let (sup, child, _self_actor) = make_supervisor_with_child();
            {
                let mut roster = locked_roster!(sup);
                let spec = &mut roster.child_specs[0];
                // Restartable by policy with a declared delay, so the crash
                // takes the DELAYED path rather than restarting in line.
                spec.restart_policy = RESTART_PERMANENT;
                spec.backoff = RestartBackoff::configured(200_000_000, 200_000_000);
            }

            actor::hew_actor_trap(child, 1);

            // A role whose restart could not be armed must settle Dead, not sit on Transient
            // waiting for a timer that was never armed.
            wait_until(|| hew_supervisor_child_get(sup, 0).tag == 2);
            let settled = hew_supervisor_child_get(sup, 0);
            assert_eq!(
                settled.reason,
                ChildSlotReason::BudgetExhausted as u8,
                "an unarmable restart is a decline, not a shutdown"
            );

            hew_supervisor_stop(sup);
        }
    }

    /// When `next_restart_time_ns` is in the future (backoff window active),
    /// a null slot returns Transient(BackoffDelay).
    #[test]
    fn child_get_backoff_active_null_slot_returns_transient_backoff_delay() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: test owns the supervisor tree; we manually set next_restart_time_ns.
        unsafe {
            let (sup, child, _self_actor) = make_supervisor_with_child();

            // Empty the slot and rule its return after a backoff delay.
            store_child_slot(&raw mut *sup, 0, ptr::null_mut());
            (*sup).book.write(
                role_book::Slot::actor(0),
                role_book::Event::Ruled(role_book::Outcome::Delay(ChildSlotReason::BackoffDelay)),
            );

            let result = hew_supervisor_child_get(sup, 0);
            assert_eq!(result.tag, 1, "expected Transient (tag=1)");
            assert_eq!(result.reason, ChildSlotReason::BackoffDelay as u8);
            assert!(result.handle.is_null());

            // Restore before teardown.
            store_child_slot(&raw mut *sup, 0, child);
            hew_supervisor_stop(sup);
        }
    }

    /// Verify `ChildLookupResult` is 16 bytes and has the expected field layout.
    #[test]
    fn child_lookup_result_size_and_layout() {
        use std::mem;
        assert_eq!(
            mem::size_of::<ChildLookupResult>(),
            16,
            "ChildLookupResult must be 16 bytes for C ABI compatibility"
        );
        assert_eq!(
            mem::align_of::<ChildLookupResult>(),
            mem::align_of::<*mut HewActor>(),
            "ChildLookupResult must align to pointer size"
        );
    }

    /// A non-null child supervisor returns Live with the bit-cast pointer.
    #[test]
    fn nested_get_live_returns_handle() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: test owns both supervisor trees; cleans up after assertions.
        unsafe {
            let (sup, _child, _self_actor) = make_supervisor_with_child();
            let child_sup = new_supervisor(STRATEGY_ONE_FOR_ONE, 1, 1_000_000_000);
            assert!(!child_sup.is_null());
            assert_eq!(hew_supervisor_start(child_sup), 0);
            attach_nested(sup, child_sup);

            let result = hew_supervisor_nested_get(sup, 0);
            assert_eq!(result.tag, 0, "expected Live (tag=0)");
            assert_eq!(result.reason, ChildSlotReason::Ok as u8);
            // The handle carries the *mut HewSupervisor bit-pattern.
            assert_eq!(result.handle, child_sup.cast::<HewActor>());

            hew_supervisor_stop(sup);
        }
    }

    /// A key beyond `child_supervisors.len()` returns `Dead(UnknownSlot)`.
    #[test]
    fn nested_get_unknown_key_returns_dead_unknown_slot() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: test owns the supervisor tree.
        unsafe {
            let (sup, _child, _self_actor) = make_supervisor_with_child();
            // No nested supervisors added; key 0 is out of range.
            let result = hew_supervisor_nested_get(sup, 0);
            assert_eq!(result.tag, 2, "expected Dead (tag=2)");
            assert_eq!(result.reason, ChildSlotReason::UnknownSlot as u8);
            assert!(result.handle.is_null());

            hew_supervisor_stop(sup);
        }
    }

    /// Park a token stop that has claimed teardown and taken the root, just
    /// before it frees the supervisor. Returns the join handle and the sender
    /// that releases it.
    fn park_claimed_token_stop(
        token: crate::lifetime::local_handles::HewLocalPidId,
    ) -> (
        std::thread::JoinHandle<c_int>,
        std::sync::mpsc::Sender<()>,
        SupervisorTestHookGuard,
    ) {
        const HANDSHAKE: Duration = Duration::from_secs(10);
        let (entered_tx, entered_rx) = std::sync::mpsc::channel();
        let (release_tx, release_rx) = std::sync::mpsc::channel::<()>();
        let release_rx = Mutex::new(release_rx);
        let hook = install_supervisor_teardown_hook_for_test(Arc::new(move || {
            entered_tx.send(()).expect("test waits for the parked stop");
            release_rx
                .lock_or_recover()
                .recv_timeout(HANDSHAKE)
                .expect("test releases the parked stop");
        }));
        let stop = std::thread::spawn(move || hew_local_pid_supervisor_stop(token));
        entered_rx
            .recv_timeout(HANDSHAKE)
            .expect("token stop reaches its teardown");
        (stop, release_tx, hook)
    }

    /// A raw stop that loses the claim to a live token stop (as a budget
    /// escalation starts) must not touch the supervisor: restoring its root
    /// would leave cleanup a pointer the winner frees.
    #[test]
    fn raw_stop_losing_to_a_live_token_stop_leaves_its_root_alone() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: this test owns the fresh tree until the token stop frees it;
        // the raw stop runs while the parked winner keeps it allocated.
        unsafe {
            let (sup, _child, _self_actor) = make_supervisor_with_child();
            assert!(crate::shutdown::is_supervisor_registered_for_test(sup));
            let token = (*sup).local_pid_id;
            // Shutdown's root sweep took the root before the token stop claimed.
            roots::hew_shutdown_unregister_supervisor(sup);
            let (stop, release, hook) = park_claimed_token_stop(token);
            hew_supervisor_stop(sup);
            let restored_while_owned = crate::shutdown::is_supervisor_registered_for_test(sup);
            release.send(()).unwrap();
            let rc = stop.join().unwrap();
            drop(hook);
            let dangling = crate::shutdown::is_supervisor_registered_for_test(sup);
            if dangling {
                // Keep cleanup off the freed allocation before failing.
                roots::hew_shutdown_unregister_supervisor(sup);
            }
            assert_eq!(rc, 0, "the token stop owns and completes teardown");
            assert!(
                !restored_while_owned && !dangling,
                "the losing raw stop restored a root its winner freed"
            );
        }
    }

    /// The shutdown sweep takes a root that a token stop then claims and
    /// frees before the sweep reaches it. Stopping the taken root must not
    /// read the freed allocation or restore it.
    #[test]
    fn swept_root_freed_by_a_token_stop_is_not_touched() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: this test owns the fresh tree until the token stop frees it.
        unsafe {
            let (sup, _child, _self_actor) = make_supervisor_with_child();
            let token = (*sup).local_pid_id;
            let swept = roots::take_supervisor_roots();
            assert_eq!(swept.len(), 1);
            assert_eq!(hew_local_pid_supervisor_stop(token), 0);
            for root in swept {
                root.stop();
            }
            let dangling = crate::shutdown::is_supervisor_registered_for_test(sup);
            if dangling {
                // Keep cleanup off the freed allocation before failing.
                roots::hew_shutdown_unregister_supervisor(sup);
            }
            assert!(!dangling, "the sweep restored a root a token stop freed");
        }
    }

    /// A sweep that takes a root while its token stop is still tearing it
    /// down leaves the allocation to that stop.
    #[test]
    fn swept_root_with_a_live_token_stop_is_left_to_its_owner() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: the parked token stop keeps the allocation live until it is
        // released; the sweep only touches it through its claim outcome.
        unsafe {
            let (sup, _child, _self_actor) = make_supervisor_with_child();
            let token = (*sup).local_pid_id;
            let swept = roots::take_supervisor_roots();
            let (stop, release, hook) = park_claimed_token_stop(token);
            for root in swept {
                root.stop();
            }
            let restored_while_owned = crate::shutdown::is_supervisor_registered_for_test(sup);
            release.send(()).unwrap();
            let rc = stop.join().unwrap();
            drop(hook);
            let dangling = crate::shutdown::is_supervisor_registered_for_test(sup);
            if dangling {
                roots::hew_shutdown_unregister_supervisor(sup);
            }
            assert_eq!(rc, 0);
            assert!(
                !restored_while_owned && !dangling,
                "the sweep restored a root its live owner freed"
            );
        }
    }

    /// A shutdown sweep that takes a root the moment its owner hands it back
    /// must restore it, or nothing reclaims the allocation.
    #[test]
    fn sweep_taking_a_root_as_it_is_handed_back_restores_it() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: this test owns the fresh top-level supervisor.
        let sup = unsafe { new_supervisor(STRATEGY_ONE_FOR_ONE, 1, 1_000_000_000) };
        assert!(!sup.is_null());
        // SAFETY: as above.
        unsafe { roots::hew_shutdown_register_supervisor(sup) };
        // SAFETY: as above.
        let teardown = unsafe { begin_supervisor_teardown(sup) }.expect("lease");
        assert_eq!(
            claim_supervisor_teardown(sup),
            crate::lifetime::local_handles::TeardownClaim::Won
        );
        // SAFETY: as above.
        unsafe { roots::hew_shutdown_unregister_supervisor(sup) };
        let observed = Arc::new(std::sync::atomic::AtomicUsize::new(0));
        let seen = Arc::clone(&observed);
        crate::supervisor::teardown::HANDBACK_ROOT_RESTORED_HOOK.with(|h| {
            h.set(Some(Box::new(move || {
                // The shutdown sweep (another thread in production).
                let taken = roots::take_supervisor_roots();
                seen.store(taken.len(), Ordering::SeqCst);
                for root in taken {
                    root.stop();
                }
            })));
        });
        FAIL_NEXT_SUPERVISOR_ACCESS_CLOSE.with(|slot| slot.set(true));
        // SAFETY: the exact teardown owner hands over the live allocation; a
        // worker-less runtime runs the teardown here.
        unsafe { teardown::publish_teardown(sup, teardown.clone()) };
        let registered = crate::shutdown::is_supervisor_registered_for_test(sup);
        if !registered {
            // Restore the root so cleanup reclaims it before the test fails.
            // SAFETY: still live; claimed by the handed-back owner.
            unsafe { roots::hew_shutdown_register_supervisor(sup) };
        }
        drop(teardown);
        crate::scheduler::hew_runtime_cleanup();
        assert_eq!(observed.load(Ordering::SeqCst), 1, "sweep saw the root");
        assert!(
            registered,
            "sweep inside the handback window dropped the root"
        );
    }

    #[test]
    fn nested_supervisor_teardown_retains_unvisited_siblings_when_its_scheduler_stops() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: test owns parent and both attached nested supervisors until handback cleanup.
        unsafe {
            let parent = new_supervisor(STRATEGY_ONE_FOR_ONE, 1, 1_000_000_000);
            let child_a = new_supervisor(STRATEGY_ONE_FOR_ONE, 1, 1_000_000_000);
            let child_b = new_supervisor(STRATEGY_ONE_FOR_ONE, 1, 1_000_000_000);
            assert!(!parent.is_null() && !child_a.is_null() && !child_b.is_null());
            attach_nested(parent, child_a);
            attach_nested(parent, child_b);

            (*parent)
                .roster
                .lock_or_recover()
                .retiring_children
                .push(Arc::new(
                    crate::actor_native::NativeActorCompletion::default(),
                ));

            roots::hew_shutdown_register_supervisor(parent);
            let teardown = begin_supervisor_teardown(parent).expect("lease");
            assert_eq!(
                claim_supervisor_teardown(parent),
                crate::lifetime::local_handles::TeardownClaim::Won
            );
            roots::hew_shutdown_unregister_supervisor(parent);

            crate::runtime::rt_current()
                .scheduler
                .set_shutdown_for_test();
            teardown::publish_teardown(parent, teardown.clone());
            assert!(
                crate::shutdown::is_supervisor_registered_for_test(parent),
                "a retiring child its stopped scheduler cannot finish hands the tree back after the first child"
            );
            drop(teardown);

            let remaining_nested = (*parent)
                .roster
                .lock_or_recover()
                .child_supervisors
                .iter()
                .filter(|p| !p.is_null())
                .count();
            assert_eq!(
                remaining_nested, 1,
                "unvisited nested child supervisor must remain rooted in parent roster"
            );

            (*parent).roster.lock_or_recover().retiring_children.clear();
            crate::scheduler::hew_runtime_cleanup();
        }
    }
}

// ── Failure reporting ───────────────────────────────────────────────────

/// Which child a supervisor gave up on.
#[derive(Debug, Clone, Copy)]
pub(crate) enum GiveupChild {
    /// An actor child, by roster index.
    Actor(usize),
    /// A nested supervisor, by its slot.
    Supervisor(usize),
}

/// A supervisor's display label: its type name and id.
pub(super) fn supervisor_label(sup: *mut HewSupervisor) -> String {
    // SAFETY: callers keep the supervisor live for this read.
    let type_name = unsafe { (*sup).type_name.as_deref() }.unwrap_or("supervisor");
    // SAFETY: callers keep the supervisor live for this read.
    let self_actor = unsafe { (*sup).self_actor() };
    if self_actor.is_null() {
        return type_name.to_owned();
    }
    // SAFETY: the self actor belongs to the live supervisor.
    let id = unsafe { (*self_actor).id };
    format!("{type_name}#{}", crate::pid::hew_pid_serial(id))
}

/// Whether `sup`'s pending group restart waits only on the program's own
/// work: the siblings it stops, or a replacement's `init`. A replacement
/// whose `init` waits inside the supervisor's turn holds the restart in that
/// turn, which the wait it parks on wakes.
pub(crate) fn group_waits_on_program(sup: *mut HewSupervisor) -> bool {
    // SAFETY: the caller's pin keeps the supervisor live; the roster is held
    // only to read the pending restart.
    let roster = unsafe { &(*sup).roster }.lock_or_recover();
    if roster
        .pending_group_restart
        .as_ref()
        .is_some_and(PendingGroupRestart::waits_on_program)
    {
        return true;
    }
    let dispatching = roster.dispatching;
    drop(roster);
    // SAFETY: the self actor lives as long as its pinned supervisor.
    dispatching
        && unsafe { (*sup).self_actor().as_ref() }.is_some_and(crate::turn_wait::turn_waiting)
}

/// Whether the actor type declared for a child slot is `#[background]`.
pub(crate) fn child_is_background(sup: *mut HewSupervisor, slot: u32) -> bool {
    let Ok(index) = usize::try_from(slot) else {
        return false;
    };
    // SAFETY: the caller's pin keeps the supervisor live; the roster is held
    // only to read the slot's dispatch.
    let roster = unsafe { &(*sup).roster }.lock_or_recover();
    roster
        .child_specs
        .get(index)
        .and_then(|spec| spec.dispatch)
        .is_some_and(|dispatch| crate::actor_names::is_background(dispatch as usize))
}

/// A supervisor's identity, which no later supervisor takes, unlike its
/// address.
pub(crate) fn supervisor_identity(
    sup: *mut HewSupervisor,
) -> crate::lifetime::local_handles::HewLocalPidId {
    // SAFETY: the running child's supervisor is live while it runs, and the
    // identity is fixed at construction.
    unsafe { (*sup).local_pid_id }
}

/// The role path of a supervised child, outermost supervisor first:
/// `App#1/Workers#3/worker`.
pub(crate) fn role_path(sup: *mut HewSupervisor, child_index: i32) -> String {
    let child = usize::try_from(child_index).ok().and_then(|index| {
        // SAFETY: the running child's supervisor is live while it runs; the
        // roster is held only for short bookkeeping, never across a turn.
        let roster = unsafe { &(*sup).roster }.lock_or_recover();
        let spec = roster.child_specs.get(index)?;
        Some(child_name(spec.name, &format!("child[{index}]")))
    });
    let mut path = child.unwrap_or_else(|| format!("child[{child_index}]"));
    let mut current = sup;
    while !current.is_null() {
        path = format!("{}/{path}", supervisor_label(current));
        // SAFETY: a live supervisor's parent outlives it.
        current = unsafe { (*current).parent() };
    }
    path
}

/// Report that `sup` exhausted its restart intensity on `child`: one line,
/// the give-up counter, and the unrecovered crash when nothing above it can
/// restart the subtree.
pub(crate) fn report_giveup(sup: *mut HewSupervisor, child: GiveupChild, restarts: u64) {
    // SAFETY: callers keep the supervisor live; these policy fields are
    // immutable after construction.
    let (strategy, window, root) =
        unsafe { ((*sup).strategy, (*sup).window_ns, (*sup).parent().is_null()) };
    let child = {
        // SAFETY: as above; the roster serializes the spec read.
        let roster = unsafe { &(*sup).roster }.lock_or_recover();
        match child {
            GiveupChild::Actor(index) => roster.child_specs.get(index).map_or_else(
                || format!("child[{index}]"),
                |spec| child_name(spec.name, &format!("child[{index}]")),
            ),
            GiveupChild::Supervisor(index) => format!("supervisor[{index}]"),
        }
    };
    let outcome = if root { "stopping" } else { "escalating" };
    let window = if window.is_multiple_of(1_000_000_000) {
        format!("{}s", window / 1_000_000_000)
    } else {
        format!("{window}ns")
    };
    crate::output::write(
        crate::output::Stream::Err,
        format!(
            "hew: supervisor {} [{}] giving up on child {child}: restart intensity {restarts} in {window} exceeded; {outcome}\n",
            supervisor_label(sup),
            supervisor_strategy_name(strategy),
        )
        .as_bytes(),
    );
    crate::observe::record_supervisor_giveup();
    if root {
        crate::crash::note_unrecovered_crash();
    }
}
