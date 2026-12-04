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
    let record = if data.is_null() {
        None
    } else {
        match kind {
            HewSysMsg::ChildStopped | HewSysMsg::ChildCrashed
                if data_size >= std::mem::size_of::<ChildEvent>() =>
            {
                // SAFETY: the privileged system envelope has this typed size.
                Some(unsafe { (*data.cast::<ChildEvent>()).fault_record })
            }
            HewSysMsg::ChildSupervisorEscalated
                if data_size >= std::mem::size_of::<ChildSupervisorEscalation>() =>
            {
                // SAFETY: the privileged system envelope has this typed size.
                Some(unsafe { (*data.cast::<ChildSupervisorEscalation>()).fault_record })
            }
            HewSysMsg::DelayedRestart
                if data_size >= std::mem::size_of::<DelayedRestartEvent>() =>
            {
                // SAFETY: the privileged system envelope has this typed size.
                Some(unsafe { (*data.cast::<DelayedRestartEvent>()).fault_record })
            }
            _ => None,
        }
    };
    if let Some(record) = record
        .map(FaultRecord::from_raw)
        .filter(|record| record.is_some())
    {
        crate::exit_status::settle_supervised_fault(record, FaultRuling::Unrecovered);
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
    if !current {
        crate::exit_status::settle_supervised_fault(record, FaultRuling::Unrecovered);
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
                    crate::exit_status::settle_supervised_fault(
                        event.record(),
                        FaultRuling::Unrecovered,
                    );
                }
                return true;
            }
        }

        false
    }
}

/// Rule on an elapsed restart delay for one stable role.
///
/// # Safety
///
/// `sup` is the live supervisor retained by the current dispatch.
unsafe fn dispatch_delayed_restart(sup: *mut HewSupervisor, event: &DelayedRestartEvent) {
    // S3: establish a sampled root for the delayed-restart span too
    // (this dispatch was woken by a timer-thread sys-send, which may
    // carry a zero trace context).
    crate::tracing::ensure_supervisor_trace_root();
    let record = FaultRecord::from_raw(event.fault_record);
    // SAFETY: the stable identity is resolved under the roster lock;
    // retired dynamic children are ignored. The armed timer transferred
    // the record here; the restart's EFFECT is the ruling.
    let (nested, absorbed) = {
        // SAFETY: dispatch retains this parent while resolving the stable roster identity.
        let roster = unsafe { &(*sup).roster }.lock_or_recover();
        let nested = roster.child_supervisor_specs.iter().position(|spec| {
            spec.as_ref()
                .is_some_and(|spec| spec.identity == event.child_identity)
        });
        // A group restart that already replaced this role recovered
        // its fault; restarting it again would tear down a healthy
        // group and charge the budget twice.
        let absorbed = match nested {
            Some(index) => roster.child_supervisor_specs[index]
                .as_ref()
                .is_some_and(|spec| spec.backoff.replaced_since_armed()),
            None => roster
                .child_specs
                .iter()
                .find(|spec| spec.identity == event.child_identity)
                .is_some_and(|spec| spec.backoff.replaced_since_armed()),
        };
        (nested, absorbed)
    };
    let ruling = if absorbed {
        FaultRuling::Handled
    } else if let Some(index) = nested {
        // SAFETY: the captured identity belongs to this retained parent.
        unsafe { restart_child_supervisor_with_budget(sup, index, record) }
    } else {
        // SAFETY: actor restart resolves the stable identity under its roster guard.
        unsafe { restart_with_budget_and_strategy(sup, event.child_identity, record) }
    };
    crate::exit_status::settle_supervised_fault(record, ruling);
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

    // A queued lifecycle event can outlive its parent's restart budget or
    // the program's deadline. In either case teardown owns the remaining
    // roster, and this envelope still owns its fault record. SupervisorStop
    // must reach the teardown path even while a cut is in progress.
    // SAFETY: state points to the live supervisor backing this dispatch.
    if unsafe { (*sup).running.load(Ordering::Acquire) } == 0
        || (kind != HewSysMsg::SupervisorStop && !crate::program_end::permits_restart())
    {
        // SAFETY: this dispatch owns the validated system envelope.
        unsafe { settle_stopped_child_event(kind, data, data_size) };
        return;
    }

    // SAFETY: this dispatch retains both parent and validated typed envelope.
    if unsafe { defer_construction_event(sup, kind, data, data_size) } {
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
        HewSysMsg::SupervisorStop => {
            // SAFETY: dispatch keeps the supervisor live.
            unsafe {
                publish_supervisor_cancellation(sup);
                (*sup).running.store(0, Ordering::Release);
            }
            let mut retained = Vec::new();
            for (child_sup, child_token, child_spec) in take_nested_supervisor_roster(sup) {
                if !child_sup.is_null() {
                    retain_nested_completion(sup, child_token);
                    // Admission failure means no teardown winner exists yet;
                    // retain the parent ownership edge for the later canonical
                    // parent stop. Once admission succeeds, the stable-token
                    // claim decides ownership: only its winner detaches and
                    // publishes, while a loser never touches the child pointer.
                    let Some(teardown) =
                        crate::lifetime::local_handles::begin_current_supervisor_teardown()
                    else {
                        retained.push((child_sup, child_token, child_spec));
                        continue;
                    };
                    // SAFETY: pointer/token are one extracted parent entry.
                    if unsafe { claim_nested_supervisor_for_detach(child_sup, child_token) } {
                        // SAFETY: the successful claim is passed explicitly;
                        // this stop path must not race the claim a second time.
                        unsafe {
                            stop_supervisor_with_teardown_authority(
                                child_sup,
                                teardown,
                                crate::lifetime::local_handles::TeardownClaim::Won,
                            );
                        };
                    }
                }
            }
            if !retained.is_empty() {
                // SAFETY: dispatch keeps `sup` live through this re-publication.
                let mut guard = unsafe { &(*sup).roster }.lock_or_recover();
                // SAFETY: the guard serializes this scoped mutable roster access.
                let s = &mut *guard;
                for (child_sup, child_token, child_spec) in retained {
                    // SAFETY: a retained child stays live until the later
                    // canonical parent stop reclaims it.
                    unsafe { s.push_nested(child_sup, child_token, child_spec) };
                }
            }
            // Stop each retained actor while the roster lock prevents dynamic
            // removal from reclaiming the pointer being stopped.
            // SAFETY: dispatch keeps `sup` live for the critical section.
            let guard = unsafe { &(*sup).roster }.lock_or_recover();
            // SAFETY: the guard protects this scoped roster traversal.
            let s = &*guard;
            for child in &s.children {
                if !child.is_null() {
                    // SAFETY: child pointer is valid.
                    unsafe { actor::hew_actor_stop(*child) };
                }
            }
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
}

// ---------------------------------------------------------------------------
// Public C ABI
// ---------------------------------------------------------------------------

/// Create a new supervisor.
///
/// # Panics
///
/// Panics if the current execution has no local handle authority.
///
/// # Safety
///
/// No preconditions.
#[no_mangle]
pub unsafe extern "C" fn hew_supervisor_new(
    strategy: c_int,
    max_restarts: c_int,
    window_secs: c_int,
) -> *mut HewSupervisor {
    let Some(handles) = crate::lifetime::local_handles::current_handles() else {
        set_last_error(
            "hew_supervisor_new: supervisor construction requires a local handle authority",
        );
        return ptr::null_mut();
    };
    let runtime_id = crate::platform::executor::current_runtime_id_or_default();
    let sup = Box::new(HewSupervisor {
        runtime: crate::platform::executor::RuntimeHandle::current(),
        handles: std::ptr::from_ref(handles),
        local_pid_id: crate::lifetime::local_handles::HewLocalPidId::INVALID,
        strategy,
        max_restarts,
        window_secs,
        parent: ptr::null_mut(),
        index_in_parent: 0,
        running: AtomicI32::new(0),
        token_owned: false,
        constructing: AtomicBool::new(false),
        cancelled: AtomicBool::new(false),
        restart_timers: Arc::new(RestartTimerControl::new()),
        self_actor: ptr::null_mut(),
        roster: Mutex::new(SupervisorRoster {
            children: Vec::with_capacity(SUP_INITIAL_CAPACITY),
            child_specs: Vec::with_capacity(SUP_INITIAL_CAPACITY),
            child_count: 0,
            next_child_spec_identity: 1,
            native_startup_order: Vec::new(),
            construction_events: Vec::new(),
            child_supervisors: Vec::new(),
            child_supervisor_tokens: Vec::new(),
            child_supervisor_specs: Vec::new(),
            child_supervisor_last: Vec::new(),
            retiring_children: Vec::new(),
            pending_group_restart: None,
            restart_times: restart_history::RestartHistory::default(),
            pool_slots: Vec::new(),
            pool_specs: Vec::new(),
            config_buf: ptr::null_mut(),
            config_size: 0,
            config_drop_fn: None,
            native_code: None,
        }),
        restart_epoch: (Mutex::new(0), Condvar::new()),
        native_restart_wakers: crate::wake::ReadinessRegistrations::default(),
        role_ends: Arc::default(),
    });
    let role_ends = Arc::clone(&sup.role_ends);
    let raw = Box::into_raw(sup); // ALLOCATOR-PAIRING: GlobalAlloc
    let publication = match crate::lifetime::local_handles::begin_supervisor_publication_in(handles)
    {
        Ok(publication) => publication,
        Err(error) => {
            set_last_error(format!(
                "hew_supervisor_new: handle admission failed: {error:?}"
            ));
            // SAFETY: publication failed before any control or route was stored.
            drop(unsafe { Box::from_raw(raw) });
            return ptr::null_mut();
        }
    };
    match publication.register_supervisor(runtime_id, raw, role_ends) {
        Ok(token) => {
            // SAFETY: `raw` remains exclusively construction-owned here.
            unsafe { (*raw).local_pid_id = token };
            raw
        }
        Err(error) => {
            set_last_error(format!(
                "hew_supervisor_new: handle registration failed: {error:?}"
            ));
            // SAFETY: registration rolled back without publishing this pointer.
            drop(unsafe { Box::from_raw(raw) });
            ptr::null_mut()
        }
    }
}

/// Add a child via a child spec.
///
/// The supervisor deep-copies `init_state` and `name` from the spec.
/// The caller retains ownership of the original spec and its fields
/// (including `init_state`) and must free them independently.
/// The supervisor frees its internal copies when
/// [`hew_supervisor_stop`] is called.
///
/// # Safety
///
/// - `sup` must be a valid pointer returned by [`hew_supervisor_new`].
/// - `spec` must be a valid pointer to a [`HewChildSpec`].
/// - `spec.init_state` must be valid for `spec.init_state_size` bytes
///   (or null when `init_state_size` is 0).
#[no_mangle]
pub unsafe extern "C" fn hew_supervisor_add_child_spec(
    sup: *mut HewSupervisor,
    spec: *const HewChildSpec,
) -> c_int {
    cabi_guard!(sup.is_null() || spec.is_null(), -1);
    // SAFETY: caller guarantees `spec` is a valid, aligned, initialized `HewChildSpec` pointer.
    let sp = unsafe { &*spec };

    // The v0.6 init-closure restart model: when the spec carries an `init_fn`,
    // the thunk is THE state source on the initial spawn and every restart.
    // Skip the byte-copy state template entirely — `restart_child_from_spec`
    // ignores `init_state` on the thunk path, and capturing a template here
    // would re-introduce the owned-field aliasing hazard the thunk model fixes.
    let has_init_fn = sp.init_fn.is_some();

    // Copy init wrapper bytes — only when there is no init_fn (the thunk path
    // produces state directly, leaving init_state null).
    let state_copy = if !has_init_fn && sp.init_state_size > 0 && !sp.init_state.is_null() {
        // SAFETY: init_state is valid for init_state_size bytes.
        let buf = crate::mem::buf_try_alloc(sp.init_state_size); // ALLOCATOR-PAIRING: GlobalAlloc
        if buf.is_null() {
            return -1;
        }
        // SAFETY: both pointers are valid.
        unsafe {
            ptr::copy_nonoverlapping(
                sp.init_state.cast::<u8>(),
                buf.cast::<u8>(),
                sp.init_state_size,
            );
        };
        buf
    } else {
        ptr::null_mut()
    };

    // Deep-copy name.
    let name_copy = if sp.name.is_null() {
        ptr::null_mut()
    } else {
        // SAFETY: caller guarantees name is a valid C string.
        // Portable strdup (libc::strdup unavailable on Windows-MSVC, #2505).
        unsafe { crate::cabi::cstr_strdup(sp.name) }
    };

    let mut internal_spec = InternalChildSpec {
        identity: 0,
        revision: 1,
        spent: false,
        vacated: None,
        name: name_copy,
        state_template: Arc::new(ChildStateTemplate {
            borrows_typed_fields: false,
            allocation: Arc::new(ChildStateTemplateAllocation {
                state: state_copy,
                // On the thunk path the state size is produced by the thunk
                // result, not the spec; keep it 0 so no template path can read
                // a stale size.
                size: if has_init_fn { 0 } else { sp.init_state_size },
                owns_typed_fields: false,
                state_drop: Arc::new(ChildStateDropDescriptor::new()),
            }),
            clone_fn: None,
        }),
        dispatch: sp.dispatch,
        restart_policy: sp.restart_policy,
        stop_ns: actor::DEFAULT_STOP_BUDGET_NS,
        mailbox_capacity: sp.mailbox_capacity,
        overflow: sp.overflow,
        coalesce_match_fn: sp.coalesce_match_fn,
        coalesce_fallback: sp.coalesce_fallback,
        message_drop_fn: sp.message_drop_fn,
        sys_dispatch: sp.sys_dispatch,
        native_spawn: None,
        backoff: RestartBackoff::default(),
        circuit_breaker: CircuitBreakerState::default(),
        cycle_capable: sp.cycle_capable,
        // Carried in the spec literal so the initial supervised
        // spawn — which happens inside this call via restart_child_from_spec —
        // fires the lifecycle wrapper. A post-hoc setter would run too late to
        // cover the initial fire (see hew_supervisor_set_child_lifecycle).
        lifecycle_fn: sp.lifecycle_fn,
        // Carried IN the spec literal (like lifecycle_fn) so the INITIAL spawn
        // below uses the thunk — the load-bearing first-spawn carrier. The
        // post-hoc setter is back-fill/symmetry only.
        init_fn: sp.init_fn,
        // Installed from the exact adopted supervisor config in the reservation
        // transaction below.
        config: ptr::null_mut(),
    };

    // Reserve a complete null child/spec slot in one roster critical section.
    // No callback runs under the lock; restart below validates the reserved
    // identity and publishes into the placeholder.
    let i = {
        // SAFETY: caller keeps `sup` live; config adoption and complete roster
        // reservation are one lock-protected transaction.
        let mut guard = unsafe { &(*sup).roster }.lock_or_recover();
        // SAFETY: the guard serializes this scoped mutable supervisor access.
        let s = &mut *guard;
        if has_init_fn && !sp.config.is_null() {
            if s.config_buf.is_null() {
                s.config_buf = sp.config;
                s.config_size = sp.config_size;
            } else if s.config_buf != sp.config {
                set_last_error("hew_supervisor_add_child_spec: conflicting config buffer");
                // SAFETY: `sp.config` is a sized-block-allocated orphan distinct
                // from the already-adopted buffer (ALLOCATOR-PAIRING: GlobalAlloc).
                unsafe { crate::mem::buf_free(sp.config) };
                return -1;
            }
            internal_spec.config = s.config_buf;
        }
        let i = s.child_count;
        internal_spec.identity = s.next_child_spec_identity;
        let Some(next_identity) = s.next_child_spec_identity.checked_add(1) else {
            set_last_error("hew_supervisor_add_child_spec: child-spec identity exhausted");
            return -1;
        };
        s.next_child_spec_identity = next_identity;
        s.child_specs.push(internal_spec);
        s.children.push(ptr::null_mut());
        s.child_count += 1;
        debug_assert_eq!(s.children.len(), s.child_specs.len());
        i
    };

    // SAFETY: the exact identity-backed placeholder was reserved above.
    unsafe { restart_child_from_spec(sup, i) };
    0
}

/// Start the supervisor (create its own actor).
///
/// # Safety
///
/// `sup` must be a valid pointer returned by [`hew_supervisor_new`].
#[no_mangle]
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

    // Create the supervisor's own actor. We pass a dummy state (the sup
    // pointer itself) and override it after spawn.
    // SAFETY: spawning with the supervisor dispatch function.
    // The supervisor actor has NO application handlers: its entire protocol is
    // lifecycle signals, so it registers only the SYSTEM entry point. With
    // `dispatch` left `None`, any message a program sends to the supervisor's
    // actor handle is freed unread instead of reaching supervision logic.
    let self_actor = unsafe {
        actor::hew_actor_spawn(
            sup.cast::<HewSupervisor>().cast::<c_void>(),
            std::mem::size_of::<HewSupervisor>(),
            None,
        )
    };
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

    // Override the actor's state to point to our supervisor struct directly
    // (not a deep copy — we need the supervisor to receive updates).
    // SAFETY: self_actor is valid; free the deep copy.
    unsafe {
        if !(*self_actor).state.is_null() {
            crate::mem::buf_free((*self_actor).state); // ALLOCATOR-PAIRING: GlobalAlloc
        }
        (*self_actor).state = sup.cast::<c_void>();
        (*self_actor).state_size = 0; // mark as non-owned
    }

    // SAFETY: construction has exclusive authority over the self-actor slot.
    unsafe { (*sup).self_actor = self_actor };

    // Auto-register top-level supervisors for graceful shutdown so they
    // are cleaned up even if the generated code omits an explicit stop.
    // SAFETY: construction has exclusive authority over the parent edge.
    if unsafe { (*sup).parent.is_null() } {
        // SAFETY: sup is valid and will remain valid until shutdown.
        unsafe { roots::hew_shutdown_register_supervisor(sup) };
    }

    // SAFETY: start retains both allocations until buffered admission finishes.
    unsafe { flush_construction_events(sup, self_actor) };
    0
}

/// Notify the supervisor that a supervised child ACTOR has stopped or crashed.
///
/// `child_index` is `u32`: the escalation case that formerly rode this same
/// symbol with `child_index = -1` is now
/// [`hew_supervisor_notify_child_supervisor_escalation`], so no caller —
/// external, JIT, or generated — can express the retagging value.
///
/// # Safety
///
/// - `sup` must be a valid pointer returned by [`hew_supervisor_new`].
/// - The supervisor must have been started with [`hew_supervisor_start`].
#[no_mangle]
pub unsafe extern "C" fn hew_supervisor_notify_child_actor_event(
    sup: *mut HewSupervisor,
    child_index: u32,
    child_id: u64,
    exit_state: c_int,
    crash_code: c_int,
    fault_record: u64,
) -> bool {
    let reason = crate::internal::types::ActorEndReason::from_terminal(exit_state, false);
    // SAFETY: forwards the caller's live supervisor and exact child event.
    unsafe {
        notify_child_actor_end_event(
            sup,
            child_index,
            child_id,
            exit_state,
            reason,
            crash_code,
            fault_record,
        )
    }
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
    let event = ChildEvent {
        child_index,
        child_id,
        exit_state,
        end_reason,
        crash_code,
        fault_record,
    };

    // SAFETY: the caller retains the parent through event admission.
    unsafe { admit_child_event(sup, ConstructionEvent::Actor(event)) }
}

/// Notify the supervisor that a child SUPERVISOR exhausted its restart budget
/// and escalated.
///
/// The sibling of [`hew_supervisor_notify_child_actor_event`], split out so the
/// two events cannot be confused: `supervisor_index` indexes
/// `child_supervisors`, a different collection from the one an actor event
/// indexes. The old single symbol distinguished them by `child_index == -1`,
/// which silently retagged the meaning of the neighbouring id field.
///
/// # Safety
///
/// - `sup` must be a valid pointer returned by [`hew_supervisor_new`].
/// - The supervisor must have been started with [`hew_supervisor_start`].
#[no_mangle]
pub unsafe extern "C" fn hew_supervisor_notify_child_supervisor_escalation(
    sup: *mut HewSupervisor,
    supervisor_index: u32,
    exit_state: c_int,
    crash_code: c_int,
    fault_record: u64,
) {
    cabi_guard!(sup.is_null());
    // SAFETY: the caller retains the supervisor while its current slot is copied.
    let child_token = unsafe { &(*sup).roster }
        .lock_or_recover()
        .child_supervisor_tokens
        .get(supervisor_index as usize)
        .copied()
        .unwrap_or(crate::lifetime::local_handles::HewLocalPidId::INVALID);
    let event = ChildSupervisorEscalation {
        supervisor_index,
        child_token,
        exit_state,
        crash_code,
        fault_record,
    };

    // SAFETY: the caller retains the parent through event admission.
    unsafe {
        admit_child_event(sup, ConstructionEvent::Escalated(event));
    }
}

/// Stop the supervisor and all its children.
///
/// # Safety
///
/// `sup` must be a valid pointer returned by [`hew_supervisor_new`]. The
/// pointer must not be used after this call.
unsafe fn stop_claimed_supervisor(
    sup: *mut HewSupervisor,
    root_unregistered: bool,
    teardown: crate::lifetime::local_handles::SupervisorTeardownLease,
) -> bool {
    // SAFETY: forward the caller's unique teardown ownership.
    unsafe { finish_claimed_supervisor(sup, root_unregistered, teardown, false) }
}

pub(crate) unsafe fn finish_claimed_supervisor(
    sup: *mut HewSupervisor,
    root_unregistered: bool,
    teardown: crate::lifetime::local_handles::SupervisorTeardownLease,
    defer: bool,
) -> bool {
    if defer || current_thread_owns_supervisor_tree(sup) {
        if !spawn_owned_deferred_supervisor_stop(sup, teardown.clone()) {
            if root_unregistered {
                // SAFETY: the failed handoff leaves the top-level allocation
                // live and teardown ownership is released below.
                unsafe { roots::hew_shutdown_register_supervisor(sup) };
            }
            release_supervisor_teardown(sup);
            set_last_error("hew_supervisor_stop: failed to spawn deferred stop thread");
            drop(teardown);
            return false;
        }
        if !root_unregistered {
            // Unregister once the deferred owner is guaranteed to finish.
            // SAFETY: `sup` is live and was registered when started.
            unsafe { roots::hew_shutdown_unregister_supervisor(sup) };
        }
        drop(teardown);
        return true;
    }

    if !root_unregistered {
        // Unregister before consuming the raw pointer so shutdown cannot race
        // this exact-once teardown owner.
        // SAFETY: `sup` is live and was registered when started.
        unsafe { roots::hew_shutdown_unregister_supervisor(sup) };
    }
    run_supervisor_teardown_hook_for_test();
    // SAFETY: teardown ownership is uniquely claimed by the caller.
    let complete = unsafe { stop_supervisor_owned(sup, &teardown) };
    drop(teardown);
    complete
}

/// Ownership transferred from a nonblocking supervisor request to the
/// deterministic driver's ready list. The teardown lease keeps runtime
/// cleanup from reclaiming the allocation before this entry runs.
pub(crate) struct QueuedSupervisorStop {
    pub(crate) supervisor: *mut HewSupervisor,
    pub(crate) root_unregistered: bool,
    pub(crate) teardown: crate::lifetime::local_handles::SupervisorTeardownLease,
}

// SAFETY: the teardown lease protects the supervisor allocation across the
// ready-list handoff, and exactly one driver participant consumes this entry.
unsafe impl Send for QueuedSupervisorStop {}

impl QueuedSupervisorStop {
    pub(crate) fn run(self) {
        // SAFETY: this entry exclusively owns the already-claimed teardown.
        unsafe {
            finish_claimed_supervisor(
                self.supervisor,
                self.root_unregistered,
                self.teardown,
                false,
            );
        }
    }
}

/// Stop `sup` according to the outcome of its teardown claim.
///
/// The caller claims before cancelling: cancellation can complete a pending
/// restart construction as declined, and the declined restart starts a
/// token-owned root's own stop; claiming first leaves that stop nothing to win.
///
/// # Safety
///
/// `sup` must have been live when `claim` was taken. Only a won claim lets
/// this function touch it.
pub(crate) unsafe fn stop_supervisor_with_teardown_authority(
    sup: *mut HewSupervisor,
    teardown: crate::lifetime::local_handles::SupervisorTeardownLease,
    claim: crate::lifetime::local_handles::TeardownClaim,
) {
    use crate::lifetime::local_handles::TeardownClaim;
    match claim {
        TeardownClaim::Won => {}
        // A live owner may free the allocation at any moment; leave it alone.
        TeardownClaim::Held => return,
        TeardownClaim::HandedBack => {
            // The owner gave the live top-level allocation back to canonical
            // cleanup and keeps its claim; the caller may have taken it from
            // the root set to get here. Restore the root, or nothing reclaims
            // it and the final actor sweep frees the self actor's borrowed
            // state as its own. Registration only records the pointer.
            // SAFETY: canonical cleanup owns the live allocation until it
            // consumes the restored root.
            unsafe { roots::hew_shutdown_register_supervisor(sup) };
            return;
        }
    }
    request_supervisor_shutdown(sup);
    // Retire the public route before the teardown handoff, while leaving pin
    // reclamation to the owner after its constructor cleanup has completed.
    // SAFETY: the claimed teardown owner retains this parent through closure.
    if unsafe { begin_supervisor_access_close(sup) }.is_none() {
        // SAFETY: closure failed without consuming this claimed allocation.
        unsafe { return_supervisor_to_runtime_cleanup(sup) };
        return;
    }
    // SAFETY: teardown ownership was claimed above and remains unique.
    unsafe { stop_claimed_supervisor(sup, false, teardown) };
}

/// Stop the supervisor and all its children.
///
/// # Safety
///
/// `sup` must be a valid pointer returned by [`hew_supervisor_new`]. The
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
    unsafe { stop_supervisor_with_teardown_authority(sup, teardown, claim) };
}

/// Return the stable direct identity for one supervisor allocation.
///
/// # Safety
///
/// `sup` must be a live pointer returned by [`hew_supervisor_new`].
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

/// Query a supervisor through its stable local identity.
#[no_mangle]
pub extern "C" fn hew_local_pid_supervisor_is_running(
    token: crate::lifetime::local_handles::HewLocalPidId,
) -> c_int {
    let Some(pin) = crate::lifetime::local_handles::pin_current_supervisor(token) else {
        return 0;
    };
    run_supervisor_access_hook_for_test();
    let sup = pin.supervisor();
    // SAFETY: the pin prevents reclamation through these atomic loads.
    c_int::from(unsafe {
        (*sup).running.load(Ordering::Acquire) != 0 && !(*sup).cancelled.load(Ordering::Acquire)
    })
}

/// Stop a supervisor through its stable local identity.
#[no_mangle]
pub extern "C" fn hew_local_pid_supervisor_stop(
    token: crate::lifetime::local_handles::HewLocalPidId,
) -> c_int {
    stop_local_supervisor(token, false)
}

/// Request a graceful supervisor stop without waiting for whole-tree release.
#[no_mangle]
pub extern "C" fn hew_supervisor_stop_native(token: crate::lifetime::local_handles::HewLocalPidId) {
    if let Some((owner, slot, crate::lifetime::local_handles::SupervisorRoleKind::Supervisor)) =
        crate::lifetime::local_handles::current_actor_role_owner_slot(token)
    {
        hew_supervisor_native_role_request(owner, slot, 0);
        return;
    }
    let _ = stop_local_supervisor(token, true);
}

/// Escalate a supervisor stop to forceful teardown without waiting.
#[no_mangle]
pub extern "C" fn hew_supervisor_terminate_native(
    token: crate::lifetime::local_handles::HewLocalPidId,
) {
    if let Some((owner, slot, crate::lifetime::local_handles::SupervisorRoleKind::Supervisor)) =
        crate::lifetime::local_handles::current_actor_role_owner_slot(token)
    {
        hew_supervisor_native_role_request(owner, slot, 1);
        return;
    }
    if let Some(control) =
        crate::lifetime::local_handles::pin_current_supervisor(token).map(|pin| pin.control())
    {
        control.request_terminate();
    }
    let _ = stop_local_supervisor(token, true);
}

pub(crate) fn stop_local_supervisor(
    token: crate::lifetime::local_handles::HewLocalPidId,
    defer: bool,
) -> c_int {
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
    // SAFETY: this operation's pin keeps the owner and its roster live.
    control.retain_final_roster(unsafe { snapshot_final_roster(sup) });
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
    let top_level = unsafe { (*sup).parent.is_null() };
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
    if defer && crate::driver::active() {
        crate::driver::publish_supervisor_stop(QueuedSupervisorStop {
            supervisor: sup,
            root_unregistered: top_level,
            teardown,
        });
        return 0;
    }
    // SAFETY: this token operation claimed teardown while pinned and already
    // removed the supervisor from the runtime cleanup root set.
    c_int::from(!unsafe { finish_claimed_supervisor(sup, top_level, teardown, defer) }) * 2
}

#[cfg(all(test, not(target_arch = "wasm32")))]
#[allow(
    unused_unsafe,
    reason = "test-owned raw supervisors often group several unsafe operations"
)]
mod tests {
    use super::*;
    use crate::execution_context::{HewExecutionContext, TestExecutionContext};
    use crate::scheduler;
    use std::sync::atomic::AtomicUsize;

    #[test]
    fn supervisor_cancelled_construction_settles_refused_delivered_events() {
        let _runtime = crate::runtime_test_guard();
        // SAFETY: this test exclusively owns the supervisor and typed envelopes
        // through the forced dispatch/cancellation/admission interleaving.
        unsafe {
            let sup = hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 3, 5);
            (*sup).constructing.store(true, Ordering::Release);
            (*sup).running.store(1, Ordering::Release);
            let records =
                std::array::from_fn::<_, 3, _>(|_| crate::exit_status::open_supervised_fault());
            let role = crate::exit_status::RoleKey {
                owner: (*sup).local_pid_id,
                slot: 0,
                nested: false,
            };
            for record in records {
                crate::exit_status::attribute_supervised_fault(record, vec![role]);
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
                }),
                ConstructionEvent::Escalated(ChildSupervisorEscalation {
                    supervisor_index: 0,
                    child_token: (*sup).local_pid_id,
                    exit_state: HewActorState::Crashed as i32,
                    crash_code: 212,
                    fault_record: records[1].as_raw(),
                }),
                ConstructionEvent::Delayed(DelayedRestartEvent {
                    child_identity: 1,
                    fault_record: records[2].as_raw(),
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
                    ConstructionEvent::Delayed(payload) => (
                        HewSysMsg::DelayedRestart,
                        std::ptr::from_mut(payload).cast(),
                        std::mem::size_of_val(payload),
                    ),
                    ConstructionEvent::Stopped(_) => {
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
            assert!(!crate::exit_status::unsettled_fault_roles(role.owner)
                .iter()
                .any(|(pending, _)| *pending == role));
            hew_supervisor_stop(sup);
        }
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
                };
                let mailbox = mailbox::hew_mailbox_new();
                assert!(!mailbox.is_null());
                assert!(mailbox::mailbox_send_sys_checked(
                    mailbox,
                    HewSysMsg::ChildStopped,
                    std::ptr::from_mut(&mut event).cast(),
                    std::mem::size_of_val(&event),
                ));
                mailbox::mailbox_close(mailbox);
                if reclaim_before_free {
                    mailbox::mailbox_reclaim_queued_terminal(mailbox);
                }
                mailbox::hew_mailbox_free(mailbox);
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
                let sup = hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 3, 5);
                let role = crate::exit_status::RoleKey {
                    owner: (*sup).local_pid_id,
                    slot: 0,
                    nested: false,
                };
                let records = std::array::from_fn::<_, 3, _>(|_| {
                    let record = crate::exit_status::open_supervised_fault();
                    crate::exit_status::attribute_supervised_fault(record, vec![role]);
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
                    }),
                    ConstructionEvent::Escalated(ChildSupervisorEscalation {
                        supervisor_index: 0,
                        child_token: (*sup).local_pid_id,
                        exit_state: HewActorState::Crashed as i32,
                        crash_code: 212,
                        fault_record: records[1].as_raw(),
                    }),
                    ConstructionEvent::Delayed(DelayedRestartEvent {
                        child_identity: 1,
                        fault_record: records[2].as_raw(),
                    }),
                ];
                let mailbox = mailbox::hew_mailbox_new();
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
                        ConstructionEvent::Delayed(payload) => (
                            HewSysMsg::DelayedRestart,
                            std::ptr::from_mut(payload).cast(),
                            std::mem::size_of_val(payload),
                        ),
                        ConstructionEvent::Stopped(_) => unreachable!(),
                    };
                    assert!(mailbox::mailbox_send_sys_checked(
                        mailbox, kind, payload, size
                    ));
                }
                assert!(records
                    .iter()
                    .all(|record| crate::exit_status::supervised_fault_is_open(*record)));
                assert!(crate::exit_status::unsettled_fault_roles(role.owner)
                    .iter()
                    .any(|(pending, _)| *pending == role));
                mailbox::mailbox_close(mailbox);
                if reclaim_before_free {
                    mailbox::mailbox_reclaim_queued_terminal(mailbox);
                    assert!(records
                        .iter()
                        .all(|record| !crate::exit_status::supervised_fault_is_open(*record)));
                }
                mailbox::hew_mailbox_free(mailbox);
                assert!(records
                    .iter()
                    .all(|record| !crate::exit_status::supervised_fault_is_open(*record)));
                assert!(!crate::exit_status::unsettled_fault_roles(role.owner)
                    .iter()
                    .any(|(pending, _)| *pending == role));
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

    unsafe extern "C" fn unused_nested_restart() -> *mut HewSupervisor {
        ptr::null_mut()
    }

    #[test]
    fn mixed_child_kinds_stop_in_reverse_declaration_order() {
        let _guard = crate::runtime_test_guard();
        CHILD_STOP_ORDER.lock_or_recover().clear();

        let spec = |label: &mut u64| HewChildSpec {
            name: ptr::null(),
            init_state: std::ptr::from_mut(label).cast(),
            init_state_size: std::mem::size_of::<u64>(),
            dispatch: Some(noop_child_dispatch),
            sys_dispatch: None,
            restart_policy: RESTART_TEMPORARY,
            mailbox_capacity: -1,
            overflow: OVERFLOW_DROP_NEW,
            coalesce_match_fn: None,
            coalesce_fallback: OVERFLOW_DROP_NEW,
            message_drop_fn: None,
            cycle_capable: 0,
            lifecycle_fn: None,
            init_fn: None,
            config: ptr::null_mut(),
            config_size: 0,
        };
        // SAFETY: each declaration copies its label before the stack value
        // changes, and every returned actor/supervisor stays owned by its tree.
        unsafe {
            let parent = hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 1, 1);
            let nested = hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 1, 1);
            assert!(!parent.is_null() && !nested.is_null());
            let mut first = 1_u64;
            let mut middle = 2_u64;
            let mut last = 3_u64;
            let first_spec = spec(&mut first);
            let middle_spec = spec(&mut middle);
            let last_spec = spec(&mut last);
            assert_eq!(
                hew_supervisor_add_child_spec(parent, &raw const first_spec),
                0
            );
            assert_eq!(
                hew_supervisor_add_child_spec(nested, &raw const middle_spec),
                0
            );
            assert_eq!(hew_supervisor_start(nested), 0);
            assert_eq!(
                hew_supervisor_add_child_supervisor_with_init(
                    parent,
                    nested,
                    unused_nested_restart
                ),
                0
            );
            assert_eq!(
                hew_supervisor_add_child_spec(parent, &raw const last_spec),
                0
            );
            assert_eq!(hew_supervisor_start(parent), 0);

            let parent_roster = (*parent).roster.lock_or_recover();
            let first_child = parent_roster.children[0];
            let last_child = parent_roster.children[1];
            drop(parent_roster);
            let middle_child = (*nested).roster.lock_or_recover().children[0];
            actor::hew_actor_set_terminate(first_child, record_child_stop);
            actor::hew_actor_set_terminate(middle_child, record_child_stop);
            actor::hew_actor_set_terminate(last_child, record_child_stop);
            hew_supervisor_stop(parent);
        }
        assert_eq!(*CHILD_STOP_ORDER.lock_or_recover(), [3, 2, 1]);
    }

    /// Test-only shorthand that still obtains the typed roster guard. Tests
    /// own each supervisor for the complete guard lifetime.
    macro_rules! locked_roster {
        ($sup:expr) => {{
            // SAFETY: each use is scoped to a test-owned live supervisor.
            unsafe { &(*$sup).roster }.lock_or_recover()
        }};
    }

    /// A started `one_for_all` supervisor whose permanent children carry
    /// `labels` in declaration order, each recording its stop and carrying a
    /// native completion, as compiled actors do.
    unsafe fn make_group_with_recorded_children(labels: &mut [u64]) -> *mut HewSupervisor {
        // SAFETY: the test owns the fresh tree; each declaration copies its
        // label before the next one is built.
        unsafe {
            let sup = hew_supervisor_new(STRATEGY_ONE_FOR_ALL, 5, 60);
            assert!(!sup.is_null());
            for label in labels.iter_mut() {
                let spec = HewChildSpec {
                    name: ptr::null(),
                    init_state: std::ptr::from_mut(label).cast(),
                    init_state_size: std::mem::size_of::<u64>(),
                    dispatch: Some(noop_child_dispatch),
                    sys_dispatch: None,
                    restart_policy: RESTART_PERMANENT,
                    mailbox_capacity: -1,
                    overflow: OVERFLOW_DROP_NEW,
                    coalesce_match_fn: None,
                    coalesce_fallback: OVERFLOW_DROP_NEW,
                    message_drop_fn: None,
                    cycle_capable: 0,
                    lifecycle_fn: None,
                    init_fn: None,
                    config: ptr::null_mut(),
                    config_size: 0,
                };
                assert_eq!(hew_supervisor_add_child_spec(sup, &raw const spec), 0);
            }
            assert_eq!(hew_supervisor_start(sup), 0);
            for &child in &locked_roster!(sup).children {
                (*child).native = Some(crate::actor_native::NativeActor::default());
                actor::hew_actor_set_terminate(child, record_child_stop);
            }
            sup
        }
    }

    fn child_identity(sup: *mut HewSupervisor, index: usize) -> u64 {
        locked_roster!(sup).child_specs[index].identity
    }

    #[test]
    fn worker_less_group_restart_stops_each_sibling_at_once() {
        let sched = crate::scheduler::NoWorkerSchedulerForTest::install();
        CHILD_STOP_ORDER.lock_or_recover().clear();
        let mut labels = [1_u64, 2, 3];
        // SAFETY: the test owns the tree and drives its restart as the
        // supervisor's dispatch would.
        unsafe {
            let sup = make_group_with_recorded_children(&mut labels);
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
        assert_eq!(*CHILD_STOP_ORDER.lock_or_recover(), [3, 2, 1]);
    }

    #[test]
    fn giving_up_mid_group_restart_finishes_the_sibling_still_stopping() {
        let sched = crate::scheduler::NoWorkerSchedulerForTest::install();
        CHILD_STOP_ORDER.lock_or_recover().clear();
        let mut labels = [1_u64, 2, 3];
        // SAFETY: the test owns the tree, stands in for the group restart that
        // began stopping the last sibling while workers ran, and drives the
        // joining failure as the supervisor's dispatch would.
        unsafe {
            let sup = make_group_with_recorded_children(&mut labels);
            let (first, second, last) = (
                child_identity(sup, 0),
                child_identity(sup, 1),
                child_identity(sup, 2),
            );
            let mut group = PendingGroupRestart::new(sup);
            group
                .failures
                .push((RestartChildRole::Actor(first), FaultRecord::NONE));
            let (stopping, _) = take_child_slot_by_identity(sup, last);
            let completion = Arc::clone((*stopping).native_completion().expect("native"));
            retain_child_completion(sup, Arc::clone(&completion));
            completion.wake_on_finish(&group.waker);
            group.stopping.push(StoppedIncarnation {
                actor: stopping,
                completion: Arc::clone(&completion),
                stop: SiblingStop::Graceful,
                deadline: None,
                nested: None,
            });
            locked_roster!(sup).pending_group_restart = Some(group);

            // The failed role is retired while the group waits, so the next
            // failure finds nothing to restart it into and the supervisor gives
            // up with the last sibling still stopping.
            assert_eq!(hew_supervisor_remove_child(sup, 0), 0);
            let ruling = restart::restart_children_for_strategy(
                sup,
                STRATEGY_ONE_FOR_ALL,
                RestartChildRole::Actor(second),
                FaultRecord::NONE,
            );
            assert_eq!(ruling, FaultRuling::Unrecovered);
            assert!(!completion.is_finished());
            assert_eq!(
                locked_roster!(sup)
                    .pending_group_restart
                    .as_ref()
                    .map(|group| group.stopping.len()),
                Some(1)
            );
            assert_eq!(*CHILD_STOP_ORDER.lock_or_recover(), [1]);

            // The supervisor's own stop finishes that sibling before it stops
            // the children it still holds.
            // Each sibling that ended reported to the supervisor; run those
            // turns as a worker would before the stop.
            while sched.activate_one_global() {}
            hew_supervisor_stop(sup);
            assert!(completion.is_finished());
        }
        assert_eq!(*CHILD_STOP_ORDER.lock_or_recover(), [1, 3, 2]);
    }

    #[test]
    fn a_sibling_cut_short_that_does_not_finish_hands_the_supervisor_back() {
        let _rt = crate::runtime_test_guard();
        CHILD_STOP_ORDER.lock_or_recover().clear();
        let mut labels = [1_u64, 2];
        // SAFETY: the test owns the tree and stands in for a group restart
        // whose stop of the last sibling is still waiting on that sibling's
        // running turn.
        unsafe {
            let sup = make_group_with_recorded_children(&mut labels);
            let (first, last) = (child_identity(sup, 0), child_identity(sup, 1));
            let mut group = PendingGroupRestart::new(sup);
            group
                .failures
                .push((RestartChildRole::Actor(first), FaultRecord::NONE));
            let (stopping, _) = take_child_slot_by_identity(sup, last);
            let completion = Arc::clone((*stopping).native_completion().expect("native"));
            retain_child_completion(sup, Arc::clone(&completion));
            completion.wake_on_finish(&group.waker);
            group.stopping.push(StoppedIncarnation {
                actor: stopping,
                completion: Arc::clone(&completion),
                stop: SiblingStop::Stopped,
                deadline: None,
                nested: None,
            });
            locked_roster!(sup).pending_group_restart = Some(group);

            // The stop waits out the quiescence period, then hands the tree
            // to canonical cleanup without touching the children it holds.
            hew_supervisor_stop(sup);
            assert!(!completion.is_finished());
            assert!(crate::shutdown::is_supervisor_registered_for_test(sup));
            assert!(CHILD_STOP_ORDER.lock_or_recover().is_empty());

            // The turn ends; cleanup frees the sibling and stops the rest.
            actor::hew_actor_stop(stopping);
            assert!(completion.is_finished());
        }
        crate::scheduler::hew_runtime_cleanup();
        assert!(crate::runtime::default_runtime_ptr(Ordering::Acquire).is_null());
        assert_eq!(*CHILD_STOP_ORDER.lock_or_recover(), [2, 1]);
    }

    #[test]
    fn a_nested_sibling_past_its_bound_that_does_not_finish_hands_the_supervisor_back() {
        let _rt = crate::runtime_test_guard();
        CHILD_STOP_ORDER.lock_or_recover().clear();
        let mut labels = [1_u64, 2];
        // SAFETY: the test owns both trees and stands in for a group restart
        // whose stop of a nested supervisor has passed that supervisor's
        // `stop:` bound without finishing.
        unsafe {
            let sup = make_group_with_recorded_children(&mut labels);
            let nested = hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 1, 1);
            assert!(!nested.is_null());
            let control = crate::lifetime::local_handles::current_supervisor_control_for_raw(
                (*nested).local_pid_id,
                nested,
            )
            .expect("a live supervisor has a control");
            control.request_terminate();
            let mut group = PendingGroupRestart::new(sup);
            group.failures.push((
                RestartChildRole::Actor(child_identity(sup, 0)),
                FaultRecord::NONE,
            ));
            let completion = Arc::new(crate::actor_native::NativeActorCompletion::default());
            retain_child_completion(sup, Arc::clone(&completion));
            completion.wake_on_finish(&group.waker);
            group.stopping.push(StoppedIncarnation {
                actor: ptr::null_mut(),
                completion: Arc::clone(&completion),
                stop: SiblingStop::Graceful,
                deadline: None,
                nested: Some(control),
            });
            locked_roster!(sup).pending_group_restart = Some(group);

            // The stop waits out the quiescence period, then hands the tree
            // to canonical cleanup without touching the children it holds.
            hew_supervisor_stop(sup);
            assert!(!completion.is_finished());
            assert!(crate::shutdown::is_supervisor_registered_for_test(sup));
            assert!(CHILD_STOP_ORDER.lock_or_recover().is_empty());

            // The nested stop ends; cleanup releases the group and stops each
            // child it holds once.
            completion.finish(0);
            hew_supervisor_stop(nested);
        }
        crate::scheduler::hew_runtime_cleanup();
        assert!(crate::runtime::default_runtime_ptr(Ordering::Acquire).is_null());
        let mut stopped = CHILD_STOP_ORDER.lock_or_recover().clone();
        stopped.sort_unstable();
        assert_eq!(stopped, [1, 2]);
    }

    unsafe fn teardown_is_claimed(sup: *mut HewSupervisor) -> bool {
        // SAFETY: callers pass a test-owned live supervisor.
        let token = unsafe { (*sup).local_pid_id };
        crate::lifetime::local_handles::current_supervisor_control_for_raw(token, sup)
            .is_some_and(|control| control.teardown_is_claimed())
    }

    struct OwnedDeferredSupervisorSpawnFailureGuard;

    impl Drop for OwnedDeferredSupervisorSpawnFailureGuard {
        fn drop(&mut self) {
            FAIL_OWNED_DEFERRED_SUPERVISOR_SPAWN.with(|slot| slot.set(false));
        }
    }

    fn fail_owned_deferred_supervisor_spawn() -> OwnedDeferredSupervisorSpawnFailureGuard {
        FAIL_OWNED_DEFERRED_SUPERVISOR_SPAWN.with(|slot| slot.set(true));
        OwnedDeferredSupervisorSpawnFailureGuard
    }

    /// Poll `condition` until it holds. The pass condition is the event
    /// itself; the test runner's timeout is the only hang guard.
    fn wait_until(mut condition: impl FnMut() -> bool) {
        while !condition() {
            std::thread::sleep(std::time::Duration::from_millis(1));
        }
    }

    unsafe extern "C-unwind" fn noop_child_dispatch(
        _ctx: *mut crate::execution_context::HewExecutionContext,
        _state: *mut c_void,
        _msg_type: i32,
        _data: *mut c_void,
        _size: usize,
        _borrow_mode: i32,
    ) -> *mut c_void {
        std::ptr::null_mut()
    }

    static BORROWED_NORMAL_DISPATCH_COUNT: AtomicUsize = AtomicUsize::new(0);
    static BORROWED_NORMAL_DROP_COUNT: AtomicUsize = AtomicUsize::new(0);

    unsafe extern "C-unwind" fn counted_borrowed_dispatch(
        _ctx: *mut crate::execution_context::HewExecutionContext,
        _state: *mut c_void,
        _msg_type: i32,
        _data: *mut c_void,
        _size: usize,
        _borrow_mode: i32,
    ) -> *mut c_void {
        BORROWED_NORMAL_DISPATCH_COUNT.fetch_add(1, Ordering::SeqCst);
        ptr::null_mut()
    }

    unsafe extern "C" fn count_borrowed_normal_drop(_state: *mut c_void) {
        BORROWED_NORMAL_DROP_COUNT.fetch_add(1, Ordering::SeqCst);
    }

    unsafe fn make_supervisor_with_child() -> (*mut HewSupervisor, *mut HewActor, *mut HewActor) {
        // SAFETY: this helper creates a fresh supervisor tree for the test and
        // returns the owned raw pointers without publishing them elsewhere.
        unsafe {
            let sup = hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 1, 1);
            assert!(!sup.is_null());

            let spec = HewChildSpec {
                name: ptr::null(),
                init_state: ptr::null_mut(),
                init_state_size: 0,
                dispatch: Some(noop_child_dispatch),
                sys_dispatch: None,
                restart_policy: RESTART_TEMPORARY,
                mailbox_capacity: -1,
                overflow: OVERFLOW_DROP_NEW,
                coalesce_match_fn: None,
                coalesce_fallback: OVERFLOW_DROP_NEW,
                message_drop_fn: None,
                cycle_capable: 0,
                lifecycle_fn: None,
                init_fn: None,
                config: ptr::null_mut(),
                config_size: 0,
            };
            assert_eq!(hew_supervisor_add_child_spec(sup, &raw const spec), 0);
            assert_eq!(hew_supervisor_start(sup), 0);

            let child = locked_roster!(sup).children[0];
            let self_actor = (*sup).self_actor;
            (sup, child, self_actor)
        }
    }

    unsafe extern "C" fn restart_nested_with_child() -> *mut HewSupervisor {
        // SAFETY: the parent restart adapter takes ownership of the fresh tree.
        unsafe { make_supervisor_with_child().0 }
    }

    #[test]
    fn supervisor_teardown_quiescence_waits_expire_fail_closed() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: this test owns the fresh tree and restores terminal states
        // before consuming it through the normal public stop path.
        unsafe {
            let (sup, child, self_actor) = make_supervisor_with_child();

            // A worker can die with any one of these ownership edges still
            // active.  Each wait must return at its shared deadline rather than
            // spin forever; the caller then returns the tree to cleanup without
            // freeing a live actor or timer-borrowed supervisor.
            (*self_actor)
                .actor_state
                .store(HewActorState::Running as i32, Ordering::Release);
            assert!(!wait_for_supervisor_self_actor_quiescent(
                sup,
                Instant::now()
            ));

            let timer = (*sup)
                .restart_timers
                .begin(FaultRecord::NONE)
                .expect("fresh supervisor accepts a timer lease");
            assert!(!wait_for_pending_restart_timers(
                &(*sup).restart_timers,
                Instant::now()
            ));

            (*child)
                .actor_state
                .store(HewActorState::Runnable as i32, Ordering::Release);
            assert!(!wait_for_child_quiescent(child, Instant::now()));

            drop(timer);
            (*self_actor)
                .actor_state
                .store(HewActorState::Stopped as i32, Ordering::Release);
            (*child)
                .actor_state
                .store(HewActorState::Stopped as i32, Ordering::Release);
            hew_supervisor_stop(sup);
        }
    }

    #[test]
    fn runtime_cleanup_cancels_long_restart_timer_without_retry() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: the production timer lease owns the raw supervisor borrow;
        // canonical cleanup cancels and drains it before reclaiming the tree.
        unsafe {
            let (sup, _child, _self_actor) = make_supervisor_with_child();
            let timers = Arc::clone(&(*sup).restart_timers);
            schedule_delayed_restart(sup, 0, Duration::from_secs(30), FaultRecord::NONE);
            assert_eq!(
                timers.pending_for_test(),
                1,
                "long-backoff timer must publish its raw borrow before spawn"
            );

            let started = Instant::now();
            crate::scheduler::hew_runtime_cleanup();

            assert!(
                started.elapsed() < Duration::from_secs(2),
                "cleanup must wake a 30-second restart backoff instead of leasing its full delay"
            );
            assert_eq!(timers.pending_for_test(), 0);
            assert!(
                crate::runtime::default_runtime_ptr(Ordering::Acquire).is_null(),
                "one cleanup call must reclaim the runtime after cancellable timers drain"
            );
        }
    }

    /// SHUTDOWN CANCELS AN ARMED TIMER. The timer thread breaks out of its wait
    /// without ever running the restart, so the record the arming TRANSFERRED to
    /// it must be settled at the cancel site.
    ///
    /// Leaving it Open still fails closed on the exit code, but the transition
    /// is incomplete and it is not free: `hew_shutdown_wait` holds the runtime
    /// open for its whole quiescence period (`drain_is_idle` is gated on
    /// `has_open_supervised_faults`) waiting for a ruling that can no longer
    /// arrive, because the only authority that could have made it was cancelled.
    #[test]
    fn cancelling_an_armed_restart_timer_settles_its_record() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: the supervisor outlives the timer lease, which drains before
        // this body returns.
        unsafe {
            let (sup, _child, _self_actor) = make_supervisor_with_child();
            let timers = Arc::clone(&(*sup).restart_timers);
            let record = crate::exit_status::open_supervised_fault();
            assert!(
                crate::exit_status::supervised_fault_is_open(record),
                "a freshly opened record awaits a ruling"
            );

            assert!(
                schedule_delayed_restart(sup, 0, Duration::from_secs(30), record),
                "the timer is admitted and spawned, so the record is armed"
            );
            assert_eq!(timers.pending_for_test(), 1);
            assert!(
                crate::exit_status::supervised_fault_is_open(record),
                "arming TRANSFERS the record to the timer; it does not settle it"
            );

            timers.cancel();
            assert!(
                timers.wait_for_drain(Instant::now() + Duration::from_secs(5)),
                "cancellation must wake the 30-second backoff"
            );

            assert!(
                !crate::exit_status::supervised_fault_is_open(record),
                "a cancelled timer attempts no restart, so it settles the record \
                 it owned instead of stranding it Open for the shutdown quiesce"
            );
        }
    }

    #[test]
    fn driver_wheel_cancellation_reclaims_restart_payload() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: the test owns the supervisor and wheel. Cancellation removes
        // the wheel entry before either allocation is freed.
        unsafe {
            let (sup, _child, _self_actor) = make_supervisor_with_child();
            let timers = Arc::clone(&(*sup).restart_timers);
            let wheel = crate::timer_wheel::hew_timer_wheel_new();
            let record = crate::exit_status::open_supervised_fault();
            let lease = timers.begin(record).expect("fresh timer admission");
            assert!(arm_driver_restart_timer(
                lease,
                wheel,
                sup as usize,
                0,
                Duration::from_secs(24),
                record,
            ));
            assert_eq!(timers.pending_for_test(), 1);

            timers.cancel();
            assert_eq!(timers.pending_for_test(), 0);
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
    fn cancelled_restart_timer_settles_record_before_publishing_drain() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: the supervisor outlives the timer lease, which drains before
        // this body returns.
        unsafe {
            let (sup, _child, _self_actor) = make_supervisor_with_child();
            let timers = Arc::clone(&(*sup).restart_timers);
            let record = crate::exit_status::open_supervised_fault();
            let released = Arc::new(std::sync::Barrier::new(2));
            let continue_timer = Arc::new(std::sync::Barrier::new(2));
            let released_hook = Arc::clone(&released);
            let continue_timer_hook = Arc::clone(&continue_timer);
            let _hook_guard = install_restart_timer_released_hook_for_test(Arc::new(move || {
                released_hook.wait();
                continue_timer_hook.wait();
            }));

            assert!(schedule_delayed_restart(
                sup,
                0,
                Duration::from_secs(30),
                record
            ));
            timers.cancel();
            released.wait();
            assert!(timers.wait_for_drain(Instant::now() + Duration::from_secs(5)));

            let settled_before_drain = !crate::exit_status::supervised_fault_is_open(record);
            continue_timer.wait();
            let settle_deadline = Instant::now() + Duration::from_secs(5);
            while crate::exit_status::supervised_fault_is_open(record)
                && Instant::now() < settle_deadline
            {
                std::thread::yield_now();
            }
            assert!(
                settled_before_drain,
                "a timer must settle its record before releasing the drain lease"
            );
        }
    }

    #[test]
    fn public_stop_cancels_long_restart_timer_promptly() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: public stop owns and reclaims the fresh supervisor only after
        // the production timer lease has observed cancellation and drained.
        unsafe {
            let (sup, _child, _self_actor) = make_supervisor_with_child();
            let timers = Arc::clone(&(*sup).restart_timers);
            schedule_delayed_restart(sup, 0, Duration::from_secs(30), FaultRecord::NONE);
            assert_eq!(timers.pending_for_test(), 1);

            let started = Instant::now();
            hew_supervisor_stop(sup);

            assert!(
                started.elapsed() < Duration::from_secs(2),
                "public stop must interrupt a long restart backoff"
            );
            assert_eq!(timers.pending_for_test(), 0);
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
            assert_eq!(hew_supervisor_add_child_supervisor(parent, nested), 0);
            let timers = Arc::clone(&(*nested).restart_timers);
            schedule_delayed_restart(nested, 0, Duration::from_secs(30), FaultRecord::NONE);
            assert_eq!(timers.pending_for_test(), 1);

            let started = Instant::now();
            crate::scheduler::hew_runtime_cleanup();

            assert!(
                started.elapsed() < Duration::from_secs(2),
                "recursive cleanup must wake a nested supervisor's long timer"
            );
            assert_eq!(timers.pending_for_test(), 0);
            assert!(
                crate::runtime::default_runtime_ptr(Ordering::Acquire).is_null(),
                "nested timer cancellation must finish in the initial cleanup pass"
            );
        }
    }

    #[test]
    fn supervisor_stop_detaches_timed_out_child_before_cleanup_handoff() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: the test owns both fresh supervisors. A deliberately retained
        // production timer lease forces the nested stop through its bounded
        // fail-closed handoff; releasing it then lets canonical cleanup reclaim
        // both independent roots.
        unsafe {
            let (parent, _parent_child, _parent_self) = make_supervisor_with_child();
            let (nested, _nested_child, _nested_self) = make_supervisor_with_child();
            assert_eq!(hew_supervisor_add_child_supervisor(parent, nested), 0);
            let timer = (*nested)
                .restart_timers
                .begin(FaultRecord::NONE)
                .expect("fresh nested supervisor accepts a timer lease");

            supervisor_sys_dispatch_impl(
                ptr::null_mut(),
                parent.cast::<c_void>(),
                HewSysMsg::SupervisorStop as i32,
                ptr::null_mut(),
                0,
            );

            assert!(
                (*nested).parent.is_null(),
                "child must detach before a bounded stop can return it to cleanup"
            );
            assert!(
                crate::shutdown::is_supervisor_registered_for_test(nested),
                "timed-out detached child must become an independent cleanup root"
            );
            assert!(
                locked_roster!(parent).child_supervisors.is_empty(),
                "parent must not retain a second ownership edge"
            );

            drop(timer);
            crate::scheduler::hew_runtime_cleanup();
            assert!(crate::runtime::default_runtime_ptr(Ordering::Acquire).is_null());
        }
    }

    #[test]
    fn supervisor_stop_retains_child_when_teardown_admission_is_closed() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: this test owns both supervisors and closes admission only in
        // its isolated runtime immediately before canonical cleanup.
        unsafe {
            let (parent, _parent_child, _parent_self) = make_supervisor_with_child();
            let (nested, _nested_child, _nested_self) = make_supervisor_with_child();
            assert_eq!(hew_supervisor_add_child_supervisor(parent, nested), 0);

            crate::runtime::rt_current()
                .local_handles
                .close_supervisor_teardown_admission();
            supervisor_sys_dispatch_impl(
                ptr::null_mut(),
                parent.cast::<c_void>(),
                HewSysMsg::SupervisorStop as i32,
                ptr::null_mut(),
                0,
            );

            assert_eq!((*nested).parent, parent);
            assert_eq!(locked_roster!(parent).child_supervisors, vec![nested]);
            assert!(
                !crate::shutdown::is_supervisor_registered_for_test(nested),
                "without teardown admission the original parent edge remains the sole root"
            );
            crate::scheduler::hew_runtime_cleanup();
        }
    }

    #[test]
    fn nested_parent_claim_wins_before_token_stop_without_root_imbalance() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: the parent dispatch owns roster extraction; the barrier holds
        // the claimed child live at the canonical teardown edge.
        unsafe {
            let (parent, _parent_child, _parent_self) = make_supervisor_with_child();
            let (nested, _nested_child, _nested_self) = make_supervisor_with_child();
            assert_eq!(hew_supervisor_add_child_supervisor(parent, nested), 0);
            let token = (*nested).local_pid_id;

            let entered = Arc::new(std::sync::Barrier::new(2));
            let release = Arc::new(std::sync::Barrier::new(2));
            let entered_hook = Arc::clone(&entered);
            let release_hook = Arc::clone(&release);
            let hook_guard = install_supervisor_teardown_hook_for_test(Arc::new(move || {
                entered_hook.wait();
                release_hook.wait();
            }));

            let parent_addr = parent as usize;
            let stop = std::thread::spawn(move || {
                supervisor_sys_dispatch_impl(
                    ptr::null_mut(),
                    (parent_addr as *mut HewSupervisor).cast::<c_void>(),
                    HewSysMsg::SupervisorStop as i32,
                    ptr::null_mut(),
                    0,
                );
            });
            entered.wait();

            assert_eq!(hew_local_pid_supervisor_stop(token), 1);
            assert!(locked_roster!(parent).child_supervisors.is_empty());
            assert!(!crate::shutdown::is_supervisor_registered_for_test(nested));
            assert_eq!(
                crate::shutdown::registered_supervisor_count_for_test(),
                1,
                "parent remains the only cleanup root after its child claim wins"
            );

            release.wait();
            stop.join().expect("parent-owned nested stop");
            drop(hook_guard);
            hew_supervisor_stop(parent);
            assert_eq!(crate::shutdown::registered_supervisor_count_for_test(), 0);
        }
    }

    #[test]
    fn nested_token_stop_wins_before_parent_claim_without_dangling_root() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: the token pin is held across the barrier, proving the parent
        // can lose without dereferencing or publishing the nested pointer.
        unsafe {
            let (parent, _parent_child, _parent_self) = make_supervisor_with_child();
            let (nested, _nested_child, _nested_self) = make_supervisor_with_child();
            assert_eq!(hew_supervisor_add_child_supervisor(parent, nested), 0);
            let token = (*nested).local_pid_id;

            let entered = Arc::new(std::sync::Barrier::new(2));
            let release = Arc::new(std::sync::Barrier::new(2));
            let entered_hook = Arc::clone(&entered);
            let release_hook = Arc::clone(&release);
            let hook_guard = install_supervisor_close_hook_for_test(Arc::new(move || {
                entered_hook.wait();
                release_hook.wait();
            }));
            let token_stop = std::thread::spawn(move || hew_local_pid_supervisor_stop(token));
            entered.wait();

            supervisor_sys_dispatch_impl(
                ptr::null_mut(),
                parent.cast::<c_void>(),
                HewSysMsg::SupervisorStop as i32,
                ptr::null_mut(),
                0,
            );

            assert!(locked_roster!(parent).child_supervisors.is_empty());
            assert!(!crate::shutdown::is_supervisor_registered_for_test(nested));
            assert_eq!(
                crate::shutdown::registered_supervisor_count_for_test(),
                1,
                "token-owned nested stop must not publish a second root while parent remains"
            );
            release.wait();
            assert_eq!(token_stop.join().expect("token-owned nested stop"), 0);
            drop(hook_guard);
            hew_supervisor_stop(parent);
            assert_eq!(crate::shutdown::registered_supervisor_count_for_test(), 0);
        }
    }

    #[test]
    fn supervisor_stop_detaches_child_before_deferred_spawn_failure() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: the test installs one nested child as current actor solely to
        // select the production deferred-stop branch.
        unsafe {
            let (parent, _parent_child, _parent_self) = make_supervisor_with_child();
            let (nested, nested_child, _nested_self) = make_supervisor_with_child();
            assert_eq!(hew_supervisor_add_child_supervisor(parent, nested), 0);
            let fail_guard = fail_owned_deferred_supervisor_spawn();
            let ctx = TestExecutionContext::install(HewExecutionContext {
                actor: nested_child,
                actor_id: (*nested_child).id,
                ..HewExecutionContext::default()
            });

            supervisor_sys_dispatch_impl(
                ptr::null_mut(),
                parent.cast::<c_void>(),
                HewSysMsg::SupervisorStop as i32,
                ptr::null_mut(),
                0,
            );

            assert!((*nested).parent.is_null());
            assert!(locked_roster!(parent).child_supervisors.is_empty());
            assert!(
                crate::shutdown::is_supervisor_registered_for_test(nested),
                "deferred spawn failure must leave the detached child rooted"
            );

            drop(ctx);
            drop(fail_guard);
            crate::scheduler::hew_runtime_cleanup();
        }
    }

    #[test]
    fn runtime_cleanup_retains_tree_when_timer_thread_cannot_drain() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: the test owns the fresh tree and deliberately holds a real
        // timer lease past the bounded cleanup wait to exercise the fail-closed
        // fallback, then releases it before retrying reclamation.
        unsafe {
            let (sup, child, self_actor) = make_supervisor_with_child();
            let child_id = (*child).id;
            let self_id = (*self_actor).id;
            roots::hew_shutdown_register_supervisor(sup);
            let timer = (*sup)
                .restart_timers
                .begin(FaultRecord::NONE)
                .expect("fresh supervisor accepts a timer lease");

            crate::scheduler::hew_runtime_cleanup();

            assert!(
                crate::shutdown::is_supervisor_registered_for_test(sup),
                "canonical cleanup must retain a supervisor while a timer could dereference it"
            );
            assert!(
                actor::is_actor_live_with_id(child_id, child)
                    && actor::is_actor_live_with_id(self_id, self_actor),
                "incomplete cleanup must leave runtime-owned actors live with the retained tree"
            );
            assert!(
                !crate::runtime::default_runtime_ptr(Ordering::Acquire).is_null(),
                "incomplete cleanup must leave the runtime installed for retry"
            );

            drop(timer);
            crate::scheduler::hew_runtime_cleanup();
            assert!(
                crate::runtime::default_runtime_ptr(Ordering::Acquire).is_null(),
                "retry after timer drain must reclaim the retained tree and runtime"
            );
        }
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
            assert!(
                test_wait_for_restart(sup, 1, 5_000) >= 1,
                "a supervisor restart must complete while live metrics reset runs"
            );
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
            assert_eq!(
                hew_supervisor_child_count(sup),
                1,
                "the forged user-queue send must not alter the child roster"
            );

            // NON-VACUITY: "the child survived" only means something if the
            // supervisor was actually running and WOULD have acted on a real
            // event. Deliver the same ChildCrashed by its legitimate route —
            // the privileged system send — and require that it does reclaim
            // the child. The forgery and the real thing carry identical bytes;
            // only the channel differs, which is the whole point.
            hew_supervisor_notify_child_actor_event(
                sup,
                0,
                child_id,
                HewActorState::Crashed as c_int,
                0,
                FaultRecord::NONE.as_raw(),
            );
            // The supervision path must be live: an event delivered on the SYSTEM channel must
            // reclaim the child, otherwise the forgery assertions above prove nothing.
            wait_until(|| !actor::is_actor_live_with_id(child_id, child));

            hew_supervisor_stop(sup);
        }
    }

    #[test]
    fn borrowed_legacy_actor_dispatches_normal_message_without_drop_authority() {
        let _rt = crate::runtime_test_guard();
        let _sched = RealSchedulerGuard::new();
        BORROWED_NORMAL_DISPATCH_COUNT.store(0, Ordering::SeqCst);
        BORROWED_NORMAL_DROP_COUNT.store(0, Ordering::SeqCst);

        // SAFETY: this test exclusively owns the supervisor through stop.
        unsafe {
            let sup = hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 1, 1);
            assert!(!sup.is_null());
            let state = 9_u64;
            let spec = HewChildSpec {
                name: ptr::null(),
                init_state: std::ptr::from_ref(&state).cast_mut().cast(),
                init_state_size: std::mem::size_of::<u64>(),
                dispatch: Some(counted_borrowed_dispatch),
                sys_dispatch: None,
                restart_policy: RESTART_TEMPORARY,
                mailbox_capacity: -1,
                overflow: OVERFLOW_DROP_NEW,
                coalesce_match_fn: None,
                coalesce_fallback: OVERFLOW_DROP_NEW,
                message_drop_fn: None,
                cycle_capable: 0,
                lifecycle_fn: None,
                init_fn: None,
                config: ptr::null_mut(),
                config_size: 0,
            };
            assert_eq!(hew_supervisor_add_child_spec(sup, &raw const spec), 0);
            hew_supervisor_set_child_state_drop(sup, 0, count_borrowed_normal_drop);
            let child = locked_roster!(sup).children[0];
            assert!((*child).state_drop_borrowed.load(Ordering::Acquire));
            assert!((*child).state_drop_fn.is_some());
            assert!((*child).state_clone_fn.is_none());

            actor::hew_actor_send(child, 77, ptr::null_mut(), 0);
            // Legacy borrowed actor must complete an ordinary user dispatch.
            wait_until(|| BORROWED_NORMAL_DISPATCH_COUNT.load(Ordering::Acquire) == 1);
            assert!(
                !(*child).state_drop_consumed.load(Ordering::Acquire),
                "normal dispatch must not fabricate crash-escrow consumption"
            );

            hew_supervisor_stop(sup);
            assert_eq!(BORROWED_NORMAL_DROP_COUNT.load(Ordering::SeqCst), 0);
        }
    }

    #[test]
    fn reserved_two_child_roster_targets_setter_by_exact_index() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: construction and inspection are single-threaded; the test
        // owns the supervisor until stop.
        unsafe {
            let sup = hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 1, 1);
            let states = [11_u64, 22_u64];
            for state in &states {
                let spec = HewChildSpec {
                    name: ptr::null(),
                    init_state: std::ptr::from_ref(state).cast_mut().cast(),
                    init_state_size: std::mem::size_of::<u64>(),
                    dispatch: Some(noop_child_dispatch),
                    sys_dispatch: None,
                    restart_policy: RESTART_TEMPORARY,
                    mailbox_capacity: -1,
                    overflow: OVERFLOW_DROP_NEW,
                    coalesce_match_fn: None,
                    coalesce_fallback: OVERFLOW_DROP_NEW,
                    message_drop_fn: None,
                    cycle_capable: 0,
                    lifecycle_fn: None,
                    init_fn: None,
                    config: ptr::null_mut(),
                    config_size: 0,
                };
                assert_eq!(
                    hew_supervisor_add_child_spec(sup, &raw const spec),
                    0,
                    "static add remains a status-only ABI"
                );
            }

            hew_supervisor_set_child_state_drop(sup, 1, count_borrowed_normal_drop);
            assert!(locked_roster!(sup).child_specs[0]
                .state_template
                .allocation
                .state_drop
                .load()
                .is_none());
            assert!(locked_roster!(sup).child_specs[1]
                .state_template
                .allocation
                .state_drop
                .load()
                .is_some());
            assert!(locked_roster!(sup).children[0]
                .as_ref()
                .unwrap()
                .state_drop_fn
                .is_none());
            assert!(locked_roster!(sup).children[1]
                .as_ref()
                .unwrap()
                .state_drop_fn
                .is_some());
            hew_supervisor_stop(sup);
        }
    }

    static TEARDOWN_RACE_DROP_COUNT: AtomicUsize = AtomicUsize::new(0);

    unsafe extern "C" fn count_teardown_race_state_drop(_state: *mut c_void) {
        TEARDOWN_RACE_DROP_COUNT.fetch_add(1, Ordering::SeqCst);
    }

    unsafe extern "C" fn init_counted_teardown_race_state(
        _config: *const c_void,
    ) -> HewChildInitResult {
        // SAFETY: the runtime owns and later libc-frees this wrapper.
        let state = crate::mem::buf_try_alloc(std::mem::size_of::<u64>()).cast::<u64>();
        if state.is_null() {
            return HewChildInitResult {
                state: ptr::null_mut(),
                size: 0,
            };
        }
        // SAFETY: state points to one freshly allocated u64.
        unsafe { *state = 17 };
        HewChildInitResult {
            state: state.cast::<c_void>(),
            size: std::mem::size_of::<u64>(),
        }
    }

    unsafe fn make_supervisor_with_counted_child() -> *mut HewSupervisor {
        // SAFETY: this helper owns the fresh supervisor; the init thunk gives
        // each child independently-owned state so the callback is an actor-
        // teardown counter, not a legacy shallow-template alias counter.
        unsafe {
            let sup = hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 1, 1);
            assert!(!sup.is_null());
            let spec = HewChildSpec {
                name: ptr::null(),
                init_state: ptr::null_mut(),
                init_state_size: 0,
                dispatch: Some(noop_child_dispatch),
                sys_dispatch: None,
                restart_policy: RESTART_TEMPORARY,
                mailbox_capacity: -1,
                overflow: OVERFLOW_DROP_NEW,
                coalesce_match_fn: None,
                coalesce_fallback: OVERFLOW_DROP_NEW,
                message_drop_fn: None,
                cycle_capable: 0,
                lifecycle_fn: None,
                init_fn: Some(init_counted_teardown_race_state),
                config: ptr::null_mut(),
                config_size: 0,
            };
            assert_eq!(hew_supervisor_add_child_spec(sup, &raw const spec), 0);
            hew_supervisor_set_child_state_drop(sup, 0, count_teardown_race_state_drop);
            sup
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
            assert_eq!(
                // SAFETY: the pointers are live and distinct.
                unsafe { hew_supervisor_add_child_supervisor(sup, child) },
                0
            );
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

    #[test]
    fn direct_supervisor_pin_blocks_stop_reclamation_until_use_finishes() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: this test owns the fresh supervisor.
        let sup = unsafe { hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 1, 1) };
        assert!(!sup.is_null());
        // SAFETY: fresh allocation remains live until the stop thread completes.
        unsafe { (*sup).running.store(1, Ordering::Release) };
        // SAFETY: sup is a live supervisor created above.
        let token = unsafe { hew_supervisor_direct_id(sup) };

        let entered = Arc::new(std::sync::Barrier::new(2));
        let release = Arc::new(std::sync::Barrier::new(2));
        let entered_hook = entered.clone();
        let release_hook = release.clone();
        let _hook = install_supervisor_access_hook_for_test(Arc::new(move || {
            entered_hook.wait();
            release_hook.wait();
        }));
        let resolver = std::thread::spawn(move || hew_local_pid_supervisor_is_running(token));
        entered.wait();

        let (done_tx, done_rx) = std::sync::mpsc::channel();
        let stop = std::thread::spawn(move || {
            done_tx
                .send(hew_local_pid_supervisor_stop(token))
                .expect("stop completion receiver");
        });
        // Stop retires the route before it waits for the pinned use.
        wait_until(|| crate::lifetime::local_handles::current_supervisor_counts_for_test().0 == 0);
        assert!(matches!(
            done_rx.try_recv(),
            Err(std::sync::mpsc::TryRecvError::Empty)
        ));

        release.wait();
        assert_eq!(resolver.join().expect("resolver thread"), 0);
        stop.join().expect("stop thread");
        assert_eq!(done_rx.recv().expect("stop result"), 0);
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
        let sup = unsafe { hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 1, 1) };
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
        assert_eq!(hew_local_pid_supervisor_is_running(token), 0);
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
        let sup = unsafe { hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 1, 1) };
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
        let resolver = std::thread::spawn(move || hew_local_pid_supervisor_is_running(token));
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
        cleanup.join().expect("cleanup thread");
        done_rx.recv().expect("cleanup completion");
    }

    #[test]
    fn supervisor_pin_timeout_leaks_fail_closed_until_pin_drops() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: this test owns the fresh supervisor.
        let sup = unsafe { hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 1, 1) };
        assert!(!sup.is_null());
        // SAFETY: sup is live.
        let token = unsafe { hew_supervisor_direct_id(sup) };
        let pin = crate::lifetime::local_handles::pin_current_supervisor(token)
            .expect("live supervisor pin");

        // SAFETY: sup remains allocated and test-owned. A zero timeout forces
        // the fail-closed branch while `pin` remains held.
        assert!(!unsafe { close_supervisor_access_with_timeout(sup, std::time::Duration::ZERO) });
        assert_eq!(
            crate::lifetime::local_handles::current_supervisor_counts_for_test(),
            (0, 1)
        );
        assert_eq!(hew_local_pid_supervisor_is_running(token), 0);

        drop(pin);
        // SAFETY: the failed close leaked the still-allocated supervisor; this
        // retry drains the now-empty pin set and owns destruction.
        unsafe { hew_supervisor_stop(sup) };
        assert_eq!(
            crate::lifetime::local_handles::current_supervisor_counts_for_test(),
            (0, 0)
        );
    }

    #[test]
    fn owned_stop_returns_root_to_cleanup_when_access_close_fails() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: this test owns the fresh top-level supervisor.
        let sup = unsafe { hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 1, 1) };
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
        // SAFETY: the exact teardown owner retains the live allocation.
        unsafe { stop_supervisor_owned(sup, &teardown) };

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
        let sup = unsafe { hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 1, 1) };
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

    #[test]
    fn stop_supervisor_from_child_dispatch_is_deferred() {
        // Install a runtime so the live-actor registry resolves; held for the
        // whole test (it serializes actor-freeing tests on the shared lock).
        let _rt = crate::runtime_test_guard();
        // SAFETY: this test owns the supervisor tree and only mutates the
        // current actor context within the test thread.
        unsafe {
            let (sup, child, self_actor) = make_supervisor_with_child();
            // Probe liveness by (id, ptr): sibling tests in this process spawn
            // actors concurrently, and a recycled allocation address would make
            // a pointer-only probe report the freed actor as live again (ABA).
            let child_id = (*child).id;
            let self_id = (*self_actor).id;
            (*child)
                .actor_state
                .store(HewActorState::Running as i32, Ordering::Release);

            let _ctx = TestExecutionContext::install(HewExecutionContext {
                actor: child,
                actor_id: child_id,
                ..HewExecutionContext::default()
            });
            // The child stays Running until after the stop returns, so a stop
            // that waited for the current dispatch thread could never return;
            // a deferred stop returns with the tree still live.
            hew_supervisor_stop(sup);
            assert!(
                actor::is_actor_live_with_id(child_id, child),
                "child-owned supervisor stop should return immediately instead of waiting for the current dispatch thread"
            );
            (*child)
                .actor_state
                .store(HewActorState::Stopped as i32, Ordering::Release);

            // Child actor should be freed asynchronously after deferred supervisor stop.
            wait_until(|| !actor::is_actor_live_with_id(child_id, child));
            // Supervisor self actor should be freed asynchronously after deferred stop.
            wait_until(|| !actor::is_actor_live_with_id(self_id, self_actor));
        }
    }

    #[test]
    fn stop_supervisor_from_child_terminate_is_deferred() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: the unfinished terminate keeps the child allocated until its
        // owner releases the gate after observing the reentrant stop return.
        unsafe {
            let (sup, child, self_actor) = make_supervisor_with_child();
            let child_id = (*child).id;
            let self_id = (*self_actor).id;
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
            wait_until(|| !actor::is_actor_live_with_id(child_id, child));
            wait_until(|| !actor::is_actor_live_with_id(self_id, self_actor));
        }
    }

    /// Serializes the deferred-teardown join-barrier tests. They share the
    /// process-global `DEFERRED_TEARDOWN_THREADS` registry and each holds its
    /// teardown open with a gated terminate; running two of them concurrently
    /// would let one test's `drain_deferred_teardown_threads` steal and join
    /// the other's still-gated handle, so the victim's own drain observes an
    /// empty registry and asserts before the stolen teardown frees its actor.
    /// Production only ever drains once, single-threaded, in
    /// `cleanup_all_actors`; this lock restores that precondition for the tests.
    static TEARDOWN_DRAIN_SERIAL: std::sync::Mutex<()> = std::sync::Mutex::new(());

    #[test]
    fn deferred_stop_returns_root_to_cleanup_after_scheduler_shutdown() {
        let _rt = crate::runtime_test_guard();
        let _serial = TEARDOWN_DRAIN_SERIAL
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        // SAFETY: this test owns the supervisor tree and installs the child as
        // the current actor only long enough to select the deferred stop path.
        unsafe {
            let (sup, child, _self_actor) = make_supervisor_with_child();
            roots::hew_shutdown_register_supervisor(sup);
            (*child)
                .actor_state
                .store(HewActorState::Runnable as i32, Ordering::Release);

            let _ctx = TestExecutionContext::install(HewExecutionContext {
                actor: child,
                actor_id: (*child).id,
                ..HewExecutionContext::default()
            });
            hew_supervisor_stop(sup);

            // Deferred supervisor owner must be registered before shutdown.
            wait_until(|| crate::lifetime::live_actors::deferred_teardown_thread_count() == 1);

            crate::scheduler::hew_sched_shutdown();
            crate::lifetime::live_actors::drain_deferred_teardown_threads();

            assert!(
                crate::shutdown::is_supervisor_registered_for_test(sup),
                "shutdown-aware deferred stop must restore the top-level root"
            );
            assert!(
                teardown_is_claimed(sup),
                "handoff must keep teardown claimed until canonical cleanup"
            );

            crate::scheduler::hew_runtime_cleanup();
        }
    }

    #[test]
    fn drain_deferred_teardown_joins_in_flight_supervisor_stop() {
        let _rt = crate::runtime_test_guard();
        let _serial = TEARDOWN_DRAIN_SERIAL
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        // The deferred-sup-stop thread dereferences the supervisor's child and
        // self actors for the whole teardown. `cleanup_all_actors` joins the
        // registered teardown threads before sweeping `LIVE_ACTORS`; this test
        // exercises that join barrier directly. The teardown is held open
        // across the drain call by an unfinished child terminate, so a drain
        // that does not join the deferred-sup-stop thread returns while the
        // supervisor self actor is still tracked.
        // SAFETY: this test owns the supervisor tree and gates the teardown
        // through test-controlled atomics, mirroring the reentrant-terminate
        // test above.
        unsafe {
            let (sup, child, self_actor) = make_supervisor_with_child();
            let child_id = (*child).id;
            let self_id = (*self_actor).id;
            let child_ref = &*child;
            child_ref
                .actor_state
                .store(HewActorState::Stopped as i32, Ordering::Release);
            child_ref.terminate_called.store(true, Ordering::Release);
            child_ref.terminate_finished.store(false, Ordering::Release);

            let _ctx = TestExecutionContext::install(HewExecutionContext {
                actor: child,
                actor_id: child_id,
                ..HewExecutionContext::default()
            });
            // Deferred path: the current thread owns the supervisor tree.
            hew_supervisor_stop(sup);

            // Release the gated terminate while the drain below is joining the
            // teardown thread. The store always happens-before the child's
            // allocation is freed: the teardown thread blocks on
            // `terminate_finished` before reclaiming the child.
            let child_addr = child as usize;
            let release = std::thread::spawn(move || {
                std::thread::sleep(std::time::Duration::from_millis(100));
                // SAFETY: the teardown thread cannot free the child before
                // observing this store (see comment above).
                (*(child_addr as *mut HewActor))
                    .terminate_finished
                    .store(true, Ordering::Release);
            });

            crate::lifetime::live_actors::drain_deferred_teardown_threads();

            // The join barrier guarantees the teardown finished — no polling.
            assert!(
                !actor::is_actor_live_with_id(child_id, child),
                "joined teardown must have released the child actor"
            );
            assert!(
                !actor::is_actor_live_with_id(self_id, self_actor),
                "joined teardown must have released the supervisor self actor"
            );

            release.join().unwrap();
        }
    }

    #[test]
    fn drain_deferred_teardown_joins_in_flight_restart_free() {
        let _rt = crate::runtime_test_guard();
        let _serial = TEARDOWN_DRAIN_SERIAL
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        // The ONE_FOR_ALL / REST_FOR_ONE restart arms free stopped siblings on
        // a background "deferred-free" thread that runs ordinary exact-
        // authority actor teardown on actors still tracked in
        // `LIVE_ACTORS`. `cleanup_all_actors` must join that teardown before
        // sweeping the registry, or the sweep races the in-flight free into a
        // use-after-free / double-free. This drives the production restart spawn
        // helper directly and holds the free open across the drain via a gated
        // terminate, so a drain that does NOT join the deferred-free thread
        // (the pre-fix detached spawn) returns while the sibling is still
        // tracked and the assertion fails.
        // SAFETY: this test owns the supervisor tree and gates the teardown
        // through test-controlled atomics, mirroring the supervisor-stop
        // variant above.
        unsafe {
            let (sup, child, _self_actor) = make_supervisor_with_child();
            let child_id = (*child).id;

            // Detach the sibling from the supervisor exactly as the restart
            // arms do via `take_child_slot`, then drive it to a quiescent
            // terminal state and gate its terminate open.
            let taken = take_child_slot(&raw mut *sup, 0);
            assert_eq!(taken, child);
            let child_ref = &*child;
            child_ref
                .actor_state
                .store(HewActorState::Stopped as i32, Ordering::Release);
            child_ref.terminate_called.store(true, Ordering::Release);
            child_ref.terminate_finished.store(false, Ordering::Release);

            // Production restart teardown spawn + registration.
            spawn_deferred_restart_free(vec![DeferredFree(child)]);

            // Release the gated terminate while the drain below is joining the
            // deferred-free thread. The teardown blocks in
            // actor resource teardown on `terminate_finished`
            // before reclaiming the sibling, so this store happens-before the
            // free.
            let child_addr = child as usize;
            let release = std::thread::spawn(move || {
                std::thread::sleep(std::time::Duration::from_millis(100));
                // SAFETY: the teardown thread cannot free the sibling before
                // observing this store (see comment above).
                (*(child_addr as *mut HewActor))
                    .terminate_finished
                    .store(true, Ordering::Release);
            });

            crate::lifetime::live_actors::drain_deferred_teardown_threads();

            // The join barrier guarantees the teardown finished — no polling.
            assert!(
                !actor::is_actor_live_with_id(child_id, child),
                "joined restart teardown must have released the stopped sibling"
            );

            release.join().unwrap();
        }
    }

    #[test]
    fn concurrent_second_stop_returns_while_deferred_owner_waits() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: this test owns the supervisor tree, injects a synthetic
        // current actor for the owner-thread path, and only mutates actor
        // states through test-controlled atomics.
        unsafe {
            let (sup, child, self_actor) = make_supervisor_with_child();
            // Probe liveness by (id, ptr) — see
            // stop_supervisor_from_child_dispatch_is_deferred for the ABA
            // rationale.
            let child_id = (*child).id;
            let self_id = (*self_actor).id;
            let child_sup = hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 1, 1);
            assert!(!child_sup.is_null());
            assert_eq!(hew_supervisor_add_child_supervisor(sup, child_sup), 0);

            (*child)
                .actor_state
                .store(HewActorState::Running as i32, Ordering::Release);
            (*self_actor)
                .actor_state
                .store(HewActorState::Running as i32, Ordering::Release);

            let _ctx = TestExecutionContext::install(HewExecutionContext {
                actor: child,
                actor_id: (*child).id,
                ..HewExecutionContext::default()
            });
            // The deferred teardown owns the tree until the test lets both
            // actors reach Stopped, so the second stop can only return by not
            // racing into teardown ownership.
            hew_supervisor_stop(sup);

            let sup_addr = sup as usize;
            let second = std::thread::spawn(move || {
                hew_supervisor_stop(sup_addr as *mut HewSupervisor);
            });
            second.join().unwrap();
            assert_eq!(
                locked_roster!(sup).child_supervisors.len(),
                1,
                "deferred teardown must not mutate child supervisor vectors before self actor quiesces"
            );

            (*self_actor)
                .actor_state
                .store(HewActorState::Stopped as i32, Ordering::Release);
            (*child)
                .actor_state
                .store(HewActorState::Stopped as i32, Ordering::Release);

            // Child actor should still be released after the deferred winner completes.
            wait_until(|| !actor::is_actor_live_with_id(child_id, child));
            // Supervisor self actor should still be released after the deferred winner
            // completes.
            wait_until(|| !actor::is_actor_live_with_id(self_id, self_actor));
        }
    }

    #[test]
    fn failed_deferred_spawn_keeps_supervisor_registered() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: this test owns the supervisor tree, injects the current actor
        // to exercise the owner-thread path, and then performs synchronous
        // cleanup once the injected spawn failure has been asserted.
        unsafe {
            let (sup, child, _self_actor) = make_supervisor_with_child();
            let fail_guard = fail_owned_deferred_supervisor_spawn();

            let _ctx = TestExecutionContext::install(HewExecutionContext {
                actor: child,
                actor_id: (*child).id,
                ..HewExecutionContext::default()
            });
            crate::hew_clear_error();
            hew_supervisor_stop(sup);

            assert!(
                crate::shutdown::is_supervisor_registered_for_test(sup),
                "failed deferred spawn must not orphan the top-level supervisor from shutdown tracking"
            );
            let err = crate::hew_last_error();
            assert!(!err.is_null(), "spawn failure should surface an error");
            let msg = std::ffi::CStr::from_ptr(err).to_string_lossy();
            assert!(
                msg.contains("failed to spawn deferred stop thread"),
                "spawn failure should preserve the stop error, got: {msg}"
            );

            drop(fail_guard);
            hew_supervisor_stop(sup);
        }
    }

    // ---------------------------------------------------------------------------
    // Tests for hew_supervisor_child_get and hew_supervisor_nested_get
    // ---------------------------------------------------------------------------

    /// A running child returns Live with its actor pointer.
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

    /// The lookup-token-then-send shape loses the ask when the restart
    /// machinery advances the slot inside the unlocked gap. Both faces of the
    /// window, forced deterministically at the exact seam the two-call codegen
    /// sequence exposed:
    ///
    /// 1. Token resolved, replacement lands, OLD incarnation stopped, THEN the
    ///    send: refused (`ErrActorStopped`) even though the caller observed a
    ///    Live slot at resolve time.
    /// 2. Token resolved, ask ACCEPTED by the old incarnation, THEN the
    ///    replacement wave retires it: the accepted ask's reply resolves null
    ///    with only the orphaned marker — the input that surfaced as a silent
    ///    join-site trap with no diagnostic.
    #[test]
    fn stale_role_token_send_after_replacement_loses_the_ask() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: the test owns the supervisor tree and sequences the
        // replacement wave by hand; no worker threads run.
        unsafe {
            let (sup, old_child, _self_actor) = make_supervisor_with_child();
            let supervisor_token = (*sup).local_pid_id;

            // Face 1: resolve → replace+stop → send.
            let live = hew_local_pid_supervisor_child_get(supervisor_token, 0);
            assert_eq!(live.tag, 0, "pre-race lookup must observe a Live slot");
            let old_token = (*old_child).local_pid_id;
            assert_eq!(
                live.handle as usize,
                usize::from(old_token),
                "the lookup handle word is the incarnation's stable token"
            );

            let replacement = restart_child_from_spec(sup, 0);
            assert!(!replacement.is_null(), "replacement spawn must succeed");
            actor::hew_actor_stop(old_child);

            let ch = crate::reply_channel::hew_reply_channel_new();
            let status =
                actor::hew_local_pid_ask_with_channel(old_token, 7, ptr::null_mut(), 0, ch.cast());
            assert_eq!(
                status,
                crate::internal::types::HewError::ErrActorStopped as i32,
                "a stale role token resolved before the replacement wave must refuse the send"
            );
            crate::reply_channel::hew_reply_channel_free(ch);
            // The old incarnation stopped Idle → Stopped; reclaim it.
            assert_eq!(actor::hew_actor_free(old_child), 0);

            // Face 2: resolve → ask accepted → replacement wave retires the
            // target. The accepted ask's reply resolves null + orphaned.
            let live2 = hew_local_pid_supervisor_child_get(supervisor_token, 0);
            assert_eq!(live2.tag, 0, "replacement slot must be Live");
            let repl_token = (*replacement).local_pid_id;
            assert_eq!(live2.handle as usize, usize::from(repl_token));
            let ch2 = crate::reply_channel::hew_reply_channel_new();
            let status2 = actor::hew_local_pid_ask_with_channel(
                repl_token,
                7,
                ptr::null_mut(),
                0,
                ch2.cast(),
            );
            assert_eq!(
                status2,
                crate::internal::types::HewError::Ok as i32,
                "the ask must be accepted while the incarnation is current"
            );

            // The replacement wave retires the accepted-ask target: pull it
            // from the slot and tear it down (worker-less runtime: force the
            // terminal state the drain would have produced, then free — the
            // free path retires the queued ask's sender ref).
            let retired = take_child_slot(&raw mut *sup, 0);
            assert_eq!(retired, replacement);
            assert!(
                scheduler::discard_queued_actor_for_test(retired),
                "worker-less fixture must consume the accepted ask's wake entry"
            );
            (*retired)
                .actor_state
                .store(HewActorState::Stopped as i32, Ordering::Release);
            assert_eq!(actor::hew_actor_free(retired), 0);

            let reply = crate::reply_channel::hew_reply_wait(ch2);
            assert!(
                reply.is_null(),
                "an ask orphaned by the replacement wave must resolve a null reply"
            );
            assert_eq!(
                crate::reply_channel::hew_reply_channel_is_orphaned(ch2),
                1,
                "the orphaned marker is the only fact the null-only reply carries"
            );
            assert_eq!(
                crate::reply_channel::hew_reply_channel_failure_kind(ch2),
                crate::internal::types::HEW_REPLY_FAIL_ACTOR_STOPPED,
                "the status-bearing surface classifies the retirement as an actor stop"
            );
            crate::reply_channel::hew_reply_channel_free(ch2);

            hew_supervisor_stop(sup);
        }
    }

    /// The owner-scoped role ask resolves the slot and submits under ONE
    /// `roster` critical section: the slot writers cannot interpose
    /// (probed at the seam), and the ask lands in the incarnation that was
    /// current at resolve time — never a later one, never nowhere.
    #[test]
    fn role_ask_submits_to_resolved_incarnation_under_slot_lock() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: the test owns the supervisor tree; the seam hook probes the
        // lock from a joined helper thread (synchronization only, no sleeps).
        unsafe {
            let (sup, old_child, _self_actor) = make_supervisor_with_child();
            let supervisor_token = (*sup).local_pid_id;
            let sup_addr = sup as usize;

            let probed = Arc::new(AtomicBool::new(false));
            let probed_hook = Arc::clone(&probed);
            *ROLE_ASK_SUBMIT_GAP_HOOK.lock_or_recover() = Some(Arc::new(move || {
                let handle = std::thread::spawn(move || {
                    // The supervisor outlives the ask call that fires this
                    // hook; the probe only touches the lock word.
                    let sup = sup_addr as *mut HewSupervisor;
                    (*sup).roster.try_lock().is_err()
                });
                let writer_excluded = handle.join().expect("lock probe thread");
                assert!(
                    writer_excluded,
                    "roster must be held at the resolve→submit seam so \
                     store_child_slot/take_child_slot cannot interpose"
                );
                probed_hook.store(true, Ordering::Release);
            }));

            let ch = crate::reply_channel::hew_reply_channel_new();
            let status = hew_supervisor_role_ask_with_channel(
                supervisor_token,
                0,
                42,
                ptr::null_mut(),
                0,
                ch.cast(),
            );
            *ROLE_ASK_SUBMIT_GAP_HOOK.lock_or_recover() = None;
            assert_eq!(status, crate::internal::types::HewError::Ok as i32);
            assert!(
                probed.load(Ordering::Acquire),
                "the seam hook must have run inside the critical section"
            );

            // A replacement landing AFTER the owner-scoped submission cannot
            // repoint the already-enqueued ask.
            let replacement = restart_child_from_spec(sup, 0);
            assert!(!replacement.is_null());

            let old_mb = (*old_child).mailbox.cast::<mailbox::HewMailbox>();
            let node = mailbox::hew_mailbox_try_recv(old_mb);
            assert!(
                !node.is_null(),
                "the ask must be enqueued in the incarnation resolved under the lock"
            );
            assert_eq!((*node).msg_type, 42);
            assert_eq!(
                (*node).reply_channel,
                ch.cast(),
                "the enqueued node must carry the caller's reply channel"
            );
            let repl_mb = (*replacement).mailbox.cast::<mailbox::HewMailbox>();
            assert!(
                mailbox::hew_mailbox_try_recv(repl_mb).is_null(),
                "the replacement incarnation must not receive the pre-swap ask"
            );

            // Node free retires the queued sender ref (orphan path) so the
            // creator-side wait resolves; then reclaim both incarnations.
            mailbox::hew_msg_node_free(node);
            assert!(crate::reply_channel::hew_reply_wait(ch).is_null());
            crate::reply_channel::hew_reply_channel_free(ch);

            assert!(
                scheduler::discard_queued_actor_for_test(old_child),
                "worker-less fixture must consume the accepted ask's wake entry"
            );
            (*old_child)
                .actor_state
                .store(HewActorState::Stopped as i32, Ordering::Release);
            assert_eq!(actor::hew_actor_free(old_child), 0);
            hew_supervisor_stop(sup);
        }
    }

    /// A mid-restart (null) slot refuses the owner-scoped ask closed: nothing
    /// is enqueued and the caller's channel reference survives.
    #[test]
    fn role_ask_mid_restart_slot_fails_closed() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: test owns the tree; nulls the slot to model the restart
        // window, then restores it for teardown.
        unsafe {
            let (sup, child, _self_actor) = make_supervisor_with_child();
            let supervisor_token = (*sup).local_pid_id;
            store_child_slot(&raw mut *sup, 0, ptr::null_mut());

            let before = crate::reply_channel::active_channel_count();
            let ch = crate::reply_channel::hew_reply_channel_new();
            crate::hew_clear_error();
            let status = hew_supervisor_role_ask_with_channel(
                supervisor_token,
                0,
                7,
                ptr::null_mut(),
                0,
                ch.cast(),
            );
            assert_eq!(
                status,
                crate::internal::types::HewError::ErrActorStopped as i32,
                "a mid-restart slot must refuse, never guess a future incarnation"
            );
            let err = crate::hew_last_error();
            assert!(!err.is_null(), "the refusal must record a diagnostic");
            let msg = std::ffi::CStr::from_ptr(err).to_string_lossy();
            assert!(
                msg.contains("Restarting"),
                "the refusal must carry the classified slot state (tag semantics); got: {msg}"
            );
            assert_eq!(
                crate::reply_channel::active_channel_count(),
                before + 1,
                "the refused ask must preserve the caller-owned channel reference"
            );
            crate::reply_channel::hew_reply_channel_free(ch);

            store_child_slot(&raw mut *sup, 0, child);
            hew_supervisor_stop(sup);
        }
    }

    /// Mechanism-2 regression (dogfood F1) + transient-restart classification:
    /// a synchronous stable-role refusal must classify itself in the TLS
    /// ask-error slot as `AskError::ActorRestarting` when the slot is
    /// transiently unavailable (`Restarting`, `BackoffDelay`, `CircuitOpen`),
    /// and as `AskError::ActorStopped` when permanently unavailable
    /// (`BudgetExhausted`, `UnknownSlot`, `SupervisorShutdown`), across both
    /// the with-channel and blocking entry points.
    #[test]
    fn role_ask_refusal_classifies_restarting_vs_stopped_ask_error() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: test owns the tree; manipulates slot state under `roster`
        // to exercise every `ChildSlotReason`, then restores it for teardown.
        unsafe {
            let (sup, child, _self_actor) = make_supervisor_with_child();
            let supervisor_token = (*sup).local_pid_id;
            store_child_slot(&raw mut *sup, 0, ptr::null_mut());

            let _ = crate::actor::hew_actor_ask_take_last_error();
            let ch = crate::reply_channel::hew_reply_channel_new();
            let probe_channel = |key: u32| -> (i32, i32) {
                let status = hew_supervisor_role_ask_with_channel(
                    supervisor_token,
                    key,
                    7,
                    ptr::null_mut(),
                    0,
                    ch.cast(),
                );
                (status, crate::actor::hew_actor_ask_take_last_error())
            };

            // 1. Restarting -> AskError::ActorRestarting (channel + blocking).
            let (status, err) = probe_channel(0);
            assert_eq!(
                status,
                crate::internal::types::HewError::ErrActorStopped as i32,
                "a mid-restart slot must refuse closed"
            );
            assert_eq!(
                err,
                crate::internal::types::AskError::ActorRestarting as i32,
                "a restarting slot must record AskError::ActorRestarting"
            );
            let reply = hew_supervisor_role_ask(supervisor_token, 0, 7, ptr::null_mut(), 0);
            assert!(reply.is_null());
            assert_eq!(
                crate::actor::hew_actor_ask_take_last_error(),
                crate::internal::types::AskError::ActorRestarting as i32,
                "blocking role ask on restarting slot must preserve AskError::ActorRestarting"
            );

            // 2. BackoffDelay -> AskError::ActorRestarting.
            (*sup).roster.lock_or_recover().child_specs[0]
                .backoff
                .next_restart_time_ns = monotonic_time_ns().saturating_add(60_000_000_000);
            assert_eq!(
                probe_channel(0).1,
                crate::internal::types::AskError::ActorRestarting as i32,
                "BackoffDelay must record AskError::ActorRestarting"
            );

            // 3. CircuitOpen -> AskError::ActorRestarting.
            {
                let mut guard = (*sup).roster.lock_or_recover();
                guard.child_specs[0].backoff.next_restart_time_ns = 0;
                guard.child_specs[0].circuit_breaker.state = 1;
            }
            assert_eq!(
                probe_channel(0).1,
                crate::internal::types::AskError::ActorRestarting as i32,
                "CircuitOpen must record AskError::ActorRestarting"
            );

            // 4. BudgetExhausted (spent) -> AskError::ActorStopped.
            {
                let mut guard = (*sup).roster.lock_or_recover();
                guard.child_specs[0].circuit_breaker.state = 0;
                guard.child_specs[0].spent = true;
            }
            assert_eq!(
                probe_channel(0).1,
                crate::internal::types::AskError::ActorStopped as i32,
                "BudgetExhausted must record AskError::ActorStopped"
            );

            // 5. UnknownSlot -> AskError::ActorStopped.
            assert_eq!(
                probe_channel(99).1,
                crate::internal::types::AskError::ActorStopped as i32,
                "UnknownSlot must record AskError::ActorStopped"
            );

            // 6. Restore slot, stop supervisor -> SupervisorShutdown -> AskError::ActorStopped.
            (*sup).roster.lock_or_recover().child_specs[0].spent = false;
            store_child_slot(&raw mut *sup, 0, child);
            hew_supervisor_stop(sup);
            assert_eq!(
                probe_channel(0).1,
                crate::internal::types::AskError::ActorStopped as i32,
                "SupervisorShutdown must record AskError::ActorStopped"
            );
            crate::reply_channel::hew_reply_channel_free(ch);
        }
    }

    /// A null reply channel is rejected before submission, but must still
    /// classify the failure for with-channel callers that read the TLS slot.
    #[test]
    fn role_ask_null_channel_records_ask_error() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: test owns the supervisor tree and passes a null channel to
        // exercise the submit guard directly.
        unsafe {
            let (sup, _child, _self_actor) = make_supervisor_with_child();
            let supervisor_token = (*sup).local_pid_id;

            let _ = crate::actor::hew_actor_ask_take_last_error();
            let status = hew_supervisor_role_ask_with_channel(
                supervisor_token,
                0,
                7,
                ptr::null_mut(),
                0,
                ptr::null_mut(),
            );
            assert_eq!(
                status,
                crate::internal::types::HewError::ErrOom as i32,
                "a null reply channel must be rejected as OOM"
            );
            assert_eq!(
                crate::actor::hew_actor_ask_take_last_error(),
                crate::internal::types::AskError::ActorStopped as i32,
                "the null-channel refusal must report a real AskError, not NoError"
            );

            hew_supervisor_stop(sup);
        }
    }

    /// Fixture for the lock-order test: a supervised child with a BOUNDED
    /// Block-policy mailbox (capacity 1), so a second enqueue WAITS for space.
    unsafe fn make_supervisor_with_block_mailbox_child(
    ) -> (*mut HewSupervisor, *mut HewActor, *mut HewActor) {
        // SAFETY: this helper creates a fresh supervisor tree for the test and
        // returns the owned raw pointers without publishing them elsewhere.
        unsafe {
            let sup = hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 1, 1);
            assert!(!sup.is_null());

            let spec = HewChildSpec {
                name: ptr::null(),
                init_state: ptr::null_mut(),
                init_state_size: 0,
                dispatch: Some(noop_child_dispatch),
                sys_dispatch: None,
                restart_policy: RESTART_TEMPORARY,
                mailbox_capacity: 1,
                overflow: 0, // HewOverflowPolicy::Block
                coalesce_match_fn: None,
                coalesce_fallback: 0,
                message_drop_fn: None,
                cycle_capable: 0,
                lifecycle_fn: None,
                init_fn: None,
                config: ptr::null_mut(),
                config_size: 0,
            };
            assert_eq!(hew_supervisor_add_child_spec(sup, &raw const spec), 0);
            assert_eq!(hew_supervisor_start(sup), 0);

            let child = locked_roster!(sup).children[0];
            let self_actor = (*sup).self_actor;
            (sup, child, self_actor)
        }
    }

    #[test]
    fn native_capacity_wait_follows_a_replaced_supervised_role() {
        use crate::mailbox::native::{
            hew_actor_send_wait_free, hew_actor_send_wait_new, hew_actor_send_wait_poll,
        };
        use crate::wake::blocking::Readiness;
        unsafe extern "C" fn drop_empty(_payload: *mut c_void) {}
        let _rt = crate::runtime_test_guard();
        let _scheduler = crate::scheduler::NoWorkerSchedulerForTest::install();
        let (ready, waker) = Readiness::new();
        // SAFETY: the worker-less fixture owns the supervisor and both incarnations.
        unsafe {
            let (sup, old_child, _self_actor) = make_supervisor_with_block_mailbox_child();
            let role = hew_supervisor_native_role_owner((*sup).local_pid_id, 0, false);
            let old_mailbox = (*old_child).mailbox.cast::<mailbox::HewMailbox>();
            assert_eq!(
                mailbox::hew_mailbox_send(old_mailbox, 1, ptr::null_mut(), 0),
                0
            );
            let caller = crate::actor_caller::local_sender();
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
            mailbox::mailbox_close(old_mailbox);
            assert!(
                ready.take_ready(),
                "retiring the old mailbox wakes its waiter"
            );

            let replacement = restart_child_from_spec(sup, 0);
            assert!(!replacement.is_null());
            actor::hew_actor_stop(old_child);
            assert_eq!(actor::hew_actor_free(old_child), 0);
            let replacement_mailbox = (*replacement).mailbox.cast::<mailbox::HewMailbox>();
            assert_eq!(
                mailbox::hew_mailbox_send(replacement_mailbox, 2, ptr::null_mut(), 0),
                0
            );
            assert_eq!(
                hew_actor_send_wait_poll(wait),
                crate::actor_native::HewSubmitStatus::Pending as i32
            );
            assert!(!ready.take_ready());
            let filler = mailbox::hew_mailbox_try_recv(replacement_mailbox);
            assert!(!filler.is_null());
            mailbox::hew_msg_node_free(filler);
            assert!(
                ready.take_ready(),
                "the same role waiter must subscribe to its new mailbox"
            );
            assert_eq!(
                hew_actor_send_wait_poll(wait),
                crate::actor_native::HewSubmitStatus::Accepted as i32
            );
            let request = mailbox::hew_mailbox_try_recv(replacement_mailbox);
            assert!(!request.is_null());
            assert_eq!((*request).msg_type, 7);
            mailbox::hew_msg_node_free(request);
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

    /// LOCK-ORDER INVARIANT: the role-ask enqueue — including a Block-policy
    /// capacity WAIT — never runs under `roster`. Holding the lock
    /// across the wait closes a cycle: the submitter waits for the child to
    /// drain its full mailbox, while the child's own handler can be blocked
    /// acquiring `roster` for a stable-role ask of its own. The pinned
    /// hook proves the lock is FREE at submission time, and a full Block
    /// mailbox is then drained by the test to complete the waiting enqueue.
    #[test]
    fn role_ask_block_mailbox_wait_runs_outside_roster() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: the test owns the supervisor tree; thread coordination uses
        // barriers and joins only (no sleeps).
        unsafe {
            let (sup, child, _self_actor) = make_supervisor_with_block_mailbox_child();
            let supervisor_token = (*sup).local_pid_id;
            let sup_addr = sup as usize;

            // Fill the capacity-1 mailbox so the role ask's enqueue must wait.
            actor::hew_actor_send(child, 1, ptr::null_mut(), 0);
            assert!(
                mailbox::hew_mailbox_len((*child).mailbox.cast()) >= 1,
                "the pre-fill send must occupy the capacity-1 mailbox"
            );

            let entered_submit = Arc::new(std::sync::Barrier::new(2));
            let entered_hook = Arc::clone(&entered_submit);
            let lock_free_at_submit = Arc::new(AtomicBool::new(false));
            let lock_free_hook = Arc::clone(&lock_free_at_submit);
            *ROLE_ASK_PINNED_SUBMIT_HOOK.lock_or_recover() = Some(Arc::new(move || {
                // The resolve phase released roster before this point;
                // probe from a joined helper thread (try_lock from the owning
                // thread is not the invariant under test).
                let probe = std::thread::spawn(move || {
                    let sup = sup_addr as *mut HewSupervisor;
                    // The supervisor outlives the ask that fires this hook;
                    // the probe only touches the lock word.
                    (*sup).roster.try_lock().is_ok()
                });
                lock_free_hook.store(probe.join().expect("lock probe"), Ordering::Release);
                entered_hook.wait();
            }));

            let ch = crate::reply_channel::hew_reply_channel_new();
            let ch_addr = ch as usize;
            let submitter = std::thread::spawn(move || {
                // The channel outlives the submission (the main thread joins
                // before freeing); the token is a Copy scalar identity.
                hew_supervisor_role_ask_with_channel(
                    supervisor_token,
                    0,
                    42,
                    ptr::null_mut(),
                    0,
                    ch_addr as *mut c_void,
                )
            });

            // The submitter is at (or past) the pinned-submit seam; the slot
            // lock must be free even though its enqueue may be waiting for
            // mailbox capacity.
            entered_submit.wait();
            *ROLE_ASK_PINNED_SUBMIT_HOOK.lock_or_recover() = None;
            assert!(
                lock_free_at_submit.load(Ordering::Acquire),
                "roster must be FREE during the role-ask submission \
                 (the Block-policy capacity wait must not run under the slot lock)"
            );
            assert!(
                (*sup).roster.try_lock().is_ok(),
                "slot writers must not be excluded while the enqueue waits"
            );

            // Drain the pre-fill message: capacity frees and the waiting
            // enqueue completes.
            let mb = (*child).mailbox.cast::<mailbox::HewMailbox>();
            let prefill = mailbox::hew_mailbox_try_recv(mb);
            assert!(!prefill.is_null());
            mailbox::hew_msg_node_free(prefill);

            let status = submitter.join().expect("submitter thread");
            assert_eq!(
                status,
                crate::internal::types::HewError::Ok as i32,
                "the waiting enqueue must complete once capacity frees"
            );

            // Drain the ask node (retires its queued sender ref), resolve the
            // creator-side wait, and tear down.
            let ask_node = mailbox::hew_mailbox_try_recv(mb);
            assert!(!ask_node.is_null());
            assert_eq!((*ask_node).msg_type, 42);
            mailbox::hew_msg_node_free(ask_node);
            assert!(crate::reply_channel::hew_reply_wait(ch).is_null());
            crate::reply_channel::hew_reply_channel_free(ch);

            // Worker-less runtime: the enqueue left the child Runnable with no
            // worker to drain it; restore Idle so the supervisor stop's
            // quiescence wait can finalize it.
            (*child)
                .actor_state
                .store(HewActorState::Idle as i32, Ordering::Release);
            hew_supervisor_stop(sup);
        }
    }

    /// A retirement landing between the classified resolve and the ID-pinned
    /// submission fails CLOSED with a named refusal — the interleaving that
    /// was a use-after-free in the raw lookup-then-ask shape (an unpinned
    /// child pointer dereferenced after the incarnation was freed). Covers
    /// both role-ask entry points; the channel twin also preserves the
    /// caller's creator reference.
    #[test]
    fn role_ask_retirement_between_resolve_and_submit_fails_closed() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: the test owns the tree; the hook retires + frees the
        // resolved incarnation at the exact resolve→submit seam.
        unsafe {
            let (sup, _child, _self_actor) = make_supervisor_with_child();
            let supervisor_token = (*sup).local_pid_id;
            let sup_addr = sup as usize;

            // The hook retires the CURRENT incarnation: pull it from the
            // slot, force the terminal state the drain would have produced
            // (worker-less runtime), and free it — the exact former-UAF
            // interleaving, now required to fail closed.
            let retire_hook: Arc<dyn Fn() + Send + Sync> = Arc::new(move || {
                let sup = sup_addr as *mut HewSupervisor;
                // The supervisor outlives the ask firing this hook; the
                // retired incarnation is exclusively owned once pulled from
                // the slot.
                let retired = take_child_slot(&raw mut *sup, 0);
                assert!(!retired.is_null(), "hook must find the live incarnation");
                (*retired)
                    .actor_state
                    .store(HewActorState::Stopped as i32, Ordering::Release);
                assert_eq!(actor::hew_actor_free(retired), 0);
            });

            // Channel twin.
            *ROLE_ASK_PINNED_SUBMIT_HOOK.lock_or_recover() = Some(Arc::clone(&retire_hook));
            let before = crate::reply_channel::active_channel_count();
            let ch = crate::reply_channel::hew_reply_channel_new();
            crate::hew_clear_error();
            let status = hew_supervisor_role_ask_with_channel(
                supervisor_token,
                0,
                7,
                ptr::null_mut(),
                0,
                ch.cast(),
            );
            *ROLE_ASK_PINNED_SUBMIT_HOOK.lock_or_recover() = None;
            assert_eq!(
                status,
                crate::internal::types::HewError::ErrActorStopped as i32
            );
            let err = crate::hew_last_error();
            assert!(!err.is_null());
            let msg = std::ffi::CStr::from_ptr(err).to_string_lossy();
            assert!(
                msg.contains("retired during submission"),
                "the refusal must name the retirement interleaving; got: {msg}"
            );
            assert_eq!(
                crate::reply_channel::active_channel_count(),
                before + 1,
                "the refused ask must preserve the caller-owned channel reference"
            );
            crate::reply_channel::hew_reply_channel_free(ch);

            // Blocking twin: re-arm the slot with a fresh incarnation, retire
            // it at the same seam, and require the null + AskError refusal.
            let respawned = restart_child_from_spec(sup, 0);
            assert!(!respawned.is_null());
            *ROLE_ASK_PINNED_SUBMIT_HOOK.lock_or_recover() = Some(retire_hook);
            let reply = hew_supervisor_role_ask(supervisor_token, 0, 7, ptr::null_mut(), 0);
            *ROLE_ASK_PINNED_SUBMIT_HOOK.lock_or_recover() = None;
            assert!(
                reply.is_null(),
                "the blocking role ask must refuse, never dereference the retired incarnation"
            );
            assert_eq!(
                actor::hew_actor_ask_take_last_error(),
                crate::internal::types::AskError::ActorStopped as i32,
                "the blocking refusal must bind AskError::ActorStopped"
            );

            hew_supervisor_stop(sup);
        }
    }

    /// TOOTH for identity-slot reuse at the resolve→submit seam: the hook
    /// retires the resolved incarnation A, then spawns a genuine actor B that
    /// recycles A's identity slot. A pin that matched the slot alone would find
    /// B and enqueue to it; the incarnation's pin must instead refuse CLOSED and
    /// never enqueue.
    /// Covers both entry points; run 20× to shake out any ordering dependence.
    /// Build the hook: retire and free the resolved incarnation A, then spawn
    /// B into A's recycled slot, publishing B's pointer through `alias_out`.
    ///
    /// # Safety
    ///
    /// `sup_addr` must be a live `*mut HewSupervisor` the caller owns for the
    /// hook's lifetime; the caller reclaims the actor stored in `alias_out`.
    #[cfg(not(target_arch = "wasm32"))]
    unsafe fn make_role_ask_alias_hook(
        sup_addr: usize,
        alias_out: Arc<AtomicUsize>,
    ) -> Arc<dyn Fn() + Send + Sync> {
        Arc::new(move || {
            let sup = sup_addr as *mut HewSupervisor;
            // SAFETY: the caller owns `sup` for the hook's lifetime; the retired
            // incarnation is exclusively owned once pulled from the slot.
            unsafe {
                // Retire the resolved incarnation A and free it, so its
                // identity slot is recycled.
                let retired = take_child_slot(&raw mut *sup, 0);
                assert!(!retired.is_null(), "hook must find the live incarnation");
                let (a_id, a_token) = ((*retired).id, (*retired).local_pid_id);
                (*retired)
                    .actor_state
                    .store(HewActorState::Stopped as i32, Ordering::Release);
                assert_eq!(actor::hew_actor_free(retired), 0);

                // Spawn a genuine actor B. A's slot is the only recycled one,
                // so B occupies it.
                let b = actor::hew_actor_spawn(ptr::null_mut(), 0, Some(noop_child_dispatch));
                assert!(!b.is_null(), "alias actor B must spawn");
                assert!(
                    crate::lifetime::live_actors::shares_identity_slot_for_test(
                        (*b).local_pid_id,
                        a_token
                    ),
                    "B must recycle A's identity slot"
                );
                assert_ne!((*b).id, a_id, "B must carry its own id");
                alias_out.store(b as usize, Ordering::Release);
            }
        })
    }

    #[test]
    fn role_ask_recycled_identity_slot_refuses_closed_never_enqueues() {
        for _ in 0..20 {
            let _rt = crate::runtime_test_guard();
            // SAFETY: the test owns the tree; the hook retires the resolved
            // incarnation and installs a slot-recycling replacement at the
            // exact resolve→submit seam, then the test reclaims both.
            unsafe {
                let (sup, _child, _self_actor) = make_supervisor_with_child();
                let supervisor_token = (*sup).local_pid_id;
                let sup_addr = sup as usize;
                // Carries the fabricated alias actor B out of the hook so the
                // test can assert it never received the ask and then free it.
                let alias_out = Arc::new(AtomicUsize::new(0));

                // ── Channel twin: refuse closed with the named diagnostic. ──
                *ROLE_ASK_PINNED_SUBMIT_HOOK.lock_or_recover() =
                    Some(make_role_ask_alias_hook(sup_addr, Arc::clone(&alias_out)));
                let before = crate::reply_channel::active_channel_count();
                let ch = crate::reply_channel::hew_reply_channel_new();
                crate::hew_clear_error();
                let status = hew_supervisor_role_ask_with_channel(
                    supervisor_token,
                    0,
                    7,
                    ptr::null_mut(),
                    0,
                    ch.cast(),
                );
                *ROLE_ASK_PINNED_SUBMIT_HOOK.lock_or_recover() = None;
                assert_eq!(
                    status,
                    crate::internal::types::HewError::ErrActorStopped as i32,
                    "a recycled slot must refuse closed, never submit to the wrong actor"
                );
                let err = crate::hew_last_error();
                assert!(!err.is_null());
                let msg = std::ffi::CStr::from_ptr(err).to_string_lossy();
                assert!(
                    msg.contains("retired during submission"),
                    "the refusal must name the retirement; got: {msg}"
                );
                assert_eq!(
                    crate::reply_channel::active_channel_count(),
                    before + 1,
                    "the refused ask must preserve the caller-owned channel reference"
                );
                crate::reply_channel::hew_reply_channel_free(ch);

                // The aliasing actor B must NOT have received the ask.
                let b_channel = alias_out.swap(0, Ordering::AcqRel) as *mut HewActor;
                assert!(!b_channel.is_null(), "the channel-path hook must spawn B");
                assert_eq!(
                    crate::mailbox::hew_mailbox_len((*b_channel).mailbox.cast()),
                    0,
                    "the wrong-actor alias must never be enqueued (channel twin)"
                );
                (*b_channel)
                    .actor_state
                    .store(HewActorState::Stopped as i32, Ordering::Release);
                assert_eq!(actor::hew_actor_free(b_channel), 0);

                // ── Blocking twin: null reply + AskError::ActorStopped. ──
                let respawned = restart_child_from_spec(sup, 0);
                assert!(!respawned.is_null());
                *ROLE_ASK_PINNED_SUBMIT_HOOK.lock_or_recover() =
                    Some(make_role_ask_alias_hook(sup_addr, Arc::clone(&alias_out)));
                let reply = hew_supervisor_role_ask(supervisor_token, 0, 7, ptr::null_mut(), 0);
                *ROLE_ASK_PINNED_SUBMIT_HOOK.lock_or_recover() = None;
                assert!(
                    reply.is_null(),
                    "the blocking role ask must refuse, never deliver to the aliased actor"
                );
                assert_eq!(
                    actor::hew_actor_ask_take_last_error(),
                    crate::internal::types::AskError::ActorStopped as i32,
                    "the blocking refusal must bind AskError::ActorStopped"
                );

                let b_blocking = alias_out.swap(0, Ordering::AcqRel) as *mut HewActor;
                assert!(!b_blocking.is_null(), "the blocking-path hook must spawn B");
                assert_eq!(
                    crate::mailbox::hew_mailbox_len((*b_blocking).mailbox.cast()),
                    0,
                    "the wrong-actor alias must never be enqueued (blocking twin)"
                );
                (*b_blocking)
                    .actor_state
                    .store(HewActorState::Stopped as i32, Ordering::Release);
                assert_eq!(actor::hew_actor_free(b_blocking), 0);

                hew_supervisor_stop(sup);
            }
        }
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

    /// After `hew_supervisor_stop`, the supervisor has `running == 0` and
    /// subsequent lookups return Dead(SupervisorShutdown).
    #[test]
    fn child_get_stopped_supervisor_returns_dead_supervisor_shutdown() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: test owns the supervisor tree; stop is called before the
        // pointer is last used.
        unsafe {
            let (sup, _child, _self_actor) = make_supervisor_with_child();

            // Force running to 0 directly so we can query without spawning threads.
            (*sup).running.store(0, Ordering::Release);

            let result = hew_supervisor_child_get(sup, 0);
            assert_eq!(result.tag, 2, "expected Dead (tag=2)");
            assert_eq!(result.reason, ChildSlotReason::SupervisorShutdown as u8);
            assert!(result.handle.is_null());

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

    // ── await_restart cooperative observer ───────────────────────────────────

    #[test]
    fn native_restart_wait_rejects_ending_incarnations() {
        let _rt = crate::runtime_test_guard();
        let (ready, waker) = crate::wake::blocking::Readiness::new();
        // SAFETY: no workers run. The test owns the tree and drives the exact
        // intermediate states before handing both incarnations to teardown.
        let (healthy, ending, closed, replacement_ready, notified) = unsafe {
            let (sup, child, _self_actor) = make_supervisor_with_child();
            let wait = hew_supervisor_native_restart_wait_new(
                (*sup).local_pid_id,
                0,
                ROLE_KIND_ACTOR,
                waker.descriptor(),
            );
            let healthy = hew_supervisor_native_restart_wait_poll(wait);
            // A cancelled parked call publishes its failure while Stopping;
            // a failed resume publishes its fallback while Crashing. Neither
            // has published the terminal fault record or its replacement yet.
            let ending = [HewActorState::Stopping, HewActorState::Crashing].map(|state| {
                (*child).actor_state.store(state as i32, Ordering::Release);
                hew_supervisor_native_restart_wait_poll(wait)
            });
            // External timer faults close admission before their checked turn
            // drains, while the physical state may still read Running.
            (*child)
                .actor_state
                .store(HewActorState::Running as i32, Ordering::Release);
            mailbox::mailbox_close((*child).mailbox.cast());
            let closed = hew_supervisor_native_restart_wait_poll(wait);

            (*child)
                .actor_state
                .store(HewActorState::Idle as i32, Ordering::Release);
            let replacement = restart_child_from_spec(sup, 0);
            assert!(!replacement.is_null());
            actor::hew_actor_stop(child);
            assert_eq!(actor::hew_actor_free(child), 0);
            wake_restart_waiters(sup);
            let notified = ready.take_ready();
            let replacement_ready = hew_supervisor_native_restart_wait_poll(wait);
            hew_supervisor_native_restart_wait_free(wait);
            hew_supervisor_stop(sup);
            (healthy, ending, closed, replacement_ready, notified)
        };
        assert_eq!(healthy, 1, "a healthy occupant needs no restart wait");
        assert_eq!(ending, [0, 0], "an ending occupant is not a settled role");
        assert_eq!(
            closed, 0,
            "closed admission cannot satisfy restart readiness"
        );
        assert!(
            notified,
            "replacement settlement wakes the registered observer"
        );
        assert_eq!(replacement_ready, 1, "the fresh occupant settles the wait");
    }

    #[test]
    fn native_restart_wait_survives_supervisor_reclamation() {
        let _rt = crate::runtime_test_guard();
        let (ready, waker) = crate::wake::blocking::Readiness::new();
        // SAFETY: the test owns the tree and observer. No worker runs, and the
        // observer must use its stable identity after teardown frees the tree.
        unsafe {
            let (sup, child, _) = make_supervisor_with_child();
            let wait = hew_supervisor_native_restart_wait_new(
                (*sup).local_pid_id,
                0,
                ROLE_KIND_ACTOR,
                waker.descriptor(),
            );
            (*child)
                .actor_state
                .store(HewActorState::Stopping as i32, Ordering::Release);
            assert_eq!(hew_supervisor_native_restart_wait_poll(wait), 0);
            (*child)
                .actor_state
                .store(HewActorState::Idle as i32, Ordering::Release);
            assert!(
                close_supervisor_access_with_timeout(sup, Duration::ZERO),
                "a suspended observer cannot retain an allocation pin"
            );
            hew_supervisor_stop(sup);
            assert!(ready.take_ready(), "shutdown wakes the restart observer");
            assert_eq!(hew_supervisor_native_restart_wait_poll(wait), 1);
            hew_supervisor_native_restart_wait_free(wait);
        }
    }

    #[test]
    fn native_restart_wait_follows_replaced_nested_owner() {
        let _rt = crate::runtime_test_guard();
        let (ready, waker) = crate::wake::blocking::Readiness::new();
        // SAFETY: the test owns both trees. It changes the ending flags only
        // while no worker runs, then uses the production nested replacement.
        unsafe {
            let (root, _, _) = make_supervisor_with_child();
            let (old_inner, _, _) = make_supervisor_with_child();
            assert_eq!(
                hew_supervisor_add_child_supervisor_with_init(
                    root,
                    old_inner,
                    restart_nested_with_child,
                ),
                0
            );
            let role = crate::lifetime::local_handles::current_supervisor_role_owner(
                (*root).local_pid_id,
                0,
                crate::lifetime::local_handles::SupervisorRoleKind::Supervisor,
            );
            let wait = hew_supervisor_native_restart_wait_new(
                role,
                0,
                ROLE_KIND_ACTOR,
                waker.descriptor(),
            );
            assert_eq!(hew_supervisor_native_restart_wait_poll(wait), 1);

            (*old_inner).cancelled.store(true, Ordering::Release);
            assert_eq!(
                hew_supervisor_native_restart_wait_poll(wait),
                0,
                "the ending owner does not decide the stable leaf role"
            );
            (*old_inner).cancelled.store(false, Ordering::Release);
            let new_inner = restart_child_supervisor_from_spec(root, 0);
            assert!(!new_inner.is_null());
            notify_restart(root);
            assert!(ready.take_ready(), "parent replacement wakes the observer");
            assert_eq!(
                hew_supervisor_native_restart_wait_poll(wait),
                1,
                "the same role reaches the new owner's leaf"
            );

            // A spent parent slot has no replacement and must release the
            // observer. Remove the test-owned tree before stopping it.
            {
                let mut roster = locked_roster!(root);
                roster.child_supervisor_specs[0]
                    .as_mut()
                    .expect("nested declaration")
                    .spent = true;
                roster.child_supervisors[0] = ptr::null_mut();
                roster.child_supervisor_tokens[0] =
                    crate::lifetime::local_handles::HewLocalPidId::INVALID;
            }
            wake_restart_waiters(root);
            assert!(
                ready.take_ready(),
                "terminal parent ruling wakes the observer"
            );
            assert_eq!(hew_supervisor_native_restart_wait_poll(wait), 1);
            hew_supervisor_native_restart_wait_free(wait);
            hew_supervisor_stop(new_inner);
            hew_supervisor_stop(root);
        }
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
            assert_eq!(hew_supervisor_add_child_supervisor(root, inner), 0);
            hew_actor_handle_retain((*root).local_pid_id);
            let owner = current_supervisor_role_owner(
                (*root).local_pid_id,
                0,
                SupervisorRoleKind::Supervisor,
            );
            let leaf = current_supervisor_role_owner(owner, 0, SupervisorRoleKind::Actor);
            let answer = || super::current_actor_role(leaf);

            actor::hew_actor_trap(child, 1);
            wait_until(|| hew_supervisor_child_get(inner, 0).tag == 2);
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
            assert_eq!(answer(), crashed, "read from the departed owner's roster");
            hew_supervisor_stop(inner);
            assert_eq!(answer(), crashed, "read from the ends it recorded");
            hew_supervisor_stop(root);
            assert_eq!(answer(), crashed, "the named role keeps both owners' ends");
            hew_actor_handle_release(leaf);
        }
    }

    /// A role answers from the ruling its supervisor will make, while its
    /// child's end is in flight and after the slot empties before that ruling
    /// lands: the restart policy against the end, then the crash hook, then
    /// the root's restart budget.
    #[test]
    fn a_vacant_role_answers_with_the_ruling_its_supervisor_will_make() {
        use crate::internal::types::ActorEndReason::{Crashed, Stopped, Terminated};
        let _rt = crate::runtime_test_guard();
        // SAFETY: the test owns this unstarted root supervisor.
        unsafe {
            let sup = hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 1, 60);
            assert!(!sup.is_null());
            for restart_policy in [RESTART_PERMANENT, RESTART_TRANSIENT, RESTART_TEMPORARY] {
                let spec = HewChildSpec {
                    name: ptr::null(),
                    init_state: ptr::null_mut(),
                    init_state_size: 0,
                    dispatch: Some(noop_child_dispatch),
                    sys_dispatch: None,
                    restart_policy,
                    mailbox_capacity: -1,
                    overflow: OVERFLOW_DROP_NEW,
                    coalesce_match_fn: None,
                    coalesce_fallback: OVERFLOW_DROP_NEW,
                    message_drop_fn: None,
                    cycle_capable: 0,
                    lifecycle_fn: None,
                    init_fn: None,
                    config: ptr::null_mut(),
                    config_size: 0,
                };
                assert_eq!(hew_supervisor_add_child_spec(sup, &raw const spec), 0);
            }
            let returns = |slot: usize, end, action| {
                let roster = locked_roster!(sup);
                role::role_returns(sup, &roster, &roster.child_specs[slot], end, action)
            };
            let ends = [Stopped, Terminated, Crashed];
            let policy_rows = ends.map(|end| [0, 1, 2].map(|slot| returns(slot, end, None)));
            assert_eq!(
                policy_rows,
                [
                    [true, false, false],
                    [true, true, false],
                    [true, true, false],
                ],
                "rows are Stopped, Terminated, Crashed; columns permanent, transient, temporary"
            );
            for action in [CRASH_ACTION_KILL, CRASH_ACTION_ESCALATE] {
                assert!(
                    !returns(0, Crashed, Some(action)),
                    "a root child the hook kills or escalates stays away"
                );
            }
            record_restart(&mut locked_roster!(sup).restart_times, 1);
            assert!(
                !returns(0, Crashed, None),
                "a root whose restart budget is spent gives up"
            );

            for (slot, returns) in [(0, true), (2, false)] {
                let mut roster = locked_roster!(sup);
                roster.child_specs[slot].vacated = Some(Vacancy {
                    last: LastOccupant::Ended(crate::monitor::TerminalMonitorReason::new(
                        Crashed, 1,
                    )),
                    returns,
                });
                let answer = classify_null_child_slot(&roster, slot);
                assert_eq!(
                    (answer.tag, answer.reason),
                    if returns {
                        (1, ChildSlotReason::Restarting as u8)
                    } else {
                        (2, ChildSlotReason::BudgetExhausted as u8)
                    }
                );
            }
            hew_supervisor_stop(sup);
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
    ///
    /// This asserts the CLASSIFICATION only. The matching "a blocked
    /// `await_restart` is released" assertion belongs with the flush barrier:
    /// on the current barrier the grace window releases the waiter regardless,
    /// so asserting it here would pass whether or not the role was retired.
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

    /// A tripped circuit breaker declines the restart the same way. Without the
    /// spent mark the slot would read `Transient(CircuitOpen)` for the whole
    /// cooldown even though nothing will refill it.
    #[test]
    fn circuit_breaker_threshold_above_eight_opens_at_configured_count() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: this fixture owns its supervisor and records policy events
        // directly under the roster lock, without starting scheduler workers.
        unsafe {
            let (sup, _child, _self_actor) = make_supervisor_with_child();
            assert_eq!(hew_supervisor_set_circuit_breaker(sup, 0, 9, 60, 5), 0);
            let mut states = Vec::new();
            {
                let mut roster = locked_roster!(sup);
                for _ in 0..9 {
                    circuit_breaker_record_crash(&mut roster.child_specs[0], 1, 0);
                    states.push(roster.child_specs[0].circuit_breaker.state);
                }
            }
            hew_supervisor_stop(sup);
            assert_eq!(&states[..8], &[0; 8]);
            assert_eq!(states[8], 1, "ninth crash must open threshold-nine breaker");
        }
    }

    #[test]
    fn circuit_breaker_reconfiguration_resets_decision_history_only() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: this fixture exclusively owns its supervisor and child.
        unsafe {
            let (sup, _child, _self_actor) = make_supervisor_with_child();
            assert_eq!(hew_supervisor_set_circuit_breaker(sup, 0, 2, 60, 5), 0);
            {
                let mut roster = locked_roster!(sup);
                circuit_breaker_record_crash(&mut roster.child_specs[0], 1, 0);
                assert_eq!(roster.child_specs[0].circuit_breaker.crash_times.len(), 1);
            }
            assert_eq!(hew_supervisor_set_circuit_breaker(sup, 0, 3, 60, 5), 0);
            {
                let mut roster = locked_roster!(sup);
                let spec = &mut roster.child_specs[0];
                assert!(spec.circuit_breaker.crash_times.is_empty());
                circuit_breaker_record_crash(spec, 1, 0);
                assert_eq!((*spec.circuit_breaker.crash_stats).total_crashes, 2);
            }
            assert_eq!(hew_supervisor_set_circuit_breaker(sup, 0, 3, 60, 8), 0);
            assert_eq!(
                locked_roster!(sup).child_specs[0]
                    .circuit_breaker
                    .crash_times
                    .len(),
                1
            );
            assert_eq!(hew_supervisor_set_circuit_breaker(sup, 0, 3, 10, 8), 0);
            assert!(locked_roster!(sup).child_specs[0]
                .circuit_breaker
                .crash_times
                .is_empty());
            hew_supervisor_stop(sup);
        }
    }

    #[test]
    fn breaker_declined_child_slot_classifies_dead_budget_exhausted() {
        let _rt = crate::runtime_test_guard();
        let _scheduler = RealSchedulerGuard::new();
        // SAFETY: the test owns the supervisor tree.
        unsafe {
            let (sup, child, _self_actor) = make_supervisor_with_child();
            {
                let mut roster = locked_roster!(sup);
                let spec = &mut roster.child_specs[0];
                // Restartable by policy, so the breaker is the only authority
                // that can decline.
                spec.restart_policy = RESTART_PERMANENT;
                spec.circuit_breaker.max_crashes = 1;
                spec.circuit_breaker.window_secs = 60;
                spec.circuit_breaker.cooldown_secs = 600;
            }

            actor::hew_actor_trap(child, 1);

            // A breaker decline must settle the slot Dead.
            wait_until(|| hew_supervisor_child_get(sup, 0).tag == 2);
            let settled = hew_supervisor_child_get(sup, 0);
            assert_eq!(
                settled.reason,
                ChildSlotReason::BudgetExhausted as u8,
                "a declined restart is BudgetExhausted, not CircuitOpen"
            );

            hew_supervisor_stop(sup);
        }
    }

    /// When the circuit breaker is OPEN (state == 1), a null slot returns
    /// Transient(CircuitOpen).
    #[test]
    fn child_get_circuit_open_null_slot_returns_transient_circuit_open() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: test owns the supervisor tree; we manually set state fields.
        unsafe {
            let (sup, child, _self_actor) = make_supervisor_with_child();

            // Null the slot and open the circuit breaker.
            store_child_slot(&raw mut *sup, 0, ptr::null_mut());
            locked_roster!(sup).child_specs[0].circuit_breaker.state = 1; // HEW_CIRCUIT_BREAKER_OPEN

            let result = hew_supervisor_child_get(sup, 0);
            assert_eq!(result.tag, 1, "expected Transient (tag=1)");
            assert_eq!(result.reason, ChildSlotReason::CircuitOpen as u8);
            assert!(result.handle.is_null());

            // Restore before teardown.
            locked_roster!(sup).child_specs[0].circuit_breaker.state = 0; // HEW_CIRCUIT_BREAKER_CLOSED
            store_child_slot(&raw mut *sup, 0, child);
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

            // Null the slot and set the backoff deadline far in the future.
            store_child_slot(&raw mut *sup, 0, ptr::null_mut());
            // 1 hour from now in nanoseconds
            locked_roster!(sup).child_specs[0]
                .backoff
                .next_restart_time_ns = monotonic_time_ns().saturating_add(3_600_000_000_000);

            let result = hew_supervisor_child_get(sup, 0);
            assert_eq!(result.tag, 1, "expected Transient (tag=1)");
            assert_eq!(result.reason, ChildSlotReason::BackoffDelay as u8);
            assert!(result.handle.is_null());

            // Restore before teardown.
            locked_roster!(sup).child_specs[0]
                .backoff
                .next_restart_time_ns = 0;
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
            let child_sup = hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 1, 1);
            assert!(!child_sup.is_null());
            assert_eq!(hew_supervisor_add_child_supervisor(sup, child_sup), 0);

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

    // ── state_clone_fn tests (Lane A1) ─────────────────────────────────────
    //
    // These tests exercise the supervisor-restart deep-clone path. The shape
    // mirrors the production C1 scenario: an actor holds a heap-allocated
    // owned field (here a sized-block byte buffer) and the supervisor must
    // produce an independently-owned restart-state, not a byte-alias.

    /// A miniature heap-bearing state struct used to validate clone/drop
    /// callbacks. Owns `payload` (from the sized-block allocator); the `sentinel` exists so the
    /// wrapper is non-trivially sized.
    #[repr(C)]
    struct HeapState {
        payload: *mut u8,
        payload_len: usize,
        sentinel: u32,
    }

    static CLONE_CALL_COUNT: AtomicUsize = AtomicUsize::new(0);
    static DROP_CALL_COUNT: AtomicUsize = AtomicUsize::new(0);
    static CLONE_FORCE_NULL: AtomicBool = AtomicBool::new(false);
    /// Serializes the `state_clone_fn_*` tests because they share the global
    /// `CLONE_*` / `DROP_CALL_COUNT` atomics above (test binary runs tests
    /// in parallel threads by default).
    static CLONE_TEST_SERIAL: std::sync::Mutex<()> = std::sync::Mutex::new(());

    fn reset_clone_counters() {
        CLONE_CALL_COUNT.store(0, Ordering::SeqCst);
        DROP_CALL_COUNT.store(0, Ordering::SeqCst);
        CLONE_FORCE_NULL.store(false, Ordering::SeqCst);
    }

    /// Deep-clone callback: allocates a fresh `HeapState` wrapper + fresh
    /// payload buffer, copies payload bytes. Returns null if
    /// `CLONE_FORCE_NULL` is set (used by the failure-blocks-restart test).
    unsafe extern "C-unwind" fn heap_state_clone(src: *const c_void) -> *mut c_void {
        CLONE_CALL_COUNT.fetch_add(1, Ordering::SeqCst);
        if CLONE_FORCE_NULL.load(Ordering::SeqCst) {
            return ptr::null_mut();
        }
        // SAFETY: caller (runtime) guarantees src is a HeapState wrapper.
        let src = unsafe { &*src.cast::<HeapState>() };
        // SAFETY: allocated via the sized-block allocator to pair with buf_free in drop/teardown.
        let dst = crate::mem::buf_try_alloc(std::mem::size_of::<HeapState>()).cast::<HeapState>();
        if dst.is_null() {
            return ptr::null_mut();
        }
        let new_payload = if src.payload_len > 0 {
            // SAFETY: payload_len is in-bounds malloc size.
            let buf = crate::mem::buf_try_alloc(src.payload_len).cast::<u8>();
            if buf.is_null() {
                // SAFETY: dst was just allocated.
                unsafe { crate::mem::buf_free(dst.cast::<c_void>()) };
                return ptr::null_mut();
            }
            // SAFETY: src.payload is valid for src.payload_len bytes.
            unsafe { ptr::copy_nonoverlapping(src.payload, buf, src.payload_len) };
            buf
        } else {
            ptr::null_mut()
        };
        // SAFETY: dst was just allocated.
        unsafe {
            (*dst).payload = new_payload;
            (*dst).payload_len = src.payload_len;
            (*dst).sentinel = src.sentinel;
        }
        dst.cast::<c_void>()
    }

    /// Drop callback: frees the wrapper's payload buffer (NOT the wrapper).
    unsafe extern "C" fn heap_state_drop(state: *mut c_void) {
        DROP_CALL_COUNT.fetch_add(1, Ordering::SeqCst);
        if state.is_null() {
            return;
        }
        // SAFETY: state is a HeapState wrapper.
        let s = unsafe { &mut *state.cast::<HeapState>() };
        if !s.payload.is_null() {
            // SAFETY: payload came from the clone callback's sized-block allocation.
            unsafe { crate::mem::buf_free(s.payload.cast::<c_void>()) };
            s.payload = ptr::null_mut();
        }
    }

    /// Build a heap-bearing initial-state template (caller owns the
    /// returned pointer; pass to `add_child_spec` which will byte-copy it).
    // Box return is intentional for clear ownership of the malloc-backed payload.
    #[allow(clippy::unnecessary_box_returns, reason = "explicit ownership in test")]
    fn make_heap_template() -> Box<HeapState> {
        // Use Box to keep ownership clear in the test; the runtime byte-copies
        // it into a sized-block buffer inside add_child_spec.
        let payload_bytes: &[u8] = b"original";
        // SAFETY: allocate the payload buffer via the sized-block allocator to match clone-fn's allocator.
        let payload = crate::mem::buf_try_alloc(payload_bytes.len()).cast::<u8>();
        // SAFETY: payload buffer came from the sized-block allocator.
        unsafe { ptr::copy_nonoverlapping(payload_bytes.as_ptr(), payload, payload_bytes.len()) };
        Box::new(HeapState {
            payload,
            payload_len: payload_bytes.len(),
            sentinel: 0xDEAD_BEEF,
        })
    }

    #[allow(
        clippy::unnecessary_box_returns,
        reason = "the returned template keeps explicit source ownership in these tests"
    )]
    unsafe fn add_heap_child(
        sup: *mut HewSupervisor,
        restart_policy: c_int,
        register_clone: bool,
    ) -> Box<HeapState> {
        let template = make_heap_template();
        let spec = HewChildSpec {
            name: ptr::null(),
            init_state: std::ptr::from_ref(&*template).cast_mut().cast::<c_void>(),
            init_state_size: std::mem::size_of::<HeapState>(),
            dispatch: Some(noop_child_dispatch),
            sys_dispatch: None,
            restart_policy,
            mailbox_capacity: -1,
            overflow: OVERFLOW_DROP_NEW,
            coalesce_match_fn: None,
            coalesce_fallback: OVERFLOW_DROP_NEW,
            message_drop_fn: None,
            cycle_capable: 0,
            lifecycle_fn: None,
            init_fn: None,
            config: ptr::null_mut(),
            config_size: 0,
        };
        assert_eq!(
            // SAFETY: caller owns `sup`; `spec` and its template are live for the call.
            unsafe { hew_supervisor_add_child_spec(sup, &raw const spec) },
            0
        );
        // SAFETY: successful registration added exactly one child to live `sup`.
        let index = c_int::try_from(unsafe { locked_roster!(sup).child_count - 1 })
            .expect("test child index fits c_int");
        // SAFETY: the child was just added at `index`.
        unsafe {
            hew_supervisor_set_child_state_drop(sup, index, heap_state_drop);
            if register_clone {
                hew_supervisor_set_child_state_clone(sup, index, heap_state_clone);
            }
        }
        template
    }

    unsafe fn make_supervisor_with_heap_child(
        register_clone: bool,
    ) -> (*mut HewSupervisor, Box<HeapState>) {
        // SAFETY: test owns the supervisor tree.
        unsafe {
            let sup = hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 4, 1);
            assert!(!sup.is_null());
            let template = add_heap_child(sup, RESTART_PERMANENT, register_clone);
            (sup, template)
        }
    }

    unsafe fn dispatch_terminal_child_event(
        sup: *mut HewSupervisor,
        child_index: usize,
        kind: HewSysMsg,
        terminal_state: HewActorState,
    ) {
        // SAFETY: caller owns live `sup` and supplies a valid child index.
        let child = unsafe { locked_roster!(sup).children[child_index] };
        assert!(!child.is_null());
        // The production scheduler establishes the terminal state before it
        // sends this event to the supervisor system mailbox.
        // SAFETY: `sup`, `child`, and the stack event remain live for this
        // synchronous call; this is the same implementation reached by the
        // system mailbox.
        unsafe {
            (*child)
                .actor_state
                .store(terminal_state as i32, Ordering::Release);
            (*sup).running.store(1, Ordering::Release);
            let event = ChildEvent {
                child_index: u32::try_from(child_index).expect("test index fits u32"),
                child_id: (*child).id,
                exit_state: terminal_state as c_int,
                end_reason: crate::internal::types::ActorEndReason::from_terminal(
                    terminal_state as c_int,
                    false,
                ),
                crash_code: 0,
                fault_record: 0,
            };
            supervisor_sys_dispatch_impl(
                ptr::null_mut(),
                sup.cast::<c_void>(),
                kind as i32,
                (&raw const event).cast_mut().cast::<c_void>(),
                std::mem::size_of::<ChildEvent>(),
            );
        }
    }

    #[test]
    fn production_child_events_apply_exact_state_drop_authority() {
        let _rt = crate::runtime_test_guard();
        let _serial = CLONE_TEST_SERIAL
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);

        for (terminal_state, consumed) in [
            (HewActorState::Crashed, false),
            (HewActorState::Crashed, true),
            (HewActorState::Stopped, false),
        ] {
            reset_clone_counters();
            // SAFETY: each loop iteration exclusively owns its supervisor.
            unsafe {
                let sup = hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 4, 1);
                assert!(!sup.is_null());
                let _template = add_heap_child(sup, RESTART_TEMPORARY, true);
                let child = locked_roster!(sup).children[0];
                assert!(
                    !(*child).state_drop_borrowed.load(Ordering::Acquire),
                    "clone-backed state must carry final-drop authority"
                );

                if consumed {
                    // Model the dispatch crash escrow consuming the typed
                    // state before it publishes ChildCrashed.
                    heap_state_drop((*child).state);
                    actor::record_dispatch_state_drop_consumed(child);
                }

                let kind = if terminal_state == HewActorState::Crashed {
                    HewSysMsg::ChildCrashed
                } else {
                    HewSysMsg::ChildStopped
                };
                dispatch_terminal_child_event(sup, 0, kind, terminal_state);

                assert_eq!(
                    DROP_CALL_COUNT.load(Ordering::SeqCst),
                    1,
                    "{terminal_state:?}, consumed={consumed}: production event must invoke exactly one typed drop"
                );
                assert!(locked_roster!(sup).children[0].is_null());
                hew_supervisor_stop(sup);
            }
        }
    }

    #[test]
    fn one_for_all_fresh_sibling_keeps_its_final_drop_authority() {
        let _rt = crate::runtime_test_guard();
        let _serial = CLONE_TEST_SERIAL
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        reset_clone_counters();

        // SAFETY: the test owns the complete supervisor tree.
        unsafe {
            let sup = hew_supervisor_new(STRATEGY_ONE_FOR_ALL, 8, 60);
            assert!(!sup.is_null());
            let _template0 = add_heap_child(sup, RESTART_PERMANENT, true);
            let _template1 = add_heap_child(sup, RESTART_PERMANENT, true);
            let failed = locked_roster!(sup).children[0];
            let sibling = locked_roster!(sup).children[1];
            assert!(!(*failed).state_drop_borrowed.load(Ordering::Acquire));
            assert!(!(*sibling).state_drop_borrowed.load(Ordering::Acquire));

            // The failed actor's escrow consumes one authority. The normally
            // stopped sibling must independently consume its own authority in
            // deferred teardown; neither is a shallow-template alias.
            heap_state_drop((*failed).state);
            actor::record_dispatch_state_drop_consumed(failed);
            dispatch_terminal_child_event(sup, 0, HewSysMsg::ChildCrashed, HewActorState::Crashed);
            crate::lifetime::live_actors::drain_deferred_teardown_threads();

            assert_eq!(
                DROP_CALL_COUNT.load(Ordering::SeqCst),
                2,
                "one consumed crash plus one fresh stopped sibling must drop exactly twice"
            );
            assert!(!locked_roster!(sup).children[0].is_null());
            assert!(!locked_roster!(sup).children[1].is_null());
            hew_supervisor_stop(sup);
        }
    }

    #[test]
    fn rest_for_one_fresh_sibling_drops_once_and_fault_escrow_is_suppressed() {
        let _rt = crate::runtime_test_guard();
        let _serial = CLONE_TEST_SERIAL
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        reset_clone_counters();

        // SAFETY: the test owns the complete supervisor tree.
        unsafe {
            let sup = hew_supervisor_new(STRATEGY_REST_FOR_ONE, 8, 60);
            assert!(!sup.is_null());
            let _template0 = add_heap_child(sup, RESTART_PERMANENT, true);
            let _template1 = add_heap_child(sup, RESTART_PERMANENT, true);
            let failed = locked_roster!(sup).children[0];
            let fresh_sibling_id = (*locked_roster!(sup).children[1]).id;

            // Crash escrow consumes the failed incarnation exactly once. The
            // later sibling stops normally and retains its independent final
            // drop authority through deferred REST_FOR_ONE teardown.
            heap_state_drop((*failed).state);
            actor::record_dispatch_state_drop_consumed(failed);
            dispatch_terminal_child_event(sup, 0, HewSysMsg::ChildCrashed, HewActorState::Crashed);
            crate::lifetime::live_actors::drain_deferred_teardown_threads();

            assert_eq!(
                DROP_CALL_COUNT.load(Ordering::SeqCst),
                2,
                "REST_FOR_ONE must suppress the consumed fault escrow and drop the fresh sibling once"
            );
            assert!(!locked_roster!(sup).children[0].is_null());
            assert!(!locked_roster!(sup).children[1].is_null());
            assert_ne!((*locked_roster!(sup).children[1]).id, fresh_sibling_id);
            hew_supervisor_stop(sup);
        }
    }

    #[test]
    fn state_clone_fn_basic_round_trip() {
        let _rt = crate::runtime_test_guard();
        // Registers a clone fn that deep-clones HeapState, drives a restart
        // via restart_child_from_spec, verifies clone_fn was invoked and the
        // new actor's state is a distinct allocation.
        let _serial = CLONE_TEST_SERIAL
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        reset_clone_counters();
        // SAFETY: test owns the supervisor tree.
        unsafe {
            let (sup, _template) = make_supervisor_with_heap_child(true);

            // Registration of clone_fn re-clones spec.init_state in place to
            // break the initial byte-alias. Expect: 1 clone call so far.
            assert_eq!(
                CLONE_CALL_COUNT.load(Ordering::SeqCst),
                1,
                "set_child_state_clone must re-clone the spec template once to break initial byte-alias"
            );

            let initial_child = locked_roster!(sup).children[0];
            assert!(!initial_child.is_null());
            let initial_state_ptr = (*initial_child).state;
            let spec_template_after_reg = locked_roster!(sup).child_specs[0]
                .state_template
                .allocation
                .state;
            assert_ne!(
                initial_state_ptr, spec_template_after_reg,
                "spec.init_state must be re-cloned to a distinct allocation; actor.state still byte-copied from original"
            );

            // Drive a restart. The supervisor sees state_clone_fn=Some and
            // routes through hew_actor_spawn_opts_adopt.
            let restarted = restart_child_from_spec(sup, 0);
            assert!(!restarted.is_null(), "restart must succeed");
            assert_eq!(
                CLONE_CALL_COUNT.load(Ordering::SeqCst),
                2,
                "clone_fn must be invoked once per restart (1 reg + 1 restart = 2 total)"
            );
            assert_ne!(
                (*restarted).state,
                spec_template_after_reg,
                "restarted actor.state must be a fresh clone, not aliasing the spec template"
            );
            assert!(
                (*restarted).init_state.is_null(),
                "adopt-spawn path must leave actor.init_state null (spec holds the template)"
            );
            assert!(
                (*restarted).state_drop_fn.is_some(),
                "the second actor incarnation must retain the state-drop descriptor"
            );
            assert!(
                !(*restarted).state_drop_consumed.load(Ordering::Acquire),
                "a fresh restarted incarnation begins with unconsumed final-drop authority"
            );

            // Sentinel survived the round-trip.
            let restarted_payload = &*(*restarted).state.cast::<HeapState>();
            assert_eq!(restarted_payload.sentinel, 0xDEAD_BEEF);
            assert_eq!(restarted_payload.payload_len, b"original".len());

            hew_supervisor_stop(sup);
        }
    }

    #[test]
    fn restart_snapshot_cannot_publish_across_clone_generation_replacement() {
        let _rt = crate::runtime_test_guard();
        let _serial = CLONE_TEST_SERIAL
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        reset_clone_counters();

        // SAFETY: the test owns the supervisor and joins the only racing
        // restart before reclaiming either incarnation.
        unsafe {
            let (sup, _template) = make_supervisor_with_heap_child(false);
            let initial = locked_roster!(sup).children[0];
            assert!((*initial).state_drop_borrowed.load(Ordering::Acquire));

            let entered = Arc::new(std::sync::Barrier::new(2));
            let release = Arc::new(std::sync::Barrier::new(2));
            let entered_hook = Arc::clone(&entered);
            let release_hook = Arc::clone(&release);
            let hook = install_restart_spec_snapshot_hook_for_test(Arc::new(move || {
                entered_hook.wait();
                release_hook.wait();
            }));

            let sup_addr = sup as usize;
            let stale_restart = std::thread::spawn(move || {
                // SAFETY: the parent thread keeps `sup` live through join.
                restart_child_from_spec(sup_addr as *mut HewSupervisor, 0) as usize
            });
            entered.wait();

            hew_supervisor_set_child_state_clone(sup, 0, heap_state_clone);
            assert_eq!(CLONE_CALL_COUNT.load(Ordering::SeqCst), 1);
            let stored = (*initial)
                .state_clone_fn
                .expect("setter must install clone authority before ownership");
            assert!(std::ptr::fn_addr_eq(
                stored,
                heap_state_clone as actor::HewStateCloneFn
            ));
            assert!(
                !(*initial).state_drop_borrowed.load(Ordering::Acquire),
                "successful generation replacement transfers the then-current actor to owned"
            );

            release.wait();
            assert_eq!(stale_restart.join().expect("stale restart"), 0);
            assert_eq!(
                locked_roster!(sup).children[0],
                initial,
                "old-generation restart must not replace the back-filled incarnation"
            );
            drop(hook);

            let replacement = restart_child_from_spec(sup, 0);
            assert!(!replacement.is_null());
            assert!(!(*replacement).state_drop_borrowed.load(Ordering::Acquire));
            assert!((*replacement).state_clone_fn.is_some());

            actor::hew_actor_stop(initial);
            assert_eq!(actor::hew_actor_free(initial), 0);
            hew_supervisor_stop(sup);
        }
    }

    #[test]
    fn owner_stop_freezes_role_snapshot_before_a_pending_restart_publishes() {
        let _rt = crate::runtime_test_guard();
        let _serial = CLONE_TEST_SERIAL
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        reset_clone_counters();

        // SAFETY: the retained supervisor pin excludes reclamation until the
        // racing restart has returned and the roster assertion has finished.
        unsafe {
            let (sup, _source) = make_supervisor_with_heap_child(true);
            let initial = locked_roster!(sup).children[0];
            let token = (*sup).local_pid_id;
            let pin = crate::lifetime::local_handles::pin_current_supervisor(token)
                .expect("parent pin before stop");
            let (ready, waker) = crate::wake::blocking::Readiness::new();
            let observer = crate::actor_native::hew_actor_wait_new(token, waker.descriptor());

            let entered = Arc::new(std::sync::Barrier::new(2));
            let release = Arc::new(std::sync::Barrier::new(2));
            let entered_hook = Arc::clone(&entered);
            let release_hook = Arc::clone(&release);
            let hook = install_restart_spec_snapshot_hook_for_test(Arc::new(move || {
                entered_hook.wait();
                release_hook.wait();
            }));
            let address = sup as usize;
            let pending = std::thread::spawn(move || {
                // SAFETY: the retained pin above keeps the parent live.
                restart_child_from_spec(address as *mut HewSupervisor, 0) as usize
            });
            entered.wait();

            crate::supervisor::hew_supervisor_stop_native(token);
            assert!(crate::lifetime::local_handles::pin_current_supervisor(token).is_none());
            release.wait();
            assert_eq!(pending.join().expect("pending restart"), 0);
            assert_eq!(locked_roster!(sup).children[0], initial);
            drop(hook);
            drop(pin);

            ready.wait();
            assert_eq!(crate::actor_native::hew_actor_wait_poll(observer), 1);
            crate::actor_native::hew_actor_wait_free(observer);
        }
    }

    #[test]
    fn remove_child_drops_clone_backed_actor_and_template_exactly_once_each() {
        let _rt = crate::runtime_test_guard();
        let _serial = CLONE_TEST_SERIAL
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        reset_clone_counters();

        // SAFETY: this test exclusively owns the supervisor and its sole slot.
        unsafe {
            let (sup, _source_template) = make_supervisor_with_heap_child(true);
            assert_eq!(DROP_CALL_COUNT.load(Ordering::SeqCst), 0);
            assert_eq!(hew_supervisor_remove_child(sup, 0), 0);
            assert_eq!(
                DROP_CALL_COUNT.load(Ordering::SeqCst),
                2,
                "remove must route actor state and independently-owned spec template through one typed drop each"
            );
            assert_eq!(hew_supervisor_remove_child(sup, 0), -1);
            hew_supervisor_stop(sup);
            assert_eq!(DROP_CALL_COUNT.load(Ordering::SeqCst), 2);
        }
    }

    #[test]
    fn state_clone_fn_failure_blocks_restart() {
        let _rt = crate::runtime_test_guard();
        // clone_fn returns null. Verify: restart returns null, child slot
        // is null, circuit-breaker success counter is NOT advanced.
        let _serial = CLONE_TEST_SERIAL
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        reset_clone_counters();
        // SAFETY: test owns the supervisor tree.
        unsafe {
            let (sup, _template) = make_supervisor_with_heap_child(true);
            // Put the breaker in HALF_OPEN: if the null-clone path
            // incorrectly called `circuit_breaker_record_success`, it would
            // transition the state back to CLOSED. Observing HALF_OPEN
            // unchanged is the strongest available signal that the success
            // path was NOT taken.
            locked_roster!(sup).child_specs[0].circuit_breaker.state = 2; // HEW_CIRCUIT_BREAKER_HALF_OPEN
            let baseline_clone_calls = CLONE_CALL_COUNT.load(Ordering::SeqCst);

            CLONE_FORCE_NULL.store(true, Ordering::SeqCst);
            let restarted = restart_child_from_spec(sup, 0);
            assert!(
                restarted.is_null(),
                "null-clone-return must propagate as a failed restart"
            );
            assert_eq!(
                CLONE_CALL_COUNT.load(Ordering::SeqCst),
                baseline_clone_calls + 1,
                "clone_fn must be called exactly once before the null-return short-circuit"
            );
            assert_eq!(
                locked_roster!(sup).child_specs[0].circuit_breaker.state,
                2,
                "circuit-breaker must remain HALF_OPEN; null-clone must NOT call record_success"
            );
            assert!(
                locked_roster!(sup).children[0].is_null(),
                "child slot must be null after a blocked restart"
            );

            // Clear the flag so cleanup doesn't infinite-loop in any
            // subsequent restart attempt during stop.
            CLONE_FORCE_NULL.store(false, Ordering::SeqCst);
            hew_supervisor_stop(sup);
        }
    }

    #[test]
    fn borrowed_template_restart_keeps_external_payload_alive() {
        let runtime = crate::runtime_test_guard();
        let _serial = CLONE_TEST_SERIAL
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        reset_clone_counters();
        // SAFETY: source retains its payload through stop AND runtime cleanup;
        // no dispatch mutates or consumes the borrowed fields.
        let source = unsafe {
            let (sup, source) = make_supervisor_with_heap_child(false);
            assert_eq!(hew_supervisor_set_child_state_borrowed(sup, 0), 0);
            let initial = locked_roster!(sup).children[0];
            let initial_id = (*initial).id;
            (*(*initial).state.cast::<HeapState>()).sentinel = 0;

            // Registration must not turn the external owner into an actor owner.
            hew_supervisor_set_child_state_clone(sup, 0, heap_state_clone);
            assert_eq!(CLONE_CALL_COUNT.load(Ordering::SeqCst), 0);
            assert!((*initial).state_drop_borrowed.load(Ordering::Acquire));
            assert!(locked_roster!(sup).child_specs[0]
                .state_template
                .clone_fn
                .is_none());

            let replacement = restart_child_from_spec(sup, 0);
            assert!(!replacement.is_null());
            assert_ne!((*replacement).id, initial_id);
            assert!((*replacement).state_drop_borrowed.load(Ordering::Acquire));
            assert!((*replacement).state_drop_fn.is_some());
            let state = &*(*replacement).state.cast::<HeapState>();
            assert_eq!(
                state.sentinel, 0xDEAD_BEEF,
                "restart restores template scalar state"
            );
            assert_eq!(
                state.payload, source.payload,
                "payload remains an external borrow"
            );
            assert_eq!(
                std::slice::from_raw_parts(state.payload, state.payload_len),
                b"original"
            );

            // Direct restart replaced the slot; this test must retire its old
            // incarnation explicitly before stopping the current child/spec.
            actor::hew_actor_stop(initial);
            assert_eq!(actor::hew_actor_free(initial), 0);
            hew_supervisor_stop(sup);
            source
        };
        drop(runtime);
        assert_eq!(DROP_CALL_COUNT.load(Ordering::SeqCst), 0);
        // SAFETY: external ownership lasted through all alias reclamation.
        unsafe {
            assert_eq!(
                std::slice::from_raw_parts(source.payload, source.payload_len),
                b"original"
            );
            crate::mem::buf_free(source.payload.cast());
        }
    }

    #[test]
    fn owned_clone_template_cannot_be_reclassified_as_borrowed() {
        let runtime = crate::runtime_test_guard();
        let _serial = CLONE_TEST_SERIAL
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        reset_clone_counters();
        // SAFETY: this test owns the clone-backed supervisor until stop.
        unsafe {
            let (sup, _source_wrapper) = make_supervisor_with_heap_child(true);
            assert_eq!(hew_supervisor_set_child_state_borrowed(sup, 0), -1);
            let child = locked_roster!(sup).children[0];
            assert!(!(*child).state_drop_borrowed.load(Ordering::Acquire));
            assert!(
                !locked_roster!(sup).child_specs[0]
                    .state_template
                    .borrows_typed_fields
            );
            hew_supervisor_stop(sup);
        }
        drop(runtime);
        assert_eq!(
            DROP_CALL_COUNT.load(Ordering::SeqCst),
            2,
            "initial actor and owned template each release their payload"
        );
    }

    #[test]
    fn borrowed_contract_wins_over_reentrant_clone_registration() {
        thread_local! {
            static TARGET: std::cell::Cell<*mut HewSupervisor> = const { std::cell::Cell::new(ptr::null_mut()) };
        }
        unsafe extern "C-unwind" fn clone_then_borrow(state: *const c_void) -> *mut c_void {
            // SAFETY: the caller leases a live HeapState template for this callback.
            let clone = unsafe { heap_state_clone(state) };
            TARGET.with(|target| {
                // SAFETY: the test keeps the target supervisor alive for the callback.
                let status = unsafe { hew_supervisor_set_child_state_borrowed(target.get(), 0) };
                assert_eq!(status, 0);
            });
            clone
        }
        let runtime = crate::runtime_test_guard();
        let _serial = CLONE_TEST_SERIAL
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        reset_clone_counters();
        // SAFETY: this thread owns the supervisor and keeps the external
        // payload alive through re-entry, stop, and complete reclamation.
        let source = unsafe {
            let (sup, source) = make_supervisor_with_heap_child(false);
            TARGET.with(|target| target.set(sup));
            hew_supervisor_set_child_state_clone(sup, 0, clone_then_borrow);
            TARGET.with(|target| target.set(ptr::null_mut()));
            assert_eq!(CLONE_CALL_COUNT.load(Ordering::SeqCst), 1);
            assert_eq!(
                DROP_CALL_COUNT.load(Ordering::SeqCst),
                1,
                "only the unpublished clone is dropped"
            );
            let roster = locked_roster!(sup);
            assert!(roster.child_specs[0].state_template.borrows_typed_fields);
            assert!(roster.child_specs[0].state_template.clone_fn.is_none());
            assert!((*roster.children[0])
                .state_drop_borrowed
                .load(Ordering::Acquire));
            drop(roster);
            hew_supervisor_stop(sup);
            source
        };
        drop(runtime);
        assert_eq!(DROP_CALL_COUNT.load(Ordering::SeqCst), 1);
        // SAFETY: the source is the sole remaining owner after all aliases retire.
        unsafe {
            assert_eq!(
                std::slice::from_raw_parts(source.payload, source.payload_len),
                b"original"
            );
            crate::mem::buf_free(source.payload.cast());
        }
    }

    #[test]
    fn borrowed_contract_invalidates_an_inflight_restart_snapshot() {
        let runtime = crate::runtime_test_guard();
        let _serial = CLONE_TEST_SERIAL
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        reset_clone_counters();
        // SAFETY: source outlives every incarnation; the only racing restart
        // is joined before any actor, spec, or external payload is reclaimed.
        let source = unsafe {
            let (sup, source) = make_supervisor_with_heap_child(false);
            let initial = locked_roster!(sup).children[0];
            let entered = Arc::new(std::sync::Barrier::new(2));
            let release = Arc::new(std::sync::Barrier::new(2));
            let entered_hook = Arc::clone(&entered);
            let release_hook = Arc::clone(&release);
            let hook = install_restart_spec_snapshot_hook_for_test(Arc::new(move || {
                entered_hook.wait();
                release_hook.wait();
            }));
            let address = sup as usize;
            let pending = std::thread::spawn(move || {
                restart_child_from_spec(address as *mut HewSupervisor, 0) as usize
            });
            entered.wait();
            assert_eq!(hew_supervisor_set_child_state_borrowed(sup, 0), 0);
            release.wait();
            assert_eq!(pending.join().unwrap(), 0);
            drop(hook);
            assert_eq!(locked_roster!(sup).children[0], initial);
            let replacement = restart_child_from_spec(sup, 0);
            assert!(!replacement.is_null());
            assert!((*replacement).state_drop_borrowed.load(Ordering::Acquire));
            actor::hew_actor_stop(initial);
            assert_eq!(actor::hew_actor_free(initial), 0);
            hew_supervisor_stop(sup);
            source
        };
        drop(runtime);
        assert_eq!(DROP_CALL_COUNT.load(Ordering::SeqCst), 0);
        // SAFETY: all aliases are reclaimed and the source still owns its payload.
        unsafe { crate::mem::buf_free(source.payload.cast()) };
    }

    #[test]
    fn state_drop_fn_without_state_clone_fn_refuses_restart() {
        let _rt = crate::runtime_test_guard();
        // A `state_drop_fn` registered without a `state_clone_fn` means the
        // actor's state owns heap fields but has no sound way to clone the
        // spec template for a restart. Byte-copying it would alias those
        // owned heap pointers between the template and the restarted actor
        // (double-free at teardown). The restart must refuse rather than
        // silently fall back to that unsound byte-copy (#1893).
        let _serial = CLONE_TEST_SERIAL
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        reset_clone_counters();
        // SAFETY: test owns the supervisor tree.
        unsafe {
            let (sup, _template) = make_supervisor_with_heap_child(false);
            assert_eq!(
                CLONE_CALL_COUNT.load(Ordering::SeqCst),
                0,
                "no clone fn registered => no clone calls"
            );

            let restarted = restart_child_from_spec(sup, 0);
            assert!(
                restarted.is_null(),
                "a state_drop_fn registered without state_clone_fn must refuse the restart"
            );
            assert_eq!(
                CLONE_CALL_COUNT.load(Ordering::SeqCst),
                0,
                "a refused restart must NOT invoke clone_fn either"
            );
            assert!(
                locked_roster!(sup).children[0].is_null(),
                "a refused restart must leave the child slot null"
            );

            hew_supervisor_stop(sup);
        }
    }

    /// Negative control for `state_drop_fn_without_state_clone_fn_refuses_restart`:
    /// a genuinely `BitCopy` actor (neither `state_drop_fn` nor `state_clone_fn`
    /// registered — no owned heap fields at all) must still restart via the
    /// legacy byte-copy path. The refusal above is specific to the dangerous
    /// drop-without-clone combination, not to "no clone fn" in general.
    #[test]
    fn no_state_ops_registered_still_uses_legacy_bytecopy_restart() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: test owns the supervisor tree.
        unsafe {
            let (sup, _child, _self_actor) = make_supervisor_with_child();
            let restarted = restart_child_from_spec(sup, 0);
            assert!(
                !restarted.is_null(),
                "a BitCopy actor with neither state_drop_fn nor state_clone_fn \
                 registered must still restart via the legacy byte-copy path"
            );
            hew_supervisor_stop(sup);
        }
    }

    #[test]
    fn state_clone_fn_alias_freedom_under_mutation() {
        let _rt = crate::runtime_test_guard();
        // C1 regression: with clone_fn registered, mutating actor.state's
        // owned heap fields must NOT dangle spec.init_state's pointers.
        // Verifies that registration breaks the initial byte-alias and that
        // a subsequent restart deep-clones from the clean spec template.
        let _serial = CLONE_TEST_SERIAL
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        reset_clone_counters();
        // SAFETY: test owns the supervisor tree.
        unsafe {
            let (sup, _template) = make_supervisor_with_heap_child(true);
            let child = locked_roster!(sup).children[0];
            assert!(!child.is_null());

            // Simulate the actor reallocating its `payload` (Vec growth):
            // free the old payload, malloc a fresh, larger one, splice into
            // actor.state. After this, if spec.init_state still aliased the
            // old payload pointer, a clone read would UAF.
            let actor_state = &mut *(*child).state.cast::<HeapState>();
            crate::mem::buf_free(actor_state.payload.cast::<c_void>());
            let new_payload = crate::mem::buf_try_alloc(64).cast::<u8>();
            assert!(!new_payload.is_null());
            libc::memset(new_payload.cast::<c_void>(), 0xAB, 64);
            actor_state.payload = new_payload;
            actor_state.payload_len = 64;

            // Critically, the spec template was re-cloned at registration
            // time; its `payload` points to an independent allocation that
            // is unaffected by the mutation above.
            let spec_template = &*locked_roster!(sup).child_specs[0]
                .state_template
                .allocation
                .state
                .cast::<HeapState>();
            assert_ne!(
                spec_template.payload, actor_state.payload,
                "post-registration: spec.init_state.payload must be independent from actor.state.payload"
            );
            assert_eq!(
                spec_template.payload_len,
                b"original".len(),
                "spec template payload length must reflect the clean clone, not the mutated actor"
            );

            // Restart: clone_fn reads spec.init_state (clean), not
            // actor.state (mutated). Must not UAF.
            let baseline_clones = CLONE_CALL_COUNT.load(Ordering::SeqCst);
            let restarted = restart_child_from_spec(sup, 0);
            assert!(!restarted.is_null());
            assert_eq!(CLONE_CALL_COUNT.load(Ordering::SeqCst), baseline_clones + 1);

            let restarted_state = &*(*restarted).state.cast::<HeapState>();
            assert_eq!(
                restarted_state.payload_len,
                b"original".len(),
                "restart must reproduce the clean template, not the mutated actor's state"
            );
            assert_ne!(
                restarted_state.payload, spec_template.payload,
                "restart payload must be an independent clone, not aliasing the spec template"
            );

            hew_supervisor_stop(sup);
        }
    }

    const FORCED_BYTECOPY_FREED_SPEC_ENV: &str = "HEW_SUPERVISOR_FORCED_BYTECOPY_FREED_SPEC_PROBE";

    #[cfg(target_os = "macos")]
    const GUARD_MALLOC_DYLIB: &str = "/usr/lib/libgmalloc.dylib";

    unsafe fn free_spec_template_payload(sup: *mut HewSupervisor) -> *mut u8 {
        let spec_template = locked_roster!(sup).child_specs[0]
            .state_template
            .allocation
            .state
            .cast::<HeapState>();
        assert!(!spec_template.is_null());
        // SAFETY: `spec_template` is valid for this test fixture and owns `payload`.
        unsafe {
            let payload = (*spec_template).payload;
            assert!(!payload.is_null());
            crate::mem::buf_free(payload.cast::<c_void>());
            payload
        }
    }

    unsafe fn run_forced_bytecopy_freed_spec_payload_probe() -> ! {
        // Install a runtime so spawn/track resolve. Before #1893 this
        // subprocess faulted intentionally (GuardMalloc SIGSEGV) by forcing
        // the legacy byte-copy path to alias a freed spec payload. That
        // path is no longer reachable: a `state_drop_fn` registered without
        // a `state_clone_fn` now refuses the restart outright, so this
        // probe proves the refusal instead of the fault.
        let _rt = crate::runtime_test_guard();
        // SAFETY: test subprocess owns `sup` until exit.
        unsafe {
            let (sup, _template) = make_supervisor_with_heap_child(false);
            let _dangling_payload = free_spec_template_payload(sup);

            let restarted = restart_child_from_spec(sup, 0);
            assert!(
                restarted.is_null(),
                "a state_drop_fn registered without state_clone_fn must refuse the restart, \
                 not byte-copy a freed spec payload"
            );
        }

        std::process::exit(0);
    }

    #[cfg(target_os = "macos")]
    fn assert_forced_bytecopy_freed_spec_faults_under_guard_malloc(test_name: &str) {
        if !std::path::Path::new(GUARD_MALLOC_DYLIB).exists() {
            eprintln!("skipping GuardMalloc alias-fault probe: {GUARD_MALLOC_DYLIB} not found");
            return;
        }

        let status = std::process::Command::new(std::env::current_exe().expect("current_exe"))
            .args(["--exact", test_name, "--nocapture"])
            .env("RUST_TEST_THREADS", "1")
            .env(FORCED_BYTECOPY_FREED_SPEC_ENV, "1")
            .env("DYLD_INSERT_LIBRARIES", GUARD_MALLOC_DYLIB)
            .env("MallocGuardEdges", "1")
            .stdout(std::process::Stdio::null())
            .stderr(std::process::Stdio::null())
            .status()
            .expect("spawn GuardMalloc alias-fault helper");
        assert!(
            status.success(),
            "the refused restart must exit cleanly under GuardMalloc, never fault; status={status:?}"
        );
    }

    #[cfg(not(target_os = "macos"))]
    fn assert_forced_bytecopy_freed_spec_faults_under_guard_malloc(_test_name: &str) {}

    #[test]
    fn null_clone_restart_blocks_freed_spec_payload_alias_probe() {
        if std::env::var_os(FORCED_BYTECOPY_FREED_SPEC_ENV).is_some() {
            // SAFETY: helper runs in a subprocess and intentionally faults
            // under GuardMalloc after constructing the legacy byte-copy alias.
            unsafe { run_forced_bytecopy_freed_spec_payload_probe() };
        }

        let _rt = crate::runtime_test_guard();
        let _serial = CLONE_TEST_SERIAL
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        reset_clone_counters();
        // SAFETY: test owns the supervisor tree and mutates only its test state.
        unsafe {
            let (sup, _template) = make_supervisor_with_heap_child(true);
            let child = locked_roster!(sup).children[0];
            assert!(!child.is_null());

            // Poison the source every restart path actually reads:
            // spec.init_state, not the current child actor's state.
            let dangling_payload = free_spec_template_payload(sup);
            let baseline_clones = CLONE_CALL_COUNT.load(Ordering::SeqCst);

            CLONE_FORCE_NULL.store(true, Ordering::SeqCst);
            let restarted = restart_child_from_spec(sup, 0);
            assert!(
                restarted.is_null(),
                "null-clone policy must block the restart instead of byte-copying a freed spec payload"
            );
            assert_eq!(
                CLONE_CALL_COUNT.load(Ordering::SeqCst),
                baseline_clones + 1,
                "restart must call clone_fn once before the null-return short-circuit"
            );
            assert!(
                locked_roster!(sup).children[0].is_null(),
                "blocked restart must leave the child slot null"
            );
            assert_eq!(
                (&*locked_roster!(sup).child_specs[0]
                    .state_template
                    .allocation
                    .state
                    .cast::<HeapState>())
                    .payload,
                dangling_payload,
                "test setup must leave the freed spec payload in place as the byte-copy falsifier"
            );

            CLONE_FORCE_NULL.store(false, Ordering::SeqCst);
            // Null the already-freed spec payload so that InternalChildSpec::drop
            // (which now calls state_drop_fn before buf_free) does not double-free
            // the dangling pointer.  The falsifier assertion above already verified
            // it was in place; the test's correctness doesn't depend on it surviving
            // past that point.
            (&mut *locked_roster!(sup).child_specs[0]
                .state_template
                .allocation
                .state
                .cast::<HeapState>())
                .payload = ptr::null_mut();
            assert_eq!(actor::hew_actor_free(child), 0);
            hew_supervisor_stop(sup);
        }

        assert_forced_bytecopy_freed_spec_faults_under_guard_malloc(
            "supervisor::tests::null_clone_restart_blocks_freed_spec_payload_alias_probe",
        );
    }

    #[test]
    fn hew_supervisor_set_child_state_clone_back_fills() {
        let _rt = crate::runtime_test_guard();
        // Setting the clone fn after add_child_spec must back-fill it onto
        // the already-spawned actor so future direct-spawn restart consumers
        // see the same callback. Mirror of the state_drop_fn back-fill test.
        let _serial = CLONE_TEST_SERIAL
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        reset_clone_counters();
        // SAFETY: test owns the supervisor tree.
        unsafe {
            let sup = hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 1, 1);
            assert!(!sup.is_null());
            let template = make_heap_template();
            let spec = HewChildSpec {
                name: ptr::null(),
                init_state: std::ptr::from_ref(&*template).cast_mut().cast::<c_void>(),
                init_state_size: std::mem::size_of::<HeapState>(),
                dispatch: Some(noop_child_dispatch),
                sys_dispatch: None,
                restart_policy: RESTART_TEMPORARY,
                mailbox_capacity: -1,
                overflow: OVERFLOW_DROP_NEW,
                coalesce_match_fn: None,
                coalesce_fallback: OVERFLOW_DROP_NEW,
                message_drop_fn: None,
                cycle_capable: 0,
                lifecycle_fn: None,
                init_fn: None,
                config: ptr::null_mut(),
                config_size: 0,
            };
            assert_eq!(hew_supervisor_add_child_spec(sup, &raw const spec), 0);
            let child = locked_roster!(sup).children[0];
            assert!(!child.is_null());
            assert!(
                (*child).state_clone_fn.is_none(),
                "before set_child_state_clone, actor.state_clone_fn must be None"
            );

            hew_supervisor_set_child_state_drop(sup, 0, heap_state_drop);
            hew_supervisor_set_child_state_clone(sup, 0, heap_state_clone);

            let stored = (*child)
                .state_clone_fn
                .expect("back-fill must populate actor.state_clone_fn");
            assert_eq!(
                stored as *const () as usize, heap_state_clone as *const () as usize,
                "back-filled fn pointer must match the registered fn"
            );
            // The spec template was re-cloned during registration.
            assert_eq!(CLONE_CALL_COUNT.load(Ordering::SeqCst), 1);

            // The source wrapper was byte-copied into the initial actor.
            // Registering the drop callback lets actor cleanup release its
            // shared payload; the cloned spec releases its distinct payload.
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
        let sup = unsafe { hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 1, 1) };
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
        // SAFETY: the exact teardown owner retains the live allocation.
        unsafe { stop_supervisor_owned(sup, &teardown) };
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
    fn nested_supervisor_teardown_retains_unvisited_siblings_on_timeout() {
        let _rt = crate::runtime_test_guard();
        // SAFETY: test owns parent and both attached nested supervisors until handback cleanup.
        unsafe {
            let parent = hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 1, 1);
            let child_a = hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 1, 1);
            let child_b = hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 1, 1);
            assert!(!parent.is_null() && !child_a.is_null() && !child_b.is_null());
            assert_eq!(hew_supervisor_add_child_supervisor(parent, child_a), 0);
            assert_eq!(hew_supervisor_add_child_supervisor(parent, child_b), 0);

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
            assert!(
                !stop_supervisor_owned(parent, &teardown),
                "unfinished retiring child during shutdown must time out after first child"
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

/// A supervisor's display label: its actor type and id.
fn supervisor_label(sup: *mut HewSupervisor) -> String {
    // SAFETY: callers keep the supervisor live for this read.
    let self_actor = unsafe { (*sup).self_actor };
    if self_actor.is_null() {
        return "supervisor".to_owned();
    }
    // SAFETY: the self actor belongs to the live supervisor.
    let (id, dispatch) = unsafe {
        (
            (*self_actor).id,
            (*self_actor)
                .dispatch
                .map_or(0, |dispatch| dispatch as usize),
        )
    };
    // Supervisors register no type name of their own.
    let name =
        crate::profiler::actor_registry::lookup_registered_dispatch_type_by_ptr_owned(dispatch)
            .unwrap_or_else(|| "supervisor".to_owned());
    format!("{name}#{}", crate::pid::hew_pid_serial(id))
}

/// A supervisor's identity, which no later supervisor takes, unlike its
/// address.
#[cfg(not(target_arch = "wasm32"))]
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
        current = unsafe { (*current).parent };
    }
    path
}

/// Report that `sup` exhausted its restart intensity on `child`: one line,
/// the give-up counter, and the unrecovered crash when nothing above it can
/// restart the subtree.
pub(crate) fn report_giveup(sup: *mut HewSupervisor, child: GiveupChild, restarts: c_int) {
    // SAFETY: callers keep the supervisor live; these policy fields are
    // immutable after construction.
    let (strategy, window, root) =
        unsafe { ((*sup).strategy, (*sup).window_secs, (*sup).parent.is_null()) };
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
    crate::output::write(
        crate::output::Stream::Err,
        format!(
            "hew: supervisor {} [{}] giving up on child {child}: restart intensity {restarts} in {window}s exceeded; {outcome}\n",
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
