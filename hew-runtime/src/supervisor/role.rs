//! Role-keyed send/ask, circuit breaker and restart-await entry points.
#[allow(
    clippy::wildcard_imports,
    reason = "submodule split from a single large file; re-exports its parent scope"
)]
use super::*;
use crate::lifetime::live_actors::ActorIncarnation;

#[cfg(all(test, not(target_arch = "wasm32")))]
fn fire_role_ask_submit_gap_hook() {
    let hook = ROLE_ASK_SUBMIT_GAP_HOOK.lock_or_recover().clone();
    if let Some(hook) = hook {
        hook();
    }
}

/// Test-only hook fired by the role-ask entry points AFTER `roster` is
/// released and BEFORE the ID-pinned submission. Two regressions install it:
/// the lock-order test probes `roster` from a helper thread and asserts
/// it is FREE (the enqueue — including a Block-policy capacity wait — never
/// runs under the slot lock), and the retirement-interleaving test frees the
/// resolved incarnation here and asserts the submission fails closed instead
/// of touching reclaimed storage.
#[cfg(all(test, not(target_arch = "wasm32")))]
pub(crate) static ROLE_ASK_PINNED_SUBMIT_HOOK: Mutex<Option<Arc<dyn Fn() + Send + Sync>>> =
    Mutex::new(None);

#[cfg(all(test, not(target_arch = "wasm32")))]
fn fire_role_ask_pinned_submit_hook() {
    let hook = ROLE_ASK_PINNED_SUBMIT_HOOK.lock_or_recover().clone();
    if let Some(hook) = hook {
        hook();
    }
}

/// Name a [`ChildSlotReason`] discriminant for the role-ask refusal
/// diagnostic. Fail-closed: an out-of-range discriminant (ABI drift) names
/// itself as such rather than borrowing a real reason's name.
#[cfg(not(target_arch = "wasm32"))]
const fn child_slot_reason_name(reason: u8) -> &'static str {
    match reason {
        r if r == ChildSlotReason::Ok as u8 => "Ok",
        r if r == ChildSlotReason::Restarting as u8 => "Restarting",
        r if r == ChildSlotReason::BackoffDelay as u8 => "BackoffDelay",
        r if r == ChildSlotReason::CircuitOpen as u8 => "CircuitOpen",
        r if r == ChildSlotReason::BudgetExhausted as u8 => "BudgetExhausted",
        r if r == ChildSlotReason::SupervisorShutdown as u8 => "SupervisorShutdown",
        r if r == ChildSlotReason::UnknownSlot as u8 => "UnknownSlot",
        _ => "(unrecognized ChildSlotReason discriminant)",
    }
}

/// Whether a [`ChildSlotReason`] represents a transient restart state rather
/// than a permanently dead slot.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) const fn child_slot_reason_is_restarting(reason: u8) -> bool {
    reason == ChildSlotReason::Restarting as u8
        || reason == ChildSlotReason::BackoffDelay as u8
        || reason == ChildSlotReason::CircuitOpen as u8
}

/// Refuse an owner-scoped role ask closed, recording the classified slot
/// state so a Dead slot is never conflated with a Transient one at the
/// diagnostic surface (the tag semantics of the classified lookup ABIs —
/// contrast the tag-unchecked handle extraction the retired token path
/// performed, which collapsed every non-Live state into a token-0 send).
#[cfg(not(target_arch = "wasm32"))]
fn role_refuse(reason: u8, key: u32, record_ask_error: bool) -> i32 {
    set_last_error(format!(
        "stable-role ask refused: child slot {key} is {}",
        child_slot_reason_name(reason)
    ));
    // Classify the refusal in the TLS ask-error slot: the suspending
    // with-channel caller binds its Err kind from
    // `hew_actor_ask_take_last_error`, and an unwritten slot misreports this
    // genuine refusal as `AskError::NoError` (dogfood F1, mechanism 2).
    if record_ask_error {
        let error = if child_slot_reason_is_restarting(reason) {
            crate::internal::types::AskError::ActorRestarting
        } else {
            crate::internal::types::AskError::ActorStopped
        };
        crate::actor::record_ask_error(error);
    }
    crate::internal::types::HewError::ErrActorStopped as i32
}

/// The ruling of a supervised role (spec 5.10.1): whether it holds a running
/// incarnation, comes back, or is gone. Every answer about a role reads it.
/// The reason names how, for the classified lookups and refusals.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Ruling {
    /// The role holds a running incarnation, and no fault that restarts it is
    /// unsettled.
    Live,
    /// The role comes back: its occupant is ending or its slot is vacant, and
    /// the restart kind, the budget and the crash hook bring it back.
    Returning(ChildSlotReason),
    /// The role does not come back, or its supervisor or one above it is
    /// ending.
    Gone(ChildSlotReason),
}

impl Ruling {
    /// The classified lookup a slot without a live occupant answers.
    pub(crate) fn lookup(self) -> ChildLookupResult {
        match self {
            Self::Returning(reason) => ChildLookupResult::transient(reason),
            Self::Gone(reason) => ChildLookupResult::dead(reason),
            Self::Live => ChildLookupResult::transient(ChildSlotReason::Restarting),
        }
    }

    fn reason(self) -> ChildSlotReason {
        match self {
            Self::Live => ChildSlotReason::Ok,
            Self::Returning(reason) | Self::Gone(reason) => reason,
        }
    }
}

/// Whether `sup` itself has begun to stop: cancelled, or no longer running
/// once its construction has finished.
///
/// # Safety
///
/// The caller must hold a supervisor pin keeping `sup` live.
unsafe fn stopping(sup: *mut HewSupervisor) -> bool {
    // SAFETY: the caller's pin keeps `sup` live for these atomic reads.
    unsafe {
        (*sup).cancelled.load(Ordering::Acquire)
            || ((*sup).running.load(Ordering::Acquire) == 0
                && !(*sup).constructing.load(Ordering::Acquire))
    }
}

/// Whether `sup` is ending: it, or any supervisor above it, has begun to stop
/// (spec 5.10.3, rule 2).
///
/// # Safety
///
/// The caller must hold a supervisor pin keeping `sup` live. A nested
/// supervisor's parent outlives it.
pub(crate) unsafe fn supervisor_ending(sup: *mut HewSupervisor) -> bool {
    let mut current = sup;
    while !current.is_null() {
        // SAFETY: `sup` is pinned and each parent outlives its children.
        if unsafe { stopping(current) } {
            return true;
        }
        // SAFETY: as above; `parent` is immutable after registration.
        current = unsafe { (*current).parent };
    }
    false
}

/// The ruling of a vacant actor slot from its declaration: spent, declined,
/// or coming back after a circuit-breaker cooldown, a backoff delay or an
/// active restart.
pub(super) fn vacant_ruling(spec: &InternalChildSpec) -> Ruling {
    if spec.spent
        || spec
            .vacated
            .as_ref()
            .is_some_and(|vacancy| !vacancy.returns)
    {
        return Ruling::Gone(ChildSlotReason::BudgetExhausted);
    }
    // Value 1 is HEW_CIRCUIT_BREAKER_OPEN.
    if spec.circuit_breaker.state == 1 {
        return Ruling::Returning(ChildSlotReason::CircuitOpen);
    }
    let now_ns = monotonic_time_ns();
    if spec.backoff.next_restart_time_ns > now_ns {
        return Ruling::Returning(ChildSlotReason::BackoffDelay);
    }
    Ruling::Returning(ChildSlotReason::Restarting)
}

/// The end an occupant whose end has begun is ruled by, or `None` while it
/// runs: the request its end began with (spec 5.10.3, rule 1), or for an end
/// no one requested, a crash. A fault after a requested end, in a queued turn
/// or in a stop hook, does not change it: a requested stop is not restarted
/// because the actor then failed (D633(1)), although its observers see the
/// crash.
pub(super) fn occupant_end(actor: &HewActor) -> Option<crate::internal::types::ActorEndReason> {
    use crate::internal::types::ActorEndReason;
    let completion = actor.native_completion();
    let state = actor.actor_state.load(Ordering::Acquire);
    let faulted = state == HewActorState::Crashed as i32
        || state == HewActorState::Crashing as i32
        || actor.pending_external_trap_code.load(Ordering::Acquire) != 0;
    let cause = completion.and_then(|completion| completion.cause());
    let observed = if faulted {
        ActorEndReason::Crashed
    } else {
        cause?.end()
    };
    Some(completion.map_or(observed, |completion| completion.ruling_end(observed)))
}

/// Whether the supervisor brings a role back after its occupant ends with
/// `end` and the native crash hook ruled `native_action`. An occupied slot
/// answers with it while the end is in flight, and the event that empties the
/// slot records it, so the answer holds until the supervisor rules.
///
/// # Safety
///
/// `sup` is live and `roster` is its locked roster.
pub(super) unsafe fn role_returns(
    sup: *mut HewSupervisor,
    roster: &SupervisorRoster,
    spec: &InternalChildSpec,
    end: crate::internal::types::ActorEndReason,
    native_action: Option<i32>,
) -> bool {
    if spec.spent || !restart_policy_restarts(spec.restart_policy, end) {
        return false;
    }
    // SAFETY: `parent` is immutable after child registration and `sup` is live.
    let has_parent = unsafe { !(*sup).parent.is_null() };
    match native_action {
        Some(CRASH_ACTION_KILL) => return false,
        Some(CRASH_ACTION_ESCALATE) => return has_parent,
        _ => {}
    }
    // Without a backoff timer, a root supervisor whose restart budget is
    // already exhausted will stop permanently rather than restart.
    // SAFETY: `max_restarts` and `window_secs` are immutable while `sup` is live.
    let (max_restarts, window_secs) = unsafe { ((*sup).max_restarts, (*sup).window_secs) };
    spec.backoff.selected()
        || has_parent
        || (max_restarts > 0
            && restart_within_window(window_secs, &roster.restart_times) < max_restarts)
}

/// The root of the role path `owner` names and the nested roles from the root
/// down to `owner`, each with its slot in its parent. `None` when `owner`
/// names no supervisor role path.
fn role_path(
    owner: crate::lifetime::local_handles::HewLocalPidId,
) -> Option<(
    crate::lifetime::local_handles::HewLocalPidId,
    Vec<(crate::lifetime::local_handles::HewLocalPidId, u32)>,
)> {
    use crate::lifetime::local_handles::{current_actor_role_owner_slot, SupervisorRoleKind};
    let mut root = owner;
    let mut path = Vec::new();
    while let Some((parent, parent_slot, kind)) = current_actor_role_owner_slot(root) {
        if kind != SupervisorRoleKind::Supervisor {
            return None;
        }
        path.push((root, parent_slot));
        root = parent;
    }
    path.reverse();
    Some((root, path))
}

/// What one read of a role found: its ruling, and for an actor role the
/// incarnation in its slot while its owner runs.
struct RoleRead {
    ruling: Ruling,
    occupant: Option<ActorIncarnation>,
    /// The occupant's allocation, for the raw lookup ABI.
    child: *mut HewActor,
}

impl RoleRead {
    const fn ruled(ruling: Ruling) -> Self {
        Self {
            ruling,
            occupant: None,
            child: ptr::null_mut(),
        }
    }
}

/// Read the role `slot` under `owner` (a nested role when `nested`) from the
/// root of its role path down, asking each supervisor on the way for the
/// ruling of the nested role that leads to the next: a role under a nested
/// owner that is being replaced comes back with it, and one under an owner
/// that is gone is gone. An owner that is ending does not end its roles early
/// (D633(2)): a role whose occupant still runs is `Live` until its own end
/// begins, and from then answers by the ruling of the outermost owner that is
/// ending. `waker`, when given, is registered at each supervisor read, so a
/// change to any of them wakes it.
fn read_role(
    owner: crate::lifetime::local_handles::HewLocalPidId,
    slot: u32,
    nested: bool,
    waker: Option<&Arc<crate::wake::OwnedWaker>>,
) -> RoleRead {
    let Some((root, path)) = role_path(owner) else {
        return RoleRead::ruled(Ruling::Gone(ChildSlotReason::SupervisorShutdown));
    };
    let Some(root_pin) = crate::lifetime::local_handles::pin_current_supervisor(root) else {
        // The tree's stop has closed its handle access: a role answers from
        // the ends it recorded.
        return closed_tree_read(
            owner,
            slot,
            nested,
            Ruling::Gone(ChildSlotReason::SupervisorShutdown),
        );
    };
    let mut sup = root_pin.supervisor();
    // SAFETY: the root pin retains `sup`.
    let mut ending =
        unsafe { stopping(sup) }.then_some(Ruling::Gone(ChildSlotReason::SupervisorShutdown));
    let mut pins = Vec::with_capacity(path.len());
    for (role, parent_slot) in path {
        if let Some(waker) = waker {
            // SAFETY: the root pin or the last hop's pin retains `sup`.
            unsafe { &(*sup).native_restart_wakers }.register(waker);
        }
        // SAFETY: as above.
        let child = match unsafe { nested_slot_read(sup, parent_slot, false, ending) } {
            NestedRead::Ruled(ruling) => return RoleRead::ruled(ruling),
            NestedRead::Closed(ruling) => return closed_tree_read(owner, slot, nested, ruling),
            NestedRead::Held { child, ending: own } => {
                ending = ending.or(own);
                child
            }
        };
        let Some(pin) = crate::lifetime::local_handles::pin_current_supervisor(role)
            .filter(|pin| pin.supervisor() == child)
        else {
            // The role path names an incarnation the owner no longer holds:
            // its replacement is in flight.
            return RoleRead::ruled(
                ending.unwrap_or(Ruling::Returning(ChildSlotReason::Restarting)),
            );
        };
        sup = pin.supervisor();
        pins.push(pin);
    }
    if let Some(waker) = waker {
        // SAFETY: the root pin or the last hop's pin retains `sup`.
        unsafe { &(*sup).native_restart_wakers }.register(waker);
    }
    if nested {
        // SAFETY: the root pin or the last hop's pin retains `sup`.
        RoleRead::ruled(match unsafe { nested_slot_read(sup, slot, true, ending) } {
            NestedRead::Ruled(ruling) | NestedRead::Closed(ruling) => ruling,
            NestedRead::Held { ending: own, .. } => ending.or(own).unwrap_or(Ruling::Live),
        })
    } else {
        // SAFETY: as above.
        unsafe { actor_slot_read(sup, slot, ending) }
    }
}

/// Read role `slot` under `owner` once the stop of a supervisor on its path,
/// ruled `ending`, has closed that supervisor's handle access. An actor role's
/// child that the stop found running still serves until its own end begins
/// (D633(2)), read from the ends the stop recorded; otherwise the role
/// answers `ending`.
fn closed_tree_read(
    owner: crate::lifetime::local_handles::HewLocalPidId,
    slot: u32,
    nested: bool,
    ending: Ruling,
) -> RoleRead {
    if nested {
        return RoleRead::ruled(ending);
    }
    let Some(LastOccupant::Child { actor, .. }) = last_role_occupant(owner, slot) else {
        return RoleRead::ruled(ending);
    };
    let Some(pin) = crate::lifetime::live_actors::pin_incarnation(actor) else {
        return RoleRead::ruled(ending);
    };
    if occupant_end(pin.actor()).is_some() {
        return RoleRead::ruled(ending);
    }
    RoleRead {
        ruling: Ruling::Live,
        occupant: Some(actor),
        child: ptr::null_mut(),
    }
}

/// What one supervisor answers for its nested role on a role path.
enum NestedRead {
    /// The role answers this, and nothing below it is read.
    Ruled(Ruling),
    /// The role's supervisor is ending with this ruling and has closed its
    /// handle access: the roles below it are read from its recorded ends.
    Closed(Ruling),
    /// The role holds `child`; `ending` is its ruling when it has begun to
    /// stop, which the roles below it answer by once their own ends begin.
    Held {
        child: *mut HewSupervisor,
        ending: Option<Ruling>,
    },
}

/// Read nested role `slot` of `sup`. `ending` is the ruling of an owner above
/// it that is ending: a vacant role answers it, and a pending fault no longer
/// brings anything back. A nested supervisor that has begun to stop is ruled
/// by its restart kind for how it stops, as an actor role is by its request:
/// a stop, or a give-up ruled as a crash. A fault below the role is pending on
/// every role above it too, so only the observed role reads its own pending
/// fault (`observed`); a role on the way to it reads only a sibling's.
///
/// # Safety
///
/// The caller's pin retains `sup`.
unsafe fn nested_slot_read(
    sup: *mut HewSupervisor,
    slot: u32,
    observed: bool,
    ending: Option<Ruling>,
) -> NestedRead {
    let faults = pending_fault_roles(sup);
    // SAFETY: the caller's pin retains `sup`.
    let Some(occupant) = (unsafe { nested_slot_occupant(sup, slot) }) else {
        return NestedRead::Ruled(Ruling::Gone(ChildSlotReason::UnknownSlot));
    };
    let NestedOccupant {
        child,
        token,
        spent,
        restart_policy,
        ending: ended,
    } = occupant;
    // The roster is released before the token is pinned: no roster and
    // handle-registry nesting.
    let held = crate::lifetime::local_handles::pin_current_supervisor(token)
        .is_some_and(|pin| pin.supervisor() == child);
    // A nested supervisor whose end has begun is ruled by how it began, and
    // still is once it has ended and until this supervisor rules its role.
    let own = crate::lifetime::local_handles::current_supervisor_completion(token)
        .or(ended)
        .and_then(|completion| completion.cause())
        .map(|cause| nested_stop_ruling(spent, restart_policy, cause.end()));
    if !held {
        return match own {
            Some(own) => NestedRead::Closed(ending.unwrap_or(own)),
            None => NestedRead::Ruled(ending.unwrap_or(if spent {
                Ruling::Gone(ChildSlotReason::SupervisorShutdown)
            } else {
                Ruling::Returning(ChildSlotReason::Restarting)
            })),
        };
    }
    // SAFETY: the parent's pin and the nested token keep `child` live; the
    // flags are atomics.
    if own.is_some() || unsafe { stopping(child) } {
        return NestedRead::Held {
            child,
            ending: Some(own.unwrap_or_else(|| {
                nested_stop_ruling(
                    spent,
                    restart_policy,
                    crate::internal::types::ActorEndReason::Stopped,
                )
            })),
        };
    }
    if ending.is_none() {
        // SAFETY: the caller's pin retains `sup`; its identity is immutable.
        let owner = unsafe { (*sup).local_pid_id };
        let role = RoleKey {
            owner,
            slot,
            nested: true,
        };
        // SAFETY: the caller's pin retains `sup` and its roster.
        let roster = unsafe { &(*sup).roster }.lock_or_recover();
        if (observed && faults.contains(&role))
            || sibling_fault_restarts_role(sup, &roster, &faults, slot, true)
        {
            return NestedRead::Ruled(Ruling::Returning(ChildSlotReason::Restarting));
        }
    }
    NestedRead::Held {
        child,
        ending: None,
    }
}

/// The ruling of a nested role whose supervisor has begun to end as `end`:
/// its restart kind applied to that end, unless the role is spent.
fn nested_stop_ruling(
    spent: bool,
    restart_policy: c_int,
    end: crate::internal::types::ActorEndReason,
) -> Ruling {
    if !spent && restart_policy_restarts(restart_policy, end) {
        Ruling::Returning(ChildSlotReason::Restarting)
    } else {
        Ruling::Gone(ChildSlotReason::SupervisorShutdown)
    }
}

/// The ruling of the outermost supervisor at or above `sup` that has begun to
/// stop, which the roles below it answer by once their own ends begin, or
/// `None` while none has: a root is gone, a nested one is ruled by how it
/// began to end.
///
/// # Safety
///
/// The caller's pin keeps `sup` live; each parent outlives its children.
unsafe fn ending_ruling(sup: *mut HewSupervisor) -> Option<Ruling> {
    let mut ending = None;
    let mut current = sup;
    while !current.is_null() {
        // SAFETY: `sup` is pinned and each parent outlives its children; the
        // links are immutable after registration.
        let (parent, index) = unsafe { ((*current).parent, (*current).index_in_parent) };
        // SAFETY: as above.
        if unsafe { stopping(current) } {
            ending = Some(if parent.is_null() {
                Ruling::Gone(ChildSlotReason::SupervisorShutdown)
            } else {
                // SAFETY: the parent outlives `current`.
                let occupant = u32::try_from(index)
                    .ok()
                    .and_then(|slot| unsafe { nested_slot_occupant(parent, slot) });
                // SAFETY: as above; its identity is immutable.
                let token = unsafe { (*current).local_pid_id };
                let end = crate::lifetime::local_handles::current_supervisor_completion(token)
                    .and_then(|completion| completion.cause())
                    .map_or(crate::internal::types::ActorEndReason::Stopped, |cause| {
                        cause.end()
                    });
                occupant.map_or(
                    Ruling::Gone(ChildSlotReason::SupervisorShutdown),
                    |occupant| nested_stop_ruling(occupant.spent, occupant.restart_policy, end),
                )
            });
        }
        current = parent;
    }
    ending
}

/// Classify actor role `key` of `sup` for the raw lookup ABIs, by the ruling
/// [`read_role`] gives it, with the allocation of a live occupant.
///
/// # Safety
///
/// The caller keeps `sup` live.
pub(super) unsafe fn actor_slot_lookup(
    sup: *mut HewSupervisor,
    key: u32,
) -> (Ruling, *mut HewActor) {
    // SAFETY: forwarded from the caller.
    let read = unsafe { actor_slot_read(sup, key, ending_ruling(sup)) };
    (read.ruling, read.child)
}

/// Nested role `slot` of a supervisor, read under its roster.
struct NestedOccupant {
    child: *mut HewSupervisor,
    token: crate::lifetime::local_handles::HewLocalPidId,
    spent: bool,
    restart_policy: c_int,
    /// The occupant's completion once its end has begun, kept after its stop
    /// has closed its route and until this supervisor rules the role.
    ending: Option<Arc<crate::actor_native::NativeActorCompletion>>,
}

/// Nested role `slot` of `sup`: its occupant, the occupant's token, whether
/// the role is spent, its restart kind and the occupant's end once begun, or
/// `None` for an unknown slot.
///
/// # Safety
///
/// The caller's pin retains `sup`.
unsafe fn nested_slot_occupant(sup: *mut HewSupervisor, slot: u32) -> Option<NestedOccupant> {
    let index = slot as usize;
    // SAFETY: the caller's pin retains `sup` and its roster.
    let roster = unsafe { &(*sup).roster }.lock_or_recover();
    let child = *roster.child_supervisors.get(index)?;
    let token = roster.child_supervisor_tokens[index];
    let spec = roster
        .child_supervisor_specs
        .get(index)
        .and_then(Option::as_ref);
    let ending = roster
        .nested_latest_end
        .get(index)
        .and_then(Option::as_ref)
        .filter(|latest| latest.supervisor_token == Some(token))
        .map(|latest| Arc::clone(&latest.completion));
    Some(NestedOccupant {
        child,
        token,
        spent: spec.is_some_and(|spec| spec.spent),
        restart_policy: spec.map_or(RESTART_TEMPORARY, |spec| spec.restart_policy),
        ending,
    })
}

/// Read actor role `slot` of `sup` in one roster critical section: its ruling
/// and its occupant. `ending` is the ruling of an owner that is ending, which
/// the role answers once its occupant's end has begun or its slot is vacant;
/// an occupant that still runs serves until then (D633(2)).
///
/// # Safety
///
/// The caller's pin retains `sup`.
unsafe fn actor_slot_read(sup: *mut HewSupervisor, slot: u32, ending: Option<Ruling>) -> RoleRead {
    let faults = pending_fault_roles(sup);
    // SAFETY: the caller's pin retains `sup` and its roster.
    let roster = unsafe { &(*sup).roster }.lock_or_recover();
    let index = slot as usize;
    if index >= roster.child_count {
        return RoleRead::ruled(Ruling::Gone(ChildSlotReason::UnknownSlot));
    }
    let child = roster
        .children
        .get(index)
        .copied()
        .unwrap_or(ptr::null_mut());
    let spec = &roster.child_specs[index];
    if child.is_null() {
        return RoleRead::ruled(ending.unwrap_or_else(|| vacant_ruling(spec)));
    }
    #[cfg(test)]
    fire_role_ask_submit_gap_hook();
    // SAFETY: `roster` keeps the non-null child allocation live.
    let actor = unsafe { &*child };
    // SAFETY: as above; only the incarnation is copied out.
    let occupant = Some(unsafe { ActorIncarnation::of(child) });
    let ruling = if let Some(end) = occupant_end(actor) {
        let native_action = actor
            .native
            .as_ref()
            .and_then(crate::actor_native::NativeActor::crash_action);
        ending.unwrap_or_else(|| {
            // SAFETY: the caller's pin retains `sup`; `roster` is its roster.
            if unsafe { role_returns(sup, &roster, spec, end, native_action) } {
                Ruling::Returning(ChildSlotReason::Restarting)
            } else {
                Ruling::Gone(ChildSlotReason::BudgetExhausted)
            }
        })
    } else if ending.is_some() {
        Ruling::Live
    } else {
        // SAFETY: the caller's pin retains `sup`; its identity is immutable.
        let owner = unsafe { (*sup).local_pid_id };
        let role = RoleKey {
            owner,
            slot,
            nested: false,
        };
        if faults.contains(&role) || sibling_fault_restarts_role(sup, &roster, &faults, slot, false)
        {
            Ruling::Returning(ChildSlotReason::Restarting)
        } else {
            Ruling::Live
        }
    };
    RoleRead {
        ruling,
        occupant,
        child,
    }
}

/// The ruling of the role `owner` and `slot` name.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn role_ruling(
    owner: crate::lifetime::local_handles::HewLocalPidId,
    slot: u32,
    nested: bool,
) -> Ruling {
    read_role(owner, slot, nested, None).ruling
}

/// The ruling of the actor role `token` names, with the incarnation in its
/// slot. A direct actor handle names no role: its actor reads as `Gone` once
/// it ends.
pub(crate) fn actor_role_ruling(
    token: crate::lifetime::local_handles::HewLocalPidId,
) -> (Ruling, Option<ActorIncarnation>) {
    use crate::lifetime::local_handles::{current_actor_role_owner_slot, SupervisorRoleKind};
    match current_actor_role_owner_slot(token) {
        Some((owner, slot, SupervisorRoleKind::Actor)) => {
            let read = read_role(owner, slot, false, None);
            (read.ruling, read.occupant)
        }
        _ => (Ruling::Gone(ChildSlotReason::SupervisorShutdown), None),
    }
}

/// Resolve the CURRENT incarnation of a stable-role slot under ONE `roster`
/// critical section, with every refusal classified by slot state (see
/// [`role_ask_refuse`]).
///
/// This is phase one of the owner-scoped role ask. The lock covers resolution
/// and classification ONLY — never the mailbox submission. LOCK-ORDER
/// INVARIANT: `roster` must not be held across a mailbox enqueue,
/// because a Block-policy mailbox at capacity WAITS for space
/// (`mailbox.rs` `HewOverflowPolicy::Block`), and the child draining that
/// mailbox may itself issue a stable-role ask that acquires `roster` —
/// holding the lock across the wait closes a cycle (submitter waits for the
/// drainer, drainer waits for the lock). Phase two therefore submits under a pin on
/// the returned incarnation (`with_live_incarnation`), the same liveness
/// protocol every send uses: the pin guarantees the allocation outlives the
/// submission, and a retirement that lands between the phases fails CLOSED
/// instead of touching reclaimed storage.
///
/// The result is the exact incarnation the roster held; a restart between the
/// phases gives the replacement a different id, so phase two refuses closed
/// rather than delivering to it. It is copied out under `roster`; no pointer
/// crosses the lock boundary.
#[cfg(not(target_arch = "wasm32"))]
fn role_resolve_current_child(
    token: crate::lifetime::local_handles::HewLocalPidId,
    key: u32,
    record_ask_error: bool,
) -> Result<ActorIncarnation, i32> {
    role_slot(token, key).map_err(|(reason, _)| role_refuse(reason, key, record_ask_error))
}

/// Read one stable-role slot: its occupant while its owner runs, or the
/// classified ruling it has none with the child that last held it. A role
/// whose owner or an owner above it is ending names the child it holds, or
/// once its role ends are recorded, the child they name. An owner the role
/// path no longer reaches answers with the child [`last_role_occupant`] finds.
fn role_slot(
    token: crate::lifetime::local_handles::HewLocalPidId,
    key: u32,
) -> Result<ActorIncarnation, (u8, Option<LastOccupant>)> {
    let read = read_role(token, key, false, None);
    if let Some(occupant) = read.occupant {
        return Ok(occupant);
    }
    Err((read.ruling.reason() as u8, leaf_last_occupant(token, key)))
}

/// The child actor role `key` under `owner` holds or last held, read from the
/// owner's recorded ends once its stop has begun.
fn leaf_last_occupant(
    owner: crate::lifetime::local_handles::HewLocalPidId,
    key: u32,
) -> Option<LastOccupant> {
    let Some(pin) = crate::lifetime::local_handles::pin_current_supervisor(owner) else {
        return last_role_occupant(owner, key);
    };
    let sup = pin.supervisor();
    let index = key as usize;
    // SAFETY: the pin keeps `sup` and its roster live.
    let roster = unsafe { &(*sup).roster }.lock_or_recover();
    // Teardown records the role ends under this lock before it takes any
    // child, so once they are set they name the child this role held.
    // SAFETY: the pin keeps the allocation live.
    unsafe { (*sup).role_ends.get() }.map_or_else(
        || roster.last_occupant(index),
        |ends| ends.actors.get(index).cloned().flatten(),
    )
}

/// The child actor role `key` under `owner` last held, once the role path
/// pins no live owner: a nested role on it stands vacant, or a route on it has
/// closed.
fn last_role_occupant(
    owner: crate::lifetime::local_handles::HewLocalPidId,
    key: u32,
) -> Option<LastOccupant> {
    let index = key as usize;
    read_role_owner(
        &last_role_owner(owner)?,
        |_, roster| roster.last_occupant(index),
        |ends| ends.actors.get(index).cloned().flatten(),
    )
}

/// The extent of the pool the supervisor `owner` names, read from the
/// incarnation that last held it: a pool keeps its extent after its tree
/// ends. None when it names no pool.
pub(crate) fn last_pool_extent(
    owner: crate::lifetime::local_handles::HewLocalPidId,
) -> Option<usize> {
    read_role_owner(&last_role_owner(owner)?, super::pool::pool_extent, |ends| {
        ends.pool
    })
}

/// The supervisor incarnation `owner` last named: a root's own, or the one
/// that last held each nested role on its path. Each supervisor on the path
/// answers from its live roster while its route is open, then from the ends
/// it recorded as the route closed, which outlive its allocation.
fn last_role_owner(
    owner: crate::lifetime::local_handles::HewLocalPidId,
) -> Option<crate::lifetime::local_handles::RoleOwner> {
    let (mut hop, path) = crate::lifetime::local_handles::current_role_path(owner)?;
    for slot in path {
        let index = slot as usize;
        hop = read_role_owner(
            &hop,
            |_, roster| roster.child_supervisor_last.get(index).cloned().flatten(),
            |ends| ends.nested.get(index).cloned().flatten(),
        )?;
    }
    Some(hop)
}

/// Read one supervisor incarnation on a role path: its recorded ends once
/// set, otherwise its live roster under a pin. Every stop records the ends
/// before it closes the route, and runtime cleanup closes routes only after
/// the workers that could read them have joined, so a refused pin finds the
/// ends set.
fn read_role_owner<T>(
    owner: &crate::lifetime::local_handles::RoleOwner,
    live: impl FnOnce(&HewSupervisor, &SupervisorRoster) -> Option<T>,
    ended: impl FnOnce(&crate::lifetime::local_handles::FinalEnds) -> Option<T>,
) -> Option<T> {
    if let Some(ends) = owner.ends.get() {
        return ended(ends);
    }
    let Some(pin) = crate::lifetime::local_handles::pin_current_supervisor(owner.token) else {
        return ended(owner.ends.get()?);
    };
    // SAFETY: the pin keeps the allocation and its roster live.
    let supervisor = unsafe { &*pin.supervisor() };
    let roster = supervisor.roster.lock_or_recover();
    live(supervisor, &roster)
}

/// What an observation of a stable actor role answers for (spec 5.7.1).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum RoleOccupant {
    /// The incarnation to observe: the role's occupant, or the child that
    /// last held it while that child is still ending. The caller must still
    /// pin it before acting on it.
    Occupied(ActorIncarnation),
    /// No child to observe: how the one that last held the role ended, or a
    /// clean stop for a role that never held one.
    Vacant(crate::monitor::TerminalMonitorReason),
}

/// Resolve a stable actor role for an observation: the child it holds, or the
/// one that last held it, read together.
pub(crate) fn current_actor_role(
    token: crate::lifetime::local_handles::HewLocalPidId,
) -> RoleOccupant {
    let Some((owner, slot, crate::lifetime::local_handles::SupervisorRoleKind::Actor)) =
        crate::lifetime::local_handles::current_actor_role_owner_slot(token)
    else {
        return RoleOccupant::Vacant(crate::monitor::TerminalMonitorReason::stopped());
    };
    match role_slot(owner, slot) {
        Ok(occupant) => RoleOccupant::Occupied(occupant),
        Err((_, last)) => follow_last_occupant(last),
    }
}

/// Answer for the child that last held a role: its recorded end, or the child
/// itself while it is still ending. A child that retires has its end recorded
/// in its completion first.
fn follow_last_occupant(last: Option<LastOccupant>) -> RoleOccupant {
    let (actor, completion) = match last {
        None => return RoleOccupant::Vacant(crate::monitor::TerminalMonitorReason::stopped()),
        Some(LastOccupant::Ended(end)) => return RoleOccupant::Vacant(end),
        Some(LastOccupant::Child { actor, completion }) => (actor, completion),
    };
    let recorded = || {
        completion
            .as_deref()
            .and_then(crate::actor_native::NativeActorCompletion::end)
    };
    if let Some(end) = recorded() {
        return RoleOccupant::Vacant(end);
    }
    if crate::lifetime::live_actors::pin_incarnation(actor).is_some() {
        return RoleOccupant::Occupied(actor);
    }
    RoleOccupant::Vacant(recorded().unwrap_or_else(crate::monitor::TerminalMonitorReason::stopped))
}

/// Resolve a stable actor role to its current exact incarnation. The caller
/// must still pin that incarnation before acting on it.
pub(crate) fn current_actor_role_identity(
    token: crate::lifetime::local_handles::HewLocalPidId,
) -> Option<ActorIncarnation> {
    let (owner, slot, kind) = crate::lifetime::local_handles::current_actor_role_owner_slot(token)?;
    if kind != crate::lifetime::local_handles::SupervisorRoleKind::Actor {
        return None;
    }
    role_slot(owner, slot).ok()
}

/// Check the owning supervisor lifetime without selecting an actor incarnation.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn actor_role_authority_live(
    root: crate::lifetime::local_handles::HewLocalPidId,
) -> bool {
    let Some(pin) = crate::lifetime::local_handles::pin_current_supervisor(root) else {
        return false;
    };
    let sup = pin.supervisor();
    // SAFETY: the stable control pin keeps `sup` live.
    !unsafe { supervisor_ending(sup) }
}

/// Obtain the declared interface even while the actor role has no occupant.
/// Only copied metadata crosses the roster guard; no worker is selected here.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn actor_role_export_metadata(
    token: crate::lifetime::local_handles::HewLocalPidId,
) -> Option<(crate::lifetime::local_handles::HewLocalPidId, usize)> {
    let root = crate::lifetime::local_handles::current_actor_role_root(token)?;
    if !actor_role_authority_live(root) {
        return None;
    }
    let (owner, slot, kind) = crate::lifetime::local_handles::current_actor_role_owner_slot(token)?;
    if kind != crate::lifetime::local_handles::SupervisorRoleKind::Actor {
        return None;
    }
    let pin = crate::lifetime::local_handles::pin_current_supervisor(owner)?;
    let sup = pin.supervisor();
    // SAFETY: the control pin retains the supervisor and its roster.
    let roster = unsafe { &(*sup).roster }.lock_or_recover();
    // SAFETY: the caller's pin keeps `sup` live.
    if unsafe { supervisor_ending(sup) } {
        return None;
    }
    let dispatch = roster.child_specs.get(slot as usize)?.dispatch?;
    Some((root, dispatch as usize))
}

/// The classified refusal for a resolution that succeeded but whose
/// incarnation was retired before the pinned submission could begin. Fail-closed
/// and named: the ask enqueued nothing.
#[cfg(not(target_arch = "wasm32"))]
fn role_ask_refuse_retired(token: crate::lifetime::local_handles::HewLocalPidId, key: u32) -> i32 {
    set_last_error(format!(
        "stable-role ask refused: child slot {key} incarnation retired during submission"
    ));
    // Nothing was admitted because the pin refused before enqueueing, so the
    // role's ruling classifies the refusal.
    let error = if matches!(role_ruling(token, key, false), Ruling::Returning(_)) {
        crate::internal::types::AskError::ActorRestarting
    } else {
        crate::internal::types::AskError::ActorStopped
    };
    crate::actor::record_ask_error(error);
    crate::internal::types::HewError::ErrActorStopped as i32
}

/// Submit a tell through a stable `(supervisor token, child slot)` role.
/// No actor pointer escapes the owner-scoped resolution and identity-pinned
/// enqueue sequence. A restarting, stopped, or retired child returns
/// `ErrActorStopped`; the caller retains its payload on every error.
///
/// # Safety
///
/// `data` must point to at least `size` readable bytes, or be null for zero size.
#[cfg(not(target_arch = "wasm32"))]
#[no_mangle]
pub unsafe extern "C" fn hew_supervisor_role_send(
    token: crate::lifetime::local_handles::HewLocalPidId,
    key: u32,
    msg_type: i32,
    data: *mut c_void,
    size: usize,
) -> i32 {
    let child = match role_resolve_current_child(token, key, false) {
        Ok(child) => child,
        Err(code) => return code,
    };
    crate::lifetime::live_actors::with_live_incarnation(child, |pin| {
        // SAFETY: the identity pin keeps the resolved incarnation live and
        // the caller supplies the readable payload range.
        unsafe { crate::actor::actor_send_pinned(pin, msg_type, data, size) }
    })
    .unwrap_or_else(|| {
        set_last_error(format!(
            "stable-role tell refused: child slot {key} incarnation retired during submission"
        ));
        crate::internal::types::HewError::ErrActorStopped as i32
    })
}

/// Submit an ask with a caller-owned reply channel through a fungible
/// `(stable supervisor token, static slot)` role.
///
/// Two-phase owner-scoped submission, replacing the racy
/// lookup-token-then-send shape (`hew_local_pid_supervisor_child_get` followed
/// by `hew_local_pid_ask_with_channel`), whose unlocked gap let the restart
/// machinery advance the slot between resolution and submission — the
/// resolved identity went stale, or the ask was accepted by an incarnation
/// the supervisor was about to retire, orphaning the reply with no diagnostic
/// at the join site:
///
/// 1. [`role_resolve_current_child`]: resolve + classify under
///    `roster`; only the exact incarnation's identity leaves the lock.
/// 2. Pinned submission via `with_live_incarnation`: the pin
///    keeps the allocation live for the complete enqueue (including a
///    Block-policy capacity wait, which deliberately runs OUTSIDE
///    `roster` — see the lock-order invariant on phase one). A
///    retirement interposing between the phases fails closed with a named
///    refusal; an ask accepted and then retired before dispatch resolves
///    through the classified-null machinery (`hew_reply_channel_failure_kind`).
///
/// Returns `HewError::Ok` on submission; every refusal is classified in the
/// error slot. The channel-reference discipline matches
/// [`crate::actor::hew_actor_ask_with_channel`]: the caller's creator ref
/// survives failure.
///
/// # Safety
///
/// `data` and `ch` must satisfy
/// [`crate::actor::hew_actor_ask_with_channel`]'s contract.
#[cfg(not(target_arch = "wasm32"))]
#[no_mangle]
pub unsafe extern "C" fn hew_supervisor_role_ask_with_channel(
    token: crate::lifetime::local_handles::HewLocalPidId,
    key: u32,
    msg_type: i32,
    data: *mut c_void,
    size: usize,
    ch: *mut c_void,
) -> i32 {
    let child = match role_resolve_current_child(token, key, true) {
        Ok(child) => child,
        Err(code) => return code,
    };
    #[cfg(test)]
    fire_role_ask_pinned_submit_hook();
    crate::lifetime::live_actors::with_live_incarnation(child, |pin| {
        // SAFETY: the send pin keeps `actor` live for the submission;
        // `data`/`ch` follow this fn's contract. The pin refuses closed
        // (returns None) once the resolved incarnation retired, so no
        // wrong-actor enqueue can occur here.
        unsafe { crate::actor::ask_with_channel_pinned(pin.as_ptr(), msg_type, data, size, ch) }
    })
    .unwrap_or_else(|| role_ask_refuse_retired(token, key))
}

/// Blocking twin of [`hew_supervisor_role_ask_with_channel`] for callers with
/// no parkable continuation (`main` / free functions): resolve the role under
/// `roster` (classified refusals), then run the pinned blocking ask
/// (`ask_incarnation`).
///
/// This replaces the raw lookup-then-ask pair the blocking fungible path
/// emitted (`hew_supervisor_child_get` returning an UNPINNED `*mut HewActor`,
/// then `hew_actor_ask` dereferencing it), whose gap let a restart free the
/// incarnation between the lookup and the deref — a use-after-free, not a
/// refusal. No pointer crosses the resolve/submit boundary here; a retirement
/// interposing between the phases fails closed to a null reply with
/// `AskError::ActorStopped`.
///
/// Return contract matches [`crate::actor::hew_actor_ask`]: the reply buffer
/// (caller frees) or null with the ask error recorded for
/// `hew_actor_ask_take_last_error`.
///
/// # Safety
///
/// `data` must point to at least `size` readable bytes, or be null when
/// `size` is 0.
#[cfg(not(target_arch = "wasm32"))]
#[no_mangle]
pub unsafe extern "C" fn hew_supervisor_role_ask(
    token: crate::lifetime::local_handles::HewLocalPidId,
    key: u32,
    msg_type: i32,
    data: *mut c_void,
    size: usize,
) -> *mut c_void {
    let Ok(child) = role_resolve_current_child(token, key, true) else {
        // `role_resolve_current_child` already classified the refusal in TLS
        // (`AskError::ActorRestarting` vs `AskError::ActorStopped`).
        return ptr::null_mut();
    };
    #[cfg(test)]
    fire_role_ask_pinned_submit_hook();
    // SAFETY: the ask pins the resolved incarnation for the submission and
    // blocks on the reply channel; `data`/`size` follow this fn's contract. A
    // retired incarnation fails closed to a null reply with
    // `AskError::ActorStopped`, never a wrong-actor delivery.
    unsafe { crate::actor::ask_incarnation(child, msg_type, data, size) }
}

/// Look up a nested child supervisor by its compile-time-assigned slot index.
///
/// Used for traversing supervision trees one dot segment at a time:
/// `app.api.auth` calls this for `.api` (returning `*mut HewSupervisor`
/// cast as `handle`), then [`hew_supervisor_child_get`] for `.auth`.
///
/// The returned `handle` field carries a `*mut HewSupervisor` bit-pattern.
/// The compile-time type at the call site disambiguates — codegen reinterprets
/// the pointer without an additional tag because the checker has already typed
/// the dot segment as a supervisor child.
///
/// Discrimination: same FSM as [`hew_supervisor_child_get`], but over
/// `child_supervisors` and `child_supervisor_specs`. A null supervisor slot
/// (child supervisor being restarted) returns `Transient(Restarting)`;
/// an out-of-range `key` returns `Dead(UnknownSlot)`.
///
/// The roster's pointer is a cached address; the slot's stable token is the one
/// authority for that allocation's lifetime. A slot whose token no longer pins
/// holds a retired occupant, which reads exactly like an empty slot: the ruling
/// that replaces it is in flight.
///
/// # Safety
///
/// `sup` must be a valid pointer returned by [`hew_supervisor_new`] (or by a
/// prior nested lookup). Behaviour is undefined if `sup` has been freed.
#[no_mangle]
pub unsafe extern "C" fn hew_supervisor_nested_get(
    sup: *mut HewSupervisor,
    key: u32,
) -> ChildLookupResult {
    if sup.is_null() {
        return ChildLookupResult::dead(ChildSlotReason::SupervisorShutdown);
    }
    // SAFETY: the caller keeps `sup` live.
    let ending = unsafe { ending_ruling(sup) };
    // SAFETY: as above.
    match unsafe { nested_slot_read(sup, key, true, ending) } {
        NestedRead::Ruled(ruling) | NestedRead::Closed(ruling) => ruling.lookup(),
        NestedRead::Held { child, ending: own } => match ending.or(own) {
            // Reinterpret the supervisor pointer as HewActor* for the shared
            // result struct. Codegen reconstructs the *mut HewSupervisor at
            // the typed call site; neither type is read through here.
            None => ChildLookupResult::live(child.cast::<HewActor>()),
            Some(ruling) => ruling.lookup(),
        },
    }
}

/// Return whether the supervisor is still running (1) or stopped (0).
///
/// # Safety
///
/// `sup` must be a valid pointer returned by [`hew_supervisor_new`].
#[no_mangle]
pub unsafe extern "C" fn hew_supervisor_is_running(sup: *mut HewSupervisor) -> c_int {
    cabi_guard!(sup.is_null(), 0);
    // SAFETY: caller guarantees sup is valid for this atomic load.
    unsafe { (*sup).running.load(Ordering::Acquire) }
}

/// Configure circuit breaker settings for a child.
/// Changing the threshold or window starts a fresh decision history. The
/// diagnostic crash statistics remain cumulative.
///
/// # Safety
///
/// `sup` must be a valid pointer returned by [`hew_supervisor_new`].
/// `child_index` must be within the range of added children.
#[no_mangle]
pub unsafe extern "C" fn hew_supervisor_set_circuit_breaker(
    sup: *mut HewSupervisor,
    child_index: c_int,
    max_crashes: u32,
    window_secs: u32,
    cooldown_secs: u32,
) -> c_int {
    if sup.is_null() || child_index < 0 {
        return -1;
    }

    #[expect(
        clippy::cast_sign_loss,
        reason = "child_index is checked to be non-negative"
    )]
    let index = child_index as usize;

    // SAFETY: caller keeps `sup` live through this metadata update.
    let mut guard = unsafe { &(*sup).roster }.lock_or_recover();
    // SAFETY: the guard serializes this scoped mutable roster access.
    let s = &mut *guard;
    if index >= s.child_count {
        return -1;
    }

    let spec = &mut s.child_specs[index];
    if spec.circuit_breaker.max_crashes != max_crashes
        || spec.circuit_breaker.window_secs != window_secs
    {
        spec.circuit_breaker.crash_times.clear();
    }
    spec.circuit_breaker.max_crashes = max_crashes;
    spec.circuit_breaker.window_secs = window_secs;
    spec.circuit_breaker.cooldown_secs = cooldown_secs;

    0
}

/// Get the current circuit breaker state for a child.
///
/// Returns 0 for CLOSED, 1 for OPEN, 2 for `HALF_OPEN`, -1 for error.
///
/// # Safety
///
/// `sup` must be a valid pointer returned by [`hew_supervisor_new`].
/// `child_index` must be within the range of added children.
#[no_mangle]
pub unsafe extern "C" fn hew_supervisor_get_child_circuit_state(
    sup: *mut HewSupervisor,
    child_index: c_int,
) -> c_int {
    if sup.is_null() || child_index < 0 {
        return -1;
    }

    #[expect(
        clippy::cast_sign_loss,
        reason = "child_index is checked to be non-negative"
    )]
    let index = child_index as usize;

    // SAFETY: caller keeps `sup` live through this metadata read.
    let guard = unsafe { &(*sup).roster }.lock_or_recover();
    // SAFETY: the guard protects this scoped roster access.
    let s = &*guard;
    if index >= s.child_count {
        return -1;
    }

    s.child_specs[index].circuit_breaker.state
}

// ---------------------------------------------------------------------------
// Dynamic Supervision — Add/Remove Children at Runtime
// ---------------------------------------------------------------------------

/// A native coroutine observes one stable role without blocking the driver.
/// Stable identities survive suspension; allocation pins cover only a readiness
/// check so an idle observer cannot prevent supervisor teardown.
pub struct HewNativeRestartWait {
    owner: crate::lifetime::local_handles::HewLocalPidId,
    slot: u32,
    nested: bool,
    waker: Arc<crate::wake::OwnedWaker>,
}

impl std::fmt::Debug for HewNativeRestartWait {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("HewNativeRestartWait")
            .field("owner", &self.owner)
            .field("slot", &self.slot)
            .field("nested", &self.nested)
            .finish_non_exhaustive()
    }
}

/// Register before the caller checks readiness, closing the gap between a
/// restart publication and coroutine suspension.
///
/// # Safety
/// `waker` obeys the retained native wake contract.
#[no_mangle]
pub unsafe extern "C" fn hew_supervisor_native_restart_wait_new(
    owner: crate::lifetime::local_handles::HewLocalPidId,
    slot: u32,
    role_kind: c_int,
    waker: *const crate::wake::HewWaker,
) -> *mut HewNativeRestartWait {
    cabi_guard!(waker.is_null(), ptr::null_mut());
    // SAFETY: the caller keeps its wake descriptor live during retention.
    let waker = Arc::new(unsafe { crate::wake::OwnedWaker::retain(&*waker) });
    if let Some(pin) = role_path(owner)
        .and_then(|(root, _)| crate::lifetime::local_handles::pin_current_supervisor(root))
    {
        // Register before the first readiness check. A parent publishes its
        // replacement on this root even if the nested owner has retired.
        // SAFETY: the root pin retains the supervisor through registration.
        unsafe { &(*pin.supervisor()).native_restart_wakers }.register(&waker);
    }
    Box::into_raw(Box::new(HewNativeRestartWait {
        owner,
        slot,
        nested: role_kind == ROLE_KIND_SUPERVISOR,
        waker,
    }))
}

/// Wait for the stable role carried by an ordinary actor handle.
/// Direct handles have no replacement and complete immediately.
/// # Safety
/// `waker` obeys the retained native wake contract.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_restart_wait_new(
    token: crate::lifetime::local_handles::HewLocalPidId,
    waker: *const crate::wake::HewWaker,
) -> *mut HewNativeRestartWait {
    use crate::lifetime::local_handles::{
        current_actor_role_owner_slot, HewLocalPidId, SupervisorRoleKind,
    };
    cabi_guard!(waker.is_null(), ptr::null_mut());
    let (owner, slot, kind) = current_actor_role_owner_slot(token).unwrap_or((
        HewLocalPidId::INVALID,
        0,
        SupervisorRoleKind::Actor,
    ));
    // SAFETY: the caller retains the forwarded descriptor through registration.
    unsafe {
        hew_supervisor_native_restart_wait_new(
            owner,
            slot,
            if kind == SupervisorRoleKind::Supervisor {
                ROLE_KIND_SUPERVISOR
            } else {
                ROLE_KIND_ACTOR
            },
            waker,
        )
    }
}

/// Return 0 while the selected role is returning or its ending occupant still
/// holds the slot, or 1 once its ruling is `Live` or a settled `Gone`.
///
/// A turn of an actor that a group restart is stopping cannot wait for a
/// role the same group restart takes: that role returns only after the stop
/// finishes. The actor is cut at once instead, as it would be when its
/// `stop:` bound passed.
///
/// # Safety
/// `wait` remains live and uniquely owned by the caller.
#[no_mangle]
pub unsafe extern "C" fn hew_supervisor_native_restart_wait_poll(
    wait: *const HewNativeRestartWait,
) -> c_int {
    cabi_guard!(wait.is_null(), 1);
    // SAFETY: the caller owns the wait until it is freed.
    let wait = unsafe { &*wait };
    let read = read_role(wait.owner, wait.slot, wait.nested, Some(&wait.waker));
    match read.ruling {
        Ruling::Live => return 1,
        // A role that is not coming back settles once its ending occupant
        // has left the slot and the supervisor has ruled on that end.
        Ruling::Gone(_) => return c_int::from(read.occupant.is_none()),
        Ruling::Returning(_) => {}
    }
    if let Some(owner) = restart_wait_on_own_stop(wait) {
        // SAFETY: the pin keeps the owning actor live.
        unsafe { actor::begin_end(owner.as_ptr(), crate::actor_native::EndCause::OwnStop) };
    }
    0
}

/// The actor owning the running work, when a group restart stopping it takes
/// the role `wait` observes, at any supervisor on the role's path.
fn restart_wait_on_own_stop(
    wait: &HewNativeRestartWait,
) -> Option<crate::lifetime::live_actors::ActorPin> {
    let (owner, groups) = super::current_stop_groups()?;
    let (root, path) = role_path(wait.owner)?;
    let root_pin = crate::lifetime::local_handles::pin_current_supervisor(root)?;
    let mut sup = root_pin.supervisor();
    let mut owner_pins = Vec::with_capacity(path.len());
    for (role, slot) in path {
        if groups.iter().any(|group| group.takes(sup, slot, true)) {
            return Some(owner);
        }
        let pin = crate::lifetime::local_handles::pin_current_supervisor(role)?;
        sup = pin.supervisor();
        owner_pins.push(pin);
    }
    groups
        .iter()
        .any(|group| group.takes(sup, wait.slot, wait.nested))
        .then_some(owner)
}

/// The roles of `sup` a crash is still pending under. An armed delayed restart
/// whose role a group restart has replaced since is not: its timer is
/// absorbed when it fires.
fn pending_fault_roles(sup: *mut HewSupervisor) -> Vec<RoleKey> {
    // SAFETY: the caller's pin retains `sup`; its identity is immutable.
    let faults = crate::exit_status::unsettled_fault_roles(unsafe { (*sup).local_pid_id });
    if !faults.iter().any(|(_, armed)| *armed) {
        return faults.into_iter().map(|(role, _)| role).collect();
    }
    // SAFETY: the caller's pin retains `sup` and its roster.
    let roster = unsafe { &(*sup).roster }.lock_or_recover();
    let replaced = |role: RoleKey| {
        let slot = role.slot as usize;
        if role.nested {
            roster
                .child_supervisor_specs
                .get(slot)
                .and_then(Option::as_ref)
                .is_some_and(|spec| spec.backoff.replaced_since_armed())
        } else {
            roster
                .child_specs
                .get(slot)
                .is_some_and(|spec| spec.backoff.replaced_since_armed())
        }
    };
    faults
        .into_iter()
        .filter(|(role, armed)| !armed || !replaced(*role))
        .map(|(role, _)| role)
        .collect()
}

/// Whether a sibling's crash still awaiting its supervisor's ruling will
/// restart the role at `slot` with it: any sibling's under `one_for_all`, an
/// earlier sibling's under `rest_for_one`. The ruling may still decline, and
/// settling it wakes the restart waiters to read the role again.
fn sibling_fault_restarts_role(
    sup: *mut HewSupervisor,
    roster: &SupervisorRoster,
    faulted: &[RoleKey],
    slot: u32,
    nested: bool,
) -> bool {
    // SAFETY: the caller's pin retains `sup`; the strategy is immutable.
    let strategy = unsafe { (*sup).strategy };
    if strategy == STRATEGY_ONE_FOR_ONE || strategy == STRATEGY_SIMPLE_ONE_FOR_ONE {
        return false;
    }
    if faulted
        .iter()
        .all(|role| role.slot == slot && role.nested == nested)
    {
        return false;
    }
    let Some(waited) = restart::strategy_role_at(roster, slot, nested) else {
        return false;
    };
    let roles = restart::strategy_roles(roster);
    faulted
        .iter()
        .filter(|role| role.slot != slot || role.nested != nested)
        .filter_map(|role| restart::strategy_role_at(roster, role.slot, role.nested))
        .any(|failed| {
            super::restart_policy::choose_roles(roles.iter().copied(), strategy, failed)
                .contains(&waited)
        })
}

/// Detach a native restart observer, releasing its retained wake.
///
/// # Safety
/// The caller transfers its unique wait owner.
#[no_mangle]
pub unsafe extern "C" fn hew_supervisor_native_restart_wait_free(wait: *mut HewNativeRestartWait) {
    cabi_guard!(wait.is_null());
    // SAFETY: the caller relinquishes the unique owner.
    drop(unsafe { Box::from_raw(wait) });
}

// ── Restart observation (deterministic testing) ─────────────────────────────

/// Block until the supervisor's restart epoch reaches at least `target`, or
/// `timeout_ms` milliseconds elapse.
///
/// Returns the current epoch on success, or `0` on timeout. The epoch starts at
/// 0 when the supervisor is constructed, counts completed restart cycles
/// (including the cycle that exhausts the budget), and never resets.
///
/// Test-support only — reads the same `restart_epoch` counter/Condvar the
/// contextless blocking `await_restart` path
/// uses for restart completion. It is not part of the C ABI: no
/// `#[no_mangle]`, no entry in `scripts/cabi-surface.json` or
/// `scripts/runtime-export-classification.toml`. Callers are Rust test code in
/// this workspace (`hew-runtime/tests/*.rs`, this module's own unit tests),
/// never generated or native code.
///
/// # Safety
///
/// `sup` must be a valid pointer returned by [`hew_supervisor_new`].
#[doc(hidden)]
pub unsafe fn test_wait_for_restart(
    sup: *mut HewSupervisor,
    target: usize,
    timeout_ms: u64,
) -> usize {
    let target = u64::try_from(target).unwrap_or(u64::MAX);
    // SAFETY: the caller keeps the allocation live for the whole wait.
    let (lock, cv) = unsafe { &(*sup).restart_epoch };
    let timeout = std::time::Duration::from_millis(timeout_ms);
    let deadline = std::time::Instant::now() + timeout;
    let mut count = lock.lock_or_recover();
    while *count < target {
        let remaining = deadline.saturating_duration_since(std::time::Instant::now());
        if remaining.is_zero() {
            return 0;
        }
        let (guard, wait_result) = cv.wait_timeout_or_recover(count, remaining);
        count = guard;
        if wait_result.timed_out() && *count < target {
            return 0;
        }
    }
    usize::try_from(*count).unwrap_or(usize::MAX)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn native_restart_wait_entry_points_fail_closed_on_null() {
        // SAFETY: guarded C-ABI entry points accept null safely.
        unsafe {
            assert!(hew_supervisor_native_restart_wait_new(
                crate::lifetime::local_handles::HewLocalPidId::INVALID,
                0,
                0,
                ptr::null(),
            )
            .is_null());
            assert!(hew_actor_restart_wait_new(
                crate::lifetime::local_handles::HewLocalPidId::INVALID,
                ptr::null(),
            )
            .is_null());
            assert_eq!(hew_supervisor_native_restart_wait_poll(ptr::null()), 1);
            hew_supervisor_native_restart_wait_free(ptr::null_mut());
        }
    }
}

// ---------------------------------------------------------------------------
// Pool slot substrate — Phase 2.0.b
// ---------------------------------------------------------------------------
