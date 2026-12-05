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

/// Whether `sup` is shutting down: cancelled, or no longer running once its
/// construction has finished.
///
/// # Safety
///
/// The caller must hold a supervisor pin keeping `sup` live.
unsafe fn supervisor_shutting_down(sup: *mut HewSupervisor) -> bool {
    // SAFETY: the caller's pin keeps `sup` live for these atomic reads.
    unsafe {
        (*sup).cancelled.load(Ordering::Acquire)
            || ((*sup).running.load(Ordering::Acquire) == 0
                && !(*sup).constructing.load(Ordering::Acquire))
    }
}

/// Whether `slot` on `sup` is currently restarting (or its occupant has just
/// ended and is eligible for restart before the supervisor dispatches its
/// exit event).
///
/// # Safety
///
/// The caller must hold a supervisor pin keeping `sup` live.
unsafe fn supervisor_child_slot_is_restarting(sup: *mut HewSupervisor, slot: u32) -> bool {
    // SAFETY: the caller's pin keeps `sup` live.
    if unsafe { supervisor_shutting_down(sup) } {
        return false;
    }
    // SAFETY: caller holds a pin retaining `sup` and its roster.
    let guard = unsafe { &(*sup).roster }.lock_or_recover();
    let s = &*guard;
    // Re-check shutdown under `roster`.
    // SAFETY: the caller's pin keeps `sup` live.
    if unsafe { supervisor_shutting_down(sup) } {
        return false;
    }
    let i = slot as usize;
    if i >= s.child_count {
        return false;
    }
    let child = s.children.get(i).copied().unwrap_or(ptr::null_mut());
    if child.is_null() {
        return child_slot_reason_is_restarting(classify_null_child_slot(s, i).reason);
    }
    // The slot still points at the ending incarnation while its exit event
    // is in flight to `supervisor_sys_dispatch`. Report restarting only when
    // the child is eligible for a restart (or escalation to a live parent).
    let spec = &s.child_specs[i];
    // SAFETY: `roster` keeps the non-null child allocation live.
    let actor = unsafe { &*child };
    let end = crate::actor::end_in_flight(actor);
    let native_action = actor
        .native
        .as_ref()
        .and_then(crate::actor_native::NativeActor::crash_action);
    // SAFETY: the caller's pin retains `sup`.
    unsafe { role_returns(sup, s, spec, end, native_action) }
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

/// Whether `token` names a supervised actor role that is currently restarting
/// (including backoff delay, circuit-breaker cooldown, or an ancestor nested
/// supervisor restart) rather than permanently dead.
///
/// Direct actor handles (not supervisor roles) always return `false`.
pub(crate) fn actor_role_is_restarting(
    token: crate::lifetime::local_handles::HewLocalPidId,
) -> bool {
    use crate::lifetime::local_handles::{
        current_actor_role_owner_slot, pin_current_supervisor, SupervisorRoleKind,
    };
    let Some((owner, slot, kind)) = current_actor_role_owner_slot(token) else {
        return false;
    };
    if kind != SupervisorRoleKind::Actor {
        return false;
    }
    let mut root = owner;
    let mut owner_path = Vec::new();
    while let Some((parent, parent_slot, parent_kind)) = current_actor_role_owner_slot(root) {
        if parent_kind != SupervisorRoleKind::Supervisor {
            return false;
        }
        owner_path.push((root, parent_slot));
        root = parent;
    }
    owner_path.reverse();
    let Some(root_pin) = pin_current_supervisor(root) else {
        return false;
    };
    let mut sup = root_pin.supervisor();
    let mut owner_pins = Vec::with_capacity(owner_path.len());
    let mut current_role = None;
    for (role, parent_slot) in &owner_path {
        // SAFETY: `root_pin` or the previous `owner_pin` retains `sup`.
        let current = unsafe { hew_supervisor_nested_get(sup, *parent_slot) };
        if !restart_wait_owner_is_current(current_role, sup) {
            return true;
        }
        if current.tag == 1 {
            return true;
        }
        if current.tag == 2 {
            return current_role.is_some() && restart_wait_owner_ending(sup);
        }
        let Some(pin) = pin_current_supervisor(*role) else {
            return true;
        };
        sup = pin.supervisor();
        owner_pins.push(pin);
        current_role = Some(*role);
    }
    if !restart_wait_owner_is_current(current_role, sup) {
        return true;
    }
    // SAFETY: `root_pin` or the last `owner_pin` retains `sup`.
    if unsafe { supervisor_child_slot_is_restarting(sup, slot) } {
        return true;
    }
    // If a nested owner is shutting down (e.g. escalating), its live parent
    // still owns the restart ruling.
    !owner_path.is_empty() && restart_wait_owner_ending(sup)
}

/// Whether the role `token` names comes back after `ended`, the incarnation
/// that held it, ended: the role is restarting, or a later incarnation already
/// holds it. An actor's own token names no role and never comes back.
pub(crate) fn role_returns_after(
    token: crate::lifetime::local_handles::HewLocalPidId,
    ended: ActorIncarnation,
) -> bool {
    use crate::lifetime::local_handles::{current_actor_role_owner_slot, SupervisorRoleKind};
    if actor_role_is_restarting(token) {
        return true;
    }
    let Some((owner, slot, kind)) = current_actor_role_owner_slot(token) else {
        return false;
    };
    kind == SupervisorRoleKind::Actor
        && role_slot(owner, slot).is_ok_and(|current| current != ended)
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

/// Read one stable-role slot in one `roster` critical section: its occupant,
/// or the classified reason it has none with the child that last held it. A
/// supervisor that is shutting down names the child it holds, or once its
/// role ends are recorded, the child they name; so does one under an ancestor
/// that is shutting down, which takes the role with it. An owner the role path
/// no longer reaches answers with the child [`last_role_occupant`] finds.
fn role_slot(
    token: crate::lifetime::local_handles::HewLocalPidId,
    key: u32,
) -> Result<ActorIncarnation, (u8, Option<LastOccupant>)> {
    let Some(pin) = crate::lifetime::local_handles::pin_current_supervisor(token) else {
        return Err((
            ChildSlotReason::SupervisorShutdown as u8,
            last_role_occupant(token, key),
        ));
    };
    let sup = pin.supervisor();
    let ancestor_ending = role_ancestor_ending(token);

    // SAFETY: the stable-identity pin keeps `sup` live through this lookup.
    let guard = unsafe { &(*sup).roster }.lock_or_recover();
    // SAFETY: the guard protects this scoped child/spec roster access.
    let s = &*guard;
    let i = key as usize;

    // Check shutdown under the lock: the supervisor can be cancelled at any
    // point before it is acquired.
    // SAFETY: the stable-identity pin keeps `sup` live.
    let shutting_down = unsafe { supervisor_shutting_down(sup) };
    if ancestor_ending || shutting_down {
        // Teardown records the role ends under this lock before it takes any
        // child, so once they are set they name the child this role held.
        // SAFETY: the stable-identity pin keeps the allocation live.
        let last = unsafe { (*sup).role_ends.get() }.map_or_else(
            || s.last_occupant(i),
            |ends| ends.actors.get(i).cloned().flatten(),
        );
        return Err((ChildSlotReason::SupervisorShutdown as u8, last));
    }

    if i >= s.child_count {
        return Err((ChildSlotReason::UnknownSlot as u8, None));
    }

    let child = s.children.get(i).copied().unwrap_or(ptr::null_mut());
    if child.is_null() {
        // Mid-restart (Transient) or permanently dead: refuse rather than
        // guess a future incarnation. Nothing was enqueued; the refusal
        // carries the classified slot state (the tag semantics the lookup
        // ABIs expose) so a Dead slot is never conflated with a Transient
        // one at the diagnostic surface.
        return Err((classify_null_child_slot(s, i).reason, s.last_occupant(i)));
    }

    #[cfg(test)]
    fire_role_ask_submit_gap_hook();

    // SAFETY: `child` is the slot's live incarnation and cannot be replaced or
    // reclaimed while `roster` is held; only its incarnation is copied out — no
    // pointer crosses the lock boundary.
    Ok(unsafe { ActorIncarnation::of(child) })
}

/// Whether a supervisor above the nested supervisor `owner` on its role path
/// gave up, is stopping or has ended.
fn role_ancestor_ending(owner: crate::lifetime::local_handles::HewLocalPidId) -> bool {
    use crate::lifetime::local_handles::{
        current_actor_role_owner_slot, pin_current_supervisor, SupervisorRoleKind,
    };
    let mut role = owner;
    while let Some((parent, _, kind)) = current_actor_role_owner_slot(role) {
        if kind != SupervisorRoleKind::Supervisor {
            return false;
        }
        let Some(pin) = pin_current_supervisor(parent) else {
            return true;
        };
        // SAFETY: the pin keeps the ancestor live.
        if unsafe { supervisor_shutting_down(pin.supervisor()) } {
            return true;
        }
        role = parent;
    }
    false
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
    !unsafe { supervisor_shutting_down(sup) }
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
    if unsafe { supervisor_shutting_down(sup) } {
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
    // Nothing was admitted because the pin refused before enqueueing, so classify restarting vs dead from the live slot.
    let restarting =
        crate::lifetime::local_handles::pin_current_supervisor(token).is_some_and(|pin| {
            // SAFETY: `pin` retains the supervisor for this slot check.
            unsafe { supervisor_child_slot_is_restarting(pin.supervisor(), key) }
        });
    let error = if restarting {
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
    if unsafe { supervisor_shutting_down(sup) } {
        return ChildLookupResult::dead(ChildSlotReason::SupervisorShutdown);
    }

    let i = key as usize;
    // The pointer, its stable token and the spec are one parallel-roster entry
    // protected by `roster`; restart, nested stop, and public lookup cannot
    // observe different generations of the triple. The roster is released
    // before the token is pinned, so no roster/handle-registry nesting.
    let entry = {
        // SAFETY: caller keeps `sup` live through this nested-roster lookup.
        let guard = unsafe { &(*sup).roster }.lock_or_recover();
        // SAFETY: the guard protects this scoped parallel-roster access.
        let s = &*guard;
        debug_assert_eq!(s.child_supervisors.len(), s.child_supervisor_tokens.len());
        if i >= s.child_supervisors.len() {
            return ChildLookupResult::dead(ChildSlotReason::UnknownSlot);
        }
        let spent = s
            .child_supervisor_specs
            .get(i)
            .and_then(Option::as_ref)
            .is_some_and(|spec| spec.spent);
        (s.child_supervisors[i], s.child_supervisor_tokens[i], spent)
    };
    let (child_sup, token, spent) = entry;

    if crate::lifetime::local_handles::pin_current_supervisor(token)
        .is_some_and(|pin| pin.supervisor() == child_sup)
    {
        // Reinterpret the supervisor pointer as HewActor* for the shared
        // result struct. Codegen reconstructs the *mut HewSupervisor at the
        // typed call site. The cast is a bit-pattern reinterpretation only;
        // neither type is read through at this point.
        // SAFETY: cast is a pointer-size-preserving reinterpretation; the
        // MIR call site at the dotted-access lowering casts back to
        // *mut HewSupervisor before dereferencing.
        return ChildLookupResult::live(child_sup.cast::<HewActor>());
    }

    if spent {
        return ChildLookupResult::dead(ChildSlotReason::SupervisorShutdown);
    }
    // Empty or retired slot — the child supervisor is being restarted, was
    // never started, or its occupant is already retired.
    ChildLookupResult::transient(ChildSlotReason::Restarting)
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

/// Whether a selected role still holds a running incarnation. The roster and
/// local-handle pin keep the actor or nested supervisor live during the read.
fn role_holds_running_incarnation(sup: *mut HewSupervisor, key: u32, nested: bool) -> bool {
    let index = key as usize;
    if nested {
        let entry = {
            // SAFETY: the caller keeps `sup` live for this lookup.
            let roster = unsafe { &(*sup).roster }.lock_or_recover();
            roster
                .child_supervisors
                .get(index)
                .copied()
                .zip(roster.child_supervisor_tokens.get(index).copied())
        };
        let Some((child, token)) = entry else {
            return false;
        };
        let Some(pin) = crate::lifetime::local_handles::pin_current_supervisor(token) else {
            return false;
        };
        if pin.supervisor() != child {
            return false;
        }
        // SAFETY: the pin holds this nested supervisor's allocation live.
        unsafe {
            !(*child).cancelled.load(Ordering::Acquire)
                && (*child).running.load(Ordering::Acquire) != 0
        }
    } else {
        // SAFETY: the caller keeps `sup` live for this lookup.
        let roster = unsafe { &(*sup).roster }.lock_or_recover();
        let Some(child) = roster.children.get(index).copied() else {
            return false;
        };
        if child.is_null() {
            return false;
        }
        // SAFETY: the roster guard owns this child and its mailbox.
        let actor = unsafe { &*child };
        let state = actor.actor_state.load(Ordering::Acquire);
        let running = [
            HewActorState::Idle,
            HewActorState::Runnable,
            HewActorState::Running,
            HewActorState::Suspended,
            HewActorState::Constructing,
        ]
        .iter()
        .any(|candidate| state == *candidate as i32);
        // Cancellation and crash fallback can wake the caller before terminal
        // publication opens the role's fault record. That ending incarnation
        // cannot satisfy a restart observer, even while its pointer is live.
        running
            && actor.pending_external_trap_code.load(Ordering::Acquire) == 0
            // SAFETY: the roster guard retains the child and its mailbox.
            && !unsafe { mailbox::mailbox_is_closed(actor.mailbox.cast()) }
    }
}

/// A native coroutine observes one stable role without blocking the driver.
/// Stable identities survive suspension; allocation pins cover only a readiness
/// check so an idle observer cannot prevent supervisor teardown.
pub struct HewNativeRestartWait {
    root: crate::lifetime::local_handles::HewLocalPidId,
    /// Stable supervisor-role tokens and their slots, from root to owner.
    owner_path: Vec<(crate::lifetime::local_handles::HewLocalPidId, u32)>,
    slot: u32,
    nested: bool,
    waker: Arc<crate::wake::OwnedWaker>,
}

impl std::fmt::Debug for HewNativeRestartWait {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("HewNativeRestartWait")
            .field("root", &self.root)
            .field("owner_depth", &self.owner_path.len())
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
    let mut root = owner;
    let mut owner_path = Vec::new();
    while let Some((parent, parent_slot, kind)) =
        crate::lifetime::local_handles::current_actor_role_owner_slot(root)
    {
        if kind != crate::lifetime::local_handles::SupervisorRoleKind::Supervisor {
            root = crate::lifetime::local_handles::HewLocalPidId::INVALID;
            break;
        }
        owner_path.push((root, parent_slot));
        root = parent;
    }
    owner_path.reverse();
    let root_pin = crate::lifetime::local_handles::pin_current_supervisor(root);
    if let Some(pin) = &root_pin {
        // Register before the first readiness check. A parent publishes its
        // replacement on this root even if the nested owner has retired.
        // SAFETY: the root pin retains the supervisor through registration.
        unsafe { &(*pin.supervisor()).native_restart_wakers }.register(&waker);
    }
    Box::into_raw(Box::new(HewNativeRestartWait {
        root,
        owner_path,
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

/// Return 0 while the selected role is transient, or 1 when it has a live
/// incarnation without a pending fault or is permanently dead.
///
/// A turn of an actor that a group restart is stopping cannot wait for a
/// role the same group restart takes: that role returns only after the stop
/// finishes. The actor terminates at once instead, as it would when its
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
    if restart_wait_ready(wait) {
        return 1;
    }
    if let Some(owner) = restart_wait_on_own_stop(wait) {
        // SAFETY: the pin keeps the owning actor live.
        unsafe { actor::hew_actor_terminate(owner.as_ptr()) };
    }
    0
}

/// Whether the role `wait` observes has a live incarnation without a pending
/// fault, or is permanently dead.
fn restart_wait_ready(wait: &HewNativeRestartWait) -> bool {
    let Some(root_pin) = crate::lifetime::local_handles::pin_current_supervisor(wait.root) else {
        return true;
    };
    let mut sup = root_pin.supervisor();
    let mut owner_pins = Vec::with_capacity(wait.owner_path.len());
    let mut current_role = None;
    for (role, slot) in &wait.owner_path {
        // Register at every current ancestor before inspecting its child.
        // When this ancestor is replaced, its parent registration wakes us;
        // when its own child changes, this registration wakes us.
        // SAFETY: root_pin or owner_pin retains this supervisor.
        unsafe { &(*sup).native_restart_wakers }.register(&wait.waker);
        // SAFETY: root_pin or owner_pin retains this supervisor.
        let current = unsafe { hew_supervisor_nested_get(sup, *slot) };
        if !restart_wait_owner_is_current(current_role, sup) {
            return false;
        }
        if current.tag != 0 {
            // A closing nested owner is an old incarnation. Its parent still
            // owns the role ruling; only a live owner's spent slot is final.
            return current.tag == 2 && (current_role.is_none() || !restart_wait_owner_ending(sup));
        }
        // A sibling's crash under a group strategy replaces this nested
        // owner, and with it the role below.
        if sibling_fault_restarts_role(sup, &pending_fault_roles(sup), *slot, true) {
            return false;
        }
        let Some(pin) = crate::lifetime::local_handles::pin_current_supervisor(*role) else {
            return false;
        };
        sup = pin.supervisor();
        owner_pins.push(pin);
        current_role = Some(*role);
    }
    // Register the current leaf owner before checking its role. This also
    // covers a replacement that happened between registration and traversal.
    // SAFETY: root_pin or owner_pin retains this supervisor.
    unsafe { &(*sup).native_restart_wakers }.register(&wait.waker);
    // SAFETY: root_pin or owner_pin retains the supervisor for this lookup.
    let current = unsafe {
        if wait.nested {
            hew_supervisor_nested_get(sup, wait.slot)
        } else {
            hew_supervisor_child_get(sup, wait.slot)
        }
    };
    if !restart_wait_owner_is_current(current_role, sup) {
        return false;
    }
    if current.tag == 2 {
        return wait.owner_path.is_empty() || !restart_wait_owner_ending(sup);
    }
    if current.tag != 0 {
        return false;
    }
    // SAFETY: root_pin or owner_pin retains this supervisor and its identity.
    let owner = unsafe { (*sup).local_pid_id };
    let role = RoleKey {
        owner,
        slot: wait.slot,
        nested: wait.nested,
    };
    if !role_holds_running_incarnation(sup, wait.slot, wait.nested) {
        return false;
    }
    let pending = pending_fault_roles(sup);
    !pending.contains(&role) && !sibling_fault_restarts_role(sup, &pending, wait.slot, wait.nested)
}

/// The actor owning the running work, when a group restart stopping it takes
/// the role `wait` observes, at any supervisor on the role's path.
fn restart_wait_on_own_stop(
    wait: &HewNativeRestartWait,
) -> Option<crate::lifetime::live_actors::ActorPin> {
    let (owner, groups) = super::current_stop_groups()?;
    let root_pin = crate::lifetime::local_handles::pin_current_supervisor(wait.root)?;
    let mut sup = root_pin.supervisor();
    let mut owner_pins = Vec::with_capacity(wait.owner_path.len());
    for (role, slot) in &wait.owner_path {
        if groups.iter().any(|group| group.takes(sup, *slot, true)) {
            return Some(owner);
        }
        let pin = crate::lifetime::local_handles::pin_current_supervisor(*role)?;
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
    // SAFETY: the caller's pin retains `sup` and its roster.
    let roster = unsafe { &(*sup).roster }.lock_or_recover();
    let Some(waited) = restart::strategy_role_at(&roster, slot, nested) else {
        return false;
    };
    let roles = restart::strategy_roles(&roster);
    faulted
        .iter()
        .filter(|role| role.slot != slot || role.nested != nested)
        .filter_map(|role| restart::strategy_role_at(&roster, role.slot, role.nested))
        .any(|failed| {
            super::restart_policy::choose_roles(roles.iter().copied(), strategy, failed)
                .contains(&waited)
        })
}

fn restart_wait_owner_ending(sup: *mut HewSupervisor) -> bool {
    // SAFETY: the caller holds a supervisor pin through both atomic reads.
    unsafe {
        (*sup).cancelled.load(Ordering::Acquire) || (*sup).running.load(Ordering::Acquire) == 0
    }
}

fn restart_wait_owner_is_current(
    role: Option<crate::lifetime::local_handles::HewLocalPidId>,
    sup: *mut HewSupervisor,
) -> bool {
    role.is_none_or(|role| {
        crate::lifetime::local_handles::pin_current_supervisor(role)
            .is_some_and(|pin| pin.supervisor() == sup)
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
