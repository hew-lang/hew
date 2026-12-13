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

/// Whether `sup` is ending: it, or any supervisor above it, has begun to stop
/// (spec 5.10.3, rule 2), as its role book records.
///
/// # Safety
///
/// The caller must hold a supervisor pin keeping `sup` live. A nested
/// supervisor's parent outlives it.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) unsafe fn supervisor_ending(sup: *mut HewSupervisor) -> bool {
    let mut current = sup;
    while !current.is_null() {
        // SAFETY: `sup` is pinned and each parent outlives its children.
        if unsafe { &(*current).book }.ending().is_some() {
            return true;
        }
        // SAFETY: as above; `parent` is immutable after registration.
        current = unsafe { (*current).parent };
    }
    false
}

/// The effective and own ruling of `slot` under `sup`, read from the books on
/// its path: a hop overrides the role's own ruling when its owner is ending or
/// its nested role is being replaced or will not come back.
///
/// # Safety
///
/// The caller keeps `sup` live; each parent outlives its children.
pub(super) unsafe fn ruling_at(sup: *mut HewSupervisor, slot: Slot) -> (Ruling, Ruling) {
    // SAFETY: forwarded from the caller.
    let own = unsafe { &(*sup).book }
        .read(|roles| roles.get(slot).map(role_book::RoleState::own))
        .unwrap_or(Ruling::Gone(ChildSlotReason::UnknownSlot));
    let mut over = None;
    let mut current = sup;
    while !current.is_null() {
        // SAFETY: as above; the links are immutable after registration.
        let (book, parent, index) = unsafe {
            (
                &(*current).book,
                (*current).parent,
                (*current).index_in_parent,
            )
        };
        over = book.ending().or(over);
        if !parent.is_null() {
            let hop = u32::try_from(index).ok().and_then(|index| {
                // SAFETY: the parent outlives `current`.
                unsafe { &(*parent).book }.read(|roles| {
                    roles
                        .get(Slot::nested(index))
                        .and_then(role_book::RoleState::passes_down)
                })
            });
            over = hop.or(over);
        }
        current = parent;
    }
    (over.unwrap_or(own), own)
}

/// Read the role `slot` under `owner` (a nested role when `nested`) from the
/// books on its path. `waker`, when given, is registered on each of them.
fn read_role(
    owner: crate::lifetime::local_handles::HewLocalPidId,
    slot: u32,
    nested: bool,
    waker: Option<&Arc<crate::wake::OwnedWaker>>,
) -> Result<RoleView, Ruling> {
    let (root, path) = crate::lifetime::local_handles::current_role_path(owner)
        .ok_or(Ruling::Gone(ChildSlotReason::SupervisorShutdown))?;
    role_book::view(
        &root.book,
        root.token,
        &path,
        Slot {
            index: slot,
            nested,
        },
        waker,
    )
    .ok_or(Ruling::Gone(ChildSlotReason::UnknownSlot))
}

/// Read role `slot` under `owner` for an observer, registering `waker` on
/// every book on its path.
pub(crate) fn role_view(
    owner: crate::lifetime::local_handles::HewLocalPidId,
    slot: u32,
    nested: bool,
    waker: Option<&Arc<crate::wake::OwnedWaker>>,
) -> Option<RoleView> {
    read_role(owner, slot, nested, waker).ok()
}

/// Classify actor role `key` of `sup` for the raw lookup ABIs, by its
/// ruling, with the allocation of a running occupant.
///
/// # Safety
///
/// The caller keeps `sup` live and holds its roster through use of the occupant.
pub(super) unsafe fn actor_slot_lookup(
    sup: *mut HewSupervisor,
    roster: &SupervisorRoster,
    key: u32,
) -> (Ruling, *mut HewActor) {
    if key as usize >= roster.child_count {
        return (Ruling::Gone(ChildSlotReason::UnknownSlot), ptr::null_mut());
    }
    #[cfg(test)]
    fire_role_ask_submit_gap_hook();
    let child = roster
        .children
        .get(key as usize)
        .copied()
        .unwrap_or(ptr::null_mut());
    // SAFETY: forwarded from the caller.
    let (ruling, own) = unsafe { ruling_at(sup, Slot::actor(key)) };
    if own == Ruling::Live && !child.is_null() {
        (Ruling::Live, child)
    } else {
        (
            if ruling == Ruling::Live {
                Ruling::Returning(ChildSlotReason::Restarting)
            } else {
                ruling
            },
            ptr::null_mut(),
        )
    }
}

/// The ruling of the role `owner` and `slot` name.
#[cfg(all(test, not(target_arch = "wasm32")))]
pub(crate) fn role_ruling(
    owner: crate::lifetime::local_handles::HewLocalPidId,
    slot: u32,
    nested: bool,
) -> Ruling {
    read_role(owner, slot, nested, None).map_or_else(|ruling| ruling, |view| view.ruling)
}

/// The ruling of the actor role `token` names, with the incarnation in its
/// slot. A direct actor handle names no
/// role: its actor reads as `Gone` once it ends.
pub(crate) fn actor_role_ruling(
    token: crate::lifetime::local_handles::HewLocalPidId,
) -> (Ruling, Option<ActorIncarnation>) {
    use crate::lifetime::local_handles::{current_actor_role_owner_slot, SupervisorRoleKind};
    match current_actor_role_owner_slot(token) {
        Some((owner, slot, SupervisorRoleKind::Actor)) => match read_role(owner, slot, false, None)
        {
            Ok(view) => (view.ruling, live_occupant(&view)),
            Err(ruling) => (ruling, None),
        },
        _ => (Ruling::Gone(ChildSlotReason::SupervisorShutdown), None),
    }
}

/// Whether a request that `refused` turned away (`None` when the role's slot
/// held no incarnation) meets its role restarting (spec 5.10.3): the role
/// returns, or another incarnation than the one that refused already holds
/// it. The refusal is classified by the incarnation, not by the ruling alone,
/// since a replacement published after the refusal reads `Live`. A refusal by
/// the live occupant itself, a gone role, or an actor's own handle is `Dead`.
pub(crate) fn actor_role_refusal_restarts(
    token: crate::lifetime::local_handles::HewLocalPidId,
    refused: Option<ActorIncarnation>,
) -> bool {
    refusal_restarts(actor_role_ruling(token), refused)
}

fn refusal_restarts(
    (ruling, current): (Ruling, Option<ActorIncarnation>),
    refused: Option<ActorIncarnation>,
) -> bool {
    match ruling {
        Ruling::Returning(_) => true,
        Ruling::Live => current.is_none() || current != refused,
        Ruling::Gone(_) => false,
    }
}

/// The incarnation in a role's slot. It serves until its own end begins,
/// whatever the ruling: its admission decides, and a refusal is answered by
/// the ruling.
fn live_occupant(view: &RoleView) -> Option<ActorIncarnation> {
    view.occupant.as_ref().and_then(Occupant::actor)
}

/// Resolve the CURRENT incarnation of a stable-role slot, with every refusal
/// classified by the role's ruling (see [`role_ask_refuse`]).
///
/// This is phase one of the owner-scoped role ask. Phase two submits under a
/// pin on the returned incarnation (`with_live_incarnation`), the same
/// liveness protocol every send uses: the pin guarantees the allocation
/// outlives the submission, and a retirement that lands between the phases
/// fails CLOSED instead of touching reclaimed storage. A restart between the
/// phases gives the replacement a different id, so phase two refuses closed
/// rather than delivering to it.
#[cfg(not(target_arch = "wasm32"))]
fn role_resolve_current_child(
    token: crate::lifetime::local_handles::HewLocalPidId,
    key: u32,
    record_ask_error: bool,
) -> Result<ActorIncarnation, i32> {
    role_slot(token, key).map_err(|reason| role_refuse(reason, key, record_ask_error))
}

/// Read one stable-role slot: its occupant, or the classified ruling it
/// answers when the slot is vacant.
fn role_slot(
    token: crate::lifetime::local_handles::HewLocalPidId,
    key: u32,
) -> Result<ActorIncarnation, u8> {
    let view = read_role(token, key, false, None).map_err(|ruling| ruling.reason() as u8)?;
    #[cfg(test)]
    fire_role_ask_submit_gap_hook();
    live_occupant(&view).ok_or_else(|| {
        if view.ruling == Ruling::Live {
            ChildSlotReason::Restarting as u8
        } else {
            view.ruling.reason() as u8
        }
    })
}

/// The extent of the pool the supervisor `owner` names: from its live roster,
/// or from its book once its tree has ended. None when it names no pool.
pub(crate) fn last_pool_extent(
    owner: crate::lifetime::local_handles::HewLocalPidId,
) -> Option<usize> {
    let (root, path) = crate::lifetime::local_handles::current_role_path(owner)?;
    let mut hop = root;
    for slot in path {
        let next = hop.book.read(|roles| {
            roles
                .get(Slot::nested(slot))?
                .occupant_or_last()
                .and_then(|occupant| match occupant {
                    Occupant::Nested { token, book, .. } => {
                        Some(crate::lifetime::local_handles::RoleOwner {
                            token: *token,
                            book: Arc::clone(book),
                        })
                    }
                    Occupant::Actor { .. } => None,
                })
        })?;
        hop = next;
    }
    if let Some(extent) = hop.book.pool_extent() {
        return Some(extent);
    }
    let pin = crate::lifetime::local_handles::pin_current_supervisor(hop.token)?;
    // SAFETY: the pin keeps the allocation and its roster live.
    let supervisor = unsafe { &*pin.supervisor() };
    let roster = supervisor.roster.lock_or_recover();
    super::pool::pool_extent(supervisor, &roster)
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
/// one that last held it while it is still ending, or how that one ended.
pub(crate) fn current_actor_role(
    token: crate::lifetime::local_handles::HewLocalPidId,
) -> RoleOccupant {
    let stopped = RoleOccupant::Vacant(crate::monitor::TerminalMonitorReason::stopped());
    let Some((owner, slot, crate::lifetime::local_handles::SupervisorRoleKind::Actor)) =
        crate::lifetime::local_handles::current_actor_role_owner_slot(token)
    else {
        return stopped;
    };
    let Ok(view) = read_role(owner, slot, false, None) else {
        return stopped;
    };
    if let Some(occupant) = view.occupant.as_ref() {
        if let Some(actor) = occupant.actor() {
            // An occupant whose end has finished leaves the role vacant before
            // its supervisor takes the slot back.
            return occupant
                .target()
                .and_then(|target| target.completion.end())
                .map_or(RoleOccupant::Occupied(actor), RoleOccupant::Vacant);
        }
    }
    let Some(last) = view
        .latest
        .or_else(|| view.last.and_then(|last| last.target()))
    else {
        return view.ended.map_or(stopped, RoleOccupant::Vacant);
    };
    if let Some(end) = last.completion.end().or(view.ended) {
        return RoleOccupant::Vacant(end);
    }
    if crate::lifetime::live_actors::pin_incarnation(last.actor).is_some() {
        return RoleOccupant::Occupied(last.actor);
    }
    last.completion.end().map_or(stopped, RoleOccupant::Vacant)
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

/// Run what a book write left to run once its lock is dropped: end the
/// occupant a held request applies to, and cancel an armed restart a request
/// settled.
pub(crate) fn apply_effects(sup: *mut HewSupervisor, slot: Slot, effects: role_book::Effects) {
    end_held(effects.end);
    if effects.cancel_restart && !slot.nested {
        // SAFETY: callers keep `sup` live.
        unsafe { cancel_armed_restart(sup, slot.index) };
    }
}

/// The slot of a role a group restart takes and brings back: a temporary
/// role stops with the group and does not return (spec 5.2).
fn returning_slot(
    roster: &super::SupervisorRoster,
    role: super::restart_policy::RestartChildRole,
) -> Option<Slot> {
    match role {
        super::restart_policy::RestartChildRole::Actor(identity) => roster
            .child_specs
            .iter()
            .position(|spec| {
                spec.identity == identity && spec.restart_policy != super::RESTART_TEMPORARY
            })
            .map(|position| Slot::actor(u32::try_from(position).unwrap_or(u32::MAX))),
        super::restart_policy::RestartChildRole::Supervisor { index, .. } => roster
            .child_supervisor_specs
            .get(index)
            .and_then(Option::as_ref)
            .filter(|spec| spec.restart_policy != super::RESTART_TEMPORARY)
            .map(|_| Slot::nested(u32::try_from(index).unwrap_or(u32::MAX))),
    }
}

/// Request the end of role `slot` under `owner` (spec 5.10.3, rule 5): the
/// request is addressed to the role, not to whichever incarnation holds it
/// now. A running role ends now; a role on its way back holds the request for
/// the incarnation that returns; a role waiting out a delay settles it at
/// once; a gone role, or one whose owner above is ending or being replaced,
/// takes nothing.
pub(crate) fn role_request(
    owner: crate::lifetime::local_handles::HewLocalPidId,
    slot: Slot,
    cause: crate::actor_native::EndCause,
) {
    let Ok(view) = read_role(owner, slot.index, slot.nested, None) else {
        return;
    };
    if view.ruling != view.own {
        return;
    }
    let Some(pin) = crate::lifetime::local_handles::pin_current_supervisor(view.owner) else {
        return;
    };
    let sup = pin.supervisor();
    let budget = slot.nested || {
        // SAFETY: the pin keeps `sup` and its roster live.
        let roster = unsafe { &(*sup).roster }.lock_or_recover();
        roster
            .child_specs
            .get(slot.index as usize)
            // SAFETY: as above.
            .is_some_and(|spec| unsafe { budget_allows(sup, &roster, spec) })
    };
    let effects = view
        .book
        .write(slot, role_book::Event::Requested { cause, budget });
    apply_effects(sup, slot, effects);
}

/// Request the end of `actor` for `cause` (spec 5.10.2): the funnel every
/// stop request passes through. The graceful stop of a supervised child is
/// bounded by its `stop:` clause, whichever verb asked for it: `stop: 0s` ends
/// it at once, and a longer bound, held by the role, cuts it when it passes.
///
/// # Safety
///
/// `actor` is live; a supervised actor's supervisor outlives it.
pub(crate) unsafe fn request_end(actor: *mut HewActor, cause: crate::actor_native::EndCause) {
    use crate::actor_native::EndCause;
    // SAFETY: forwarded from this function's contract.
    let a = unsafe { &*actor };
    let sup = a.supervisor.cast::<HewSupervisor>();
    let target = ActorIncarnation::from_parts(a.id, a.local_pid_id);
    let role = match u32::try_from(a.supervisor_child_index) {
        Ok(index) if !sup.is_null() && cause == EndCause::Stop => Some(Slot::actor(index)),
        _ => None,
    };
    // SAFETY: as above.
    let book = role.map(|_| unsafe { &(*sup).book });
    let stop_ns = role.zip(book).and_then(|(slot, book)| {
        book.read(|roles| {
            roles
                .get(slot)
                .filter(|state| state.occupant().and_then(Occupant::actor) == Some(target))
                .map(role_book::RoleState::stop_ns)
        })
    });
    let cause = if stop_ns == Some(0) {
        EndCause::Bound
    } else {
        cause
    };
    // SAFETY: as above.
    unsafe { actor::begin_end(actor, cause) };
    if let (Some(slot), Some(book), Some(stop_ns)) = (role, book, stop_ns) {
        if let Ok(stop_ns) = u64::try_from(stop_ns) {
            if stop_ns > 0 {
                let bound = super::child_stop::StopBound::arm(
                    target,
                    crate::clock::runtime_now_ns().saturating_add(stop_ns),
                    None,
                );
                book.write(slot, role_book::Event::Bounded { target, bound });
            }
        }
    }
}

/// End the occupant a held role request applies to.
pub(crate) fn end_held(end: Option<(Occupant, crate::actor_native::EndCause)>) {
    if let Some((occupant, cause)) = end {
        match occupant {
            Occupant::Actor { actor, .. } => {
                if let Some(pin) = crate::lifetime::live_actors::pin_incarnation(actor) {
                    // SAFETY: the pin keeps the incarnation live.
                    unsafe { request_end(pin.as_ptr(), cause) };
                }
            }
            Occupant::Nested { token, .. } => {
                // A role request refills a role whose kind brings it back, so
                // the parent hears of the end whichever write applied the
                // request: at once, when the restart it was held behind
                // settled, or on the replacement it waited for.
                if let Some(child) = crate::lifetime::local_handles::pin_current_supervisor(token) {
                    // SAFETY: the pin keeps the child live, and a nested
                    // supervisor's parent outlives it.
                    let parent = unsafe {
                        let sup = child.supervisor();
                        (!(*sup).parent.is_null())
                            .then(|| ((*(*sup).parent).local_pid_id, (*sup).index_in_parent))
                    };
                    if let Some((parent, Ok(slot))) =
                        parent.map(|(parent, index)| (parent, u32::try_from(index)))
                    {
                        child.control().notify_parent_on_stop(parent, slot);
                    }
                }
                if cause == crate::actor_native::EndCause::Terminate {
                    hew_supervisor_terminate_native(token);
                } else {
                    hew_supervisor_stop_native(token);
                }
            }
        }
    }
}

/// Write a requested end of the supervised `actor` to its role's book: the
/// role's ruling follows the request (spec 5.10.3, rule 1). An actor whose
/// fault came first is ruled by that fault.
///
/// # Safety
///
/// `actor` is live; a supervised actor's supervisor outlives it.
pub(crate) unsafe fn record_end_request(
    actor: *mut HewActor,
    cause: crate::actor_native::EndCause,
) {
    // SAFETY: forwarded from this function's contract.
    let a = unsafe { &*actor };
    let sup = a.supervisor.cast::<HewSupervisor>();
    let Ok(index) = u32::try_from(a.supervisor_child_index) else {
        return;
    };
    if sup.is_null() || cause == crate::actor_native::EndCause::Crash {
        return;
    }
    let state = a.actor_state.load(Ordering::Acquire);
    if state == HewActorState::Crashing as i32
        || state == HewActorState::Crashed as i32
        || a.pending_external_trap_code.load(Ordering::Acquire) != 0
    {
        return;
    }
    // SAFETY: the supervisor outlives the child that names it.
    let book = unsafe { &(*sup).book };
    // SAFETY: as above.
    let target = unsafe { actor_occupant(actor) };
    let slot = Slot::actor(index);
    // A stop of a detached child, or of one already replaced, rules nothing;
    // its holder may be inside the roster, so it is not taken.
    if !book.read(|roles| {
        roles
            .get(slot)
            .and_then(role_book::RoleState::occupant)
            .is_some_and(|held| held.is(&target))
    }) {
        return;
    }
    let budget = {
        // SAFETY: as above.
        let roster = unsafe { &(*sup).roster }.lock_or_recover();
        roster
            .child_specs
            .get(index as usize)
            // SAFETY: as above.
            .is_some_and(|spec| unsafe { budget_allows(sup, &roster, spec) })
    };
    book.write(
        slot,
        role_book::Event::EndRequested {
            target,
            cause,
            budget,
        },
    );
}

/// Whether `sup`'s restart budget lets `spec` return now: a backoff or a
/// parent takes an exhausted budget over, so only a root without one gives up.
///
/// # Safety
///
/// `sup` is live and `roster` is its locked roster.
unsafe fn budget_allows(
    sup: *mut HewSupervisor,
    roster: &SupervisorRoster,
    spec: &InternalChildSpec,
) -> bool {
    // SAFETY: `parent` and the budget are immutable while `sup` is live.
    let (has_parent, max_restarts, window_secs) = unsafe {
        (
            !(*sup).parent.is_null(),
            (*sup).max_restarts,
            (*sup).window_secs,
        )
    };
    spec.backoff.selected()
        || has_parent
        || (max_restarts > 0
            && restart_within_window(window_secs, &roster.restart_times) < max_restarts)
}

/// Whether `caller` is inside the tree of the supervisor `owner`: the actor
/// it names is the current one (a task counts as its actor), and `owner` is
/// on that actor's supervisor chain. Any other sender is outside.
pub(crate) fn sender_inside(
    caller: crate::actor_caller::HewCallerStamp,
    owner: &super::TreeEnd,
) -> bool {
    let Some(serial) = caller.actor_serial() else {
        return false;
    };
    let context = crate::execution_context::current_context();
    // SAFETY: a non-null TLS context lives throughout the current execution.
    let Some(context) = (unsafe { context.as_ref() }) else {
        return false;
    };
    if crate::pid::hew_pid_serial(context.actor_id) != serial {
        return false;
    }
    // A stop hook can run after teardown detached the raw parent. A
    // scoped task carries the incarnation instead of a turn's raw actor.
    let pin;
    let actor = if context.actor.is_null() {
        let task = crate::fault::owning_actor();
        if task.actor_id() != context.actor_id {
            return false;
        }
        let Some(held) = crate::lifetime::live_actors::pin_incarnation(task) else {
            return false;
        };
        pin = held;
        pin.as_ptr()
    } else {
        context.actor
    };
    // SAFETY: the current turn or the task's pin retains the actor and mailbox.
    unsafe {
        (*actor)
            .mailbox
            .cast::<crate::mailbox::HewMailbox>()
            .as_ref()
    }
    .is_some_and(|mailbox| mailbox.belongs_to(owner))
}

/// Publish the ruling of a supervised crash, and open its record: the
/// crashed role's own ruling, from its restart kind and budget, and a pending
/// mark on each sibling its supervisor's strategy takes and on each nested
/// role above it. A second call for the same incarnation returns the record
/// the first opened.
///
/// # Safety
///
/// `sup` is the live supervisor of `actor`, which holds role `index`.
pub(crate) unsafe fn publish_crash_ruling(
    sup: *mut HewSupervisor,
    index: u32,
    actor: ActorIncarnation,
) -> FaultRecord {
    let slot = Slot::actor(index);
    // SAFETY: forwarded from this function's contract.
    let book = unsafe { &(*sup).book };
    // A group restart or teardown may have taken the slot since the crash
    // frame opened the record; the slot keeps the incarnation that left it
    // until a replacement is installed, which waits for this end.
    let opened = book.read(|roles| {
        let state = roles.get(slot)?;
        (state.occupant_or_last()?.actor()? == actor)
            .then(|| state.fault())
            .flatten()
    });
    if let Some(record) = opened {
        return FaultRecord::from_raw(record);
    }
    let record = crate::exit_status::open_supervised_fault();
    let mut marks = Vec::new();
    {
        // SAFETY: forwarded from this function's contract.
        let roster = unsafe { &(*sup).roster }.lock_or_recover();
        let Some(spec) = roster.child_specs.get(index as usize) else {
            return record;
        };
        // SAFETY: the strategy is immutable while `sup` is live.
        let strategy = unsafe { (*sup).strategy };
        let returns = !spec.spent
            && restart_policy_restarts(
                spec.restart_policy,
                crate::internal::types::ActorEndReason::Crashed,
            )
            // SAFETY: forwarded from this function's contract.
            && unsafe { budget_allows(sup, &roster, spec) };
        book.write(
            slot,
            role_book::Event::Faulted {
                target: actor,
                record: record.as_raw(),
                returns,
            },
        );
        marks.push((Arc::clone(book), slot));
        if strategy != STRATEGY_ONE_FOR_ONE && strategy != STRATEGY_SIMPLE_ONE_FOR_ONE {
            if let Some(failed) = restart::strategy_role_at(&roster, index, false) {
                let roles = restart::strategy_roles(&roster);
                for taken in
                    super::restart_policy::choose_roles(roles.iter().copied(), strategy, failed)
                {
                    if let Some(taken) =
                        returning_slot(&roster, taken).filter(|taken| *taken != slot)
                    {
                        book.write(
                            taken,
                            role_book::Event::Marked {
                                record: record.as_raw(),
                                taken: true,
                            },
                        );
                        marks.push((Arc::clone(book), taken));
                    }
                }
            }
        }
    }
    // Each nested role on the chain above, one book at a time.
    // SAFETY: forwarded from this function's contract.
    let mut chain = vec![unsafe { (*sup).local_pid_id }];
    let mut current = sup;
    loop {
        // SAFETY: each parent outlives its children; the links are immutable.
        let (parent, hop) = unsafe { ((*current).parent, (*current).index_in_parent) };
        let Ok(hop) = u32::try_from(hop) else { break };
        if parent.is_null() {
            break;
        }
        // SAFETY: as above.
        let parent_book = unsafe { &(*parent).book };
        parent_book.write(
            Slot::nested(hop),
            role_book::Event::Marked {
                record: record.as_raw(),
                taken: false,
            },
        );
        marks.push((Arc::clone(parent_book), Slot::nested(hop)));
        // SAFETY: as above.
        chain.push(unsafe { (*parent).local_pid_id });
        current = parent;
    }
    let label = crate::exit_status::RoleLabel {
        path: super::role_path(sup, i32::try_from(index).unwrap_or(-1)),
        background: super::child_is_background(sup, index),
    };
    crate::exit_status::mark_supervised_fault(record, label, chain, marks);
    record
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
fn role_ask_refuse_retired(
    token: crate::lifetime::local_handles::HewLocalPidId,
    key: u32,
    retired: ActorIncarnation,
) -> i32 {
    set_last_error(format!(
        "stable-role ask refused: child slot {key} incarnation retired during submission"
    ));
    // Nothing was admitted because the pin refused before enqueueing, so the
    // role's ruling and the incarnation that retired classify the refusal.
    let view = read_role(token, key, false, None).map_or_else(
        |ruling| (ruling, None),
        |view| (view.ruling, live_occupant(&view)),
    );
    let error = if refusal_restarts(view, Some(retired)) {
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
    .unwrap_or_else(|| role_ask_refuse_retired(token, key, child))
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
    // SAFETY: the caller keeps `sup` and its roster live.
    let child = unsafe { nested_child(sup, key) };
    // SAFETY: as above.
    match unsafe { ruling_at(sup, Slot::nested(key)) } {
        // Reinterpret the supervisor pointer as HewActor* for the shared
        // result struct. Codegen reconstructs the *mut HewSupervisor at the
        // typed call site; neither type is read through here.
        (Ruling::Live, _) if !child.is_null() => ChildLookupResult::live(child.cast::<HewActor>()),
        (ruling, _) => ruling.lookup(),
    }
}

/// The supervisor nested role `key` of `sup` holds, or null.
///
/// # Safety
///
/// The caller keeps `sup` live.
unsafe fn nested_child(sup: *mut HewSupervisor, key: u32) -> *mut HewSupervisor {
    // SAFETY: forwarded from this function's contract.
    unsafe { &(*sup).roster }
        .lock_or_recover()
        .child_supervisors
        .get(key as usize)
        .copied()
        .unwrap_or(ptr::null_mut())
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
    // Register before the first readiness check: every book on the role's
    // path wakes it.
    let _ = read_role(owner, slot, role_kind == ROLE_KIND_SUPERVISOR, Some(&waker));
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

/// Return 0 while the selected role is returning, or 1 once its ruling is
/// `Live` or `Gone`.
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
    let ruling = read_role(wait.owner, wait.slot, wait.nested, Some(&wait.waker))
        .map_or_else(|ruling| ruling, |view| view.ruling);
    if !matches!(ruling, Ruling::Returning(_)) {
        return 1;
    }
    if let Some(owner) = restart_wait_on_own_stop(wait) {
        // SAFETY: the pin keeps the owning actor live.
        unsafe { actor::begin_end(owner.as_ptr(), crate::actor_native::EndCause::OwnStop) };
    }
    0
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

    /// A refusal is classified by the incarnation that refused it: a role
    /// already holding another incarnation answers restarting, even though
    /// its ruling reads `Live` (spec 5.10.3).
    #[test]
    fn a_refusal_by_a_replaced_incarnation_reads_restarting() {
        let token = crate::lifetime::local_handles::HewLocalPidId::INVALID;
        let old = ActorIncarnation::from_parts(1, token);
        let new = ActorIncarnation::from_parts(2, token);
        let returning = Ruling::Returning(ChildSlotReason::Restarting);
        let gone = Ruling::Gone(ChildSlotReason::BudgetExhausted);
        assert!(refusal_restarts((returning, None), Some(old)));
        assert!(refusal_restarts((Ruling::Live, Some(new)), Some(old)));
        assert!(refusal_restarts((Ruling::Live, None), Some(old)));
        assert!(!refusal_restarts((Ruling::Live, Some(old)), Some(old)));
        assert!(!refusal_restarts((gone, Some(new)), Some(old)));
    }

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
