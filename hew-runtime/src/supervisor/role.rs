//! Role-keyed requests and restart waits.
#[allow(
    clippy::wildcard_imports,
    reason = "submodule split from a single large file; re-exports its parent scope"
)]
use super::*;
use crate::lifetime::live_actors::ActorIncarnation;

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
        current = unsafe { (*current).parent() };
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
                (*current).parent(),
                (*current).index_in_parent(),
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

/// Read the role `slot` under `owner` from the
/// books on its path. `waker`, when given, is registered on each of them.
fn read_role(
    owner: crate::lifetime::local_handles::HewLocalPidId,
    slot: Slot,
    waker: Option<&Arc<crate::wake::OwnedWaker>>,
) -> Result<RoleView, Ruling> {
    let (root, path) = crate::lifetime::local_handles::current_role_path(owner)
        .ok_or(Ruling::Gone(ChildSlotReason::SupervisorShutdown))?;
    role_book::view(&root.book, root.token, &path, slot, waker)
        .ok_or(Ruling::Gone(ChildSlotReason::UnknownSlot))
}

/// Read role `slot` under `owner` for an observer, registering `waker` on
/// every book on its path.
pub(crate) fn role_view(
    owner: crate::lifetime::local_handles::HewLocalPidId,
    slot: Slot,
    waker: Option<&Arc<crate::wake::OwnedWaker>>,
) -> Option<RoleView> {
    read_role(owner, slot, waker).ok()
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
    read_role(owner, Slot::new(slot, nested), None).map_or_else(|ruling| ruling, |view| view.ruling)
}

/// The ruling of the actor role `token` names, with the incarnation in its
/// slot. A direct actor handle names no
/// role: its actor reads as `Gone` once it ends.
pub(crate) fn actor_role_ruling(
    token: crate::lifetime::local_handles::HewLocalPidId,
) -> (Ruling, Option<ActorIncarnation>) {
    use crate::lifetime::local_handles::current_actor_role_owner_slot;
    match current_actor_role_owner_slot(token) {
        Some((owner, slot)) if !slot.nested => match read_role(owner, slot, None) {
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
    crate::lifetime::local_handles::admitted_actor(token)
        .is_some_and(|target| refusal_restarts(actor_role_ruling(target), refused))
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

/// Whether a live role's occupant has taken another thread's request for a
/// crash that it has not published yet. A sender whose value was refused by
/// the occupant's `#[max_heap]` can know of that crash before the role does.
fn occupant_is_crashing(view: &RoleView) -> bool {
    live_occupant(view)
        .and_then(crate::lifetime::live_actors::pin_incarnation)
        .is_some_and(|pin| pin.actor().external_trap.is_crash())
}

/// Read one stable-role slot: its occupant, or the classified ruling it
/// answers when the slot is vacant.
fn role_slot(
    token: crate::lifetime::local_handles::HewLocalPidId,
    slot: Slot,
) -> Result<ActorIncarnation, u8> {
    let view = read_role(token, slot, None).map_err(|ruling| ruling.reason() as u8)?;
    live_occupant(&view).ok_or_else(|| {
        if view.ruling == Ruling::Live {
            ChildSlotReason::Restarting as u8
        } else {
            view.ruling.reason() as u8
        }
    })
}

/// Resolve the supervisor incarnation behind a direct or nested handle.
pub(super) fn supervisor_owner(
    owner: crate::lifetime::local_handles::HewLocalPidId,
) -> Option<crate::lifetime::local_handles::RoleOwner> {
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
    Some(hop)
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
    let Some((owner, slot)) = crate::lifetime::local_handles::current_actor_role_owner_slot(token)
        .filter(|(_, slot)| !slot.nested)
    else {
        return stopped;
    };
    let Ok(view) = read_role(owner, slot, None) else {
        return slot.retired_end().map_or(stopped, RoleOccupant::Vacant);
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
    let (owner, slot) = crate::lifetime::local_handles::current_actor_role_owner_slot(token)?;
    if slot.nested {
        return None;
    }
    role_slot(owner, slot).ok()
}

/// Run what a book write left to run once its lock is dropped: end the
/// occupant a held request applies to, and cancel an armed restart a request
/// settled.
pub(crate) fn apply_effects(sup: *mut HewSupervisor, slot: Slot, effects: role_book::Effects) {
    end_held(effects.end);
    if effects.cancel_restart {
        // SAFETY: callers keep `sup` live.
        unsafe { cancel_armed_restart(sup, slot) };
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
    let Ok(view) = read_role(owner, slot, None) else {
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
                        let parent = (*sup).parent().as_ref();
                        parent.map(|parent| (parent.local_pid_id, (*sup).index_in_parent()))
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
        || a.external_trap.code().is_some()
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
/// A supervisor that waits for its adoption already counts as having one.
///
/// # Safety
///
/// `sup` is live and `roster` is its locked roster.
unsafe fn budget_allows(
    sup: *mut HewSupervisor,
    roster: &SupervisorRoster,
    spec: &InternalChildSpec,
) -> bool {
    // SAFETY: the caller keeps `sup` live; its budget is immutable. The
    // parent is read last: an adoption names it before it lets go.
    let (has_parent, max_restarts, window_ns) = unsafe {
        (
            (*sup).awaits_adoption() || !(*sup).parent().is_null(),
            (*sup).max_restarts,
            (*sup).window_ns,
        )
    };
    // A crash of a role a group restart has taken joins it uncharged.
    spec.backoff.selected()
        || has_parent
        || super::restart::taken_in(roster, spec.identity).is_some()
        || (max_restarts > 0
            && restart_within_window(window_ns, &roster.restart_times) < max_restarts)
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
        if strategy != STRATEGY_ONE_FOR_ONE {
            if let Some(failed) = restart::strategy_role_at(&roster, index, false) {
                let roles = restart::strategy_roles(&roster);
                for taken in super::restart_policy::choose_roles(&roles, strategy, failed) {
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
        let (parent, hop) = unsafe { ((*current).parent(), (*current).index_in_parent()) };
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
    let (owner, slot) = crate::lifetime::local_handles::current_actor_role_owner_slot(token)?;
    if slot.nested {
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
    // SAFETY: the same pin keeps the role book live. The roster guard
    // prevents recycling between this generation check and the metadata read.
    unsafe { &(*sup).book }.read(|roles| roles.get(slot).map(|_| ()))?;
    let dispatch = roster.child_specs.get(slot.index as usize)?.dispatch?;
    Some((root, dispatch as usize))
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
/// `sup` must be a live supervisor.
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

// ---------------------------------------------------------------------------
// Dynamic Supervision — Add/Remove Children at Runtime
// ---------------------------------------------------------------------------

/// A native coroutine observes one stable role without blocking the driver.
/// Stable identities survive suspension; allocation pins cover only a readiness
/// check so an idle observer cannot prevent supervisor teardown.
pub struct HewNativeRestartWait {
    owner: crate::lifetime::local_handles::HewLocalPidId,
    slot: Slot,
    waker: Arc<crate::wake::OwnedWaker>,
}

impl std::fmt::Debug for HewNativeRestartWait {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("HewNativeRestartWait")
            .field("owner", &self.owner)
            .field("slot", &self.slot)
            .finish_non_exhaustive()
    }
}

pub(super) unsafe fn restart_wait(
    owner: crate::lifetime::local_handles::HewLocalPidId,
    slot: Slot,
    waker: *const crate::wake::HewWaker,
) -> *mut HewNativeRestartWait {
    cabi_guard!(waker.is_null(), ptr::null_mut());
    // SAFETY: the caller keeps its wake descriptor live during retention.
    let waker = Arc::new(unsafe { crate::wake::OwnedWaker::retain(&*waker) });
    // Register before the first readiness check: every book on the role's
    // path wakes it.
    let _ = read_role(owner, slot, Some(&waker));
    Box::into_raw(Box::new(HewNativeRestartWait { owner, slot, waker }))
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
        admitted_actor, current_actor_role_owner_slot, HewLocalPidId,
    };
    let (owner, slot) = admitted_actor(token)
        .and_then(current_actor_role_owner_slot)
        .unwrap_or((HewLocalPidId::INVALID, Slot::actor(0)));
    // SAFETY: the caller retains the forwarded descriptor through registration.
    unsafe { restart_wait(owner, slot, waker) }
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
    let ruling = match read_role(wait.owner, wait.slot, Some(&wait.waker)) {
        // The crash's ruling is a write to the role, which wakes this wait.
        Ok(view) if view.ruling == Ruling::Live && occupant_is_crashing(&view) => return 0,
        Ok(view) => view.ruling,
        Err(ruling) => ruling,
    };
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
    use crate::lifetime::local_handles::current_actor_role_owner_slot;
    let mut root = owner;
    let mut path = Vec::new();
    while let Some((parent, parent_slot)) = current_actor_role_owner_slot(root) {
        if !parent_slot.nested {
            return None;
        }
        path.push((root, parent_slot.index));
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
        .any(|group| group.takes(sup, wait.slot.index, wait.slot.nested))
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
