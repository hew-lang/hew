//! Role-keyed requests and restart waits.
#[allow(
    clippy::wildcard_imports,
    reason = "submodule split from a single large file; re-exports its parent scope"
)]
use super::*;
use crate::lifetime::live_actors::ActorIncarnation;
use crate::supervision::RoleIx;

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

/// Read the role `slot` under `owner` from the books on its path. `waker`,
/// when given, hears of every change in the tree.
fn read_role(
    owner: crate::lifetime::local_handles::HewLocalPidId,
    slot: Slot,
    waker: Option<&Arc<crate::wake::OwnedWaker>>,
) -> Result<RoleView, Ruling> {
    let (root, path) = crate::lifetime::local_handles::current_role_path(owner)
        .ok_or(Ruling::Gone(ChildSlotReason::SupervisorShutdown))?;
    role_book::view(&root, &path, slot, waker).ok_or(Ruling::Gone(ChildSlotReason::UnknownSlot))
}

/// Read role `slot` under `owner` for an observer, whose `waker` hears of every
/// change in the tree.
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
    let (Some(&child), Some(spec)) = (
        roster.children.get(key as usize),
        roster.child_specs.get(key as usize),
    ) else {
        return (Ruling::Gone(ChildSlotReason::UnknownSlot), ptr::null_mut());
    };
    let role = RoleIx(spec.identity);
    // SAFETY: forwarded from the caller.
    let book = unsafe { &(*sup).book };
    let (ruling, own) = book.tree.read(|forest| {
        (
            forest.ruling(book.node, role),
            forest.own_ruling(book.node, role),
        )
    });
    if own == crate::supervision::Ruling::Live && !child.is_null() {
        return (Ruling::Live, child);
    }
    let ruling = match Ruling::named(ruling, book.tree.is_ending(book.node)) {
        Ruling::Live => Ruling::Returning(ChildSlotReason::Restarting),
        ruling => ruling,
    };
    (ruling, ptr::null_mut())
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
    role_book::owner_at(&root, &path, None)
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

/// Take hold of the child an observation of the role `token` answers for, or say
/// how the one that last held the role ended. `hold` finds nothing when the
/// child ended and was freed since the role was read. It has left the role then,
/// so the role is read again.
pub(crate) fn observe_actor_role<T>(
    token: crate::lifetime::local_handles::HewLocalPidId,
    hold: impl Fn(ActorIncarnation) -> Option<T>,
) -> Result<T, crate::monitor::TerminalMonitorReason> {
    let mut freed = None;
    loop {
        let actor = match current_actor_role(token) {
            RoleOccupant::Occupied(actor) if freed == Some(actor) => {
                return Err(crate::monitor::recorded_end(actor.actor_id())
                    .unwrap_or_else(crate::monitor::TerminalMonitorReason::stopped));
            }
            RoleOccupant::Occupied(actor) => actor,
            RoleOccupant::Vacant(end) => return Err(end),
        };
        #[cfg(test)]
        super::order_hooks::hit(
            super::order_hooks::Point::RoleObserved,
            usize::try_from(actor.actor_id()).unwrap_or(usize::MAX),
        );
        if let Some(held) = hold(actor) {
            return Ok(held);
        }
        freed = Some(actor);
    }
}

/// [`observe_actor_role`] for an observer on this node, which pins the child.
pub(crate) fn pin_current_actor_role(
    token: crate::lifetime::local_handles::HewLocalPidId,
) -> Result<
    (ActorIncarnation, crate::lifetime::live_actors::ActorPin),
    crate::monitor::TerminalMonitorReason,
> {
    observe_actor_role(token, |actor| {
        crate::lifetime::live_actors::pin_incarnation(actor).map(|pin| (actor, pin))
    })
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

/// Request the end of role `slot` under `owner` (spec 5.10.3, rule 5): the
/// request is addressed to the role, not to whichever incarnation holds it
/// now. A running role ends now; a role on its way back holds the request for
/// the incarnation that returns; a role waiting out a delay settles it at
/// once; a role below a supervisor that is being replaced waits for the one
/// that returns; a gone role, or one whose owner above is ending, takes
/// nothing.
pub(crate) fn role_request(
    owner: crate::lifetime::local_handles::HewLocalPidId,
    slot: Slot,
    request: crate::supervision::Request,
) {
    if let Ok(view) = read_role(owner, slot, None) {
        let (node, path) = view.address;
        view.book
            .tree
            .report(crate::supervision::Event::RequestRole {
                node,
                path,
                request,
            });
    }
}

/// Whether `caller` is the current actor (a task counts as its actor), it is
/// a supervised child, and `is` holds for its place. A top-level actor and
/// any other sender are outside every tree.
pub(super) fn running_member(
    caller: crate::actor_caller::HewCallerStamp,
    is: impl FnOnce(&super::Membership) -> bool,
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
    .and_then(crate::mailbox::HewMailbox::supervision)
    .is_some_and(is)
}

/// Check the owning supervisor lifetime without selecting an actor incarnation.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn actor_role_authority_live(
    root: crate::lifetime::local_handles::HewLocalPidId,
) -> bool {
    let Some(pin) = crate::lifetime::local_handles::pin_current_supervisor(root) else {
        return false;
    };
    // SAFETY: the stable control pin keeps the supervisor live.
    let book = unsafe { &(*pin.supervisor()).book };
    !book.tree.is_ending(book.node)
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
    // SAFETY: the same pin keeps the role book live. The roster guard
    // prevents recycling between this generation check and the metadata read.
    let book = unsafe { &(*sup).book };
    if book.tree.is_ending(book.node) {
        return None;
    }
    book.read(|roles| roles.get(slot).map(|_| ()))?;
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
/// A null slot (the nested supervisor is being restarted) returns
/// `Transient(Restarting)`; an out-of-range `key` returns `Dead(UnknownSlot)`.
/// A slot whose supervisor no longer takes a pin holds a retired occupant,
/// which reads exactly like an empty slot: the ruling that replaces it is in
/// flight.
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
    // SAFETY: forwarded from the caller.
    let supervisor = unsafe { &*sup };
    let (role, child) = {
        let roster = supervisor.roster.lock_or_recover();
        let Some(nested) = roster.nested.get(key as usize) else {
            return ChildLookupResult::dead(ChildSlotReason::UnknownSlot);
        };
        (
            RoleIx(nested.spec.identity),
            crate::lifetime::local_handles::pin_current_supervisor(nested.token),
        )
    };
    let ruling = supervisor.book.tree.ruling(supervisor.book.node, role);
    match (Ruling::named(ruling, true), child) {
        // Reinterpret the supervisor pointer as HewActor* for the shared
        // result struct. Codegen reconstructs the *mut HewSupervisor at the
        // typed call site; neither type is read through here.
        (Ruling::Live, Some(child)) => ChildLookupResult::live(child.supervisor().cast()),
        (ruling, _) => ruling.lookup(),
    }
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
    _awaited: Option<super::tree::Awaited>,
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
    let view = read_role(owner, slot, Some(&waker));
    Box::into_raw(Box::new(HewNativeRestartWait {
        owner,
        slot,
        waker,
        _awaited: view
            .ok()
            .map(|view| super::tree::Awaited::new(&view.book.tree, (owner, slot))),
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
        admitted_actor, current_actor_role_owner_slot, HewLocalPidId,
    };
    let (owner, slot) = admitted_actor(token)
        .and_then(current_actor_role_owner_slot)
        .unwrap_or((HewLocalPidId::INVALID, Slot::actor(0)));
    // SAFETY: the caller retains the forwarded descriptor through registration.
    unsafe { restart_wait(owner, slot, waker) }
}

/// Return 0 while the selected role is returning, or 1 once its ruling is
/// `Live` or `Gone`. A nested supervisor counts as returning until every crash
/// and restart below it is settled.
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
    // SAFETY: forwarded from the caller.
    crate::program_end::wait_status(unsafe { poll_restart_wait(wait) }, 0)
}

/// # Safety
/// As [`hew_supervisor_native_restart_wait_poll`].
unsafe fn poll_restart_wait(wait: *const HewNativeRestartWait) -> c_int {
    cabi_guard!(wait.is_null(), 1);
    // SAFETY: the caller owns the wait until it is freed.
    let wait = unsafe { &*wait };
    let Ok(view) = read_role(wait.owner, wait.slot, Some(&wait.waker)) else {
        return 1;
    };
    match view.ruling {
        // The crash's report wakes this wait.
        Ruling::Live if occupant_is_crashing(&view) => return 0,
        Ruling::Live => match standing(&view) {
            Standing::Settled => return 1,
            Standing::BeforeGroup => return 0,
            Standing::Unsettled => {}
        },
        Ruling::Returning(_) => {}
        Ruling::Gone(_) => return 1,
    }
    if let Some(owner) = restart_wait_on_own_stop(&view) {
        // SAFETY: the pin keeps the owning actor live.
        unsafe { actor::begin_end(owner.as_ptr(), crate::actor_native::EndCause::OwnStop) };
    }
    0
}

/// What can still happen to a role that was read as live.
enum Standing {
    /// Nothing that has happened will change it.
    Settled,
    /// It runs until a sibling's restart delay ends with a group restart.
    BeforeGroup,
    /// It has changed since it was read, or it holds a supervisor with a crash
    /// or a restart below it to settle, which can still replace it.
    Unsettled,
}

/// Read what decides over the role `view` shows, with its ruling once more: a
/// delay that ends between two reads would be missing from both.
fn standing(view: &RoleView) -> Standing {
    #[cfg(test)]
    super::order_hooks::hit(
        super::order_hooks::Point::RoleRead,
        super::tree::token_of(view.book.node.0).as_usize(),
    );
    let (node, path) = (&view.book.node, &view.address.1);
    let role = *path.last().expect("a role has a place in its supervisor");
    view.book.tree.read(|forest| {
        if forest.waits_for_group(&view.address) {
            Standing::BeforeGroup
        } else if forest.ruling(*node, role) != crate::supervision::Ruling::Live
            || forest.is_settling(&view.address)
        {
            Standing::Unsettled
        } else {
            Standing::Settled
        }
    })
}

/// The actor owning the running work, when a group restart stopping it takes
/// the role `view` shows, or a supervisor on that role's path.
fn restart_wait_on_own_stop(view: &RoleView) -> Option<crate::lifetime::live_actors::ActorPin> {
    let owner = crate::lifetime::live_actors::pin_incarnation(crate::fault::owning_actor())?;
    let stopped = {
        let seat = owner.actor().native_completion()?.seat.get()?;
        Arc::ptr_eq(seat.tree(), &view.book.tree)
            && view
                .book
                .tree
                .read(|forest| forest.waits_on_own_stop((seat.node(), seat.role), &view.address))
    };
    stopped.then_some(owner)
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
