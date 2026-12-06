//! Supervisor teardown, quiescence and restart-snapshot helpers.
#[allow(
    clippy::wildcard_imports,
    reason = "submodule split from a single large file; re-exports its parent scope"
)]
use super::*;

/// Race for `sup`'s teardown authority. Only [`TeardownClaim::Won`] lets the
/// caller touch `sup` afterwards: on any other outcome another owner may free
/// it at once.
pub(crate) fn claim_supervisor_teardown(
    sup: *mut HewSupervisor,
) -> crate::lifetime::local_handles::TeardownClaim {
    use crate::lifetime::local_handles::TeardownClaim;
    if sup.is_null() {
        return TeardownClaim::Held;
    }
    // SAFETY: callers guarantee a live allocation; copy its stable authority
    // without creating a whole-supervisor reference.
    let (handles, token) = unsafe { ((*sup).handles, (*sup).local_pid_id) };
    if handles.is_null() {
        return TeardownClaim::Held;
    }
    // SAFETY: a live supervisor's runtime authority outlives its control.
    let Some(control) = (unsafe { &*handles }).supervisor_control_for_raw(token, sup) else {
        return TeardownClaim::Held;
    };
    control.claim_teardown()
}

pub(crate) fn request_supervisor_shutdown(sup: *mut HewSupervisor) {
    if sup.is_null() {
        return;
    }
    begin_supervisor_end(sup, crate::actor_native::EndCause::Stop);
    publish_supervisor_cancellation(sup);
    // SAFETY: caller guarantees `sup` is a valid live supervisor pointer.
    unsafe { (*sup).running.store(0, Ordering::Release) };
}

#[cfg(all(test, not(target_arch = "wasm32")))]
thread_local! {
    /// Runs once on the installing thread after its cancellation reaches a
    /// pending constructor, before the rest of the publication.
    pub(crate) static CONSTRUCTION_CANCELLED_HOOK: std::cell::Cell<Option<Box<dyn FnOnce()>>> =
        const { std::cell::Cell::new(None) };
}

/// Record why `sup`'s end begins on the completion its observers hold, and
/// rule its roles (`OwnerEnding`), before its stop is published or anything
/// wakes: a nested role in its parent is ruled by its restart kind applied to
/// how the end began, and every role below it answers by that ruling, or by
/// `Gone` for a root (spec 5.10.1 and 5.10.3, rule 2).
pub(crate) fn begin_supervisor_end(sup: *mut HewSupervisor, cause: crate::actor_native::EndCause) {
    // SAFETY: callers keep `sup` live; its links are immutable.
    let (token, parent, index) =
        unsafe { ((*sup).local_pid_id, (*sup).parent, (*sup).index_in_parent) };
    let completion = crate::lifetime::local_handles::current_supervisor_completion(token);
    if let Some(completion) = &completion {
        completion.begin(cause);
    }
    // The tree closes to the outside before its ruling is written or anything
    // wakes: every incarnation below takes calls only from inside the
    // outermost tree whose end has begun (spec 5.10.3).
    let mut outermost = sup;
    loop {
        // SAFETY: each parent outlives its children; the links are immutable.
        let parent = unsafe { (*outermost).parent };
        // SAFETY: as above.
        if parent.is_null() || unsafe { &(*parent).book }.ending().is_none() {
            break;
        }
        outermost = parent;
    }
    // SAFETY: as above.
    close_to_outside(sup, unsafe { (*outermost).local_pid_id });
    let gone = role::Ruling::Gone(ChildSlotReason::SupervisorShutdown);
    let ruling = match u32::try_from(index) {
        Ok(index) if !parent.is_null() => {
            let slot = role_book::Slot::nested(index);
            // The parent's nested role is written first, in the order a
            // reader walks the path.
            // SAFETY: a parent outlives its nested supervisors.
            let parent_book = unsafe { &(*parent).book };
            parent_book.write(
                slot,
                role_book::Event::EndRequested {
                    target: role_book::Occupant::Nested {
                        token,
                        // SAFETY: callers keep `sup` live.
                        book: Arc::clone(unsafe { &(*sup).book }),
                        target: completion.map(|completion| {
                            crate::actor_native::NativeWaitTarget {
                                completion,
                                actor: crate::lifetime::live_actors::ActorIncarnation::NONE,
                            }
                        }),
                    },
                    cause,
                    budget: true,
                },
            );
            parent_book
                .read(|roles| roles.get(slot).map(role_book::RoleState::own))
                .filter(|ruling| matches!(ruling, role::Ruling::Returning(_)))
                .unwrap_or(gone)
        }
        _ => gone,
    };
    // SAFETY: callers keep `sup` live.
    unsafe { &(*sup).book }.begin_ending(ruling);
}

/// Close the mailbox of every incarnation below `sup`, depth first, to every
/// sender outside the tree of `owner`.
fn close_to_outside(sup: *mut HewSupervisor, owner: crate::lifetime::local_handles::HewLocalPidId) {
    let nested = {
        // SAFETY: callers keep `sup` live.
        let roster = unsafe { &(*sup).roster }.lock_or_recover();
        for &child in &roster.children {
            if !child.is_null() {
                // SAFETY: the roster lock keeps its children and their
                // mailboxes live.
                if let Some(mailbox) = unsafe {
                    (*child)
                        .mailbox
                        .cast::<crate::mailbox::HewMailbox>()
                        .as_ref()
                } {
                    mailbox.close_outside(owner);
                }
            }
        }
        roster
            .child_supervisor_tokens
            .iter()
            .copied()
            .filter(|token| *token != crate::lifetime::local_handles::HewLocalPidId::INVALID)
            .collect::<Vec<_>>()
    };
    for token in nested {
        if let Some(pin) = crate::lifetime::local_handles::pin_current_supervisor(token) {
            close_to_outside(pin.supervisor(), owner);
        }
    }
}

/// Close a child published below `sup` after its end began, as the mark pass
/// closed the children it found.
///
/// # Safety
///
/// `sup` and `child` are live.
pub(super) unsafe fn close_child_if_ending(sup: *mut HewSupervisor, child: *mut HewActor) {
    let mut outermost = None;
    let mut hop = sup;
    while !hop.is_null() {
        // SAFETY: forwarded; each parent outlives its children.
        if unsafe { &(*hop).book }.ending().is_some() {
            // SAFETY: as above.
            outermost = Some(unsafe { (*hop).local_pid_id });
        }
        // SAFETY: as above.
        hop = unsafe { (*hop).parent };
    }
    if let Some(owner) = outermost {
        // SAFETY: forwarded from this function's contract.
        if let Some(mailbox) = unsafe {
            (*child)
                .mailbox
                .cast::<crate::mailbox::HewMailbox>()
                .as_ref()
        } {
            mailbox.close_outside(owner);
        }
    }
}

pub(crate) fn publish_supervisor_cancellation(sup: *mut HewSupervisor) {
    // Publish the wait-free mirror first. Timer callbacks that already own the
    // control mutex observe this bit and skip their send; acquiring the control
    // next wakes sleepers and waits out any raw access already in progress.
    // SAFETY: callers keep `sup` live for these projected field operations.
    unsafe {
        (*sup).cancelled.store(true, Ordering::Release);
        (*sup).restart_timers.cancel();
    }
    // The control owns only an independent cancellation registration; no
    // external caller touches the suspended frame or its borrowed config.
    // SAFETY: The unique teardown claim retains the parent and exclusively owns its constructor after self-actor quiescence.
    let token = unsafe { (*sup).local_pid_id };
    if let Some(control) =
        crate::lifetime::local_handles::current_supervisor_control_for_raw(token, sup)
    {
        control.cancel_construction(crate::fault::HEW_FAULT_CANCELLED);
        #[cfg(all(test, not(target_arch = "wasm32")))]
        if let Some(hook) = CONSTRUCTION_CANCELLED_HOOK.take() {
            hook();
        }
    }
    // A pending group restart will never run. Its stopped incarnations stay
    // with the roster until teardown frees them; its records settle now.
    let (records, construction_events) = {
        // SAFETY: callers keep `sup` live; no roster reference is held here.
        let mut roster = unsafe { &(*sup).roster }.lock_or_recover();
        let records = roster
            .pending_group_restart
            .as_mut()
            .map(|group| std::mem::take(&mut group.failures))
            .unwrap_or_default();
        (records, std::mem::take(&mut roster.construction_events))
    };
    for event in construction_events {
        crate::exit_status::settle_supervised_fault(event.record(), FaultRuling::Unrecovered);
    }
    for (_, record) in records {
        crate::exit_status::settle_supervised_fault(record, FaultRuling::Unrecovered);
    }
    // Every slot now reads Dead. Release the restart barriers so a blocked
    // waiter drops its supervisor pin before teardown drains pins.
    wake_restart_waiters(sup);
}

/// Record that this supervisor will not restart `identity` and release every
/// restart barrier on it.
///
/// The decline exits of `decide_child_failure` land here: the roster slot stays
/// empty for good, so `classify_null_child_slot` must read it as Dead rather
/// than Transient and a barrier waiting on it must return instead of blocking
/// on a restart that will never come.
///
/// LOCK ORDER: the roster guard is released before the wake acquires the epoch.
pub(crate) fn mark_child_spec_spent(sup: *mut HewSupervisor, identity: u64) {
    {
        // SAFETY: callers keep `sup` live; the guard serializes this scoped
        // spec mutation with restart publication and dynamic removal.
        let mut roster = unsafe { &(*sup).roster }.lock_or_recover();
        let declined = role_book::Event::Ruled(role_book::Outcome::Declined);
        // SAFETY: callers keep `sup` live.
        let book = unsafe { &(*sup).book };
        if let Some(index) = roster
            .child_specs
            .iter()
            .position(|candidate| candidate.identity == identity)
        {
            roster.child_specs[index].spent = true;
            book.write(
                role_book::Slot::actor(u32::try_from(index).unwrap_or(u32::MAX)),
                declined,
            );
        } else if let Some(index) = roster
            .child_supervisor_specs
            .iter()
            .position(|spec| spec.as_ref().is_some_and(|spec| spec.identity == identity))
        {
            if let Some(spec) = roster.child_supervisor_specs[index].as_mut() {
                spec.spent = true;
            }
            book.write(
                role_book::Slot::nested(u32::try_from(index).unwrap_or(u32::MAX)),
                declined,
            );
        }
    }
    wake_restart_waiters(sup);
}

pub(super) fn actor_is_supervisor_quiescent(actor: *mut HewActor) -> bool {
    // SAFETY: callers keep `actor` live throughout their wait.
    let state = unsafe { (*actor).actor_state.load(Ordering::Acquire) };
    state != HewActorState::Running as i32 && state != HewActorState::Runnable as i32
}

#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn wait_for_pending_restart_timers(
    timers: &RestartTimerControl,
    deadline: Instant,
) -> bool {
    // The caller publishes cancellation before reaching this bounded wait.
    timers.wait_for_drain(deadline)
}

#[cfg(all(test, not(target_arch = "wasm32")))]
thread_local! {
    /// Runs once on the installing thread right after a handback restores its
    /// cleanup root.
    pub(crate) static HANDBACK_ROOT_RESTORED_HOOK: std::cell::Cell<Option<Box<dyn FnOnce()>>> =
        std::cell::Cell::new(None);
}

pub(super) unsafe fn return_supervisor_to_runtime_cleanup(sup: *mut HewSupervisor) {
    // Top-level stops unregister before the deferred owner starts. If scheduler
    // shutdown prevents that owner from reaching a safe actor-quiescence point,
    // restore the root so canonical post-worker cleanup remains the sole
    // destructor. Keep teardown claimed so a still-running worker cannot start
    // a second stop before the root sweep. Nested supervisors stay owned by
    // their parent tree.
    // SAFETY: the claimed owner still holds the live allocation.
    let (handles, token) = unsafe { ((*sup).handles, (*sup).local_pid_id) };
    // SAFETY: a live supervisor's runtime authority outlives its control.
    let control = unsafe { handles.as_ref() }
        .and_then(|handles| handles.supervisor_control_for_raw(token, sup));
    // SAFETY: the deferred owner still holds the live supervisor allocation.
    if unsafe { (*sup).parent.is_null() } {
        // Publish the handback before the root is back: a stop that takes the
        // restored root from the cleanup set and loses the claim must see it.
        if let Some(control) = control {
            control.hand_teardown_back();
        }
        // SAFETY: canonical cleanup still owns the live top-level allocation.
        unsafe { roots::hew_shutdown_register_supervisor(sup) };
        #[cfg(all(test, not(target_arch = "wasm32")))]
        HANDBACK_ROOT_RESTORED_HOOK.with(|h| {
            if let Some(hook) = h.take() {
                hook();
            }
        });
    }
}

/// Race for a nested supervisor's teardown authority while its parent still
/// owns the roster entry. Only the winner detaches and publishes a cleanup
/// root. The stable-token pin keeps the allocation live through the claim, so
/// a losing parent can discard its roster word without dereferencing a pointer
/// the token-based winner may immediately reclaim.
///
/// # Safety
///
/// `sup` and `token` must be the parallel values extracted from one parent
/// roster critical section.
pub(crate) unsafe fn claim_nested_supervisor_for_detach(
    sup: *mut HewSupervisor,
    token: crate::lifetime::local_handles::HewLocalPidId,
) -> bool {
    if sup.is_null() {
        return false;
    }
    let pin = crate::lifetime::local_handles::pin_current_supervisor(token);
    let control = if let Some(pin) = pin.as_ref() {
        if pin.supervisor() != sup {
            return false;
        }
        pin.control()
    } else {
        let Some(control) =
            crate::lifetime::local_handles::current_supervisor_control_for_raw(token, sup)
        else {
            return false;
        };
        // Cleanup may close this nested route before the parent's already-
        // admitted teardown owner resumes. Only use the raw parent ownership
        // edge after closure has also drained every admitted dereference.
        if !control.is_closed_and_drained() {
            return false;
        }
        control
    };
    if control.claim_teardown() != crate::lifetime::local_handles::TeardownClaim::Won {
        return false;
    }
    // SAFETY: the stable pin proves the allocation live and the successful
    // claim makes this path the only authority allowed to detach/publish it.
    // On the cleanup fallback, the exact control proves access is closed and
    // fully drained while the parent roster retains allocation ownership.
    unsafe { (*sup).parent = ptr::null_mut() };
    // SAFETY: the claimed detached allocation remains live through stop or a
    // fail-closed handoff back to canonical cleanup.
    unsafe { roots::hew_shutdown_register_supervisor(sup) };
    drop(pin);
    true
}

#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn take_nested_supervisor_roster(
    sup: *mut HewSupervisor,
) -> Vec<(
    *mut HewSupervisor,
    crate::lifetime::local_handles::HewLocalPidId,
    Option<SupervisorChildSpec>,
)> {
    // SAFETY: callers keep `sup` live and transfer the complete nested roster
    // as one lock-protected ownership unit.
    let mut roster = unsafe { &(*sup).roster }.lock_or_recover();
    debug_assert_eq!(
        roster.child_supervisors.len(),
        roster.child_supervisor_tokens.len()
    );
    debug_assert_eq!(
        roster.child_supervisors.len(),
        roster.child_supervisor_specs.len()
    );
    let supervisors = std::mem::take(&mut roster.child_supervisors);
    let tokens = std::mem::take(&mut roster.child_supervisor_tokens);
    let specs = std::mem::take(&mut roster.child_supervisor_specs);
    supervisors
        .into_iter()
        .zip(tokens)
        .zip(specs)
        .map(|((supervisor, token), spec)| (supervisor, token, spec))
        .collect()
}

fn take_nested_supervisor_slot(
    sup: *mut HewSupervisor,
    index: usize,
) -> Option<(
    *mut HewSupervisor,
    crate::lifetime::local_handles::HewLocalPidId,
)> {
    // SAFETY: callers retain exclusive teardown ownership over `sup`.
    let mut roster = unsafe { &(*sup).roster }.lock_or_recover();
    let pointer = roster.child_supervisors.get_mut(index)?;
    let supervisor_ptr = std::mem::replace(pointer, ptr::null_mut());
    if supervisor_ptr.is_null() {
        return None;
    }
    let token = std::mem::replace(
        &mut roster.child_supervisor_tokens[index],
        crate::lifetime::local_handles::HewLocalPidId::INVALID,
    );
    roster.child_supervisor_specs[index].take();
    Some((supervisor_ptr, token))
}

/// The self actor has quiesced, transferring its pending invocation to this
/// unique teardown owner. Keep siblings/config live until typed cleanup ends.
#[cfg(not(target_arch = "wasm32"))]
pub(super) unsafe fn drain_cancelled_native_group(
    sup: *mut HewSupervisor,
    deadline: Instant,
) -> bool {
    // SAFETY: The unique teardown claim retains the parent and exclusively owns its constructor after self-actor quiescence.
    let Some(mut group) = unsafe { &(*sup).roster }
        .lock_or_recover()
        .pending_group_restart
        .take()
    else {
        return true;
    };
    if let Some(construction) = group.construction.as_mut() {
        loop {
            group.readiness.clear();
            // SAFETY: The unique teardown claim retains the parent and exclusively owns its constructor after self-actor quiescence.
            if unsafe { construction.drain_cancelled(sup) } {
                break;
            }
            if Instant::now() >= deadline {
                // SAFETY: The unique teardown claim retains the parent and exclusively owns its constructor after self-actor quiescence.
                unsafe { &(*sup).roster }
                    .lock_or_recover()
                    .pending_group_restart = Some(group);
                return false;
            }
            group.readiness.wait(deadline);
        }
        group.construction.take();
    }
    group.abandon();
    true
}

/// What a poll of a [`SupervisorTeardown`] found.
pub(crate) enum TeardownPoll {
    /// The teardown is over: true when it reclaimed the tree, false when it
    /// handed the tree back to runtime cleanup.
    Done(bool),
    /// It waits; `moved` when it got further on the way.
    Waiting { moved: bool },
}

/// One supervisor's teardown, taken as far as it can go at each poll.
///
/// Each wait ends on an edge its owner raises, never on a clock: a stop hook
/// or a resource's close takes as long as it needs. The teardown returns at
/// each wait; a [`TeardownTask`] runs it as scheduled work, beside the
/// program rather than beneath it.
pub(crate) struct SupervisorTeardown {
    sup: *mut HewSupervisor,
    teardown: crate::lifetime::local_handles::SupervisorTeardownLease,
    stage: Stage,
    /// Set once every handle pin has drained.
    access: Option<ClosedSupervisorAccess>,
    /// Children still to release, the next one last.
    children: Vec<TeardownChild>,
    /// A child that could not end was left in its slot: the tree goes back to
    /// runtime cleanup once the rest have stopped.
    left_child: bool,
}

// SAFETY: the claimed teardown is the allocation's only owner; whichever one
// thread polls it holds it.
unsafe impl Send for SupervisorTeardown {}

/// A roster entry the teardown releases. Declaration identities are shared
/// across actor and nested-supervisor children even though their physical
/// roster slots are separate, so release order is the exact reverse of
/// construction order rather than one kind followed by the other.
enum TeardownChild {
    Actor { index: usize, stop_ns: i64 },
    Supervisor { index: usize, stop_ns: i64 },
}

enum Stage {
    /// The self actor finishes its last turn.
    SelfActor,
    /// The group restart the stop interrupted: its constructor finishes its
    /// cleanup, and each sibling it was still stopping finishes within its
    /// own bound before any other child stops.
    Constructor(PendingGroupRestart),
    /// Admitted handle operations release their pins.
    Pins(ClosedSupervisorAccess),
    /// The next child, latest started first.
    Children,
    /// A nested supervisor's own teardown, then its retiring incarnations.
    Nested {
        teardown: Option<Box<SupervisorTeardown>>,
        control: Option<Arc<crate::lifetime::local_handles::SupervisorControl>>,
        /// The nested supervisor's completion, retained among the retiring.
        completion: Option<Arc<crate::actor_native::NativeActorCompletion>>,
        escalated: bool,
    },
    /// A child's stop, until its cleanup, stop hooks included, finishes.
    Stopping {
        stop: child_stop::ChildStop,
        index: usize,
    },
    /// Detached incarnations finish.
    Retiring,
    /// Reclaimed or handed back.
    Done,
}

/// Where one step of a teardown left it.
enum Move {
    Wait(Stage, bool),
    To(Stage),
    HandBack(&'static str),
    Finished,
}

impl SupervisorTeardown {
    /// Begin the teardown `teardown` claimed: cancellation closes publication
    /// and the self actor stops, whose quiescence transfers any pending
    /// constructor to this owner.
    ///
    /// # Safety
    ///
    /// The caller holds `sup`'s teardown claim and hands the live allocation
    /// to this teardown, which consumes it.
    pub(crate) unsafe fn new(
        sup: *mut HewSupervisor,
        teardown: crate::lifetime::local_handles::SupervisorTeardownLease,
    ) -> Self {
        request_supervisor_shutdown(sup);
        // SAFETY: the claim keeps `sup` live.
        let self_actor = unsafe { (*sup).self_actor };
        if !self_actor.is_null() {
            // SAFETY: the self actor lives as long as its supervisor.
            unsafe { actor::begin_end(self_actor, crate::actor_native::EndCause::Stop) };
        }
        Self {
            sup,
            teardown,
            stage: Stage::SelfActor,
            access: None,
            children: Vec::new(),
            left_child: false,
        }
    }

    /// Take the teardown as far as it can go without waiting.
    pub(crate) fn poll(&mut self) -> TeardownPoll {
        let mut moved = false;
        loop {
            let stage = std::mem::replace(&mut self.stage, Stage::Done);
            match self.step(stage) {
                Move::Wait(stage, further) => {
                    self.stage = stage;
                    return TeardownPoll::Waiting {
                        moved: moved || further,
                    };
                }
                Move::To(stage) => {
                    self.stage = stage;
                    moved = true;
                }
                Move::HandBack(reason) => {
                    set_last_error(reason);
                    return TeardownPoll::Done(self.hand_back());
                }
                Move::Finished => {
                    self.finish();
                    return TeardownPoll::Done(true);
                }
            }
        }
    }

    /// Whether what the teardown waits for has ended, so a poll goes further.
    pub(crate) fn can_advance(&self) -> bool {
        match &self.stage {
            Stage::SelfActor => self.self_actor_quiescent(),
            Stage::Constructor(group) => group.readiness.is_ready() || group.stops_can_advance(),
            Stage::Pins(access) => !access.control.has_pins() && self.restart_timers_drained(),
            Stage::Children | Stage::Done => true,
            Stage::Nested {
                teardown,
                escalated,
                ..
            } => {
                (!escalated && self.control().terminating())
                    || teardown
                        .as_ref()
                        .map_or_else(|| self.retiring_finished(), |nested| nested.can_advance())
            }
            Stage::Stopping { stop, .. } => stop.can_advance(),
            Stage::Retiring => self.retiring_finished(),
        }
    }

    /// Whether no delayed restart still borrows the supervisor. Its timers
    /// saw the cancellation and each lets go on its own, raising an edge.
    fn restart_timers_drained(&self) -> bool {
        // SAFETY: the claim keeps `sup` and its timer control live.
        unsafe { &(*self.sup).restart_timers }.is_drained()
    }

    fn control(&self) -> &Arc<crate::lifetime::local_handles::SupervisorControl> {
        &self
            .access
            .as_ref()
            .expect("access closes before any child is released")
            .control
    }

    fn self_actor_quiescent(&self) -> bool {
        // SAFETY: the claim keeps `sup` and its self actor live.
        let self_actor = unsafe { (*self.sup).self_actor };
        self_actor.is_null() || actor_is_supervisor_quiescent(self_actor)
    }

    fn retiring_finished(&self) -> bool {
        // SAFETY: the claim keeps `sup` live.
        unsafe { &(*self.sup).roster }
            .lock_or_recover()
            .retiring_children
            .iter()
            .all(|completion| completion.is_settled())
    }

    /// Whether a stall left a retiring incarnation behind, such as a nested
    /// tree another stop drove: this tree is left behind with it.
    fn retiring_left(&self) -> bool {
        // SAFETY: the claim keeps `sup` live.
        unsafe { &(*self.sup).roster }
            .lock_or_recover()
            .retiring_children
            .iter()
            .any(|completion| completion.is_left())
    }

    fn step(&mut self, stage: Stage) -> Move {
        match stage {
            Stage::SelfActor => {
                if !self.self_actor_quiescent() {
                    return Move::Wait(Stage::SelfActor, false);
                }
                // SAFETY: self-actor quiescence handed the pending constructor
                // to this unique teardown claim.
                let group = unsafe { &(*self.sup).roster }
                    .lock_or_recover()
                    .pending_group_restart
                    .take();
                match group {
                    Some(group) => Move::To(Stage::Constructor(group)),
                    None => self.close_access(),
                }
            }
            Stage::Constructor(mut group) => {
                group.readiness.clear();
                if let Some(construction) = group.construction.as_mut() {
                    // SAFETY: the unique teardown claim retains the parent and
                    // exclusively owns its constructor after self-actor
                    // quiescence.
                    if !unsafe { construction.drain_cancelled(self.sup) } {
                        return Move::Wait(Stage::Constructor(group), false);
                    }
                    group.construction.take();
                }
                let due = group.stops_can_advance();
                if !group.advance_stops() {
                    return Move::Wait(Stage::Constructor(group), due);
                }
                group.abandon();
                // Its typed cleanup may release restart-wait pins, so the
                // pins drain after it.
                self.close_access()
            }
            Stage::Pins(access) => {
                if access.control.has_pins() {
                    return Move::Wait(Stage::Pins(access), false);
                }
                request_supervisor_shutdown(self.sup);
                // A delayed restart may still hold a raw borrow. Its timer saw
                // the cancellation and lets go without the program's help.
                if !self.restart_timers_drained() {
                    return Move::Wait(Stage::Pins(access), false);
                }
                self.access = Some(access);
                self.children = self.collect_children();
                Move::To(Stage::Children)
            }
            Stage::Children => match self.children.pop() {
                None => Move::To(Stage::Retiring),
                Some(TeardownChild::Supervisor { index, stop_ns }) => {
                    self.start_nested(index, stop_ns)
                }
                Some(TeardownChild::Actor { index, stop_ns }) => self.start_child(index, stop_ns),
            },
            Stage::Nested {
                teardown,
                control,
                completion,
                escalated,
            } => self.step_nested(teardown, control, completion, escalated),
            Stage::Stopping { mut stop, index } => {
                let due = stop.can_advance();
                if stop.left() {
                    // A stall left the child behind: it stays in its slot for
                    // runtime cleanup while its siblings stop.
                    store_child_slot(self.sup, index, stop.child());
                    self.left_child = true;
                    return Move::To(Stage::Children);
                }
                if !stop.poll() {
                    return Move::Wait(Stage::Stopping { stop, index }, due);
                }
                // SAFETY: the child's completion has finished all state
                // release; the runtime frees it once its last holder lets go.
                unsafe { actor::release_ended_actor(stop.child()) };
                Move::To(Stage::Children)
            }
            Stage::Retiring => {
                if !self.retiring_finished() {
                    Move::Wait(Stage::Retiring, false)
                } else if self.left_child || self.retiring_left() {
                    // The tree is left behind as its child is: whatever waits
                    // for its end, a parent's teardown included, goes on.
                    self.control().leave_terminal();
                    Move::HandBack("supervisor teardown left a child that could not end")
                } else {
                    Move::Finished
                }
            }
            Stage::Done => unreachable!("a finished teardown is not polled"),
        }
    }

    /// A nested supervisor's teardown runs inside its parent's; its retiring
    /// incarnations finish after it. A parent stop that turns into
    /// termination terminates the subtree too. A subtree whose teardown
    /// handed it back, because a child in it could not end, is left behind as
    /// that child is, and its siblings stop.
    fn step_nested(
        &mut self,
        mut teardown: Option<Box<SupervisorTeardown>>,
        control: Option<Arc<crate::lifetime::local_handles::SupervisorControl>>,
        mut completion: Option<Arc<crate::actor_native::NativeActorCompletion>>,
        mut escalated: bool,
    ) -> Move {
        let mut moved = false;
        if !escalated && self.control().terminating() {
            if let Some(control) = control.as_deref() {
                control.request_terminate();
            }
            escalated = true;
            moved = true;
        }
        if let Some(nested) = teardown.as_mut() {
            match nested.poll() {
                TeardownPoll::Done(complete) => {
                    if !complete {
                        if let Some(left) = completion.take() {
                            // SAFETY: the claim keeps `sup` live.
                            unsafe { &(*self.sup).roster }
                                .lock_or_recover()
                                .retiring_children
                                .retain(|pending| !Arc::ptr_eq(pending, &left));
                        }
                        self.left_child = true;
                    }
                    teardown = None;
                    moved = true;
                }
                TeardownPoll::Waiting { moved: further } => {
                    let stage = Stage::Nested {
                        teardown,
                        control,
                        completion,
                        escalated,
                    };
                    return Move::Wait(stage, moved || further);
                }
            }
        }
        if !self.retiring_finished() {
            let stage = Stage::Nested {
                teardown,
                control,
                completion,
                escalated,
            };
            return Move::Wait(stage, moved);
        }
        Move::To(Stage::Children)
    }

    /// Close handle admission; the pins already admitted drain next.
    fn close_access(&mut self) -> Move {
        if take_fail_next_supervisor_access_close() {
            return Move::HandBack("supervisor handle pins did not drain before reclamation");
        }
        // SAFETY: the claim retains the allocation through admission closure.
        let Some((control, handles)) = (unsafe { begin_supervisor_access_close(self.sup) }) else {
            return Move::HandBack("supervisor teardown lost its stable control");
        };
        Move::To(Stage::Pins(ClosedSupervisorAccess { control, handles }))
    }

    fn collect_children(&self) -> Vec<TeardownChild> {
        // SAFETY: access is closed and every pin drained: the roster is this
        // owner's alone.
        let roster = unsafe { &(*self.sup).roster }.lock_or_recover();
        let mut children = Vec::new();
        for (index, (pointer, spec)) in roster
            .child_supervisors
            .iter()
            .zip(&roster.child_supervisor_specs)
            .enumerate()
        {
            if !pointer.is_null() {
                // Legacy attached supervisors without a declaration go last.
                let identity = spec.as_ref().map_or(0, |spec| spec.identity);
                let stop_ns = spec.as_ref().map_or(-1, |spec| spec.stop_ns);
                children.push((identity, TeardownChild::Supervisor { index, stop_ns }));
            }
        }
        for (index, child) in roster.children.iter().enumerate() {
            if !child.is_null() {
                let spec = &roster.child_specs[index];
                children.push((
                    spec.identity,
                    TeardownChild::Actor {
                        index,
                        stop_ns: spec.stop_ns,
                    },
                ));
            }
        }
        super::restart_policy::stop_order(&mut children, &roster.native_startup_order, |entry| {
            entry.0
        });
        // The next one to release is popped from the end.
        children.into_iter().rev().map(|(_, child)| child).collect()
    }

    fn start_nested(&mut self, index: usize, stop_ns: i64) -> Move {
        let Some((pointer, token)) = take_nested_supervisor_slot(self.sup, index) else {
            return Move::To(Stage::Children);
        };
        let completion = retain_nested_completion(self.sup, token);
        // SAFETY: the supervisor retains its runtime and stable control until
        // this unique teardown owner publishes completion.
        let handles = unsafe { &*(*self.sup).handles };
        let control = handles.supervisor_control_for_raw(token, pointer);
        if let Some(control) = control.as_ref() {
            control.inherit_stop_deadline(Arc::clone(self.control()), stop_ns);
        }
        // SAFETY: the extracted pointer and token are one roster entry.
        let teardown = if unsafe { claim_nested_supervisor_for_detach(pointer, token) } {
            // SAFETY: this claim owns the nested teardown exactly once.
            unsafe { Self::claimed_nested(pointer, self.teardown.clone()) }.map(Box::new)
        } else {
            None
        };
        Move::To(Stage::Nested {
            teardown,
            control,
            completion,
            escalated: false,
        })
    }

    /// Begin a detached nested supervisor's teardown inside its parent's.
    ///
    /// # Safety
    ///
    /// The caller won `sup`'s teardown claim and its detach published it as a
    /// root.
    unsafe fn claimed_nested(
        sup: *mut HewSupervisor,
        teardown: crate::lifetime::local_handles::SupervisorTeardownLease,
    ) -> Option<Self> {
        request_supervisor_shutdown(sup);
        // Retire the public route before the teardown begins.
        // SAFETY: the claimed teardown owner retains this supervisor.
        if unsafe { begin_supervisor_access_close(sup) }.is_none() {
            // SAFETY: closure failed without consuming the claimed allocation.
            unsafe { return_supervisor_to_runtime_cleanup(sup) };
            return None;
        }
        // SAFETY: the detach registered the live allocation as a root.
        unsafe { roots::hew_shutdown_unregister_supervisor(sup) };
        run_supervisor_teardown_hook_for_test();
        // SAFETY: the claim and the allocation pass to the teardown.
        Some(unsafe { Self::new(sup, teardown) })
    }

    fn start_child(&mut self, index: usize, stop_ns: i64) -> Move {
        let taken_over = take_role_stop(self.sup, index);
        let child = take_child_slot(self.sup, index);
        if child.is_null() {
            return Move::To(Stage::Children);
        }
        // SAFETY: this unique teardown owner keeps the detached child live
        // until its stop ends.
        let stop = unsafe {
            child_stop::ChildStop::begin(
                child,
                stop_ns,
                taken_over,
                None,
                Some(Arc::clone(self.control())),
                None,
            )
        };
        Move::To(Stage::Stopping { stop, index })
    }

    fn finish(&mut self) {
        let access = self
            .access
            .take()
            .expect("a finished teardown closed access");
        // Every incarnation a pending group restart stopped has finished.
        // SAFETY: the claim keeps `sup` live.
        let pending = unsafe { &(*self.sup).roster }
            .lock_or_recover()
            .pending_group_restart
            .take();
        if let Some(group) = pending {
            group.abandon();
        }
        // SAFETY: teardown ownership was claimed once for this supervisor, the
        // self actor is no longer dispatching, and every child is released.
        let mut s = unsafe { Box::from_raw(self.sup) }; // ALLOCATOR-PAIRING: GlobalAlloc
        if !s.self_actor.is_null() {
            // SAFETY: self_actor was stopped and waited for; it is no longer
            // dispatching. Its state is this allocation, so it is detached
            // before the runtime frees the actor once its last holder lets go.
            unsafe {
                (*s.self_actor).state = ptr::null_mut();
                (*s.self_actor).state_size = 0;
                actor::release_ended_actor(s.self_actor);
            }
            s.self_actor = ptr::null_mut();
        }

        let (pools, config_buf, config_drop_fn) = {
            let mut roster = s.roster.lock_or_recover();
            let pools = std::mem::take(&mut roster.pool_slots);
            let config_buf = std::mem::replace(&mut roster.config_buf, ptr::null_mut());
            let config_drop_fn = roster.config_drop_fn.take();
            roster.config_size = 0;
            (pools, config_buf, config_drop_fn)
        };

        // Free pool slots. Each pool was Box-allocated by
        // hew_supervisor_pool_add_slot; pool_specs Drop impl handles name
        // deallocation.
        for pool in pools {
            if !pool.is_null() {
                // SAFETY: pool was created by Box::into_raw in hew_supervisor_pool_add_slot.
                unsafe { drop(Box::from_raw(pool)) }; // ALLOCATOR-PAIRING: GlobalAlloc
            }
        }

        // Free the construction-time config buffer (the init-closure restart
        // model's dynamic-data source). Freed EXACTLY ONCE here: every child
        // spec holds only a BORROW of this pointer, and the thunks only ever
        // read it. After every child actor and spec is released, no live
        // thunk can run, so the buffer has no remaining readers.
        if !config_buf.is_null() {
            // The config buffer is a flat snapshot of the moved-in config
            // value, so it OWNS the config struct's inner owned fields
            // (`string`/`bytes`/…) — the thunks only CLONE from them into actor
            // state. Run the config struct's drop-inplace glue to release the
            // buffer's own inner owned fields BEFORE the flat free; without it
            // those fields leak. `None` for an all-scalar config.
            if let Some(drop_fn) = config_drop_fn {
                // SAFETY: drop_fn is the codegen-emitted
                // `__hew_record_drop_inplace_<ConfigTy>` for this buffer's
                // config struct; config_buf points at a fully-initialised
                // instance of it. Runs exactly once (config_buf is freed below).
                unsafe { drop_fn(config_buf) };
            }
            // SAFETY: config_buf was a sized-block allocation adopted from
            // codegen via hew_supervisor_add_child_spec /
            // hew_supervisor_set_child_init_fn. Inner owned fields were
            // released above; this free reclaims the config wrapper itself.
            unsafe { crate::mem::buf_free(config_buf) }; // ALLOCATOR-PAIRING: GlobalAlloc
        }
        drop(s);
        finish_supervisor_reclamation(&access);
        self.stage = Stage::Done;
    }

    /// Give the live tree back to canonical runtime cleanup, a released child
    /// back in its slot.
    fn hand_back(&mut self) -> bool {
        match std::mem::replace(&mut self.stage, Stage::Done) {
            Stage::Constructor(group) => {
                // SAFETY: the claim keeps `sup` live.
                unsafe { &(*self.sup).roster }
                    .lock_or_recover()
                    .pending_group_restart = Some(group);
            }
            Stage::Stopping { stop, index } => store_child_slot(self.sup, index, stop.child()),
            Stage::Nested {
                teardown: Some(mut nested),
                ..
            } => {
                nested.hand_back();
            }
            _ => {}
        }
        // SAFETY: no ownership was consumed; the allocation is live.
        unsafe { return_supervisor_to_runtime_cleanup(self.sup) };
        false
    }
}

/// A supervisor's teardown run as scheduled work (spec 5.10.5): a worker runs
/// it on the threaded runtime, and the driver as one of its participants. It
/// runs until its first wait, then parks until the program moves, so the
/// stop request returns at once and whatever waits for the stop waits on the
/// tree's completion like any other wait. A parked teardown is a waiter: the
/// idle point recovers a stall in what it stops.
pub(crate) struct TeardownTask {
    ready: crate::wake::scheduled::ReadyState,
    stop: Mutex<Option<SupervisorTeardown>>,
}

impl TeardownTask {
    /// Publish `stop` to run. A runtime without workers runs it here, to its
    /// end or to the wait it can never leave, where it hands the tree back to
    /// runtime cleanup.
    pub(crate) fn publish(stop: SupervisorTeardown) {
        let task = Arc::new(Self {
            ready: crate::wake::scheduled::ReadyState::queued(),
            stop: Mutex::new(Some(stop)),
        });
        task.schedule();
    }

    fn schedule(self: Arc<Self>) {
        if crate::driver::active() {
            crate::driver::publish_work(self);
        } else if crate::platform::executor::actor_progress_available() {
            #[cfg(not(target_arch = "wasm32"))]
            crate::scheduler::enqueue_work(self);
        } else {
            self.run_here();
        }
    }

    /// No worker can run what the teardown waits for: take it as far as it
    /// goes, then give what is left back to runtime cleanup.
    fn run_here(&self) {
        if !self.ready.try_begin() {
            return;
        }
        let mut guard = self.stop.lock_or_recover();
        if let Some(mut stop) = guard.take() {
            loop {
                match stop.poll() {
                    TeardownPoll::Done(_) => break,
                    TeardownPoll::Waiting { moved: true } => {}
                    TeardownPoll::Waiting { moved: false } if stop.can_advance() => {}
                    TeardownPoll::Waiting { moved: false } => {
                        set_last_error("supervisor teardown outlived its scheduler");
                        stop.hand_back();
                        break;
                    }
                }
            }
        }
        drop(guard);
        let _ = self.ready.finish(true);
    }
}

impl crate::wake::scheduled::ReadyWork for TeardownTask {
    fn poll(self: Arc<Self>) {
        if !self.ready.try_begin() {
            return;
        }
        loop {
            // Sampled before the look, so an edge raised while it looks wakes
            // it again.
            let edge = crate::program_end::EdgeSample::take();
            let outcome = {
                let mut guard = self.stop.lock_or_recover();
                let outcome = guard.as_mut().map(SupervisorTeardown::poll);
                if matches!(outcome, None | Some(TeardownPoll::Done(_))) {
                    *guard = None;
                }
                outcome
            };
            match outcome {
                None | Some(TeardownPoll::Done(_)) => {
                    let _ = self.ready.finish(true);
                    return;
                }
                // What it waits for changed without an edge of its own.
                Some(TeardownPoll::Waiting { moved: true }) => {}
                Some(TeardownPoll::Waiting { moved: false }) => {
                    if self.ready.finish(false) {
                        // Notified while it looked: look again.
                        self.ready.begin();
                    } else {
                        crate::program_end::park_until_edge(self, edge);
                        return;
                    }
                }
            }
        }
    }
}

impl crate::program_end::EdgeWaiter for TeardownTask {
    fn wake(self: Arc<Self>) {
        if self.ready.notify() {
            self.schedule();
        }
    }
}

impl Drop for TeardownTask {
    fn drop(&mut self) {
        // A scheduler that shut down with the task still queued: the tree
        // goes back to runtime cleanup.
        if let Some(mut stop) = self.stop.get_mut().ok().and_then(Option::take) {
            set_last_error("supervisor teardown outlived its scheduler");
            stop.hand_back();
        }
    }
}

/// Begin `sup`'s teardown as scheduled work and return.
///
/// # Safety
///
/// The caller holds `sup`'s teardown claim and hands it the live allocation.
pub(crate) unsafe fn publish_teardown(
    sup: *mut HewSupervisor,
    teardown: crate::lifetime::local_handles::SupervisorTeardownLease,
) {
    // SAFETY: forwarded from the caller.
    TeardownTask::publish(unsafe { SupervisorTeardown::new(sup, teardown) });
}

/// Restart a child from its spec, returning the new actor pointer.
///
/// # Safety
///
/// `sup` must be valid and `index` must be within `child_count` (for
/// restarts) or equal to `child_count` (for initial spawns, where the
/// caller is responsible for pushing the result onto the `children` vec).
fn restart_snapshot_is_current(
    sup: *mut HewSupervisor,
    index: usize,
    spec_identity: u64,
    spec_revision: u64,
    template: &Arc<ChildStateTemplate>,
) -> bool {
    // SAFETY: caller keeps the supervisor allocation live for this operation.
    let roster = unsafe { &(*sup).roster }.lock_or_recover();
    roster.child_specs.get(index).is_some_and(|spec| {
        spec.identity == spec_identity
            && spec.revision == spec_revision
            && Arc::ptr_eq(&spec.state_template, template)
    })
}

pub(super) fn fail_restart_snapshot(
    sup: *mut HewSupervisor,
    index: usize,
    spec_identity: u64,
    spec_revision: u64,
    template: &Arc<ChildStateTemplate>,
) {
    // SAFETY: caller keeps the allocation live; roster mutation is serialized.
    let mut roster = unsafe { &(*sup).roster }.lock_or_recover();
    // SAFETY: the caller keeps the owner live; cancellation freezes slots.
    if unsafe { (*sup).cancelled.load(Ordering::Acquire) } {
        return;
    }
    let child_specs = &mut roster.child_specs;
    let Some(spec) = child_specs.get_mut(index) else {
        return;
    };
    if spec.identity != spec_identity
        || spec.revision != spec_revision
        || !Arc::ptr_eq(&spec.state_template, template)
    {
        return;
    }
    apply_restart_backoff(spec);
    // SAFETY: the same roster guard protects child-slot mutation.
    if let Some(slot) = roster.children.get_mut(index) {
        *slot = ptr::null_mut();
    }
}

pub(super) fn publish_restart_snapshot(
    sup: *mut HewSupervisor,
    index: usize,
    spec_identity: u64,
    spec_revision: u64,
    template: &Arc<ChildStateTemplate>,
    child: *mut HewActor,
) -> bool {
    // SAFETY: caller keeps the allocation live; roster mutation is serialized.
    let mut roster = unsafe { &(*sup).roster }.lock_or_recover();
    // SAFETY: shutdown publishes cancellation before capturing role targets.
    if unsafe { (*sup).cancelled.load(Ordering::Acquire) } {
        return false;
    }
    // SAFETY: caller keeps the allocation live through this guarded publish.
    let sup_actor_id = supervisor_actor_id(sup);
    // SAFETY: the roster guard above provides exclusive spec access.
    let child_specs = &mut roster.child_specs;
    let Some(spec) = child_specs.get_mut(index) else {
        return false;
    };
    if spec.identity != spec_identity
        || spec.revision != spec_revision
        || !Arc::ptr_eq(&spec.state_template, template)
    {
        return false;
    }

    // Complete registration while the exact-generation check and slot store
    // are still indivisible. A state-drop setter may have published into the
    // shared descriptor after this restart's initial snapshot; reload it here
    // so no late actor can replace the back-filled predecessor with `None`.
    if !child.is_null() {
        if let Some(drop_fn) = template.allocation.state_drop.load() {
            // SAFETY: `child` is the unpublished actor built from this exact
            // spec generation and the descriptor matches its state layout.
            unsafe { actor::hew_actor_set_state_drop(child, drop_fn) };
        }
        if let Some(clone_fn) = template.clone_fn {
            // SAFETY: same exact-generation argument as the drop descriptor.
            unsafe { actor::hew_actor_set_state_clone(child, clone_fn) };
        }
    }
    // Adoption is the commit point: the roster takes the allocation from the
    // runtime, which would otherwise free it after its terminal cleanup. A
    // child that already ended or began retiring is not published.
    // SAFETY: the caller keeps `child` live through this publish and has
    // written its supervision edge.
    if !child.is_null() && !crate::lifetime::live_actors::adopt_supervised_child(unsafe { &*child })
    {
        return false;
    }
    circuit_breaker_record_success(spec, sup_actor_id);
    if !child.is_null() {
        spec.backoff.published();
    }
    // SAFETY: the same roster guard protects child-slot mutation.
    if let Some(slot) = roster.children.get_mut(index) {
        *slot = child;
    }
    if child.is_null() {
        return true;
    }
    let slot = role_book::Slot::actor(u32::try_from(index).unwrap_or(u32::MAX));
    // SAFETY: the caller keeps `sup` and `child` live through this publish.
    unsafe { close_child_if_ending(sup, child) };
    // SAFETY: as above.
    let effects = unsafe { &(*sup).book }.write(
        slot,
        role_book::Event::Installed(unsafe { actor_occupant(child) }),
    );
    drop(roster);
    apply_effects(sup, slot, effects);
    true
}

unsafe fn discard_unpublished_restart(child: *mut HewActor, stop_ns: i64) {
    if child.is_null() {
        return;
    }
    // SAFETY: the child was freshly spawned but never published in a roster
    // slot, so this thread is its only lifecycle owner; its stop is bounded by
    // its declaration's `stop:` clause.
    unsafe {
        child_stop::stop_detached(child, stop_ns);
        let _ = actor::hew_actor_free(child);
    }
}

pub(crate) unsafe fn restart_child_from_spec(
    sup: *mut HewSupervisor,
    index: usize,
) -> *mut HewActor {
    // SAFETY: forwards the caller's liveness contract; no identity constraint
    // is needed for construction and direct index-based administrative calls.
    unsafe { restart_child_from_spec_expected(sup, index, None) }
}

#[expect(
    clippy::too_many_lines,
    reason = "one linear restart transaction keeps snapshot, spawn, registration, lifecycle, and exact-generation publish visibly ordered"
)]
pub(crate) unsafe fn restart_child_from_spec_expected(
    sup: *mut HewSupervisor,
    mut index: usize,
    expected_identity: Option<u64>,
) -> *mut HewActor {
    // Snapshot every spec scalar and retain the immutable template generation
    // under the roster lock. The Arc is the template lifetime lease: setters
    // may publish a replacement generation and remove_child may extract/drop
    // the spec immediately after this section, but neither can reclaim the
    // bytes this restart will read. Clone/init callbacks deliberately run after
    // the lock is released so unsafe out-of-tree callbacks may re-enter a
    // supervisor API without self-deadlocking.
    let (
        spec_identity,
        spec_revision,
        template,
        child_sys_dispatch,
        opts,
        state_drop_fn,
        lifecycle_fn,
        init_fn,
        config,
        stop_ns,
    ) = {
        // SAFETY: caller guarantees `sup` is live; the guard serializes roster access.
        let roster = unsafe { &(*sup).roster }.lock_or_recover();
        let child_specs = &roster.child_specs;
        if let Some(identity) = expected_identity {
            let Some(current_index) = child_specs
                .iter()
                .position(|candidate| candidate.identity == identity)
            else {
                return ptr::null_mut();
            };
            index = current_index;
        }
        let Some(spec) = child_specs.get(index) else {
            return ptr::null_mut();
        };
        // Native declarations are driven by the pending resumable transaction.
        if spec.native_spawn.is_some() {
            return ptr::null_mut();
        }
        let template = Arc::clone(&spec.state_template);
        let opts = HewActorOpts {
            init_state: template.allocation.state,
            state_size: template.allocation.size,
            dispatch: spec.dispatch,
            mailbox_capacity: spec.mailbox_capacity,
            overflow: spec.overflow,
            coalesce_match_fn: spec.coalesce_match_fn,
            coalesce_fallback: spec.coalesce_fallback,
            budget: 0,
            cycle_capable: spec.cycle_capable,
            message_drop_fn: spec.message_drop_fn,
        };
        (
            spec.identity,
            spec.revision,
            template,
            spec.sys_dispatch,
            opts,
            spec.state_template.allocation.state_drop.load(),
            spec.lifecycle_fn,
            spec.init_fn,
            spec.config,
            spec.stop_ns,
        )
    };
    run_restart_spec_snapshot_hook_for_test();

    let state_clone_fn = template.clone_fn;
    let borrows_shallow_template = init_fn.is_none()
        && state_clone_fn.is_none()
        && (template.borrows_typed_fields || (opts.state_size != 0 && !opts.init_state.is_null()));

    // ── v0.6 init-closure restart model — the leading branch ────────────
    //
    // When the spec carries an `init_fn`, the thunk PRODUCES the child's state
    // (initial spawn AND every restart) by re-running every init-arg
    // expression against the supervisor's config. This REPLACES the byte-copy
    // template / clone-fn template paths below: there is no captured template
    // to clone, so each incarnation gets fresh, unaliased owned values — the
    // structural fix for the byte-copy-template-replay aliasing hazard that
    // the retired init-arg bit-copy refusal used to wall off in the checker.
    //
    // Ownership/drop contract (the memory-safety crux):
    //  - The thunk returns a fresh, fully-owned state wrapper (`res.state`).
    //  - On thunk OOM (`res.state == null`): fail closed exactly like the
    //    clone-OOM path — apply backoff, leave the slot null, do NOT advance
    //    the circuit breaker. The crash was already counted by `record_restart`.
    //  - On success: ownership of `res.state` transfers to
    //    `hew_actor_spawn_opts_adopt` (no second deep-copy). The new actor's
    //    `state_drop_fn` (registered below) frees its owned fields on the NEXT
    //    crash/teardown. The config buffer is only READ; it is freed once at
    //    supervisor teardown.
    //  - Adopt-failure free-path: `hew_actor_spawn_opts_adopt` `buf_free`s the
    //    wrapper on failure (it cannot run `state_drop_fn`, so inner owned
    //    fields leak — OOM-only, identical to the existing clone path, tolerated
    //    because spawn-failure here implies system-wide OOM and the supervisor
    //    escalates). The restart still fails closed (null new_child below).
    //    Re-confirmed for the owned config-init thunk (the per-field deep-clone
    //    path): the thunk-produced wrapper now genuinely carries inner owned
    //    heap fields (a cloned `string`/`bytes`), so this leg leaks them on an
    //    adopt OOM — strictly OOM-only, the same bounded leak as the clone
    //    path. Do NOT add a speculative `state_drop_fn` call on this leg: the
    //    wrapper layout the drop fn expects is only guaranteed once adopt has
    //    fully initialised the actor, so dropping a half-adopted wrapper could
    //    double-free. The bounded OOM leak is the correct fail-closed posture.
    let new_child = if let Some(init_fn) = init_fn {
        // SAFETY: `init_fn` is a codegen-emitted thunk matching the
        // `HewChildInitFn` contract; `config` is either null or the
        // supervisor-owned config buffer (alive for the supervisor's lifetime).
        let res = unsafe { init_fn(config.cast_const()) };
        if res.state.is_null() {
            // Thunk OOM: fail closed (mirror the clone-OOM policy exactly).
            fail_restart_snapshot(sup, index, spec_identity, spec_revision, &template);
            return ptr::null_mut();
        }
        // Build opts around the thunk-produced state and adopt it (no second
        // copy). `init_state`/`state_size` come from the thunk result, NOT the
        // spec template (which is null/0 on the thunk path).
        let thunk_opts = HewActorOpts {
            init_state: res.state,
            state_size: res.size,
            dispatch: opts.dispatch,
            mailbox_capacity: opts.mailbox_capacity,
            overflow: opts.overflow,
            coalesce_match_fn: opts.coalesce_match_fn,
            coalesce_fallback: opts.coalesce_fallback,
            budget: 0,
            cycle_capable: opts.cycle_capable,
            message_drop_fn: opts.message_drop_fn,
        };
        // SAFETY: thunk_opts is valid; ownership of `res.state` transfers.
        unsafe { actor::hew_actor_spawn_opts_adopt(&raw const thunk_opts, res.state) }
    } else {
        // ── Legacy template paths (no init_fn) ──────────────────────────
        //
        // Kept for the degenerate stateless/legacy case and out-of-tree C ABI
        // callers. Pick the spawn shape based on whether the actor has a
        // registered deep-clone function.
        //
        // **state_clone_fn registered**: call the codegen-emitted clone fn to
        // produce a fresh, independently-owned wrapper from the spec's template,
        // then hand ownership to `hew_actor_spawn_opts_adopt`. This bypasses the
        // legacy `deep_copy_state` byte-copy that aliased owned heap pointers
        // between `spec.init_state` and `actor.state` (audit C1 UAF).
        //
        // **Null-clone-return policy**: when `clone_fn` itself returns null
        // (OOM allocating the new wrapper), we return early **without** calling
        // `circuit_breaker_record_success`. This is critical: a successful
        // restart's clone has to land before the breaker counts the restart as
        // healed, otherwise repeated null-clones would silently close the
        // breaker and mask OOM. The outer `restart_with_budget_and_strategy`
        // already counted this attempt via `record_restart`, so max-restarts /
        // escalation still fire on persistent failure. A declared backoff also
        // advances; nothing re-drives the failed spawn, so no delay is needed
        // to prevent a retry loop.
        //
        // **state_clone_fn NOT registered**: fall back to the legacy byte-copy
        // path via `hew_actor_spawn_opts`. The Q185(c) checker remains in
        // defence-in-depth so codegen-emitted actors that should have a clone
        // fn don't silently land on this path.
        if let Some(clone_fn) = state_clone_fn {
            if opts.state_size == 0 || opts.init_state.is_null() {
                // Zero-sized or null template: clone is a no-op; nothing to adopt.
                // Use the legacy path (which also produces a null state for the
                // zero-sized case).
                // SAFETY: opts is valid.
                unsafe { actor::hew_actor_spawn_opts(&raw const opts) }
            } else {
                // SAFETY: spec.init_state is a sized-block wrapper of `state_size`
                // bytes, replaced by the clone-aware template at registration
                // time. clone_fn matches the HewStateCloneFn contract.
                let cloned = unsafe { clone_fn(opts.init_state.cast_const()) };
                if cloned.is_null() {
                    // Clone OOM: apply backoff, leave slot null, do NOT advance
                    // circuit-breaker success. The crash that triggered this
                    // restart was already counted by `record_restart` at the
                    // outer level.
                    fail_restart_snapshot(sup, index, spec_identity, spec_revision, &template);
                    return ptr::null_mut();
                }
                // SAFETY: opts is valid; ownership of `cloned` is transferred.
                unsafe { actor::hew_actor_spawn_opts_adopt(&raw const opts, cloned) }
            }
        } else if state_drop_fn.is_some() && !template.borrows_typed_fields {
            // No `state_clone_fn` registered, but `state_drop_fn` IS: the
            // legacy byte-copy path below is only sound for BitCopy actor
            // state (plain-old-data fields with no owned heap pointers). A
            // registered `state_drop_fn` means the actor's state owns heap
            // fields, so byte-copying the template would alias those owned
            // pointers between the template and every spawned incarnation —
            // a double-free on teardown. Codegen-emitted actors never reach
            // this path: they carry an `init_fn` thunk that produces fresh
            // owned values per incarnation. A C-ABI caller that registers
            // `state_drop_fn` without `state_clone_fn` gets a refused restart
            // here instead of a silent alias (#1893).
            set_last_error(format!(
                "hew_supervisor_set_child_state_drop: child {index} registered a state-drop \
                 function without a matching state-clone function; restart refused rather than \
                 byte-copying owned heap state"
            ));
            fail_restart_snapshot(sup, index, spec_identity, spec_revision, &template);
            return ptr::null_mut();
        } else {
            // Either no typed drop exists (BitCopy), or the caller explicitly
            // keeps all pointees alive under the borrowed-state contract.
            // The lease pins wrapper bytes through spawn; external ownership
            // pins pointees through every incarnation's deferred reclamation.
            // Borrowed actors are marked before callbacks or publication below.
            //
            // SAFETY: opts is valid and the selected state contract admits a
            // wrapper byte copy without transferring typed-field ownership.
            unsafe { actor::hew_actor_spawn_opts(&raw const opts) }
        }
    };

    // Set supervisor back-pointer on the new child.
    if !new_child.is_null() {
        // SAFETY: new_child was just spawned and is valid.
        unsafe {
            #[expect(
                clippy::cast_possible_truncation,
                clippy::cast_possible_wrap,
                reason = "child index fits in i32 for any reasonable child count"
            )]
            {
                (*new_child).supervisor = sup.cast::<c_void>();
                (*new_child).supervisor_child_index = index as i32;
            }
            if borrows_shallow_template {
                // The legacy spawn copied only wrapper bytes from the
                // persistent spec. Its embedded fields alias the original
                // external owner, so this incarnation starts without typed-drop
                // authority. Fresh init/clone branches deliberately retain
                // the actor allocator's default owned provenance.
                actor::mark_state_drop_borrowed(new_child);
            }
        }

        // Register the child's SYSTEM entry point on every incarnation. It is
        // carried in the spec, not set post-hoc by the program, so a restarted
        // child receives `#[on(exit)]` / `#[on(down)]` signals exactly as its
        // predecessor did.
        // SAFETY: new_child was just spawned and is valid.
        unsafe { actor::hew_actor_set_sys_dispatch(new_child, child_sys_dispatch) };

        // Register the state-drop callback so restarted actors free their
        // heap-allocated fields (e.g. Vec, String) on teardown.
        if let Some(drop_fn) = state_drop_fn {
            // SAFETY: new_child is valid; drop_fn is a codegen-emitted
            // function with the correct signature.
            unsafe { actor::hew_actor_set_state_drop(new_child, drop_fn) };
        }

        // Register the state-clone callback on the actor itself for symmetry
        // and future direct-spawn restart consumers (the supervisor restart
        // path reads the clone fn from the spec, not the actor, but storing
        // it on the actor matches the state_drop_fn pattern).
        if let Some(clone_fn) = state_clone_fn {
            // SAFETY: new_child is valid; clone_fn is a codegen-emitted
            // function with the correct signature.
            unsafe { actor::hew_actor_set_state_clone(new_child, clone_fn) };
        }

        // Claim the lifecycle linearization point only while this exact spec
        // and template generation still occupy the slot. A remove that wins
        // first prevents the callback; a remove that starts after this check
        // linearizes after lifecycle began. The actor remains unpublished, so
        // a later identity mismatch simply tears it down below.
        if !restart_snapshot_is_current(sup, index, spec_identity, spec_revision, &template) {
            // SAFETY: the actor has not been stored in the supervisor roster.
            unsafe { discard_unpublished_restart(new_child, stop_ns) };
            return ptr::null_mut();
        }

        // Fire the actor's lifecycle wrapper (`init()` / `#[on(start)]`).
        //
        // THE single supervised-lifecycle firing site: both the initial
        // supervised spawn (entered here via `add_child_spec` →
        // `restart_child_from_spec(index == child_count)`) and every
        // supervisor-triggered restart (entered via
        // `restart_with_budget_and_strategy`) flow through this one call, so a
        // supervised actor runs its init/on_start exactly once per incarnation
        // — behaviourally identical to a directly-spawned actor at birth.
        //
        // Fired AFTER state_drop/clone registration and BEFORE
        // `store_child_slot`: the slot store is the visibility edge that makes
        // the child reachable via `sup.<name>`, so init/on_start complete
        // before any external code can message the child (matching the
        // direct-spawn invariant that lifecycle runs before the spawn
        // destination pointer is stored).
        //
        // The wrapper itself acquires the actor's state lock; no lock on
        // `new_child` is held here (the clone path operates on the spec
        // template, not the new actor's lock), so there is no re-entrancy.
        if let Some(lifecycle_fn) = lifecycle_fn {
            // SAFETY: new_child was just spawned and is valid; lifecycle_fn is a
            // codegen-emitted C-ABI wrapper matching the HewLifecycleFn contract.
            unsafe { lifecycle_fn(new_child) };
        }
    }

    // Publish and record circuit success only if both roster identity and the
    // immutable template generation still match after lifecycle. This closes
    // remove/swap and concurrent-setter races without holding the roster lock
    // across arbitrary lifecycle code. For initial spawns the child vec has no
    // slot yet; identity validation still succeeds and the caller pushes it.
    if !new_child.is_null()
        && !publish_restart_snapshot(
            sup,
            index,
            spec_identity,
            spec_revision,
            &template,
            new_child,
        )
    {
        // SAFETY: publication failed, so no supervisor slot owns this actor.
        unsafe { discard_unpublished_restart(new_child, stop_ns) };
        return ptr::null_mut();
    }
    new_child
}

/// Restart a child supervisor from its stored init fn, returning the new
/// supervisor pointer.
///
/// # Safety
///
/// `sup` must be valid and `index` must be within `child_supervisors`.
pub(crate) unsafe fn restart_child_supervisor_from_spec(
    sup: *mut HewSupervisor,
    index: usize,
) -> *mut HewSupervisor {
    let (spawn, old_child, old_token) = {
        // SAFETY: caller keeps `sup` live and the guard protects all three
        // parallel nested-supervisor vectors.
        let guard = unsafe { &(*sup).roster }.lock_or_recover();
        // SAFETY: `sup` remains live for this scoped, lock-protected read.
        let s = &*guard;
        debug_assert_eq!(s.child_supervisors.len(), s.child_supervisor_tokens.len());
        debug_assert_eq!(s.child_supervisors.len(), s.child_supervisor_specs.len());
        let Some(spec) = s.child_supervisor_specs.get(index).and_then(Option::as_ref) else {
            return ptr::null_mut();
        };
        if spec.spent {
            return ptr::null_mut();
        }
        (
            spec.spawn,
            s.child_supervisors[index],
            s.child_supervisor_tokens[index],
        )
    };

    let new_child = match spawn {
        // SAFETY: the constructor was registered alongside this child.
        SupervisorChildSpawn::Legacy(init) => unsafe { init() },
        // Native constructors are driven by the pending group transaction.
        SupervisorChildSpawn::Native { .. } => return ptr::null_mut(),
    };
    if new_child.is_null() {
        return ptr::null_mut();
    }

    // SAFETY: `new_child` and `sup` are valid pointers.
    unsafe {
        (*new_child).parent = sup;
        (*new_child).index_in_parent = index;
        roots::hew_shutdown_unregister_supervisor(new_child);
    }
    // SAFETY: `new_child` is the live allocation returned by `init_fn`.
    let new_token = unsafe { (*new_child).local_pid_id };
    {
        // Publish pointer+token as one exact replacement. If another teardown
        // already removed/replaced this entry while init ran, return the new
        // allocation to top-level cleanup instead of corrupting its roster.
        // SAFETY: caller keeps `sup` live through this publication attempt.
        let mut guard = unsafe { &(*sup).roster }.lock_or_recover();
        // SAFETY: the guard serializes this scoped mutable roster access.
        let s = &mut *guard;
        // SAFETY: shutdown cancellation freezes this roster before snapshot.
        if unsafe { (*sup).cancelled.load(Ordering::Acquire) }
            || s.child_supervisors.get(index).copied() != Some(old_child)
            || s.child_supervisor_tokens.get(index).copied() != Some(old_token)
        {
            // SAFETY: publication failed, so restore top-level ownership of
            // the still-live, otherwise-unpublished allocation.
            unsafe {
                (*new_child).parent = ptr::null_mut();
                roots::hew_shutdown_register_supervisor(new_child);
            }
            return ptr::null_mut();
        }
        // SAFETY: `new_child` is the live allocation returned by `init_fn`.
        let effects = unsafe { s.publish_nested(&(*sup).book, index, new_child, new_token) };
        if let Some(spec) = s.child_supervisor_specs[index].as_mut() {
            spec.backoff.published();
        }
        debug_assert_eq!(s.child_supervisors.len(), s.child_supervisor_tokens.len());
        debug_assert_eq!(s.child_supervisors.len(), s.child_supervisor_specs.len());
        drop(guard);
        apply_effects(
            sup,
            role_book::Slot::nested(u32::try_from(index).unwrap_or(u32::MAX)),
            effects,
        );
    }

    // `old_token` and `new_token` are always distinct here: `local_pid_id` is
    // minted fresh per `hew_supervisor_new` and never reset or reused, so a
    // pointer comparison is the wrong identity check — an allocator (observed
    // on Windows and macOS) can hand the freed `old_child` block straight
    // back out to `new_child`, making `old_child == new_child` true for two
    // genuinely different incarnations. The only real question here is
    // whether there was a previous child to retire at all.
    if !old_child.is_null() {
        retain_nested_completion(sup, old_token);
        stop_local_supervisor(old_token);
    }

    new_child
}
