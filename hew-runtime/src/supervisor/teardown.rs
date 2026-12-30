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
    let (token, parent, index) = unsafe {
        (
            (*sup).local_pid_id,
            (*sup).parent(),
            (*sup).index_in_parent(),
        )
    };
    let completion = crate::lifetime::local_handles::current_supervisor_completion(token);
    if let Some(completion) = &completion {
        completion.begin(cause);
    }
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
    let book = unsafe { &(*sup).book };
    book.begin_ending(ruling);
    book.wake();
}

/// Refuse every later publication, cancel what is being constructed and wake
/// the member starts that wait for their turn.
pub(crate) fn publish_supervisor_cancellation(sup: *mut HewSupervisor) {
    // SAFETY: callers keep `sup` live.
    let sup = unsafe { &*sup };
    sup.cancelled.store(true, Ordering::Release);
    if let Some(control) =
        crate::lifetime::local_handles::current_supervisor_control(sup.local_pid_id)
    {
        control.cancel_construction(crate::fault::HEW_FAULT_CANCELLED);
        #[cfg(all(test, not(target_arch = "wasm32")))]
        if let Some(hook) = CONSTRUCTION_CANCELLED_HOOK.take() {
            hook();
        }
    }
    let starts = Arc::clone(&sup.roster.lock_or_recover().starts);
    starts.finish();
}

/// Whether a supervisor's own actor runs no turn and will run none: the turn
/// that saw it stop can still be on its way out of the actor.
pub(super) fn actor_is_supervisor_quiescent(actor: *mut HewActor) -> bool {
    // SAFETY: callers keep `actor` live throughout their wait.
    let actor = unsafe { &*actor };
    let state = actor.actor_state.load(Ordering::Acquire);
    state != HewActorState::Running as i32
        && state != HewActorState::Runnable as i32
        && !actor.dispatch_active.load(Ordering::Acquire)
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
    if unsafe { (*sup).place() }.is_none() {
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
    Actor(crate::lifetime::live_actors::ActorIncarnation),
    Supervisor {
        token: crate::lifetime::local_handles::HewLocalPidId,
        stop_ns: i64,
    },
}

enum Stage {
    /// The self actor finishes its last turn.
    SelfActor,
    /// The replacement whose `init` the stop interrupted finishes its cleanup.
    Constructor,
    /// Admitted handle operations release their pins.
    Pins(ClosedSupervisorAccess),
    /// The next child, latest started first.
    Children,
    /// A nested supervisor's own teardown runs beside this one.
    Nested {
        token: crate::lifetime::local_handles::HewLocalPidId,
        completion: Arc<crate::actor_native::NativeActorCompletion>,
        escalated: bool,
    },
    /// A child's stop, until its cleanup, stop hooks included, finishes.
    Stopping(child_stop::ChildStop),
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
        let self_actor = unsafe { (*sup).self_actor() };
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

    /// The supervisor whose handle pins the teardown waits to drain.
    fn pin_wait(&self) -> Option<Arc<crate::lifetime::local_handles::SupervisorControl>> {
        match &self.stage {
            Stage::Pins(access) => Some(Arc::clone(&access.control)),
            _ => None,
        }
    }

    /// Whether what the teardown waits for has ended, so a poll goes further.
    pub(crate) fn can_advance(&self) -> bool {
        match &self.stage {
            Stage::SelfActor => self.self_actor_quiescent(),
            Stage::Constructor => self.sup().builder.is_ready(),
            Stage::Pins(access) => !access.control.has_pins(),
            Stage::Children | Stage::Done => true,
            Stage::Nested {
                completion,
                escalated,
                ..
            } => completion.is_settled() || (!escalated && self.control().terminating()),
            Stage::Stopping(stop) => stop.can_advance(),
            Stage::Retiring => self.retiring_finished(),
        }
    }

    fn control(&self) -> &Arc<crate::lifetime::local_handles::SupervisorControl> {
        &self
            .access
            .as_ref()
            .expect("access closes before any child is released")
            .control
    }

    fn sup(&self) -> &HewSupervisor {
        // SAFETY: the claim keeps `sup` live.
        unsafe { &*self.sup }
    }

    fn self_actor_quiescent(&self) -> bool {
        let self_actor = self.sup().self_actor();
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
                Move::To(Stage::Constructor)
            }
            Stage::Constructor => {
                // The self actor's last turn is over, which hands its
                // construction to this unique teardown.
                if !builder::turn(self.sup()) {
                    return Move::Wait(Stage::Constructor, false);
                }
                // Its typed cleanup may release pins, so they drain after it.
                self.close_access()
            }
            Stage::Pins(access) => {
                if access.control.has_pins() {
                    return Move::Wait(Stage::Pins(access), false);
                }
                request_supervisor_shutdown(self.sup);
                self.access = Some(access);
                self.children = self.collect_children();
                Move::To(Stage::Children)
            }
            Stage::Children => match self.children.pop() {
                None => Move::To(Stage::Retiring),
                Some(TeardownChild::Supervisor { token, stop_ns }) => {
                    self.start_nested(token, stop_ns)
                }
                Some(TeardownChild::Actor(actor)) => self.start_child(actor),
            },
            Stage::Nested {
                token,
                completion,
                mut escalated,
            } => {
                if completion.is_settled() {
                    self.left_child |= completion.is_left();
                    return Move::To(Stage::Children);
                }
                let due = !escalated && self.control().terminating();
                if due {
                    escalated = true;
                    self.request_nested(token, crate::supervision::Request::Terminate);
                }
                Move::Wait(
                    Stage::Nested {
                        token,
                        completion,
                        escalated,
                    },
                    due,
                )
            }
            Stage::Stopping(mut stop) => {
                let due = stop.can_advance();
                if stop.left() {
                    // A stall left the child behind: it stays in its slot for
                    // runtime cleanup while its siblings stop.
                    self.left_child = true;
                    return Move::To(Stage::Children);
                }
                if !stop.poll() {
                    return Move::Wait(Stage::Stopping(stop), due);
                }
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

    fn request_nested(
        &self,
        token: crate::lifetime::local_handles::HewLocalPidId,
        request: crate::supervision::Request,
    ) {
        self.sup()
            .book
            .tree
            .report(crate::supervision::Event::RequestNode {
                node: tree::node_id(token),
                request,
            });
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
        let roster = self.sup().roster.lock_or_recover();
        let mut children = Vec::new();
        for nested in &roster.nested {
            if nested.token != crate::lifetime::local_handles::HewLocalPidId::INVALID {
                children.push((
                    nested.spec.identity,
                    TeardownChild::Supervisor {
                        token: nested.token,
                        stop_ns: nested.spec.stop_ns,
                    },
                ));
            }
        }
        for (index, child) in roster.children.iter().enumerate() {
            // SAFETY: a slot holds an actor that has yet to retire, which
            // empties the slot under this lock first.
            if let Some(child) = unsafe { child.as_ref() } {
                children.push((
                    roster.child_specs[index].identity,
                    TeardownChild::Actor(
                        crate::lifetime::live_actors::ActorIncarnation::from_parts(
                            child.id,
                            child.local_pid_id,
                        ),
                    ),
                ));
            }
        }
        // The next one to release is popped from the end, so start order it is.
        let order = roster.native_startup_order();
        children.sort_by_key(|(identity, _)| order.iter().position(|at| at == identity));
        children.into_iter().map(|(_, child)| child).collect()
    }

    fn start_nested(
        &self,
        token: crate::lifetime::local_handles::HewLocalPidId,
        stop_ns: i64,
    ) -> Move {
        let Some(control) = crate::lifetime::local_handles::current_supervisor_control(token)
        else {
            // It ended and was reclaimed since the roster was read.
            return Move::To(Stage::Children);
        };
        control.inherit_stop_deadline(Arc::clone(self.control()), stop_ns);
        let escalated = self.control().terminating();
        self.request_nested(
            token,
            if escalated {
                crate::supervision::Request::Terminate
            } else {
                crate::supervision::Request::Stop
            },
        );
        Move::To(Stage::Nested {
            token,
            completion: control.completion(),
            escalated,
        })
    }

    fn start_child(&self, actor: crate::lifetime::live_actors::ActorIncarnation) -> Move {
        match child_stop::ChildStop::begin(actor, self.control()) {
            Some(stop) => Move::To(Stage::Stopping(stop)),
            // It ended since the roster was read.
            None => Move::To(Stage::Children),
        }
    }

    fn finish(&mut self) {
        let access = self
            .access
            .take()
            .expect("a finished teardown closed access");
        // SAFETY: teardown ownership was claimed once for this supervisor, the
        // self actor is no longer dispatching, and every child is released.
        let mut s = unsafe { Box::from_raw(self.sup) }; // ALLOCATOR-PAIRING: GlobalAlloc
        if !s.self_actor().is_null() {
            drop(s.actor_name.take());
            // SAFETY: self_actor was stopped and waited for; it is no longer
            // dispatching. Its state is this allocation, so it is detached
            // before the runtime frees the actor once its last holder lets go.
            unsafe {
                (*s.self_actor()).state = ptr::null_mut();
                (*s.self_actor()).state_size = 0;
                actor::release_ended_actor(s.self_actor());
            }
            s.set_self_actor(ptr::null_mut());
        }

        let (config_buf, config_drop_fn) = {
            let mut roster = s.roster.lock_or_recover();
            let config_buf = std::mem::replace(&mut roster.config_buf, ptr::null_mut());
            let config_drop_fn = roster.config_drop_fn.take();
            (config_buf, config_drop_fn)
        };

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
                // config struct; config_buf points at a fully-initialized
                // instance of it. Runs exactly once (config_buf is freed below).
                unsafe { drop_fn(config_buf) };
            }
            // SAFETY: config_buf was a sized-block allocation adopted from
            // codegen. Inner owned fields were
            // released above; this free reclaims the config wrapper itself.
            unsafe { crate::mem::buf_free(config_buf) }; // ALLOCATOR-PAIRING: GlobalAlloc
        }
        drop(s);
        finish_supervisor_reclamation(&access);
        self.stage = Stage::Done;
    }

    /// Give the live tree back to canonical runtime cleanup.
    fn hand_back(&mut self) -> bool {
        self.stage = Stage::Done;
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
    /// The supervisor whose pins its last look found it waiting to drain.
    pin_wait: Mutex<Option<Arc<crate::lifetime::local_handles::SupervisorControl>>>,
}

impl TeardownTask {
    /// Publish `stop` to run. A runtime without workers runs it here, to its
    /// end or to the wait it can never leave, where it hands the tree back to
    /// runtime cleanup.
    pub(crate) fn publish(stop: SupervisorTeardown) {
        let task = Arc::new(Self {
            ready: crate::wake::scheduled::ReadyState::queued(),
            stop: Mutex::new(Some(stop)),
            pin_wait: Mutex::new(None),
        });
        #[cfg(feature = "stall-dump")]
        {
            let mut tasks = TASKS.lock_or_recover();
            tasks.retain(|task| task.strong_count() > 0);
            tasks.push(Arc::downgrade(&task));
        }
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
                let outcome = stop.poll();
                // What the stop asked of the tree runs on this thread too.
                let carried = executor::drain();
                match outcome {
                    TeardownPoll::Done(_) => break,
                    TeardownPoll::Waiting { moved: true } => {}
                    TeardownPoll::Waiting { moved: false } if carried || stop.can_advance() => {}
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
            #[cfg(test)]
            let who = self
                .stop
                .lock_or_recover()
                .as_ref()
                .map_or(0, |stop| stop.sup as usize);
            #[cfg(test)]
            order_hooks::hit(order_hooks::Point::TeardownPoll, who);
            let edge = crate::program_end::EdgeSample::take();
            let outcome = {
                let mut guard = self.stop.lock_or_recover();
                let outcome = guard.as_mut().map(SupervisorTeardown::poll);
                if matches!(outcome, None | Some(TeardownPoll::Done(_))) {
                    *guard = None;
                }
                *self.pin_wait.lock_or_recover() =
                    guard.as_ref().and_then(SupervisorTeardown::pin_wait);
                outcome
            };
            match outcome {
                None => {
                    let _ = self.ready.finish(true);
                    return;
                }
                Some(TeardownPoll::Done(_)) => {
                    #[cfg(test)]
                    order_hooks::hit(order_hooks::Point::TeardownDone, who);
                    crate::program_end::waiter_moved();
                    let _ = self.ready.finish(true);
                    return;
                }
                // What it waits for changed without an edge of its own.
                Some(TeardownPoll::Waiting { moved: true }) => {
                    crate::program_end::waiter_moved();
                }
                Some(TeardownPoll::Waiting { moved: false }) => {
                    if self.ready.finish(false) {
                        // Notified while it looked: look again.
                        self.ready.begin();
                    } else {
                        stall_note!("a teardown parks: {}", self.describe());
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

    /// A pin its runtime call holds ends with that call, and the last
    /// release raises an edge: see
    /// [`SupervisorControl::pins_end_by_themselves`](crate::lifetime::local_handles::SupervisorControl::pins_end_by_themselves).
    #[cfg(not(target_arch = "wasm32"))]
    fn ends_by_itself(&self) -> bool {
        self.pin_wait
            .lock_or_recover()
            .as_ref()
            .is_some_and(|control| control.pins_end_by_themselves())
    }

    #[cfg(feature = "stall-dump")]
    fn describe(&self) -> String {
        TeardownTask::describe(self)
    }
}

/// Every teardown published and not yet dropped.
#[cfg(feature = "stall-dump")]
static TASKS: Mutex<Vec<std::sync::Weak<TeardownTask>>> = Mutex::new(Vec::new());

/// Each teardown still held, with the stage it waits in.
#[cfg(feature = "stall-dump")]
pub(super) fn describe_teardowns(out: &mut String) {
    use std::fmt::Write as _;
    for task in TASKS
        .lock_or_recover()
        .iter()
        .filter_map(std::sync::Weak::upgrade)
    {
        let _ = writeln!(out, "{}", task.describe());
    }
}

#[cfg(feature = "stall-dump")]
impl SupervisorTeardown {
    fn describe(&self) -> String {
        let stage = match &self.stage {
            Stage::SelfActor => format!("SelfActor quiescent={}", self.self_actor_quiescent()),
            Stage::Constructor => {
                format!("Constructor ready={}", self.sup().builder.is_ready())
            }
            Stage::Pins(access) => format!("Pins has_pins={}", access.control.has_pins()),
            Stage::Children => String::from("Children"),
            Stage::Nested {
                token, completion, ..
            } => format!("Nested {token:?} {}", completion.describe()),
            Stage::Stopping(stop) => format!("Stopping {}", stop.describe()),
            Stage::Retiring => format!("Retiring finished={}", self.retiring_finished()),
            Stage::Done => String::from("Done"),
        };
        format!(
            "{}: {stage} can_advance={}",
            lifecycle::supervisor_label(self.sup),
            self.can_advance()
        )
    }
}

#[cfg(feature = "stall-dump")]
impl TeardownTask {
    fn describe(&self) -> String {
        let parked = self.ready.parked();
        match self.stop.try_lock() {
            Ok(stop) => format!(
                "teardown parked={parked} {}",
                stop.as_ref()
                    .map_or_else(|| String::from("taken"), SupervisorTeardown::describe)
            ),
            Err(_) => format!("teardown parked={parked} locked"),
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
