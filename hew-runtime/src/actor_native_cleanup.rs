//! Consuming payload and state cleanup remains on the actor's scheduler turn.

use crate::internal::types::HewActorState;
use crate::release_walker::{HewReleaseCursor, ReleaseDriver};
use crate::runtime_sync::InlineMutex;
use crate::{actor::HewActor, coro_state::HewCoroState, fault::HewFault};
use hew_cabi::value::HewValueReleaseStart;
use std::sync::atomic::{AtomicI32, AtomicPtr, Ordering};
use std::{collections::VecDeque, ffi::c_void, ptr};

/// Borrowed crash-hook inputs and output retained until its frame drains.
#[repr(C)]
#[derive(Debug)]
pub struct HewNativeCrashContext {
    pub state: *mut c_void,
    pub kind: crate::internal::types::CrashKind,
    pub stop_ns: i64,
    pub action: i32,
    /// Borrowed from the work item for the duration of the hook.
    pub failure: *const c_void,
}

#[derive(Debug, Default)]
struct Inbox {
    owners: usize,
    closed: bool,
    pending: VecDeque<*mut HewReleaseCursor>,
}
// SAFETY: each pointer transfers an exclusive cursor, consumed by one activation.
unsafe impl Send for Inbox {}

/// What the current release driver consumes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Releasing {
    /// A discarded message payload.
    Payload,
    /// The restart ruling, before state destruction.
    Crash,
    /// The `#[on(stop)]` sequence, run on the live state.
    Stop,
    /// The actor state itself.
    State,
    /// Detached actor-local Rc survivors.
    Rc,
}

#[derive(Debug)]
struct Work {
    state: *mut HewCoroState,
    driver: Option<Box<ReleaseDriver>>,
    crash_started: bool,
    crash: Option<HewNativeCrashContext>,
    failure: Option<std::sync::Arc<crate::failure_snapshot::FailureSnapshot>>,
    stop_started: bool,
    state_started: bool,
    rc_sweep: Option<hew_observe_protocol::RcSweep>,
    releasing: Releasing,
    fault: *mut HewFault,
}
// SAFETY: the actor activation serializes execution; child wake targets retain
// identities independently and never borrow this work object.
unsafe impl Send for Work {}

#[derive(Debug, Default)]
pub(crate) struct Cleanup {
    inbox: InlineMutex<Inbox>,
    work: InlineMutex<Option<Box<Work>>>,
    state_release: AtomicPtr<c_void>,
    stop_release: AtomicPtr<c_void>,
    terminal: AtomicI32,
    /// Task scopes the running turn has open.
    pub(super) turn_scopes: std::sync::OnceLock<std::sync::Arc<std::sync::atomic::AtomicUsize>>,
    /// A trap unwound a turn. What its frames owned is lost, not released.
    pub(super) unwound: std::sync::atomic::AtomicBool,
    pub(crate) rc: std::sync::Arc<crate::rc::RcAllocations>,
    pub(crate) code: Option<crate::code_owner::CodeRoot>,
    pub(crate) value_owner: Option<crate::owned_value_budget::ValueOwner>,
    #[expect(
        clippy::option_option,
        reason = "pending adoption differs from an explicitly unbounded source owner"
    )]
    pub(crate) state_source_owner:
        InlineMutex<Option<Option<crate::owned_value_budget::ValueOwner>>>,
    pub(crate) state_layout: AtomicPtr<hew_cabi::value::HewValueLayout>,
    pub(crate) state_backing_charged: std::sync::atomic::AtomicBool,
}

impl Cleanup {
    /// The account of the actor's state: the spawner's until the new actor has
    /// taken the state over.
    fn holder(&self) -> Option<crate::owned_value_budget::ValueOwner> {
        let source = self.state_source_owner.lock();
        source
            .as_ref()
            .map_or_else(|| self.value_owner.clone(), Clone::clone)
    }

    pub(crate) fn set_state_release(&self, callback: Option<HewValueReleaseStart>) {
        self.state_release.store(
            callback.map_or(ptr::null_mut(), |f| f as *mut c_void),
            Ordering::Release,
        );
    }

    pub(crate) fn set_stop_release(&self, callback: Option<HewValueReleaseStart>) {
        self.stop_release.store(
            callback.map_or(ptr::null_mut(), |f| f as *mut c_void),
            Ordering::Release,
        );
    }

    pub(crate) fn register(&self) -> bool {
        let mut inbox = self.inbox.lock();
        if inbox.closed {
            return false;
        }
        inbox.owners = inbox
            .owners
            .checked_add(1)
            .expect("native payload owner overflow");
        true
    }

    pub(crate) fn retire_without_release(&self) {
        let mut inbox = self.inbox.lock();
        assert!(inbox.owners > 0);
        inbox.owners -= 1;
    }

    pub(crate) fn enqueue(&self, cursor: *mut HewReleaseCursor) {
        self.inbox.lock().pending.push_back(cursor);
    }

    pub(crate) fn has_work(&self) -> bool {
        self.terminal.load(Ordering::Acquire) != 0
            || self.work.lock().is_some()
            || !self.inbox.lock().pending.is_empty()
    }

    pub(crate) fn terminal_in_progress(&self) -> bool {
        self.terminal.load(Ordering::Acquire) != 0
    }

    pub(crate) fn is_driving(&self) -> bool {
        self.terminal.load(Ordering::Acquire) != 0 || self.work.lock().is_some()
    }

    /// Whether a trap unwound a turn and tasks may still run that use this
    /// actor's `Rc` values.
    fn lost_running_tasks(&self) -> bool {
        self.unwound.load(Ordering::Acquire) && self.rc.has_open_scopes()
    }

    pub(crate) fn needs_terminal_cleanup(&self) -> bool {
        !self.state_release.load(Ordering::Acquire).is_null()
            || !self.stop_release.load(Ordering::Acquire).is_null()
            || self.inbox.lock().owners != 0
            || !self.rc.is_empty()
            || self.lost_running_tasks()
            // Only checked cleanup counts what it releases, and then looks for
            // a charge that stayed behind.
            || crate::owned_value_budget::account_everything()
    }

    pub(crate) unsafe fn begin_terminal(&self, actor: &HewActor, terminal: i32) {
        self.inbox.lock().closed = true;
        self.terminal.store(terminal, Ordering::Release);
        // The completion claim precedes this scheduling handoff, so free paths
        // cannot mistake terminal publication for completed state destruction.
        actor
            .actor_state
            .store(HewActorState::Runnable as i32, Ordering::Release);
        #[cfg(test)]
        crate::supervisor::order_hooks::hit(
            crate::supervisor::order_hooks::Point::CleanupQueueing,
            usize::try_from(actor.id).unwrap_or(0),
        );
        crate::resume::sched_enqueue(ptr::from_ref(actor).cast_mut());
    }
}

/// A checked invocation belongs to either the handler or a cleanup driver.
/// Payload cleanup waits for the handler to finish, even while it sleeps.
pub(crate) fn handler_owns_turn(actor: &HewActor) -> bool {
    !actor.checked_invocation.load(Ordering::Acquire).is_null()
        && !actor
            .native
            .as_ref()
            .is_some_and(|native| native.cleanup.is_driving())
}

/// Wake queued cleanup without taking the actor away from an active handler.
pub(crate) fn wake(actor: &HewActor) {
    if actor.actor_state.load(Ordering::Acquire) == HewActorState::Constructing as i32 {
        return;
    }
    let raw = ptr::from_ref(actor).cast_mut();
    if actor
        .actor_state
        .compare_exchange(
            HewActorState::Idle as i32,
            HewActorState::Runnable as i32,
            Ordering::AcqRel,
            Ordering::Acquire,
        )
        .is_ok()
    {
        crate::resume::sched_enqueue(raw);
    } else if !handler_owns_turn(actor) {
        // An active handler rechecks the cleanup inbox as it returns to idle.
        // A wake for its discarded envelope must not resume its next wait.
        // SAFETY: the caller retains this exact actor incarnation.
        let target = unsafe { crate::lifetime::live_actors::ActorIncarnation::of(raw) };
        crate::resume::enqueue_resume_by_incarnation(target);
    }
}

/// Cancel a terminal hook already parked in terminal cleanup. State release still
/// follows through the same cleanup driver after the hook's cancel edge.
pub(crate) fn cancel_stop_hook(actor: &HewActor) {
    let Some(native) = &actor.native else {
        return;
    };
    let work = native.cleanup.work.lock();
    if let Some(work) = work.as_ref() {
        if matches!(work.releasing, Releasing::Stop | Releasing::Crash) {
            if let Some(driver) = work.driver.as_ref() {
                driver.cancel_active();
            }
        }
    }
}

/// Drive pending releases before another message or terminal completion.
/// Returns true when this activation was used by cleanup.
/// # Safety
/// The scheduler owns this actor's Running activation and no handler is live.
#[expect(
    clippy::too_many_lines,
    reason = "one scheduler activation serializes payload and state cleanup through terminal publication"
)]
pub(crate) unsafe fn drive_actor_cleanup(actor: &HewActor) -> bool {
    let Some(native) = &actor.native else {
        return false;
    };
    let cleanup = &native.cleanup;
    if !cleanup.has_work() {
        return false;
    }
    let mut work = cleanup.work.lock().take().unwrap_or_else(|| {
        // SAFETY: this activation pins the actor and owns its invocation slot.
        let state = unsafe { super::new_cleanup_state(actor) };
        Box::new(Work {
            state,
            driver: None,
            crash_started: false,
            crash: None,
            failure: None,
            stop_started: false,
            state_started: false,
            rc_sweep: None,
            releasing: Releasing::State,
            fault: ptr::null_mut(),
        })
    });
    let previous = crate::execution_context::current_context();
    let mut context = crate::execution_context::HewExecutionContext {
        actor: ptr::from_ref(actor).cast_mut(),
        actor_id: actor.id,
        parent_supervisor: actor.supervisor,
        supervisor_child_index: actor.supervisor_child_index,
        // SAFETY: the invocation remains owned until this driver completes.
        cancel_token: unsafe { crate::coro_state::hew_coro_state_token(work.state) },
        prev_context: previous,
        ..crate::execution_context::HewExecutionContext::default()
    };
    let _ = crate::execution_context::set_current_context(&raw mut context);
    let mut pending = false;
    loop {
        if matches!(work.releasing, Releasing::Stop | Releasing::Crash)
            // SAFETY: this activation retains the actor and its mailbox.
            && unsafe { crate::mailbox::mailbox_terminate_requested(actor.mailbox.cast()) }
        {
            if let Some(driver) = work.driver.as_ref() {
                driver.cancel_active();
            }
        }
        if let Some(driver) = work.driver.as_mut() {
            // SAFETY: the boxed driver and parent retain every borrowed output.
            let complete = unsafe {
                if matches!(work.releasing, Releasing::Stop | Releasing::Crash) {
                    driver.poll_terminal_hook(work.state, actor)
                } else {
                    driver.poll(work.state)
                }
            };
            if !complete {
                pending = true;
                break;
            }
            if let Some(summary) = driver.take_rc_sweep() {
                work.rc_sweep = Some(summary);
            }
            let fault = driver.take_fault();
            let failed = !fault.is_null();
            let stopped_by_termination = matches!(work.releasing, Releasing::Stop | Releasing::Crash)
                // SAFETY: this activation retains the actor and its mailbox.
                && unsafe { crate::mailbox::mailbox_terminate_requested(actor.mailbox.cast()) };
            if stopped_by_termination
                // SAFETY: this owner retains the diagnostic until the branch ends.
                && unsafe { crate::fault::hew_fault_code(fault) }
                    == crate::fault::HEW_FAULT_CANCELLED
            {
                // SAFETY: this cancellation was requested to skip the terminal
                // hook; state release remains the same driver's next phase.
                unsafe { crate::fault::hew_fault_drop(fault) };
            } else {
                // SAFETY: both operands are distinct diagnostic owners.
                work.fault = unsafe { crate::fault::hew_fault_combine(work.fault, fault) };
            }
            work.driver = None;
            match work.releasing {
                Releasing::Payload => cleanup.retire_without_release(),
                Releasing::Crash => {
                    let context = work.crash.take().expect("owned crash hook context");
                    let action = if failed { 0 } else { context.action };
                    let _ = native
                        .completion
                        .answer
                        .set(crate::supervisor::answer_of(action));
                }
                Releasing::Stop | Releasing::State | Releasing::Rc => {}
            }
        }
        let cursor = cleanup.inbox.lock().pending.pop_front();
        if let Some(cursor) = cursor {
            work.releasing = Releasing::Payload;
            work.driver = Some(ReleaseDriver::new(cursor));
            continue;
        }
        let terminal = cleanup.terminal.load(Ordering::Acquire);
        if terminal == 0 {
            break;
        }
        if cleanup.inbox.lock().owners != 0 {
            pending = true;
            break;
        }
        if !work.crash_started {
            work.crash_started = true;
            if terminal == HewActorState::Crashed as i32 {
                if let Some(start) = native.crash {
                    let code = actor.error_code.load(Ordering::Acquire);
                    work.failure = Some(native.crash_snapshot(code));
                    let stop_ns = native.completion.seat.get().map_or(-1, |seat| seat.stop_ns);
                    work.crash = Some(HewNativeCrashContext {
                        state: actor.state,
                        kind: crate::internal::types::ExitReason::from_error_code(code)
                            .to_crash_kind(),
                        stop_ns,
                        action: 0,
                        failure: std::sync::Arc::as_ptr(
                            work.failure.as_ref().expect("retained failure"),
                        )
                        .cast(),
                    });
                    let context = work.crash.as_mut().expect("initialized crash context");
                    // SAFETY: boxed Work keeps the borrowed context and actor
                    // state stable until this driver destroys the hook frame.
                    let cursor = unsafe {
                        HewReleaseCursor::payload(
                            std::ptr::from_mut(context).cast(),
                            std::mem::size_of::<HewNativeCrashContext>(),
                            start,
                            false,
                        )
                    };
                    work.releasing = Releasing::Crash;
                    work.driver = Some(ReleaseDriver::new(cursor));
                    continue;
                }
            }
        }
        // Stop hooks run on the live state after a cooperative stop and before
        // its release; a crash skips them. They may suspend like any release.
        if !work.stop_started {
            work.stop_started = true;
            let start = cleanup.stop_release.load(Ordering::Acquire);
            if terminal == HewActorState::Stopped as i32
                // SAFETY: terminal cleanup retains the actor and its mailbox.
                && !unsafe {
                    crate::mailbox::mailbox_terminate_requested(actor.mailbox.cast())
                }
                && !start.is_null()
                && !actor.state.is_null()
            {
                // SAFETY: this pointer was installed from the exact callback type.
                let start =
                    unsafe { std::mem::transmute::<*mut c_void, HewValueReleaseStart>(start) };
                // SAFETY: the hooks borrow the state, which stays with the actor.
                let cursor = unsafe {
                    HewReleaseCursor::payload(actor.state, actor.state_size, start, false)
                };
                work.releasing = Releasing::Stop;
                work.driver = Some(ReleaseDriver::new(cursor));
                continue;
            }
        }
        if !work.state_started {
            work.state_started = true;
            work.releasing = Releasing::State;
            let start = cleanup.state_release.load(Ordering::Acquire);
            if !actor.state_drop_consumed.swap(true, Ordering::AcqRel) && !actor.state.is_null() {
                if start.is_null() {
                    if let Some(drop) = actor.state_drop_fn {
                        // SAFETY: this cleanup owns the exact initialized state.
                        let owner = cleanup.holder();
                        // SAFETY: this cleanup owns the initialized state until drop returns.
                        crate::owned_value_budget::with_value_owner(&owner, || unsafe {
                            drop(actor.state);
                        });
                    }
                } else {
                    // SAFETY: this pointer was installed from the exact callback type.
                    let start =
                        unsafe { std::mem::transmute::<*mut c_void, HewValueReleaseStart>(start) };
                    // SAFETY: state storage stays with the actor after semantic release.
                    let cursor = unsafe {
                        HewReleaseCursor::payload(actor.state, actor.state_size, start, false)
                    };
                    let owner = cleanup.holder();
                    work.driver = Some(ReleaseDriver::with_value_owner(cursor, owner));
                    continue;
                }
            }
        }
        if cleanup.state_backing_charged.swap(false, Ordering::AcqRel) {
            if let Some(owner) = &cleanup.value_owner {
                // SAFETY: defining descriptor remains pinned by terminal cleanup.
                let bytes = unsafe {
                    (*(*cleanup.state_layout.load(Ordering::Acquire)).managed).slot_bytes
                };
                owner.release_backing(actor.state, bytes);
            }
        }
        // The actor's messages and state are released. A scope that is still
        // open belongs to a generator that the unwound turn lost, and its tasks
        // use the values that the sweep frees.
        if cleanup.lost_running_tasks() {
            super::stop_beside_running_tasks();
        }
        // State release may have left cycles or created fresh Rc values while
        // suspending. Every wave is detached and marked before consuming it.
        // SAFETY: terminal ownership follows turn and scoped-task quiescence.
        if let Some(cursor) = unsafe { cleanup.rc.sweep() } {
            work.releasing = Releasing::Rc;
            work.driver = Some(ReleaseDriver::with_value_owner(cursor, cleanup.holder()));
            continue;
        }
        break;
    }
    let _ = crate::execution_context::set_current_context(previous);
    if pending {
        // A hook's own cancellation is seen by its resume.
        let hook_runs_on = matches!(work.releasing, Releasing::Stop | Releasing::Crash)
            && work
                .driver
                .as_ref()
                .is_some_and(|driver| !driver.active_cancelled());
        *cleanup.work.lock() = Some(work);
        actor
            .actor_state
            .store(HewActorState::Suspended as i32, Ordering::Release);
        // A termination asked for while the hook ran, by itself or by another
        // actor, found `Running` and woke nobody. It latches before it looks
        // at the state, and this side publishes the state before it looks at
        // the latch. The requeued activation cancels the hook, once.
        std::sync::atomic::fence(Ordering::SeqCst);
        if (crate::coro_exec::take_pending_wake(actor)
            || (hook_runs_on
                // SAFETY: the unfinished cleanup retains the actor and its mailbox.
                && unsafe { crate::mailbox::mailbox_terminate_requested(actor.mailbox.cast()) }))
            && actor
                .actor_state
                .compare_exchange(
                    HewActorState::Suspended as i32,
                    HewActorState::Runnable as i32,
                    Ordering::AcqRel,
                    Ordering::Acquire,
                )
                .is_ok()
        {
            crate::resume::sched_enqueue(ptr::from_ref(actor).cast_mut());
        }
        return true;
    }
    actor
        .checked_invocation
        .store(ptr::null_mut(), Ordering::Release);
    // SAFETY: every generated child has completed and been destroyed.
    unsafe { crate::coro_state::hew_coro_state_free(work.state) };
    let terminal = cleanup.terminal.swap(0, Ordering::AcqRel);
    if let Some(owner) = cleanup.value_owner.as_ref().filter(|_| terminal != 0) {
        owner.settle();
    }
    if !work.fault.is_null() {
        // SAFETY: every child finished using this uniquely owned diagnostic.
        let fault = unsafe { Box::from_raw(work.fault) };
        let code = if terminal != 0 {
            // A fault raised while closing is a separate observation from the
            // crash that selected this terminal path.
            native.record_close_fault(*fault)
        } else {
            super::report_actor_failure(actor, *fault)
        };
        if actor.error_code.load(Ordering::Acquire) == 0 {
            actor.error_code.store(code, Ordering::Release);
        }
        if terminal == 0 {
            // SAFETY: a nonterminal discarded-payload failure faults its receiver.
            unsafe {
                crate::actor::hew_actor_trap_from_activation(ptr::from_ref(actor).cast_mut(), code);
            };
            return true;
        }
    }
    if terminal != 0 {
        if let Some(summary) = work.rc_sweep.take() {
            crate::tracing::record_rc_survivors(actor, summary);
        }
        actor.actor_state.store(terminal, Ordering::Release);
        // SAFETY: all consuming callbacks and their frames have completed.
        super::finish_actor_terminal(actor, terminal);
    } else {
        // SAFETY: this activation owns the completed cleanup turn.
        unsafe { crate::activation::settle_native_cleanup(ptr::from_ref(actor).cast_mut()) };
    }
    true
}
