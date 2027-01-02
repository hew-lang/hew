//! Local termination observers outlive the actor or supervisor allocation.

use crate::actor::HewActor;
use crate::internal::types::HewActorState;
use crate::lifetime::{live_actors, local_handles};
use crate::runtime_sync::InlineMutex;
use crate::wake::{HewWaker, OwnedWaker, ReadinessRegistrations};
use std::sync::atomic::{AtomicBool, AtomicI32, AtomicU8, Ordering};
use std::sync::Arc;

/// What a native actor allocation owns for its turns and terminal cleanup:
/// the cleanup driver and its code, Rc and value owners, the crash hook and
/// construction state. It is freed with the allocation; observers that outlive
/// it, including the identity slot, keep only [`NativeActorCompletion`].
///
/// What only a construction or an end needs is boxed, so that an idle actor
/// does not carry room for it.
#[derive(Debug, Default)]
pub(crate) struct NativeActor {
    pub(crate) completion: Arc<NativeActorCompletion>,
    pub(crate) cleanup: super::cleanup::Cleanup,
    pub(crate) crash: Option<crate::actor::HewNativeCrashFn>,
    /// `#[background]`: its turns, waits and timers are not work, and it is
    /// terminated when the program is done.
    pub(crate) background: bool,
    /// Whether only background work waits for this actor's construction.
    pub(crate) starts_in_background: bool,
    /// Wake target shared by every turn of this incarnation, created on the
    /// first turn instead of once per message.
    pub(crate) turn_wake:
        std::sync::OnceLock<std::sync::Arc<crate::lifetime::live_actors::ActorIncarnation>>,
    /// The turn in flight, which the program-end reports describe.
    pub(crate) turn: crate::turn_wait::TurnRecord,
    pub(crate) construction: InlineMutex<Option<crate::coro_state::RetainedCancellation>>,
    pub(crate) construction_budget:
        InlineMutex<Option<Box<crate::owned_value_budget::actor::ConstructionBudget>>>,
    terminal_notice: InlineMutex<Option<crate::actor::TerminalNotification>>,
    /// The fault that ended the incarnation's turns.
    fault: InlineMutex<Option<Box<crate::fault::HewFault>>>,
    /// Callers refused by the budget, answered once the crash is published.
    refused: InlineMutex<RefusedCallers>,
}

/// The reply references of callers whose request exceeded the actor's budget.
/// They must not hear of the crash before its supervisor does.
#[derive(Debug, Default)]
struct RefusedCallers {
    /// The crash is published: a later caller is answered at once.
    published: bool,
    waiting: Vec<*mut crate::reply_channel::HewReplyChannel>,
}

// SAFETY: each entry is a sender's reference to a reply channel, which any
// thread may publish on; the list owns it until it does.
unsafe impl Send for RefusedCallers {}

impl Drop for RefusedCallers {
    fn drop(&mut self) {
        // An actor freed before it could publish the crash still owes these.
        for reply in self.waiting.drain(..) {
            // SAFETY: the list owned this sender reference.
            unsafe { crate::reply_channel::publish_crash_fallback_with_failure(reply, None) };
        }
    }
}

impl NativeActor {
    pub(crate) fn with_crash(crash: Option<crate::actor::HewNativeCrashFn>) -> Self {
        Self {
            crash,
            ..Self::default()
        }
    }

    pub(crate) fn cancel_construction(&self, reason: i32) -> bool {
        let construction = self.construction.lock();
        if let Some(wake) = construction.as_ref() {
            wake.cancel(reason);
            true
        } else {
            false
        }
    }

    /// Whether a construction runs that nothing has cancelled yet.
    pub(crate) fn is_constructing(&self) -> bool {
        self.construction
            .lock()
            .as_ref()
            .is_some_and(|wake| !wake.is_requested())
    }

    pub(crate) fn defer_terminal_notification(&self, notice: crate::actor::TerminalNotification) {
        let previous = self.terminal_notice.lock().replace(notice);
        assert!(
            previous.is_none(),
            "native terminal notification already owned"
        );
    }

    /// Answer a caller whose request exceeded this actor's budget with the
    /// crash, once that is published.
    ///
    /// # Safety
    ///
    /// The caller owns `reply`, a live sender reference, and transfers it.
    pub(crate) unsafe fn answer_refused(&self, reply: *mut crate::reply_channel::HewReplyChannel) {
        {
            let mut refused = self.refused.lock();
            if !refused.published {
                refused.waiting.push(reply);
                return;
            }
        }
        // SAFETY: forwarded from this function's contract.
        unsafe {
            crate::reply_channel::publish_crash_fallback_with_failure(reply, self.fault_snapshot());
        }
    }

    /// Whether a refused caller still waits for the crash.
    pub(crate) fn has_refused(&self) -> bool {
        !self.refused.lock().waiting.is_empty()
    }

    /// Answer every refused caller, now and from now on. The crash's ruling
    /// must be published first, unless this actor will never publish it.
    /// Returns whether a caller was waiting.
    pub(crate) fn tell_refused(&self) -> bool {
        let waiting = {
            let mut refused = self.refused.lock();
            refused.published = true;
            std::mem::take(&mut refused.waiting)
        };
        let told = !waiting.is_empty();
        for reply in waiting {
            // SAFETY: the list owned this sender reference.
            unsafe {
                crate::reply_channel::publish_crash_fallback_with_failure(
                    reply,
                    self.fault_snapshot(),
                );
            }
        }
        told
    }

    /// Claim one external trap and retain its diagnostic before any waiter
    /// can observe it. The same lock serializes competing requests with the
    /// actor's checked-fault owner.
    pub(crate) fn claim_external_trap(
        &self,
        pending: &crate::actor::ExternalTrap,
        code: i32,
        actor_id: u64,
        spawn_serial: u64,
        dispatch: usize,
    ) -> crate::actor::TrapRequest {
        let mut retained = self.fault.lock();
        // Read before publishing the request. A draining turn can leave the
        // handler as soon as it observes the pending code.
        let stage = self.turn.delivery.get();
        let request = pending.request(code);
        if request != crate::actor::TrapRequest::Accepted {
            return request;
        }
        if code > 0 && retained.is_none() {
            let fault =
                crate::fault::HewFault::external(code, actor_id, spawn_serial, dispatch, stage);
            // Publish before the common breakpoint and before any losing
            // requester can obtain the retained snapshot.
            fault.raise();
            *retained = Some(Box::new(fault));
        }
        request
    }

    /// Share the originating request only with a checked cancellation of
    /// this incarnation. Release the lock before capturing the turn's stack.
    pub(crate) fn cancellation_fault(&self, code: i32) -> crate::fault::HewFault {
        let retained = self.fault.lock().clone();
        crate::fault::HewFault::cancellation(code, retained.as_deref())
    }

    /// Retain the complete incarnation diagnostic for every close observer.
    pub(crate) fn record_fault(&self, fault: crate::fault::HewFault) -> i32 {
        let mut retained = self.fault.lock();
        if let Some(primary) = retained.as_mut() {
            primary.append(fault);
        } else {
            *retained = Some(Box::new(fault));
        }
        let fault = retained.as_ref().expect("retained terminal fault");
        let code = super::report_checked_failure(fault);
        // The actor's code root is still retained here, before a waiter or
        // terminal cleanup can outlive its source tables.
        // SAFETY: this allocation's cleanup retains the actor's code root.
        let _ = unsafe { fault.snapshot() };
        code
    }

    /// The same owned failure published to the crash hook and reply waiter.
    pub(crate) fn fault_snapshot(&self) -> Option<Arc<crate::failure_snapshot::FailureSnapshot>> {
        let fault = self.fault.lock();
        // SAFETY: this allocation's cleanup retains the code root; ordinary
        // checked faults have already captured the snapshot at their origin.
        unsafe { fault.as_ref()?.snapshot() }
    }

    /// A marker may have no captured stack. Even in that case use the
    /// originating diagnostic, never the stage of the crash hook itself.
    pub(crate) fn crash_snapshot(
        &self,
        code: i32,
    ) -> Arc<crate::failure_snapshot::FailureSnapshot> {
        self.fault_snapshot().unwrap_or_else(|| {
            let retained = self.fault.lock();
            let (message, stage) = retained.as_ref().map_or_else(
                || {
                    (
                        crate::internal::types::ExitReason::from_error_code(code).trap_kind_name(),
                        None,
                    )
                },
                |fault| (fault.message(), fault.stage()),
            );
            Arc::new(crate::failure_snapshot::FailureSnapshot::without_detail(
                code, message, stage,
            ))
        })
    }

    /// Retain a fault raised by terminal hooks or state release separately
    /// from the crash that caused cleanup: it settles how the incarnation
    /// ended for its monitors and links.
    pub(crate) fn record_close_fault(&self, fault: crate::fault::HewFault) -> i32 {
        let retained = self.completion.retain_close_fault(fault);
        let code = retained.code();
        // Preserve the original crash as the primary report while keeping
        // cleanup diagnostics separate for monitors. HewFault clones share
        // each diagnostic's reported flag, so observers cannot print it twice.
        let original = self.fault.lock().clone();
        let report = if let Some(mut original) = original {
            original.append(retained);
            *original
        } else {
            retained
        };
        let _ = super::report_checked_failure(&report);
        code
    }

    /// Give the completion the fault its result reports, and copy the source
    /// facts of what it keeps while this allocation still holds the code root:
    /// a completion that outlives the allocation never reads the code image.
    /// An end that `stopped` returns over, a crash or a cleanup fault, reports
    /// none, so the crash's own fault goes with the allocation.
    fn publish_result_fault(&self, code: i32) {
        let completion = &self.completion;
        if code != 0 {
            let ended = self.fault.lock().clone();
            *completion.fault.lock() = ended;
        }
        for retained in [&completion.fault, &completion.close_fault] {
            if let Some(fault) = retained.lock().as_ref() {
                // SAFETY: this allocation's cleanup retains the code root.
                let _ = unsafe { fault.snapshot() };
            }
        }
    }
}

/// The terminal result of one actor or supervisor incarnation, shared with
/// every observer that can outlive its allocation.
///
/// Completion is published only after the checked turn and typed state cleanup.
/// Actors reserve phase 1 for cleanup; supervisors use their teardown claim.
/// Actor phase 3 publishes terminal notifications after cleanup. Phase 2 makes
/// the final result observable after either owner finishes.
#[derive(Debug, Default)]
pub struct NativeActorCompletion {
    phase: AtomicU8,
    code: AtomicI32,
    ready: ReadinessRegistrations,
    /// The fault a failed result reports when cleanup raised none of its own.
    fault: InlineMutex<Option<Box<crate::fault::HewFault>>>,
    close_fault: InlineMutex<Option<Box<crate::fault::HewFault>>>,
    /// How an actor incarnation ended, as its monitors heard it: set before
    /// they hear it, and before the allocation can retire.
    end: std::sync::OnceLock<crate::monitor::TerminalMonitorReason>,
    /// Why the end began ([`EndCause`]), escalated by later causes, or 0
    /// before one did.
    cause: AtomicU8,
    /// A stall left the incarnation behind (spec 5.10.1, `Left`): its cleanup
    /// waits on what cannot arrive, its waiters are released, and it is never
    /// freed.
    left: AtomicBool,
    /// The role this incarnation fills, for one a supervisor started. Boxed,
    /// as the stop's bound is, so that other actors carry no room for it.
    pub(crate) seat: std::sync::OnceLock<Box<crate::supervisor::Seat>>,
    pub(crate) arrivals: crate::supervisor::Arrivals,
    /// What the crash hook answered, kept past the allocation.
    pub(crate) answer: std::sync::OnceLock<crate::supervision::Answer>,
    /// The bound of a graceful stop under way.
    bound: InlineMutex<Option<Box<crate::supervisor::StopBound>>>,
}

/// Why an incarnation's end began (spec 5.10.1). A requested end stores it
/// before admission closes, and a later cause may only escalate it: a stop
/// becomes a cut, and any end becomes a crash. Before terminal cleanup claims
/// a fault, the fault is read from the incarnation's state.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[repr(u8)]
pub(crate) enum EndCause {
    /// `stop(x)`, `stop(self)`, a supervisor's or the program's stop.
    Stop = 1,
    /// `terminate(x)`, a `#[background]` actor at the program's end, or a
    /// `within` cut.
    Terminate = 2,
    /// The ending actor's turn waited with `restarted` on a role its own stop
    /// takes.
    OwnStop = 3,
    /// A fault, once terminal cleanup claims it.
    Crash = 4,
    /// A stop whose `stop:` bound passed, or `stop: 0s`.
    Bound = 5,
    /// A stop hook that a stall cut.
    Stall = 6,
}

impl EndCause {
    const fn from_raw(raw: u8) -> Option<Self> {
        match raw {
            1 => Some(Self::Stop),
            2 => Some(Self::Terminate),
            3 => Some(Self::OwnStop),
            4 => Some(Self::Crash),
            5 => Some(Self::Bound),
            6 => Some(Self::Stall),
            _ => None,
        }
    }

    /// What a supervisor is told of an end asked for with this cause.
    pub(crate) const fn request(self) -> crate::supervision::Request {
        match self {
            Self::Stop => crate::supervision::Request::Stop,
            _ => crate::supervision::Request::Terminate,
        }
    }

    /// The end this cause settles as, before any fault.
    pub(crate) const fn end(self) -> crate::internal::types::ActorEndReason {
        match self {
            Self::Stop => crate::internal::types::ActorEndReason::Stopped,
            Self::Terminate | Self::OwnStop | Self::Bound | Self::Stall => {
                crate::internal::types::ActorEndReason::Terminated
            }
            Self::Crash => crate::internal::types::ActorEndReason::Crashed,
        }
    }
}

impl NativeActorCompletion {
    /// Record why the end begins. Only the first cause is kept, or a cut that
    /// follows a stop, or a crash that follows any end. True when a request
    /// began the end, which the role's ruling then follows (spec 5.10.3,
    /// rule 1).
    pub(crate) fn begin(&self, cause: EndCause) -> bool {
        let previous =
            self.cause
                .fetch_update(Ordering::AcqRel, Ordering::Acquire, |current| {
                    match EndCause::from_raw(current) {
                        None => Some(cause as u8),
                        Some(EndCause::Crash) => None,
                        Some(_) if cause == EndCause::Crash => Some(cause as u8),
                        Some(EndCause::Stop) if cause != EndCause::Stop => Some(cause as u8),
                        Some(_) => None,
                    }
                });
        previous == Ok(0) && cause != EndCause::Crash
    }

    /// Cut the graceful stop under way at the runtime-clock instant `at_ns`.
    /// The earliest bound asked for stands.
    pub(crate) fn bound_stop(&self, actor: live_actors::ActorIncarnation, at_ns: u64) {
        if self.is_settled() {
            return;
        }
        // Armed and disarmed outside the lock: a bound that has passed fires
        // at once.
        let mut bound = Some(Box::new(crate::supervisor::StopBound::arm(actor, at_ns)));
        {
            let mut held = self.bound.lock();
            if held.as_ref().is_none_or(|held| held.at_ns() > at_ns) {
                std::mem::swap(&mut *held, &mut bound);
            }
        }
        drop(bound);
        if self.is_settled() {
            self.unbound();
        }
    }

    fn unbound(&self) {
        let bound = self.bound.lock().take();
        drop(bound);
    }

    /// Why the end began, as escalated since.
    pub(crate) fn cause(&self) -> Option<EndCause> {
        EndCause::from_raw(self.cause.load(Ordering::Acquire))
    }

    pub(crate) fn is_finished(&self) -> bool {
        self.phase.load(Ordering::Acquire) == 2
    }

    /// Whether the incarnation was left behind by a stall.
    pub(crate) fn is_left(&self) -> bool {
        self.left.load(Ordering::Acquire)
    }

    /// Whether a waiter for this end may go on: it finished, or a stall left
    /// it behind.
    pub(crate) fn is_settled(&self) -> bool {
        self.is_finished() || self.is_left()
    }

    /// This end's phase, and whether a stall left it behind.
    #[cfg(feature = "stall-dump")]
    pub(crate) fn describe(&self) -> String {
        format!(
            "phase={} left={}",
            self.phase.load(Ordering::Acquire),
            self.left.load(Ordering::Acquire)
        )
    }

    /// A stall leaves the incarnation behind: release every waiter for its
    /// end. Its cleanup is not taken from it, so it is never freed.
    pub(crate) fn leave(&self) {
        if self.left.swap(true, Ordering::AcqRel) {
            return;
        }
        self.ready.finish();
        crate::program_end::idle_edge();
    }

    /// How this actor incarnation ended, once its terminal cleanup publishes
    /// the end.
    pub(crate) fn end(&self) -> Option<crate::monitor::TerminalMonitorReason> {
        self.end.get().copied()
    }

    pub(crate) fn cleanup_in_progress(&self) -> bool {
        matches!(self.phase.load(Ordering::Acquire), 1 | 3)
    }

    /// Add a fault to the ones terminal cleanup raised, and return them all.
    pub(crate) fn retain_close_fault(
        &self,
        fault: crate::fault::HewFault,
    ) -> crate::fault::HewFault {
        let mut retained = self.close_fault.lock();
        if let Some(primary) = retained.as_mut() {
            primary.append(fault);
        } else {
            *retained = Some(Box::new(fault));
        }
        (**retained.as_ref().expect("retained close fault")).clone()
    }

    pub(crate) fn close_fault_payload(&self) -> Option<(i32, String)> {
        self.close_fault
            .lock()
            .as_ref()
            .map(|fault| fault.remote_payload())
    }

    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn finish_remote(&self, close_fault: Option<(i32, String)>) {
        // A fault in the remote actor's cleanup reaches its monitors; a
        // caller waiting in `stopped` returns (spec 4.10).
        *self.close_fault.lock() = close_fault
            .map(|(code, message)| Box::new(crate::fault::HewFault::from_remote(code, message)));
        self.finish(0);
    }

    /// Wake `waker` when this incarnation's terminal cleanup finishes. The
    /// registration is weak, and one made after the finish is not kept, so the
    /// caller keeps the waker and checks [`Self::is_finished`] afterwards.
    pub(crate) fn wake_on_finish(&self, waker: &Arc<OwnedWaker>) {
        self.ready.register(waker);
        if self.is_settled() {
            self.ready.unregister(waker);
        }
    }

    /// Publish after the unique terminal owner has released all target state.
    pub(crate) fn finish(&self, code: i32) {
        self.code.store(code, Ordering::Relaxed);
        self.phase.store(2, Ordering::Release);
        self.unbound();
        self.ready.finish();
        crate::program_end::idle_edge();
    }
}

/// Finish native state ownership before any termination observer can continue.
///
/// # Safety
/// The caller owns terminal cleanup or the completed scheduler activation. No
/// checked frame may still borrow the state. Other calls only observe the claim.
pub(crate) unsafe fn finish_native_terminal(actor: &HewActor) {
    if actor.actor_state.load(Ordering::Acquire) == HewActorState::Stopped as i32
        && !actor.terminate_finished.load(Ordering::Acquire)
    {
        return;
    }
    // SAFETY: termination is complete or the actor crashed without a stop callback.
    unsafe { finish_native_terminal_after_terminate(actor) };
}

/// Finish while the terminate owner still retains the actor allocation.
///
/// # Safety
/// The caller retains the allocation and has completed or skipped its terminate
/// callback. No checked turn may still borrow the state.
pub(crate) unsafe fn finish_native_terminal_after_terminate(actor: &HewActor) {
    let Some(native) = &actor.native else {
        return;
    };
    let state = actor.actor_state.load(Ordering::Acquire);
    if !matches!(state, s if s == HewActorState::Stopped as i32 || s == HewActorState::Crashed as i32)
        || !actor.checked_invocation.load(Ordering::Acquire).is_null()
        || native
            .completion
            .phase
            .compare_exchange(0, 1, Ordering::AcqRel, Ordering::Acquire)
            .is_err()
    {
        return;
    }
    if state == HewActorState::Crashed as i32 {
        // Terminal cleanup may hand the actor back to the scheduler to run its
        // crash hook, so the end is recorded before its state stops saying so.
        native.completion.begin(EndCause::Crash);
        // Every crash writes its failure line (spec 5.8), before the secondary
        // failures its terminal cleanup may raise.
        if let Some(fault) = native.fault.lock().as_ref() {
            fault.report_unreported();
        }
        if let Some(owner) = &native.cleanup.value_owner {
            owner.begin_terminal_cleanup();
        }
    }
    // A pending timer owns a registered payload. Retire it before terminal
    // cleanup closes the inbox and waits for its remaining owners.
    crate::timer_periodic::cancel_all_timers_for_actor(std::ptr::from_ref(actor).cast_mut());
    if native.crash.is_some() || native.cleanup.needs_terminal_cleanup() {
        // SAFETY: the terminal claim retains state until scheduler cleanup
        // completes; raw actor reclamation must observe this pending claim.
        unsafe { native.cleanup.begin_terminal(actor, state) };
        return;
    }
    // SAFETY: this terminal owner has reserved completion before taking the
    // actor's existing exactly-once state destructor authority.
    unsafe { crate::actor::drop_initialized_actor_state(actor) };
    if !native.cleanup.rc.close_empty() {
        // SAFETY: any allocations made during synchronous state release belong
        // to this same terminal owner and drain before completion publication.
        unsafe { native.cleanup.begin_terminal(actor, state) };
        return;
    }
    finish_actor_terminal(actor, state);
}

/// Publish the terminal result after consuming payload and state cleanup.
pub(crate) fn finish_actor_terminal(actor: &HewActor, state: i32) {
    let Some(native) = &actor.native else {
        return;
    };
    if let Some(owner) = &native.cleanup.value_owner {
        owner.end_terminal_cleanup();
    }
    let completion = native.completion.clone();
    let close_fault_code = completion
        .close_fault
        .lock()
        .as_ref()
        .map(|fault| fault.code());
    // A crash was reported when it happened and already counts toward the
    // exit status (or its supervisor's ruling). A fault raised by terminal
    // cleanup, in a stop hook or a close, is reported to observers as the
    // crash it ends in and counts toward the exit status on its own; it does
    // not pass to a caller waiting in `stopped`, which returns (D633(5)).
    let result = if state == HewActorState::Crashed as i32 || close_fault_code.is_some() {
        0
    } else {
        actor.error_code.load(Ordering::Acquire)
    };
    // Retirement can free the allocation, and its code root with it, while
    // observers keep the completion.
    native.publish_result_fault(result);
    if state == HewActorState::Stopped as i32 && close_fault_code.is_some() {
        // A stop has no crash record to account for failed cleanup, and no
        // supervisor restarts a requested stop, so the fault counts toward the
        // exit status here. A crashed actor's existing record remains owned
        // by its supervisor.
        crate::exit_status::record_unrecovered_actor_fault();
    }
    let actor_id = actor.id;
    crate::platform::host_io::retire_current_actor_names(actor_id);
    let notice = native.terminal_notice.lock().take();
    // The end every observer hears, kept for the ones that outlive the
    // allocation, such as the role this incarnation last held: a fault in
    // terminal cleanup ends it as a crash, and otherwise the cause that began
    // its end settles it (spec 5.10.1).
    let ended = notice.as_ref().map_or_else(
        || {
            close_fault_code.map_or_else(
                || {
                    let end = completion.cause().map_or_else(
                        || {
                            crate::internal::types::ActorEndReason::from_terminal(
                                state,
                                // SAFETY: terminal publication retains the actor
                                // and mailbox.
                                unsafe {
                                    crate::mailbox::mailbox_terminate_requested(
                                        actor.mailbox.cast(),
                                    )
                                },
                            )
                        },
                        EndCause::end,
                    );
                    crate::monitor::TerminalMonitorReason::new(end, 0)
                },
                |code| {
                    crate::monitor::TerminalMonitorReason::new(
                        crate::internal::types::ActorEndReason::Crashed,
                        code,
                    )
                },
            )
        },
        |notice| notice.reason(),
    );
    let _ = completion.end.set(ended);
    // Cleanup is complete, including the crash hook's decision, but close
    // observers stay pending until all terminal notifications are published.
    completion.phase.store(3, Ordering::Release);
    let incarnation = live_actors::ActorIncarnation::from_parts(actor_id, actor.local_pid_id);
    if let Some(notice) = notice {
        notice.publish_terminal_notification(
            incarnation,
            state,
            completion.close_fault_payload().as_ref(),
        );
    } else if state == HewActorState::Stopped as i32 {
        // Links hear only a crash, whether they were made before or after it
        // (spec 5.10.3); a clean end retires them.
        crate::link::propagate_exit_to_links(actor_id, ended.link_crash());
        crate::monitor::notify_monitors_on_end(
            incarnation,
            ended,
            completion.close_fault_payload().as_ref(),
        );
    }
    // The actor leaves its role before it can be freed.
    #[cfg(test)]
    crate::supervisor::order_hooks::hit(
        crate::supervisor::order_hooks::Point::ActorEnd,
        usize::try_from(actor_id).unwrap_or(usize::MAX),
    );
    // SAFETY: the completion has yet to finish.
    let orders = unsafe { crate::supervisor::actor_ended(&completion, ended) };
    // Observers hold the completion, not the allocation: an unsupervised
    // actor is freed once its last reference is released. Its liveness ends
    // before `stopped` can return, so no observer then reaches it.
    // SAFETY: terminal cleanup is complete and the caller retains the actor.
    unsafe { crate::actor::retire_terminal_runtime_actor(actor) };
    completion.finish(result);
    if let Some(orders) = orders {
        orders.carry_out();
    }
}

/// Request cooperative stop through a stable actor identity.
#[no_mangle]
pub extern "C" fn hew_actor_stop_native(token: local_handles::HewLocalPidId) {
    request_end_through(token, EndCause::Stop);
}

/// Request forceful termination through a stable actor identity.
#[no_mangle]
pub extern "C" fn hew_actor_terminate_native(token: local_handles::HewLocalPidId) {
    request_end_through(token, EndCause::Terminate);
}

/// A role token addresses the request to the role (spec 5.10.3, rule 5); a
/// direct handle, or `self`, to its incarnation.
fn request_end_through(token: local_handles::HewLocalPidId, cause: EndCause) {
    let Some(token) = local_handles::admitted_actor(token) else {
        return;
    };
    if let Some((owner, slot)) =
        local_handles::current_actor_role_owner_slot(token).filter(|(_, slot)| !slot.nested)
    {
        crate::supervisor::role_request(owner, slot, cause.request());
        return;
    }
    if let Some(pin) = live_actors::pin_actor(token) {
        // SAFETY: the pin keeps the actor live while its end begins.
        unsafe { crate::actor::begin_end(pin.as_ptr(), cause) };
        return;
    }
    // An imported actor's lifetime belongs to its issuer: ending it here
    // releases this node's grant instead.
    crate::platform::host_io::release_imported_actor(token);
}

#[derive(Debug)]
pub struct HewNativeActorWait {
    completion: Option<Arc<NativeActorCompletion>>,
    imported: crate::platform::host_io::ImportedWaitOperation,
    pub(crate) target: live_actors::ActorIncarnation,
    /// The end of a retired set member whose slot has since been reused.
    retired: Option<crate::monitor::TerminalMonitorReason>,
    /// For `stopped(role)`: the role's owner and slot, read again after every
    /// write while a request is held for the incarnation that returns.
    role: Option<(local_handles::HewLocalPidId, crate::supervisor::Slot)>,
    waker: Arc<OwnedWaker>,
    /// The wait rolls back a failed construction. It ignores cancellation, so
    /// it reports the end to a cancelled `main` as well.
    pub(crate) rolls_back: std::cell::Cell<bool>,
}

/// One role resolution retains the chosen incarnation through owner teardown.
#[derive(Clone, Debug)]
pub(crate) struct NativeWaitTarget {
    pub(crate) completion: Arc<NativeActorCompletion>,
    pub(crate) actor: live_actors::ActorIncarnation,
}

pub(crate) unsafe fn wait_from_target(
    target: Option<NativeWaitTarget>,
    waker: *const HewWaker,
) -> *mut HewNativeActorWait {
    // SAFETY: the caller keeps the descriptor live during retention.
    let waker = Arc::new(unsafe { OwnedWaker::retain(&*waker) });
    let actor = target
        .as_ref()
        .map_or(live_actors::ActorIncarnation::NONE, |target| target.actor);
    let completion = target.map(|target| target.completion);
    if let Some(completion) = &completion {
        completion.wake_on_finish(&waker);
    }
    Box::into_raw(Box::new(HewNativeActorWait {
        completion,
        imported: crate::platform::host_io::ImportedWaitOperation::NONE,
        target: actor,
        retired: None,
        role: None,
        waker,
        rolls_back: std::cell::Cell::new(false),
    }))
}

/// Wait for `stopped` on a role (spec 5.10.4): the most recent end of the role
/// that began or was requested. While a request is held there is no end to
/// wait for yet, so the wait reads the role's book after every write.
///
/// # Safety
/// The caller keeps the descriptor live during retention.
pub(crate) unsafe fn role_wait(
    owner: local_handles::HewLocalPidId,
    slot: crate::supervisor::Slot,
    waker: *const HewWaker,
) -> *mut HewNativeActorWait {
    // SAFETY: forwarded from this function's contract.
    let retained = Arc::new(unsafe { OwnedWaker::retain(&*waker) });
    let Some(view) = crate::supervisor::role_view(owner, slot, Some(&retained)) else {
        // SAFETY: the caller retains the descriptor and the newly created
        // wait is uniquely owned until returned.
        return unsafe {
            let wait = wait_from_target(None, waker);
            (*wait).retired = slot.retired_end();
            wait
        };
    };
    let target = stopped_target(&view);
    // SAFETY: as above.
    let wait = unsafe { wait_from_target(target, waker) };
    if view.held {
        // SAFETY: `wait_from_target` returns a fresh, uniquely owned wait.
        unsafe {
            (*wait).role = Some((owner, slot));
        }
    }
    wait
}

/// The end a role's `stopped` waits for: none while a request is held, else
/// the most recent end that began, else the incarnation it holds.
fn stopped_target(view: &crate::supervisor::RoleView) -> Option<NativeWaitTarget> {
    if view.held {
        return None;
    }
    view.latest
        .clone()
        .or_else(|| match view.occupant.as_ref()? {
            crate::supervisor::Occupant::Actor { target, .. } => target.clone(),
            crate::supervisor::Occupant::Nested { token, target, .. } => {
                target.clone().or_else(|| {
                    local_handles::current_supervisor_completion(*token).map(|completion| {
                        NativeWaitTarget {
                            completion,
                            actor: live_actors::ActorIncarnation::NONE,
                        }
                    })
                })
            }
        })
}

/// Register before checking completion so a terminal publication cannot pass
/// between observation and parking. No actor allocation is retained by the wait.
///
/// # Safety
/// The descriptor obeys the retained native wake contract.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_wait_new(
    token: local_handles::HewLocalPidId,
    waker: *const HewWaker,
) -> *mut HewNativeActorWait {
    let Some(token) = local_handles::admitted_actor(token) else {
        // SAFETY: a withdrawn grant is already terminal for this caller.
        return unsafe { wait_from_target(None, waker) };
    };
    let imported_wait =
        // SAFETY: the caller retains its live wake descriptor.
        unsafe { crate::platform::host_io::try_start_imported_actor_wait(token, waker) };
    if let Some((completion, imported)) = imported_wait {
        // SAFETY: this borrow remains live while retaining the descriptor.
        let owned = Arc::new(unsafe { OwnedWaker::retain(&*waker) });
        completion.wake_on_finish(&owned);
        return Box::into_raw(Box::new(HewNativeActorWait {
            completion: Some(completion),
            imported,
            target: live_actors::ActorIncarnation::NONE,
            retired: None,
            role: None,
            waker: owned,
            rolls_back: std::cell::Cell::new(false),
        }));
    }
    if let Some((owner, slot)) = local_handles::current_actor_role_owner_slot(token) {
        // SAFETY: the caller retains the descriptor during role resolution.
        return unsafe { role_wait(owner, slot, waker) };
    }
    // The identity retains its completion after the actor allocation is
    // reclaimed, so a late wait still reads the incarnation's own result.
    let target = live_actors::token_completion(token)
        .map(|(completion, actor)| NativeWaitTarget { completion, actor });
    // A supervisor completion is retained by the shared local-PID control
    // table after its actor route has closed.
    let target = target.or_else(|| {
        local_handles::current_supervisor_completion(token).map(|completion| NativeWaitTarget {
            completion,
            actor: live_actors::ActorIncarnation::NONE,
        })
    });
    // SAFETY: forwarded descriptor contract and exact selected incarnation.
    unsafe { wait_from_target(target, waker) }
}

/// Returns 0 while pending, 1 once the target has ended, or 2 when the
/// observation itself failed, such as a remote `stopped` whose watch was lost.
/// The target's own end, a crash or a cleanup fault included, returns 1
/// (spec 4.10).
///
/// # Safety
/// The caller uniquely owns the wait until it detaches or consumes completion.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_wait_poll(wait: *const HewNativeActorWait) -> i32 {
    // SAFETY: forwarded from the caller.
    unsafe {
        let status = poll_wait(wait);
        if (*wait).rolls_back.get() {
            return status;
        }
        crate::program_end::wait_status(status, 0)
    }
}

/// # Safety
/// As [`hew_actor_wait_poll`].
unsafe fn poll_wait(wait: *const HewNativeActorWait) -> i32 {
    // SAFETY: the operation remains live during this poll.
    let wait = unsafe { &mut *wait.cast_mut() };
    // SAFETY: the unique wait owner serializes polls of its setup operation.
    unsafe { wait.imported.poll() };
    if let Some((owner, slot)) = wait.role {
        // The view registers before it reads, so the change that ends the
        // hold is not missed.
        let view = crate::supervisor::role_view(owner, slot, Some(&wait.waker));
        if view.as_ref().is_some_and(|view| view.held) {
            return 0;
        }
        if view.is_none() {
            wait.retired = slot.retired_end();
        }
        let latest = view.and_then(|view| view.latest);
        let changed = match (&wait.completion, &latest) {
            (Some(current), Some(latest)) => !Arc::ptr_eq(current, &latest.completion),
            (None, Some(_)) => true,
            _ => false,
        };
        if changed {
            if let Some(latest) = latest {
                latest.completion.wake_on_finish(&wait.waker);
                wait.target = latest.actor;
                wait.completion = Some(latest.completion);
            }
        }
        wait.role = None;
    }
    match &wait.completion {
        Some(completion) if !completion.is_settled() => 0,
        Some(completion) if completion.code.load(Ordering::Relaxed) != 0 => 2,
        _ => 1,
    }
}

/// Acquire the complete terminal diagnostic after a failed poll. Each observer
/// owns its wrapper, while the diagnostic's report identity remains shared.
///
/// # Safety
/// `wait` is live and the caller has acquired its completed failure.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_wait_take_fault(
    wait: *const HewNativeActorWait,
) -> *mut crate::fault::HewFault {
    // SAFETY: the caller retains the immutable completed result descriptor.
    let Some(completion) = &(unsafe { &*wait }).completion else {
        return crate::fault::hew_fault_new(0);
    };
    let code = completion.code.load(Ordering::Relaxed);
    let fault = completion.fault.lock().clone();
    fault.map_or_else(
        || crate::fault::hew_fault_new(code),
        |fault| Box::into_raw(Box::new(fault.entering_frame())),
    )
}

/// How the waited-for incarnation ended, once its wait completed: the
/// `DownReason` discriminant of `stopped`'s result, with the `CrashKind` tag
/// written to `crash_kind` (zero for a clean end). A supervisor that gave up
/// ended `Crashed(Fault)`. An incarnation whose end was never recorded, one
/// freed before its end was published or never found, reads as a clean stop,
/// as a late monitor hears it.
///
/// # Safety
/// `wait` is live and its poll returned ready; `crash_kind` is writable.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_wait_end(
    wait: *const HewNativeActorWait,
    crash_kind: *mut u32,
) -> i32 {
    // SAFETY: the caller retains the completed wait.
    let wait = unsafe { &*wait };
    let end = wait
        .completion
        .as_ref()
        .and_then(|completion| {
            // A supervisor records only why its end began: a stop it was
            // asked for, or the crash of giving up.
            completion.end().or_else(|| {
                completion
                    .cause()
                    .map(|cause| crate::monitor::TerminalMonitorReason::new(cause.end(), 0))
            })
        })
        .or_else(|| {
            (!wait.target.is_none())
                .then(|| crate::monitor::recorded_end(wait.target.actor_id()))
                .flatten()
        })
        .or(wait.retired)
        .unwrap_or_else(crate::monitor::TerminalMonitorReason::stopped);
    let reason = crate::monitor::DownReason::from(end.end);
    if !crash_kind.is_null() {
        // SAFETY: the caller provides a writable slot.
        unsafe {
            *crash_kind = if reason == crate::monitor::DownReason::Crashed {
                end.crash_kind
            } else {
                0
            };
        }
    }
    reason as i32
}

/// Detach the observer without revoking any target actor cleanup.
///
/// # Safety
/// The caller transfers the unique wait owner; no polls may remain in flight.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_wait_free(wait: *mut HewNativeActorWait) {
    // SAFETY: the unique wait owner is relinquished here.
    drop(unsafe { Box::from_raw(wait) });
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::atomic::AtomicUsize;
    #[test]
    fn competing_external_traps_publish_one_shared_failure() {
        let native = Arc::new(NativeActor::default());
        let pending = Arc::new(crate::actor::ExternalTrap::new());
        let ready = Arc::new(std::sync::Barrier::new(3));
        let threads: Vec<_> = [200, 212]
            .into_iter()
            .map(|code| {
                let native = Arc::clone(&native);
                let pending = Arc::clone(&pending);
                let ready = Arc::clone(&ready);
                std::thread::spawn(move || {
                    ready.wait();
                    (code, native.claim_external_trap(&pending, code, 0, 0, 0))
                })
            })
            .collect();
        ready.wait();
        let winners: Vec<_> = threads
            .into_iter()
            .map(|thread| thread.join().unwrap())
            .filter_map(|(code, came)| {
                (came == crate::actor::TrapRequest::Accepted).then_some(code)
            })
            .collect();
        assert_eq!(winners.len(), 1);
        let first = native.fault_snapshot().expect("failure snapshot");
        let second = native.fault_snapshot().expect("same failure snapshot");
        assert_eq!(first.code, winners[0]);
        assert_eq!(pending.code(), Some(winners[0]));
        assert!(Arc::ptr_eq(&first, &second));
    }

    struct State(Arc<AtomicUsize>);
    impl Drop for State {
        fn drop(&mut self) {
            self.0.fetch_add(1, Ordering::SeqCst);
        }
    }
    unsafe extern "C" fn drop_state(state: *mut std::ffi::c_void) {
        // SAFETY: the actor owns one initialized State in the supplied wrapper.
        unsafe { std::ptr::drop_in_place(state.cast::<State>()) };
    }
    #[test]
    fn terminal_observer_waits_for_state_release_and_detaches_without_cancelling_cleanup() {
        for detach in [false, true] {
            let (ready, waker) = crate::wake::blocking::Readiness::new();
            let drops = Arc::new(AtomicUsize::new(0));
            let mut storage = std::mem::MaybeUninit::new(State(drops.clone()));
            let mut actor = crate::test_actor::stub_actor();
            actor.state = storage.as_mut_ptr().cast();
            actor.state_drop_fn = Some(drop_state);
            let native = NativeActor::default();
            let completion = native.completion.clone();
            actor.native = Some(native);
            let waker = Arc::new(waker);
            completion.wake_on_finish(&waker);
            let wait = Box::into_raw(Box::new(HewNativeActorWait {
                completion: Some(completion),
                imported: crate::platform::host_io::ImportedWaitOperation::NONE,
                target: live_actors::ActorIncarnation::NONE,
                retired: None,
                role: None,
                waker,
                rolls_back: std::cell::Cell::new(false),
            }));
            actor
                .actor_state
                .store(HewActorState::Stopped as i32, Ordering::Release);
            // SAFETY: the fixture owns all state and completion references.
            unsafe {
                finish_native_terminal(&actor);
                assert_eq!(hew_actor_wait_poll(wait), 0);
                assert_eq!(drops.load(Ordering::SeqCst), 0);
                if detach {
                    hew_actor_wait_free(wait);
                }
                actor.terminate_finished.store(true, Ordering::Release);
                finish_native_terminal(&actor);
                finish_native_terminal(&actor);
                assert_eq!(drops.load(Ordering::SeqCst), 1);
                drop(actor);
                assert_eq!(ready.take_ready(), !detach);
                if !detach {
                    assert_eq!(hew_actor_wait_poll(wait), 1);
                    hew_actor_wait_free(wait);
                }
                assert_eq!(Arc::strong_count(&ready), 1);
            }
        }
    }
    /// The result outlives the actor, so a finished completion keeps no
    /// waiter, whether it registered before the finish or after it.
    #[test]
    fn a_finished_completion_keeps_no_waiter() {
        let completion = NativeActorCompletion::default();
        let (early_ready, early) = crate::wake::blocking::Readiness::new();
        let (late_ready, late) = crate::wake::blocking::Readiness::new();
        let (early, late) = (Arc::new(early), Arc::new(late));
        completion.wake_on_finish(&early);
        assert_eq!(Arc::weak_count(&early), 1);
        completion.finish(0);
        assert!(early_ready.take_ready());
        assert_eq!(Arc::weak_count(&early), 0);
        completion.wake_on_finish(&late);
        assert!(completion.is_finished());
        assert!(!late_ready.take_ready());
        assert_eq!(Arc::weak_count(&late), 0);
    }

    /// A turn that only runs an actor's terminal cleanup is an activation like
    /// any other. It can finish the end a stalled program's scan waits for, and
    /// the scan relies on the activation count moving when it does.
    #[test]
    fn a_terminal_cleanup_turn_counts_as_an_activation() {
        let _runtime = crate::runtime_test_guard();
        let sched = crate::scheduler::NoWorkerSchedulerForTest::install();
        let mut actor = crate::test_actor::stub_actor();
        let native = NativeActor::default();
        let completion = native.completion.clone();
        actor.native = Some(native);
        let cleanup = &actor.native.as_ref().expect("native actor").cleanup;
        // A payload still in flight defers the actor's end to a cleanup turn.
        assert!(cleanup.register());
        actor
            .actor_state
            .store(HewActorState::Stopped as i32, Ordering::Release);
        actor.terminate_finished.store(true, Ordering::Release);
        // SAFETY: the fixture owns the terminal actor and its empty state.
        unsafe { finish_native_terminal(&actor) };
        let queued = sched.pop_global().expect("the cleanup turn is queued");
        assert!(std::ptr::eq(queued, &raw const actor));
        cleanup.retire_without_release();
        let completed = crate::activation::ACTIVATIONS_COMPLETED.load(Ordering::Acquire);
        crate::scheduler::activate_actor_for_test(&raw mut actor);
        assert!(completion.is_finished());
        assert_eq!(
            crate::activation::ACTIVATIONS_COMPLETED.load(Ordering::Acquire),
            completed + 1
        );
        assert_eq!(
            crate::activation::ACTIVE_ACTIVATIONS.load(Ordering::Acquire),
            0
        );
    }

    #[test]
    fn a_close_fault_counts_toward_the_exit_status_and_stopped_returns() {
        let _runtime = crate::runtime_test_guard();
        {
            crate::exit_status::reset_process_exit_status();
            let mut actor = crate::test_actor::stub_actor();
            let native = NativeActor::default();
            let completion = native.completion.clone();
            actor.native = Some(native);
            actor
                .actor_state
                .store(HewActorState::Stopped as i32, Ordering::Release);
            actor.error_code.store(212, Ordering::Release);
            let native = actor.native.as_ref().expect("native actor");
            native.record_close_fault(crate::fault::HewFault::with_message(
                212,
                "state close failed".into(),
            ));
            actor.terminate_finished.store(true, Ordering::Release);
            // SAFETY: the fixture owns the terminal actor and its empty state.
            unsafe { finish_native_terminal(&actor) };
            assert_eq!(crate::exit_status::hew_runtime_exit_status(), 1);
            let (_, waker) = crate::wake::blocking::Readiness::new();
            let wait = Box::into_raw(Box::new(HewNativeActorWait {
                completion: Some(completion),
                imported: crate::platform::host_io::ImportedWaitOperation::NONE,
                target: live_actors::ActorIncarnation::NONE,
                retired: None,
                role: None,
                waker: Arc::new(waker),
                rolls_back: std::cell::Cell::new(false),
            }));
            // SAFETY: this test owns the unique observer until its final free.
            unsafe {
                assert_eq!(hew_actor_wait_poll(wait), 1);
                hew_actor_wait_free(wait);
            }
            assert_eq!(crate::exit_status::hew_runtime_exit_status(), 1);
        }
        crate::exit_status::reset_process_exit_status();
    }

    #[test]
    fn supervisor_stop_request_observers_wait_through_config_cleanup() {
        use crate::supervisor::{hew_supervisor_stop_native, native_spawn_for_test};
        use std::ffi::c_void;

        struct PausedConfigDrop {
            entered: Arc<std::sync::Barrier>,
            release: Arc<std::sync::Barrier>,
            drops: Arc<AtomicUsize>,
        }
        unsafe extern "C" fn drop_config(config: *mut c_void) {
            // SAFETY: the supervisor owns the initialized config until this callback returns.
            let config = unsafe { config.cast::<PausedConfigDrop>().read() };
            config.entered.wait();
            config.release.wait();
            config.drops.fetch_add(1, Ordering::SeqCst);
        }

        let _rt = crate::runtime_test_guard();
        // Workers run the published teardown; this thread only requests it.
        crate::scheduler::init_real_scheduler_for_test();
        let entered = Arc::new(std::sync::Barrier::new(2));
        let release = Arc::new(std::sync::Barrier::new(2));
        let drops = Arc::new(AtomicUsize::new(0));
        // SAFETY: the fixture creates and transfers one correctly sized config allocation.
        let token = unsafe {
            let config = crate::mem::buf_try_alloc(std::mem::size_of::<PausedConfigDrop>())
                .cast::<PausedConfigDrop>();
            assert!(!config.is_null());
            config.write(PausedConfigDrop {
                entered: entered.clone(),
                release: release.clone(),
                drops: drops.clone(),
            });
            let mut fault = std::ptr::null_mut();
            let token = native_spawn_for_test(
                0,
                3,
                5,
                config.cast(),
                Some(drop_config),
                [].as_ptr(),
                0,
                &raw mut fault,
            );
            assert!(fault.is_null());
            assert_ne!(token, local_handles::HewLocalPidId::INVALID);
            token
        };
        let (ready, wake) = crate::wake::blocking::Readiness::new();
        let (late_ready, late_wake) = crate::wake::blocking::Readiness::new();
        let (detached_ready, detached_wake) = crate::wake::blocking::Readiness::new();
        // SAFETY: all wake descriptors remain live, and each wait has one owner.
        unsafe {
            let early = hew_actor_wait_new(token, wake.descriptor());
            let detached = hew_actor_wait_new(token, detached_wake.descriptor());
            assert_eq!(hew_actor_wait_poll(early), 0);
            assert!(crate::lifetime::local_handles::pin_current_supervisor(token).is_some());
            hew_actor_wait_free(detached);
            // The request must return before config cleanup reaches its gate.
            hew_supervisor_stop_native(token);
            entered.wait();
            assert!(crate::lifetime::local_handles::pin_current_supervisor(token).is_none());
            let late = hew_actor_wait_new(token, late_wake.descriptor());
            assert_eq!(hew_actor_wait_poll(early), 0);
            assert_eq!(hew_actor_wait_poll(late), 0);
            assert!(!ready.take_ready());
            assert!(!late_ready.take_ready());
            // A concurrent close cannot publish completion ahead of the cleanup owner.
            hew_supervisor_stop_native(token);
            assert_eq!(hew_actor_wait_poll(late), 0);
            assert_eq!(drops.load(Ordering::SeqCst), 0);
            release.wait();
            ready.wait();
            late_ready.wait();
            assert_eq!(drops.load(Ordering::SeqCst), 1);
            assert!(!detached_ready.take_ready());
            assert_eq!(hew_actor_wait_poll(early), 1);
            assert_eq!(hew_actor_wait_poll(late), 1);
            hew_actor_wait_free(early);
            hew_actor_wait_free(late);
            let completed = hew_actor_wait_new(token, wake.descriptor());
            assert_eq!(hew_actor_wait_poll(completed), 1);
            hew_actor_wait_free(completed);
        }
        crate::scheduler::hew_sched_shutdown();
        crate::scheduler::hew_runtime_cleanup();
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn remote_stopped_returns_over_a_cleanup_fault() {
        for close_fault in [None, Some((213, "remote state close failed".to_owned()))] {
            let completion = Arc::new(NativeActorCompletion::default());
            let payload = crate::envelope::MonitorDownPayload {
                ref_id: 7,
                target: crate::node_identity::Location::direct(
                    crate::node_identity::NodeId::from_bytes([1; 16]),
                    1,
                    1,
                )
                .unwrap(),
                reason: HewActorState::Crashed as i32,
                end_reason: crate::internal::types::ActorEndReason::Crashed as u8,
                crash_kind: crate::internal::types::CrashKind::Crashed.tag(),
                fault_code: None,
                close_fault: close_fault.clone(),
            };
            let encoded = crate::envelope::encode_monitor_down_payload(&payload).unwrap();
            let decoded = crate::envelope::decode_monitor_down_payload(&encoded).unwrap();
            completion.finish_remote(decoded.close_fault);
            let (_, waker) = crate::wake::blocking::Readiness::new();
            let wait = Box::into_raw(Box::new(HewNativeActorWait {
                completion: Some(completion),
                imported: crate::platform::host_io::ImportedWaitOperation::NONE,
                target: live_actors::ActorIncarnation::NONE,
                retired: None,
                role: None,
                waker: Arc::new(waker),
                rolls_back: std::cell::Cell::new(false),
            }));
            // SAFETY: this test owns its completed observation until final release.
            unsafe {
                assert_eq!(hew_actor_wait_poll(wait), 1);
                hew_actor_wait_free(wait);
            }
        }
    }

    #[test]
    fn stopped_after_crash_does_not_steal_supervisor_fault_ruling() {
        let _runtime = crate::runtime_test_guard();
        crate::exit_status::reset_process_exit_status();
        let mut actor = crate::test_actor::stub_actor();
        let native = NativeActor::default();
        let completion = native.completion.clone();
        actor.native = Some(native);
        actor
            .actor_state
            .store(HewActorState::Crashed as i32, Ordering::Release);
        actor.error_code.store(212, Ordering::Release);
        actor.native.as_ref().expect("native actor").record_fault(
            crate::fault::HewFault::with_message(212, "original handler crash".into()),
        );
        // SAFETY: this fixture owns the completed crashed actor.
        finish_actor_terminal(&actor, HewActorState::Crashed as i32);
        let (_, waker) = crate::wake::blocking::Readiness::new();
        let wait = Box::into_raw(Box::new(HewNativeActorWait {
            completion: Some(completion.clone()),
            imported: crate::platform::host_io::ImportedWaitOperation::NONE,
            target: live_actors::ActorIncarnation::NONE,
            retired: None,
            role: None,
            waker: Arc::new(waker),
            rolls_back: std::cell::Cell::new(false),
        }));
        // SAFETY: the test owns the unique observer until its final free.
        unsafe {
            assert_eq!(hew_actor_wait_poll(wait), 1);
            hew_actor_wait_free(wait);
        }

        crate::exit_status::reset_process_exit_status();
        let crash_record =
            crate::exit_status::open_supervised_fault(crate::exit_status::RoleLabel {
                path: String::from("App/child"),
                background: false,
            });
        let mut actor = crate::test_actor::stub_actor();
        let native = NativeActor::default();
        let completion = native.completion.clone();
        actor.native = Some(native);
        actor
            .actor_state
            .store(HewActorState::Crashed as i32, Ordering::Release);
        actor.error_code.store(212, Ordering::Release);
        let native = actor.native.as_ref().expect("native actor");
        native.record_fault(crate::fault::HewFault::with_message(
            212,
            "original handler crash".into(),
        ));
        native.record_close_fault(crate::fault::HewFault::with_message(
            213,
            "crash hook failed".into(),
        ));
        // SAFETY: this fixture owns the completed crashed actor.
        finish_actor_terminal(&actor, HewActorState::Crashed as i32);
        assert_eq!(crate::exit_status::hew_runtime_exit_status(), 1);
        let (_, waker) = crate::wake::blocking::Readiness::new();
        let wait = Box::into_raw(Box::new(HewNativeActorWait {
            completion: Some(completion),
            imported: crate::platform::host_io::ImportedWaitOperation::NONE,
            target: live_actors::ActorIncarnation::NONE,
            retired: None,
            role: None,
            waker: Arc::new(waker),
            rolls_back: std::cell::Cell::new(false),
        }));
        // SAFETY: the test owns the unique observer until its final free.
        unsafe {
            assert_eq!(hew_actor_wait_poll(wait), 1);
            // `stopped` returns over the close failure and cannot rule on the
            // original supervised crash; only effective restart owns that.
            assert_eq!(crate::exit_status::hew_runtime_exit_status(), 1);
            crate::exit_status::settle_supervised_fault(
                crash_record,
                crate::exit_status::FaultRuling::Handled,
            );
            assert_eq!(crate::exit_status::hew_runtime_exit_status(), 0);
            hew_actor_wait_free(wait);
        }
    }

    #[test]
    #[expect(
        clippy::too_many_lines,
        reason = "the fixture owns both config allocations, concurrent cleanup owners and the observer"
    )]
    fn parent_closed_waits_for_a_concurrent_nested_cleanup_owner() {
        use crate::supervisor::{
            hew_supervisor_stop_native, native_spawn_for_test, native_spawn_in_for_test,
            HewNativeChildSpec,
        };
        use std::ffi::c_void;

        struct ChildConfig {
            entered: Arc<std::sync::Barrier>,
            release: Arc<std::sync::Barrier>,
        }
        struct ParentConfig {
            child_config: *mut ChildConfig,
            child: Arc<std::sync::Mutex<Option<local_handles::HewLocalPidId>>>,
            drops: Arc<AtomicUsize>,
        }
        unsafe extern "C" fn drop_child(config: *mut c_void) {
            // SAFETY: the child owns the initialized config allocation.
            let config = unsafe { config.cast::<ChildConfig>().read() };
            config.entered.wait();
            config.release.wait();
        }
        unsafe extern "C" fn drop_parent(config: *mut c_void) {
            // SAFETY: the parent owns the initialized config allocation.
            let config = unsafe { config.cast::<ParentConfig>().read() };
            config.drops.fetch_add(1, Ordering::SeqCst);
        }
        unsafe extern "C-unwind" fn spawn_child(
            owner: local_handles::HewLocalPidId,
            config: *const c_void,
            result: *mut crate::lifetime::local_handles::HewLocalPidId,
            _fault: *mut *mut crate::fault::HewFault,
            state: *mut crate::coro_state::HewCoroState,
        ) -> *mut c_void {
            // SAFETY: this constructor runs once, hands the prepared config to
            // the child, and owns its output and completion slots.
            unsafe {
                let config = &*config.cast::<ParentConfig>();
                let mut fault = std::ptr::null_mut();
                let token = native_spawn_in_for_test(
                    true,
                    0,
                    3,
                    5,
                    config.child_config.cast(),
                    Some(drop_child),
                    [].as_ptr(),
                    0,
                    &raw mut fault,
                );
                assert!(fault.is_null());
                *config.child.lock().unwrap() = Some(token);
                *result = token;
                local_handles::hew_actor_handle_release(owner);
                crate::coro_state::hew_coro_state_finish(state, 0);
            }
            std::ptr::null_mut()
        }

        let _rt = crate::runtime_test_guard();
        let entered = Arc::new(std::sync::Barrier::new(2));
        let release = Arc::new(std::sync::Barrier::new(2));
        let drops = Arc::new(AtomicUsize::new(0));
        let child = Arc::new(std::sync::Mutex::new(None));
        // SAFETY: each config is initialized, then uniquely adopted by its supervisor.
        let parent = unsafe {
            let child_config =
                crate::mem::buf_try_alloc(std::mem::size_of::<ChildConfig>()).cast::<ChildConfig>();
            assert!(!child_config.is_null());
            child_config.write(ChildConfig {
                entered: entered.clone(),
                release: release.clone(),
            });
            let mut fault = std::ptr::null_mut();
            let parent_config = crate::mem::buf_try_alloc(std::mem::size_of::<ParentConfig>())
                .cast::<ParentConfig>();
            assert!(!parent_config.is_null());
            parent_config.write(ParentConfig {
                child_config,
                child: child.clone(),
                drops: drops.clone(),
            });
            let children = [HewNativeChildSpec {
                restart_policy: 0,
                role_kind: 1,
                spawn: Some(spawn_child),
                initial_count: 0,
                unbounded: 0,
                member_max: 0,
                name: std::ptr::null(),
                stop_ns: -1,
                startup_rank: 0,
                dispatch: None,
                backoff_initial_ns: 0,
                backoff_maximum_ns: 0,
            }];
            let parent = native_spawn_for_test(
                0,
                3,
                5,
                parent_config.cast(),
                Some(drop_parent),
                children.as_ptr(),
                children.len(),
                &raw mut fault,
            );
            assert!(fault.is_null());
            parent
        };
        let child = child.lock().unwrap().expect("the parent built its child");
        let (_, wake) = crate::wake::blocking::Readiness::new();
        let role_owner = |kind| {
            let owner = local_handles::hew_actor_handle_retain(parent);
            local_handles::current_supervisor_role_owner(owner, 0, kind)
        };
        let role = role_owner(local_handles::SupervisorRoleKind::Supervisor);
        assert_eq!(
            role,
            role_owner(local_handles::SupervisorRoleKind::Supervisor)
        );
        let actor_role = role_owner(local_handles::SupervisorRoleKind::Actor);
        assert_ne!(actor_role, role);
        assert_eq!(
            local_handles::hew_actor_handle_identical(actor_role, role),
            0
        );
        assert_eq!(
            actor_role,
            role_owner(local_handles::SupervisorRoleKind::Actor)
        );
        assert!(local_handles::pin_current_supervisor(actor_role).is_none());
        assert!(crate::supervisor::current_actor_role_identity(role).is_none());
        assert!(local_handles::pin_current_supervisor(role).is_some());
        // SAFETY: the wake descriptor stays live and this test owns the observer.
        let observer = unsafe { hew_actor_wait_new(parent, wake.descriptor()) };
        let (_, child_wake) = crate::wake::blocking::Readiness::new();
        // SAFETY: this test retains the wake descriptor and owns both observers.
        let child_observer = unsafe {
            crate::supervisor::hew_supervisor_native_role_wait_new(
                parent,
                0,
                child_wake.descriptor(),
                1,
            )
        };
        assert!(local_handles::pin_current_supervisor(child).is_some());
        let (finished, completion) = std::sync::mpsc::channel();
        let parent_close = std::thread::spawn(move || {
            hew_supervisor_stop_native(parent);
            finished.send(()).expect("parent completion receiver");
        });
        // The stop request starts child cleanup; the hook holds it here until
        // both the early and late observers have checked their selected child.
        entered.wait();
        let route_closed = local_handles::pin_current_supervisor(parent).is_none();
        // SAFETY: the explicit stop retained the selected child completion
        // before closing the parent's route; this observer registers afterward.
        let child_close = unsafe {
            crate::supervisor::hew_supervisor_native_role_wait_new(
                parent,
                0,
                child_wake.descriptor(),
                1,
            )
        };
        let early = completion.recv_timeout(std::time::Duration::from_millis(100));
        let early_drops = drops.load(Ordering::SeqCst);
        // SAFETY: the observer remains owned by this test through its last poll.
        let early_ready = unsafe { hew_actor_wait_poll(observer) };
        // SAFETY: both observers remain owned while child cleanup is paused.
        let early_child_ready = unsafe {
            (
                hew_actor_wait_poll(child_observer),
                hew_actor_wait_poll(child_close),
            )
        };
        release.wait();
        parent_close.join().expect("parent cleanup owner");
        assert!(route_closed);
        assert!(matches!(
            early,
            Err(std::sync::mpsc::RecvTimeoutError::Timeout)
        ));
        assert_eq!(early_drops, 0);
        assert_eq!(early_ready, 0);
        assert_eq!(early_child_ready, (0, 0));
        completion.recv().expect("parent result");
        assert_eq!(drops.load(Ordering::SeqCst), 1);
        // SAFETY: the observer has one owner and the cleanup threads have finished.
        unsafe {
            assert_eq!(hew_actor_wait_poll(observer), 1);
            hew_actor_wait_free(observer);
            assert_eq!(hew_actor_wait_poll(child_observer), 1);
            assert_eq!(hew_actor_wait_poll(child_close), 1);
            hew_actor_wait_free(child_observer);
            hew_actor_wait_free(child_close);
        }
        assert!(local_handles::pin_current_supervisor(role).is_none());
        assert_eq!(local_handles::current_supervisor_counts_for_test(), (0, 0));
    }
}
