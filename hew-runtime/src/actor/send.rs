//! Actor send/ask/close/stop machinery and the corresponding C ABI functions.
#[allow(
    clippy::wildcard_imports,
    reason = "submodule split from a single large file; re-exports its parent scope"
)]
use super::*;

// ── Send ────────────────────────────────────────────────────────────────
// Local host sends use the native mailbox and scheduler. Checked actor
// operations, including imported actors, use the shared request ingress.

/// Send a message to an actor (fire-and-forget).
///
/// Deep-copies `data`. If the actor is idle, transitions it to runnable
/// and enqueues it on the scheduler. The send pins the actor for the enqueue
/// and the wake, so the actor's reaction to the message, its owner's free
/// included, cannot free it under the call. A send to an actor that is no
/// longer tracked is dropped.
///
/// # Safety
///
/// - `actor` must be null or a live actor pointer on entry.
/// - `data` must point to at least `size` readable bytes, or be null
///   when `size` is 0.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_send(
    actor: *mut HewActor,
    msg_type: i32,
    data: *mut c_void,
    size: usize,
) {
    // SAFETY: Caller guarantees `actor` is valid.
    unsafe { actor_send_internal(actor, msg_type, data, size) };
}

/// Send a message to an actor by actor ID.
///
/// Returns `0` ([`HewError::Ok`]) on success — including a declared bounded
/// mailbox's silent policy-drop (`DropNew`/`DropOld`/`Coalesce`; spec §6.2).
/// A genuine, caller-visible failure keeps its own distinct non-zero
/// [`HewError`] code: `-1` (`ErrMailboxFull`) for a `Fail`-policy rejection,
/// `-2` (`ErrActorStopped`) if the actor is gone (not tracked locally,
/// stopped, or crashed), `-5` (`ErrOom`) on allocation failure, `-6`
/// (`ErrForeignRuntime`) for a cross-runtime pointer. Callers must trap on any
/// non-zero result rather than special-casing `-1`.
///
/// `dispatch` is reserved and unused. This host entry point accepts local actor
/// ids only; checked actor operations retain their own target authority.
///
/// # Safety
///
/// `data` must point to at least `size` readable bytes, or be null when
/// `size` is 0. For local actors, callers must only send to actor IDs whose
/// lifetime they still coordinate; once the live lookup succeeds, this path
/// shares the same liveness contract as [`hew_actor_send`]. `dispatch` is an
/// opaque codec key, never dereferenced.
#[cfg(not(target_arch = "wasm32"))]
pub unsafe extern "C" fn hew_actor_send_by_id(
    actor_id: u64,
    _dispatch: *const c_void,
    msg_type: i32,
    data: *mut c_void,
    size: usize,
) -> c_int {
    // Use the liveness-pin protocol: under the identity slot's lease, validate
    // the actor and count one lifetime reference; run the send; the pin drops
    // it on return. Every free first untracks the actor (so no new pins can
    // be taken after that point) and frees only once the count drains, so
    // this send either pins before the untrack (the free waits for it) or
    // finds the actor gone (no pin, no UAF).
    //
    // Genuine failures keep their distinct negative `HewError` codes and
    // declared policy loss a dedicated positive code, so checked sends can
    // report the exact outcome.
    let send_result = live_actors::pin_actor_by_id(actor_id).map(|pin| {
        // SAFETY: the pin keeps the actor live; same data/size preconditions
        // as hew_actor_send.
        unsafe { actor_send_pinned(&pin, msg_type, data, size) }
    });
    if let Some(code) = send_result {
        return code;
    }

    // Actor ids are local host handles, never authority to contact a peer.
    if crate::pid::hew_pid_is_local(actor_id) == 0 {
        crate::set_last_error(
            "hew_actor_send_by_id accepts local actor ids only; peer requests require an authenticated actor grant",
        );
        return -1;
    }
    // A local PID with no live actor behind it is gone — already stopped,
    // freed, or never existed — a genuine, caller-visible failure. Report
    // it as `ErrActorStopped`, never the overloaded `ErrMailboxFull`, so it
    // can never be mistaken for a declared bounded-mailbox overflow outcome.
    HewError::ErrActorStopped as i32
}

/// Cooperatively send to a bounded `overflow: block;` mailbox.
///
/// Returns `0` after registering the copied message and parked producer, `1`
/// when the message was admitted immediately, or a negative [`HewError`] when
/// no ownership transfer occurred. A registered producer is resumed by the
/// target mailbox after dequeue creates capacity.
///
/// `out_id` receives the [`mailbox::BlockedSenderId`] minted for a parked
/// registration (`0` when the send was admitted immediately, since there is
/// then no registration to detach). The caller passes it back to
/// [`hew_actor_detach_await_send_by_id`] to withdraw the registration by
/// identity rather than by the read-slot address, which is recycled.
///
/// # Safety
///
/// `data` must cover `size` readable bytes; `sender` is the current live actor
/// and `slot` is a live read slot whose creator ref remains with the caller.
/// `out_id` must be a writable `*mut u64`, or null to discard the id.
#[cfg(not(target_arch = "wasm32"))]
pub unsafe extern "C" fn hew_actor_await_send_by_id(
    actor_id: u64,
    msg_type: i32,
    data: *mut c_void,
    size: usize,
    sender: *mut HewActor,
    slot: *mut crate::read_slot::HewReadSlot,
    out_id: *mut u64,
) -> c_int {
    let result = live_actors::with_actor_send_by_id(actor_id, |actor| {
        // SAFETY: the live registry pin keeps the actor valid for this closure;
        // the remaining arguments retain the public ABI's contract.
        unsafe { actor_await_send_pinned(actor, msg_type, data, size, sender, slot) }
    });
    let (rc, id) = result.unwrap_or((HewError::ErrActorStopped as i32, 0));
    if !out_id.is_null() {
        // SAFETY: caller-provided non-null output, per this function's contract.
        unsafe { out_id.write(id) };
    }
    rc
}

/// Register a cooperative send while an identity-verified live-actor pin is
/// held. Shared by direct-PID and stable-supervisor-role submission.
///
/// Returns the status code and the [`mailbox::BlockedSenderId`] minted for a
/// parked registration (`0` when admitted immediately or refused).
///
/// # Safety
///
/// `actor` must remain pinned, `data` must cover `size` readable bytes, and
/// `sender`/`slot` must satisfy [`mailbox::mailbox_await_send`].
#[cfg(not(target_arch = "wasm32"))]
pub(crate) unsafe fn actor_await_send_pinned(
    actor: *mut HewActor,
    msg_type: i32,
    data: *mut c_void,
    size: usize,
    sender: *mut HewActor,
    slot: *mut crate::read_slot::HewReadSlot,
) -> (c_int, mailbox::BlockedSenderId) {
    // SAFETY: the caller holds an identity-verified live-actor pin.
    let target = unsafe { &*actor };
    if !actor_runtime_matches(target) {
        return (HewError::ErrForeignRuntime as i32, 0);
    }
    let Ok(_ingress) = crate::platform::executor::admit_external_work() else {
        return (HewError::ErrActorStopped as i32, 0);
    };
    if actor_send_is_terminal(target) {
        return (HewError::ErrActorStopped as i32, 0);
    }
    // SAFETY: the pin keeps the mailbox live and the caller supplies the
    // payload, sender, and read-slot contracts.
    let (rc, id) = unsafe {
        mailbox::mailbox_await_send(target.mailbox.cast(), msg_type, data, size, sender, slot)
    };
    if rc == mailbox::MAILBOX_AWAIT_SEND_READY {
        // SAFETY: immediate readiness means a node reached the target queue.
        unsafe { schedule_actor_after_enqueue(actor, target, msg_type) };
    }
    (rc, id)
}

/// Detach an abandoned cooperative block-send registration, named by the
/// [`mailbox::BlockedSenderId`] [`hew_actor_await_send_by_id`] minted for it.
/// Idempotent when admission or target close already resolved the waiter.
///
/// # Safety
///
/// No pointer safety obligations beyond the ordinary ABI call convention;
/// `registration_id` is an opaque scalar identity, not a pointer.
#[cfg(not(target_arch = "wasm32"))]
pub unsafe extern "C" fn hew_actor_detach_await_send_by_id(
    actor_id: u64,
    registration_id: mailbox::BlockedSenderId,
) {
    let _ = live_actors::with_actor_send_by_id(actor_id, |actor| {
        // SAFETY: the registry pin keeps the actor and mailbox live.
        unsafe { mailbox::mailbox_detach_await_send((*actor).mailbox.cast(), registration_id) };
    });
}

/// Resolve the exact actor incarnation behind a stable local handle.
///
/// # Safety
/// `out_actor_id` must be a valid writable pointer when non-null.
pub unsafe extern "C" fn hew_local_pid_actor_id(
    token: crate::lifetime::local_handles::HewLocalPidId,
    out_actor_id: *mut u64,
) -> i32 {
    if out_actor_id.is_null() {
        return HewError::ErrActorStopped as i32;
    }
    let Some(pin) = live_actors::pin_actor(token) else {
        return HewError::ErrActorStopped as i32;
    };
    // SAFETY: the caller supplied a writable out pointer; write only on success.
    unsafe { *out_actor_id = pin.actor().id };
    HewError::Ok as i32
}

/// Send through a stable local actor identity.
///
/// # Safety
/// `data` must be readable for `size` bytes, or null when `size` is zero.
#[cfg(not(target_arch = "wasm32"))]
pub unsafe extern "C" fn hew_local_pid_send(
    token: crate::lifetime::local_handles::HewLocalPidId,
    msg_type: i32,
    data: *mut c_void,
    size: usize,
) -> i32 {
    let Some(pin) = live_actors::pin_actor(token) else {
        return HewError::ErrActorStopped as i32;
    };
    // SAFETY: the actor is pinned and data follows this function's contract.
    unsafe { actor_send_pinned(&pin, msg_type, data, size) }
}

/// Try to send a message, returning an error code on failure.
///
/// Returns `0` on success, or a negative error code (see [`HewError`]).
///
/// # Safety
///
/// Same requirements as [`hew_actor_send`].
#[cfg(not(target_arch = "wasm32"))]
pub unsafe extern "C" fn hew_actor_try_send(
    actor: *mut HewActor,
    msg_type: i32,
    data: *mut c_void,
    size: usize,
) -> i32 {
    cabi_guard!(actor.is_null(), HewError::ErrActorStopped as i32);
    // Fail closed on a cross-runtime pointer (never fires single-runtime). A
    // foreign actor is tracked by its own runtime, so this precedes the pin.
    // SAFETY: the caller guarantees `actor` is live on entry.
    if !actor_runtime_matches(unsafe { &*actor }) {
        return HewError::ErrForeignRuntime as i32;
    }
    // Pin before the enqueue: once the node is linked the actor can run it,
    // end and be freed while this sender still completes its wake. An actor
    // no longer tracked is gone, the same observable condition as a closed
    // mailbox for a non-blocking sender.
    // SAFETY: as above.
    let Some(pin) = (unsafe { live_actors::pin_held_actor(actor) }) else {
        return HewError::ErrClosed as i32;
    };
    let a = pin.actor();
    let Ok(_ingress) = crate::platform::executor::admit_external_work() else {
        return HewError::ErrClosed as i32;
    };
    // Terminal-state send gate (see `actor_send_is_terminal`): reject once the
    // actor is terminal even if its mailbox is not yet closed, closing the
    // trap's terminal-CAS-before-mailbox-close window. The non-blocking caller
    // gets `ErrClosed` here — the same code `hew_mailbox_try_send` returns for a
    // closed mailbox — preserving the try_send-vs-blocking error divergence
    // (`hew_mailbox_send`'s native/WASM note): a terminal actor and a closed
    // mailbox are the same observable condition for a non-blocking sender.
    if actor_send_is_terminal(a) {
        return HewError::ErrClosed as i32;
    }
    let mb = a.mailbox.cast::<HewMailbox>();

    // SAFETY: the pin keeps the mailbox live.
    let result = unsafe { mailbox::hew_mailbox_try_send(mb, msg_type, data, size) };
    if result != 0 {
        return result;
    }

    // SAFETY: this producer fully linked a node and the pin keeps the actor live.
    unsafe { finish_mailbox_enqueue(actor, a) };

    0
}

// ── Close / Stop / Free ─────────────────────────────────────────────────

/// Try to terminalize an idle actor after its mailbox has been closed.
///
/// The winning `Idle -> Stopped` CAS is also the last point that still owns a
/// live, non-dispatching actor and its mailbox. A sender can already have
/// transferred an ask node into that mailbox while paused before its own
/// `Idle -> Runnable` CAS. Once this CAS wins the sender's wake must fail, so
/// this path must retire queued nodes before returning; no later activation can
/// do it.
///
/// `reclaim_queued = false` omits only the reclaim edge, for a unit
/// counterfactual; production callers always pass `true`.
///
/// # Safety
///
/// `actor`, `a`, and `mb` must name the same live actor/mailbox allocation, and
/// the mailbox must already be closed.
pub(crate) unsafe fn try_terminalize_idle_actor(
    actor: *mut HewActor,
    a: &HewActor,
    mb: *mut HewMailbox,
    reclaim_queued: bool,
) -> bool {
    // SAFETY: the caller keeps the actor live.
    let end = unsafe { end_idle(actor) };
    match end {
        IdleEnd::Stopped => {}
        // The trap has published the end and emptied the mailbox.
        IdleEnd::Crashed => return true,
        IdleEnd::Lost => return false,
    }

    if reclaim_queued {
        // SAFETY: winning the end of an idle actor proves no activation owns this
        // mailbox's consumer side. The actor and mailbox remain live until this
        // function returns, and the closed mailbox rejects later sends.
        unsafe { mailbox::mailbox_reclaim_queued_terminal(mb) };
    }

    crate::tracing::hew_trace_lifecycle(a.id, crate::tracing::SPAN_STOP);
    // SAFETY: actor just transitioned to Stopped; it is not being dispatched.
    unsafe { call_terminate_fn(actor) };
    true
}

/// Close `actor` to new messages and cancel its timers: the first step of
/// every stop. The stop sequence closes a whole group before it requests any
/// stop, so a hook that runs while the others are still being asked finds
/// its peers closed, as they would be had all been asked at once.
///
/// # Safety
///
/// `actor` must be a live actor pointer returned by a spawn function.
pub(crate) unsafe fn close_admission(actor: *mut HewActor, cause: crate::actor_native::EndCause) {
    // SAFETY: Caller guarantees `actor` is live throughout this request.
    let mb = unsafe { (*actor).mailbox }.cast::<HewMailbox>();
    // SAFETY: the mailbox remains live with this actor.
    unsafe {
        if cause.end() == crate::internal::types::ActorEndReason::Terminated {
            mailbox::mailbox_close_for_termination(mb);
        } else {
            mailbox::mailbox_close(mb);
        }
    }
    crate::timer_periodic::cancel_all_timers_for_actor(actor);
}

/// Begin `actor`'s end for `cause` (spec 5.10.2): the one place a requested
/// end starts. The cause is recorded on the incarnation's completion before
/// admission closes, so every answer read from it while the end is under way
/// names the end that began, and the request returns without waiting for the
/// actor's release.
///
/// # Safety
///
/// `actor` must be a valid pointer returned by a spawn function.
pub(crate) unsafe fn begin_end(actor: *mut HewActor, cause: crate::actor_native::EndCause) {
    cabi_guard!(actor.is_null());
    // SAFETY: Caller guarantees `actor` is live throughout this request.
    let a = unsafe { &*actor };
    let began = record_end_cause(a, cause);
    let seat = a
        .native_completion()
        .and_then(|completion| completion.seat.get());
    let mut cause = cause;
    if let Some(seat) = seat {
        if began {
            // The role's ruling follows the request before admission closes.
            seat.end_begun(cause.request());
        }
        // `stop: 0s` ends a child at once, whoever asks.
        if cause == crate::actor_native::EndCause::Stop && seat.stop_ns == 0 {
            cause = crate::actor_native::EndCause::Bound;
            record_end_cause(a, cause);
        }
    }
    match cause {
        // SAFETY: as above.
        crate::actor_native::EndCause::Stop => unsafe {
            if let (Some(seat), Some(completion)) = (seat, a.native_completion()) {
                seat.bound(completion, live_actors::ActorIncarnation::of(actor));
            }
            request_stop(actor);
        },
        crate::actor_native::EndCause::Terminate
        | crate::actor_native::EndCause::OwnStop
        | crate::actor_native::EndCause::Bound
        | crate::actor_native::EndCause::Stall => {
            // SAFETY: as above.
            unsafe { request_terminate(actor) }
        }
        // A fault ends the actor on its own path; the cause only records it.
        crate::actor_native::EndCause::Crash => {}
    }
}

/// The first steps of [`begin_end`]: record `cause` on the completion and
/// refuse later sends. A supervisor's tree takes them under its lock as it
/// decides the end, so no reader woken by that decision is admitted. They only
/// set flags: waking a sender or cancelling a timer there could wait for a
/// thread that waits for the tree.
///
/// # Safety
///
/// `actor` is live throughout this call.
pub(crate) unsafe fn shut_for_end(actor: *mut HewActor, cause: crate::actor_native::EndCause) {
    // SAFETY: forwarded from this function's contract.
    unsafe {
        record_end_cause(&*actor, cause);
        mailbox::mailbox_shut(
            (*actor).mailbox.cast(),
            cause.end() == crate::internal::types::ActorEndReason::Terminated,
        );
    }
}

/// Record `cause` on the incarnation's completion. A fault that came first is
/// recorded before it, so a stop of an actor that has already faulted is not
/// the request its ruling follows. True when this request began the end.
fn record_end_cause(a: &HewActor, cause: crate::actor_native::EndCause) -> bool {
    let Some(completion) = a.native_completion() else {
        return false;
    };
    let state = a.actor_state.load(Ordering::Acquire);
    if state == HewActorState::Crashing as i32
        || state == HewActorState::Crashed as i32
        || a.external_trap.code().is_some()
    {
        completion.begin(crate::actor_native::EndCause::Crash);
    }
    completion.begin(cause)
}

/// A graceful stop: closing admission preserves every queued message and the
/// active turn. An idle actor is scheduled to observe the closed mailbox on a
/// worker, so even a synchronous stop hook cannot hold the caller inside this
/// request.
///
/// # Safety
///
/// `actor` must be a valid pointer returned by a spawn function.
unsafe fn request_stop(actor: *mut HewActor) {
    // SAFETY: Caller guarantees `actor` is live throughout this request.
    unsafe { close_admission(actor, crate::actor_native::EndCause::Stop) };
    // SAFETY: as above.
    let a = unsafe { &*actor };
    if a.native
        .as_ref()
        .is_some_and(|native| native.cancel_construction(crate::fault::HEW_FAULT_CANCELLED))
    {
        return;
    }
    // SAFETY: as above; admission is closed.
    if unsafe { end_idle_without_workers(actor) } {
        return;
    }
    if a.actor_state
        .compare_exchange(
            HewActorState::Idle as i32,
            HewActorState::Runnable as i32,
            Ordering::AcqRel,
            Ordering::Acquire,
        )
        .is_ok()
    {
        crate::resume::sched_enqueue(actor);
    }
}

/// Whether a handler turn waits on `a`.
pub(crate) fn handler_turn_is_parked(a: &HewActor) -> bool {
    let state = a.actor_state.load(Ordering::Acquire);
    // A turn that waits in an ordinary function is parked as a suspended
    // coroutine is, though its actor still runs it.
    let waiting = state == HewActorState::Running as i32
        && a.native
            .as_ref()
            .is_some_and(|native| native.turn.waiting());
    let parked = state == HewActorState::Suspended as i32
        || waiting
        || (state == HewActorState::Runnable as i32 && crate::coro_exec::has_live_parked_cont(a));
    parked && crate::actor_native::cleanup::handler_owns_turn(a)
}

/// Cancel the handler turn parked on `actor` and keep the actor: a stall asks
/// this of every turn nothing can wake (HEW-SPEC-2026 §5.9.5). The turn unwinds
/// as at any suspension and its caller is answered as by a stopped actor; the
/// messages queued behind it are discarded, and later ones are served. A turn
/// in a stop hook or a resource's close is not a handler turn: the stop that
/// runs it ends it. Returns whether a cancellation was newly asked for.
///
/// # Safety
/// `actor` must be a live actor pointer returned by a spawn function.
pub(crate) unsafe fn request_turn_cancel(actor: *mut HewActor) -> bool {
    // SAFETY: caller guarantees the actor is live for this request.
    let a = unsafe { &*actor };
    if !handler_turn_is_parked(a) {
        return false;
    }
    let mb = a.mailbox.cast::<HewMailbox>();
    // SAFETY: the mailbox remains live with this actor.
    if !unsafe { mailbox::mailbox_request_turn_cancel(mb) } {
        return false;
    }
    crate::turn_poll::wake_waiting_turn(a);
    if a.actor_state
        .compare_exchange(
            HewActorState::Suspended as i32,
            HewActorState::Runnable as i32,
            Ordering::AcqRel,
            Ordering::Acquire,
        )
        .is_ok()
    {
        crate::resume::sched_enqueue(actor);
    }
    true
}

/// Request a graceful actor stop without waiting for release: the C ABI form
/// of the stop request, bounded by a supervised child's `stop:` clause.
///
/// The request pins the actor: once admission closes the actor can end and
/// its owner free it while the request still reads it. An actor no longer
/// tracked has already ended.
///
/// # Safety
/// `actor` must be null or a live actor pointer on entry.
pub unsafe extern "C" fn hew_actor_stop(actor: *mut HewActor) {
    cabi_guard!(actor.is_null());
    // SAFETY: the caller guarantees `actor` is live on entry.
    let Some(pin) = (unsafe { live_actors::pin_held_actor(actor) }) else {
        return;
    };
    // SAFETY: the pin keeps the actor live for the whole request.
    unsafe { begin_end(pin.as_ptr(), crate::actor_native::EndCause::Stop) };
}

/// An idle actor whose end no worker can run ends here: a runtime without
/// workers, or one whose workers have stopped. True when it ended.
///
/// # Safety
/// `actor` must be a live actor pointer returned by a spawn function, with its
/// admission already closed.
unsafe fn end_idle_without_workers(actor: *mut HewActor) -> bool {
    if crate::driver::active() || crate::platform::executor::actor_progress_available() {
        return false;
    }
    // SAFETY: the caller keeps the actor and its mailbox live.
    let a = unsafe { &*actor };
    // SAFETY: as above; admission is closed.
    unsafe { try_terminalize_idle_actor(actor, a, a.mailbox.cast::<HewMailbox>(), true) }
}

#[cfg(all(test, not(target_arch = "wasm32")))]
thread_local! {
    /// Runs once on the terminating thread right after admission closes.
    pub(crate) static TERMINATE_ADMISSION_CLOSED_HOOK: Cell<Option<Box<dyn FnOnce()>>> =
        const { Cell::new(None) };
}

/// Request forceful actor termination without waiting for release: the C ABI
/// form of the terminate request. It pins the actor as [`hew_actor_stop`]
/// does.
///
/// # Safety
/// `actor` must be null or a live actor pointer on entry.
pub unsafe extern "C" fn hew_actor_terminate(actor: *mut HewActor) {
    cabi_guard!(actor.is_null());
    // SAFETY: the caller guarantees `actor` is live on entry.
    let Some(pin) = (unsafe { live_actors::pin_held_actor(actor) }) else {
        return;
    };
    // SAFETY: the pin keeps the actor live for the whole request.
    unsafe { begin_end(pin.as_ptr(), crate::actor_native::EndCause::Terminate) };
}

/// A cut: admission closes immediately, queued messages are discarded by the
/// next actor activation, and a parked turn is woken so its cancellation
/// edges run. It escalates a graceful stop that has not yet completed.
///
/// # Safety
/// `actor` must be a live actor pointer returned by a spawn function.
unsafe fn request_terminate(actor: *mut HewActor) {
    // SAFETY: caller guarantees the actor is live for this request.
    let a = unsafe { &*actor };
    let mb = a.mailbox.cast::<HewMailbox>();
    if !mb.is_null() {
        // SAFETY: the mailbox remains live with this actor.
        unsafe { mailbox::mailbox_close_for_termination(mb) };
        #[cfg(all(test, not(target_arch = "wasm32")))]
        if let Some(hook) = TERMINATE_ADMISSION_CLOSED_HOOK.take() {
            hook();
        }
    }
    crate::timer_periodic::cancel_all_timers_for_actor(actor);
    if a.native
        .as_ref()
        .is_some_and(|native| native.cancel_construction(crate::fault::HEW_FAULT_CANCELLED))
    {
        return;
    }
    crate::actor_native::cleanup::cancel_stop_hook(a);

    // SAFETY: as above; admission is closed.
    if unsafe { end_idle_without_workers(actor) } {
        return;
    }
    if a.actor_state
        .compare_exchange(
            HewActorState::Idle as i32,
            HewActorState::Runnable as i32,
            Ordering::AcqRel,
            Ordering::Acquire,
        )
        .is_ok()
    {
        crate::resume::sched_enqueue(actor);
        return;
    }

    let state = a.actor_state.load(Ordering::Acquire);
    // A readiness wake may already have queued a parked continuation. Its
    // activation resumes the existing turn rather than draining the closed
    // mailbox, so it needs the same stop latch as a still-suspended turn.
    let queued_continuation =
        state == HewActorState::Runnable as i32 && crate::coro_exec::has_live_parked_cont(a);
    if state != HewActorState::Running as i32
        && state != HewActorState::Suspended as i32
        && !queued_continuation
    {
        return;
    }

    // Latch-then-recheck: a `Running` continuation can have re-parked
    // `Suspended` between the state load and the flag store, and nothing
    // consults the flag again until a wake. If it is parked now, wake it so
    // the resume path observes the latch and cancels the park; losing the CAS
    // means another delivery will drive the same path.
    crate::turn_poll::wake_waiting_turn(a);
    if a.actor_state.load(Ordering::Acquire) == HewActorState::Suspended as i32
        && a.actor_state
            .compare_exchange(
                HewActorState::Suspended as i32,
                HewActorState::Runnable as i32,
                Ordering::AcqRel,
                Ordering::Acquire,
            )
            .is_ok()
    {
        crate::resume::sched_enqueue(actor);
    }
}
