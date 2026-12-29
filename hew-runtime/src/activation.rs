//! One actor's dispatch turn, shared by every target.
//!
//! Activation is actor state, not scheduler state: it takes a queue entry,
//! runs the actor's handler or resumes its parked continuation, and settles
//! the actor's lifecycle. Nothing here reads a worker, a parker or a steal
//! deque, so the native work-stealing scheduler and the single-threaded
//! wasm32 driver run the same code and differ only in where a queue entry is
//! published and who pops it ([`crate::resume`]).

use std::ffi::c_void;
use std::panic::{catch_unwind, AssertUnwindSafe};
#[cfg(any(test, debug_assertions))]
use std::sync::atomic::AtomicBool;
use std::sync::atomic::Ordering;

#[cfg(test)]
use crate::lifetime::poison_safe::PoisonSafe;
#[cfg(test)]
use crate::scheduler::{ActivationHook, SchedulerQueueHandoffHook};

use crate::set_last_error;

use crate::actor::{self, HewActor, HEW_MSG_BUDGET};
use crate::actor_native::wait_graph::DispatchKind;
use crate::execution_context::HewExecutionContext;
use crate::fiber::TurnBase;
use crate::internal::types::{HewActorState, HewDispatchFn, HewSysDispatchFn};
use crate::lifetime::live_actors::ActorIncarnation;
use crate::mailbox::{self, hew_mailbox_has_messages, hew_msg_node_free, HewMailbox};
use crate::mailbox_header::{HewSysMsg, Origin};
use crate::resume::{sched_enqueue, sched_enqueue_owned, sched_requeue_self};

/// Activations running right now, and activations finished. The native
/// scheduler reports these as its worker and task counters; the wasm32 driver
/// has one activation at a time by construction.
pub(crate) static ACTIVE_ACTIVATIONS: crate::util::ShardedGauge = crate::util::ShardedGauge::new();
pub(crate) static ACTIVATIONS_COMPLETED: crate::util::ShardedCounter =
    crate::util::ShardedCounter::new();

#[cfg(any(test, debug_assertions))]
fn dispatch_lock_seat_for_actor(
    actor: *mut HewActor,
) -> *mut crate::execution_context::HewActorStateLockState {
    if INJECT_NULL_LOCK_SEAT_ONCE.swap(false, Ordering::AcqRel) {
        std::ptr::null_mut()
    } else {
        crate::actor::actor_state_lock_seat(actor)
    }
}
#[cfg(not(any(test, debug_assertions)))]
fn dispatch_lock_seat_for_actor(
    actor: *mut HewActor,
) -> *mut crate::execution_context::HewActorStateLockState {
    crate::actor::actor_state_lock_seat(actor)
}
pub(crate) fn current_reply_channel_consumed_on(
    ctx: *mut crate::execution_context::HewExecutionContext,
) -> bool {
    if ctx.is_null() {
        return false;
    }
    // SAFETY: caller passes a context still installed (or recently installed
    // and not yet unmapped) for this worker's dispatch frame.
    unsafe { ((*ctx).flags & crate::execution_context::HEW_CTX_FLAG_REPLY_CHANNEL_CONSUMED) != 0 }
}

/// Take the sender still owed by this dispatch. Publication may already have
/// released the last reference, so a consumed pointer must never escape here.
fn take_reply_sender_on(ctx: *mut HewExecutionContext) -> *mut c_void {
    if ctx.is_null() {
        return std::ptr::null_mut();
    }
    // SAFETY: caller passes a context still backed by live storage for this
    // worker's dispatch frame.
    unsafe {
        let consumed = current_reply_channel_consumed_on(ctx);
        let ch = std::mem::replace(&mut (*ctx).reply_channel, std::ptr::null_mut());
        (*ctx).flags &= !crate::execution_context::HEW_CTX_FLAG_REPLY_CHANNEL_CONSUMED;
        if consumed {
            std::ptr::null_mut()
        } else {
            ch
        }
    }
}
fn stash_suspended_cancel_token(
    a: &HewActor,
    token: *mut crate::cancel_token::HewCancellationToken,
) {
    if token.is_null() {
        return;
    }
    // SAFETY: the dispatch execution context holds a live token; retain it for
    // the parked continuation's resume context.
    unsafe { crate::cancel_token::hew_cancel_token_retain(token) };
    let old = a
        .suspended_cancel_token
        .swap(token.cast(), Ordering::AcqRel);
    if !old.is_null() {
        // SAFETY: the actor slot owned the old retained token.
        unsafe { crate::cancel_token::hew_cancel_token_release(old.cast()) };
    }
}
pub(crate) fn clear_suspended_cancel_token(a: &HewActor) {
    let token = a
        .suspended_cancel_token
        .swap(std::ptr::null_mut(), Ordering::AcqRel);
    if !token.is_null() {
        // SAFETY: the actor slot owned this retained token.
        unsafe { crate::cancel_token::hew_cancel_token_release(token.cast()) };
    }
}
/// Resolve the reply channel a suspending handler still owed its `ask` caller,
/// on a path that abandons the parked activation without ever resuming it.
///
/// The suspend edge MOVES the mailbox node's sender-side reference into
/// `suspended_reply_channel` (nulling the node's copy) precisely so the
/// continuation can deposit the reply on its resume edge. When there is no
/// resume — the actor was stopped, trapped, or refused its park — that
/// reference is the caller's ONLY link to a reply, and simply nulling the slot
/// strands a blocking `hew_actor_ask` at `hew_reply_wait` forever and leaks the
/// channel. Mirror the crash path (which publishes a crash fallback before
/// going terminal) by publishing the orphaned/actor-stopped failure instead, so
/// the waiter resolves to a status-bearing `Err`.
///
/// EXACTLY ONCE: the slot is taken with a `swap`, so only the caller that
/// observes the non-null pointer publishes and releases; a second visit to the
/// same actor (or a racing one) sees null and does nothing.
/// `hew_reply_channel_retire_orphaned_ask_sender_ref` consumes the sender ref
/// it publishes through — the same single release the mailbox teardown path
/// performs for an ask node that is dropped before dispatch.
pub(crate) fn retire_suspended_reply_channel(a: &HewActor) {
    // Every route that abandons the parked activation also ends the ask the
    // shutdown drain gate was tracking; drop the gate's independent reference
    // in the same motion so the pair cannot drift apart.
    release_parked_ask_channel(a);
    let ch = a
        .suspended_reply_channel
        .swap(std::ptr::null_mut(), Ordering::AcqRel);
    if !ch.is_null() {
        // SAFETY: the actor slot owned this sender-side reference, transferred
        // from the mailbox node on the suspend edge and not yet consumed.
        unsafe {
            crate::reply_channel::hew_reply_channel_retire_orphaned_ask_sender_ref(ch.cast());
        }
    }
}
/// One allocation-lifetime reference destined for a scheduler queue entry.
///
/// Queue ownership shares the actor's lifetime word with by-ID pins
/// (`live_actors`). A dequeued entry's reference stays with the activation
/// until it returns, so the count alone says whether anything can still reach
/// the allocation.
pub(crate) struct SchedulerQueueEntry {
    pub(crate) actor: *mut HewActor,
}
impl SchedulerQueueEntry {
    /// Retain the actor allocation before making it scheduler-reachable.
    ///
    /// # Safety
    ///
    /// `actor` must be non-null and live while this reference is acquired.
    pub(crate) unsafe fn retain(actor: *mut HewActor) -> Self {
        debug_assert!(!actor.is_null());
        // SAFETY: caller guarantees a live actor allocation.
        unsafe { crate::lifetime::live_actors::retain_lifetime_ref(actor) };
        Self { actor }
    }

    pub(crate) fn disarm(&mut self) {
        self.actor = std::ptr::null_mut();
    }
}
impl Drop for SchedulerQueueEntry {
    fn drop(&mut self) {
        if !self.actor.is_null() {
            // SAFETY: an armed entry owns exactly one lifetime reference.
            unsafe { release_scheduler_queue_ref(self.actor) };
        }
    }
}
/// Release one scheduler queue entry's allocation-lifetime reference, freeing
/// a retired actor when it was the last.
///
/// # Safety
///
/// `actor` must still be protected by this queue reference, exactly one
/// matching retain must exist, and the caller holds no lock the actor's
/// teardown takes: a scheduler worker between activations, or shutdown.
pub(crate) unsafe fn release_scheduler_queue_ref(actor: *mut HewActor) {
    // SAFETY: caller guarantees this queue entry keeps the allocation live.
    if unsafe { crate::lifetime::live_actors::release_lifetime_ref(actor) } {
        // SAFETY: this was the last reference of a retired, untracked actor.
        unsafe { crate::actor::reclaim_retired_actor(actor) };
    }
}
/// The suspend edge: park the actor's current continuation against a readiness
/// source and return to the worker without re-enqueuing.
///
/// Ordering is load-bearing:
/// 1. The per-actor state lock is already released, so senders do not
///    deadlock while the actor is suspended.
/// 2. `begin_park` publishes `Parked` before the handle is stored (FG3).
/// 3. `finish_park` stores the handle.
/// 4. CAS `Running → Suspended` so wakes can find the parked actor.
/// 5. Drain `pending_wake`: a wake that fired before `Suspended` was published
///    lost its own CAS, so this edge re-enqueues the actor.
///
/// # Safety
///
/// `actor` is owned by the calling activation frame (the Running CAS is held),
/// `cont` is the live, suspended continuation handle the dispatch produced. The
/// caller must have released the per-actor state lock before this call.
pub(crate) unsafe fn park_suspended_activation(actor: *mut HewActor, cont: *mut c_void) -> bool {
    // SAFETY: caller owns `actor` via the Running CAS.
    let a = unsafe { &*actor };

    if !crate::coro_exec::begin_park(a).is_ok() {
        // No turn reaches this: a turn is dispatched only once the previous one
        // has re-armed the tag to `Empty`. Destroying a suspended compiled frame
        // aborts, which is right for a second frame on one actor.
        // SAFETY: `cont` was never stored, so this frame is its only owner.
        unsafe { crate::cont::hew_cont_destroy(cont) };
        return false;
    }
    // SAFETY: `cont` is a live suspended continuation per the fn contract.
    unsafe { crate::coro_exec::finish_park(a, cont) };

    // A failed CAS means the actor was concurrently stopped or crashed.
    if a.actor_state
        .compare_exchange(
            HewActorState::Running as i32,
            HewActorState::Suspended as i32,
            Ordering::AcqRel,
            Ordering::Acquire,
        )
        .is_err()
    {
        // SAFETY: we still own the parked handle (no concurrent resume could
        // have started — the actor never reached Suspended).
        let _ = unsafe { crate::coro_exec::destroy_parked(a) };
        return false;
    }

    // A stop latched in the park window is the stopper's half of a
    // latch-then-recheck: it read `Running` and woke nobody, so this side
    // rechecks the latch after publishing `Suspended`. The resume path then
    // observes the latch and cancels the park.
    std::sync::atomic::fence(Ordering::SeqCst);
    if (crate::coro_exec::take_pending_wake(a)
        // SAFETY: the parking activation owns the actor and its turn.
        || unsafe { unobserved_stop(a) })
        && a.actor_state
            .compare_exchange(
                HewActorState::Suspended as i32,
                HewActorState::Runnable as i32,
                Ordering::AcqRel,
                Ordering::Acquire,
            )
            .is_ok()
    {
        sched_requeue_self(actor);
    }
    crate::observe::record_coroutine_suspend();
    crate::observe::hew_observe_probe_suspend(
        a.dispatch
            .map_or(std::ptr::null(), |f| f as *const std::ffi::c_void),
    );
    true
}
/// Whether a stop is latched that the parking turn has not yet observed, or a
/// stall's turn cancellation is asked for. A checked turn already cancelled by
/// the latch parks only on its own cleanup, which its completions wake.
///
/// # Safety
/// The caller owns the actor's activation, which keeps its mailbox and checked
/// invocation live.
unsafe fn unobserved_stop(a: &HewActor) -> bool {
    // A stall's turn cancellation is taken by the resume this requeue makes.
    // SAFETY: the activation keeps the mailbox live.
    if unsafe { mailbox::mailbox_turn_cancel_pending(a.mailbox.cast::<HewMailbox>()) } {
        return true;
    }
    // SAFETY: the activation keeps the mailbox live.
    if !unsafe { mailbox::mailbox_stop_requested(a.mailbox.cast::<HewMailbox>()) } {
        return false;
    }
    let turn = a.checked_invocation.load(Ordering::Acquire);
    // SAFETY: the activation keeps the borrowed invocation state live.
    turn.is_null() || unsafe { crate::coro_state::hew_coro_state_is_cancelled(turn.cast()) } == 0
}

/// Cancel a parked continuation because an out-of-band stop was latched, and
/// finalize the activation through the ordinary `Stopping → Stopped` settle.
///
/// The caller must already have published `Stopping` (from `Running` or
/// `Suspended`) so no other worker can drive this actor, and must own the
/// activation. Destroys the parked frame once, re-arms the tag, resolves the
/// `ask` reply the cancelled handler still owed, drops the suspend-edge cancel
/// token, and hands off to [`settle_after_activation`].
///
/// # Safety
///
/// `actor` is owned by the calling activation frame and is in `Stopping`.
pub(crate) unsafe fn cancel_parked_activation_for_stop(actor: *mut HewActor) {
    // SAFETY: caller owns `actor`.
    let a = unsafe { &*actor };
    // SAFETY: the caller owns the activation and has published `Stopping`, so
    // no concurrent resume can be driving this frame.
    let _ = unsafe { crate::coro_exec::destroy_parked(a) };
    let _ = crate::coro_exec::re_arm(a);
    retire_suspended_reply_channel(a);
    clear_suspended_cancel_token(a);
    settle_after_activation(actor, 0);
}
/// The RESUME re-entry: drive the actor's parked continuation to its next
/// suspend (or completion) and settle the activation.
///
/// - `ResumePoll::Pending` → re-park (see [`settle_pending_resume`]).
/// - `ResumePoll::Ready` → destroy the continuation once, then fall through to
///   the standard settle so queued messages are still served.
/// - refused (`None`) → nothing live to drive; settle as completed.
///
/// # Safety
///
/// `actor` is owned by the calling activation frame (the Running CAS is held).
#[expect(
    clippy::too_many_lines,
    reason = "keep the activation resume and cleanup sequence together"
)]
unsafe fn resume_suspended_activation(actor: *mut HewActor) {
    // SAFETY: caller owns `actor` via the Running CAS.
    let a = unsafe { &*actor };

    // The suspend tore down the original dispatch context, so reinstall one
    // carrying the handler's stashed reply channel; otherwise the resumed
    // body's `hew_reply` finds no channel and the caller hangs.
    let invocation = a.checked_invocation.load(Ordering::Acquire);
    // Snapshot before driving the frame: completion clears and frees invocation
    // state before this activation reports its fault.
    let (message_type, link_target, caller, request_deadline, trace, incoming) =
        if invocation.is_null() {
            (
                // Dispatch recorded the message the parked handler handles.
                a.turn().message(),
                None,
                crate::actor_caller::HewCallerStamp::default(),
                crate::request_deadline::RequestDeadline::default(),
                crate::tracing::HewTraceContext::default(),
                crate::call_metadata::DeliveryContext::default(),
            )
        } else {
            // SAFETY: activation ownership keeps the parked invocation live here.
            let invocation = unsafe { &*invocation.cast::<crate::coro_state::HewCoroState>() };
            (
                invocation.execution().actor_message_type,
                invocation.execution().actor_link_target(),
                invocation.execution().actor_caller,
                invocation.execution().request_deadline,
                invocation.execution().trace,
                invocation.execution().incoming.clone(),
            )
        };
    let stashed_reply = a.suspended_reply_channel.load(Ordering::Acquire);
    let stashed_cancel_token = a.suspended_cancel_token.load(Ordering::Acquire);
    let mut resume_context = HewExecutionContext {
        actor,
        actor_id: a.id,
        parent_supervisor: a.supervisor,
        supervisor_child_index: a.supervisor_child_index,
        flags: crate::execution_context::HEW_CTX_FLAG_UNWIND_BOUNDARY_INSTALLED,
        cancel_token: stashed_cancel_token.cast(),
        task_scope: std::ptr::null_mut(),
        trace,
        incoming,
        prev_context: crate::execution_context::current_context(),
        lock_seat: dispatch_lock_seat_for_actor(actor),
        reply_channel: stashed_reply,
        checked_fault: crate::actor_native::CheckedActorFault::default(),
        caller,
        request_deadline,
        value_owner: std::ptr::null(),
        actor_message_type: message_type,
        actor_link_target: link_target,
        task_wait: std::ptr::null(),
        deferred_actor_stream: crate::execution_context::DeferredActorStream::default(),
    };
    let prev_context = resume_context.prev_context;
    let installed_prev = crate::execution_context::set_current_context(&raw mut resume_context);
    debug_assert_eq!(installed_prev, prev_context);

    // Establish the actor-state escrow before resumed user code can mutate it.
    // Lexical and coroutine-frame owners are handled by LLVM cleanup edges.
    // SAFETY: this activation exclusively owns the live actor state through
    // the matching finish/recovery call.
    let crash_state_drop = if a.state_drop_borrowed.load(Ordering::Acquire) {
        None
    } else {
        match (a.state_clone_fn, a.state_drop_fn) {
            (Some(_), Some(drop)) => Some(drop),
            (None, None) => None,
            _ => {
                eprintln!("fatal: actor state has incomplete clone/drop registration");
                std::process::abort();
            }
        }
    };
    // SAFETY: this activation exclusively owns the live actor state through
    // the matching finish/recovery call.
    if !unsafe {
        crate::cont::begin_dispatch_crash_cleanup(a.state, a.state_size, crash_state_drop)
    } {
        eprintln!("fatal: could not establish resumed dispatch crash cleanup");
        std::process::abort();
    }

    crate::observe::record_coroutine_resume();
    // The suspension closed the dispatch; the resumed handler runs here.
    let outer_dispatch = crate::observe::swap_dispatch_now(crate::observe::DispatchNow::new(
        a.id,
        a.dispatch.map_or(0, |dispatch| dispatch as usize),
        message_type,
    ));
    // SAFETY: the parked handle is the executor-owned frame; `resume_park`
    // enforces FG2/FG4 internally (refuses a null slot or non-Parked tag).
    let poll = catch_unwind(AssertUnwindSafe(|| {
        // SAFETY: the parked handle is owned by this activation.
        unsafe { crate::coro_exec::resume_park(a) }
    }));
    crate::observe::swap_dispatch_now(outer_dispatch);
    let poll = match poll {
        Ok(poll) => {
            let fault = resume_context.checked_fault.take().and_then(|fault| {
                // SAFETY: this scheduler activation owns the actor and completed fault.
                unsafe {
                    crate::actor_native::normalize_dispatch_completion(
                        &raw mut resume_context,
                        fault,
                    )
                }
            });
            if let Some(fault) = fault {
                // SAFETY: the checked body returned through its cleanup graph;
                // this activation owns the completed frame and actor state.
                unsafe {
                    finish_failed_resume(
                        actor,
                        &raw mut resume_context,
                        message_type,
                        crate::actor_native::DispatchFailure::Checked(fault),
                    );
                }
                return;
            }
            poll
        }
        Err(payload) => {
            // SAFETY: catch_unwind proves the resumed stack is dead; this
            // activation still exclusively owns actor and resume_context.
            unsafe {
                finish_failed_resume(
                    actor,
                    &raw mut resume_context,
                    message_type,
                    crate::actor_native::DispatchFailure::Unwind(payload),
                );
            }
            return;
        }
    };

    // A normal resume must have retired every lexical dispatch token. The
    // state escrow is raw-discarded here; the actor's live state remains the
    // sole normal-path owner.
    // SAFETY: this is the matching close for the scope opened above.
    if !unsafe { crate::cont::finish_dispatch_crash_cleanup() } {
        eprintln!("fatal: resumed dispatch returned with live crash-cleanup owners");
        std::process::abort();
    }

    // Read the consumed flag before restoring the context: a completion that
    // did not deposit its reply (or a refused resume) leaves the slot holding
    // the only reference to a caller still in `hew_reply_wait`. A reply may
    // also be consumed before a Pending result, since disposing of an
    // undelivered reply can suspend; that continuation no longer owns a
    // sender reference, so the channel is never reinstalled for it.
    let resume_reply_consumed = current_reply_channel_consumed_on(&raw mut resume_context);
    let restored = crate::execution_context::set_current_context(prev_context);
    debug_assert_eq!(restored, &raw mut resume_context);
    if resume_reply_consumed {
        a.suspended_reply_channel
            .store(std::ptr::null_mut(), Ordering::Release);
        release_parked_ask_channel(a);
    }
    if matches!(poll, Some(crate::cont::ResumePoll::Ready) | None) {
        // The parked ask is over either way; drop the drain gate's reference
        // (a no-op inside `retire_suspended_reply_channel` on the else arm —
        // the swap keeps it exactly once).
        release_parked_ask_channel(a);
        if !resume_reply_consumed {
            retire_suspended_reply_channel(a);
        }
        clear_suspended_cancel_token(a);
    }

    match poll {
        Some(crate::cont::ResumePoll::Pending) => {
            // SAFETY: this frame still owns the activation.
            unsafe { settle_pending_resume(actor) };
        }
        Some(crate::cont::ResumePoll::Ready) | None => {
            a.turn().edge.end(poll.is_some());
            // SAFETY: the tag is `Done` (Ready) or already terminal (None);
            // destroy_parked refuses a second teardown.
            let _ = unsafe { crate::coro_exec::destroy_parked(a) };
            // Let the actor park a new continuation on its next `await`.
            let _ = crate::coro_exec::re_arm(a);
            settle_after_activation(actor, 0);
        }
    }
}

/// The activation owns the dispatch until it parks. A resume inherits
/// the same kind and retires it on completion, cancellation or failure.
struct DispatchTurn<'a>(&'a HewActor);

impl Drop for DispatchTurn<'_> {
    fn drop(&mut self) {
        if !crate::coro_exec::has_live_parked_cont(self.0) {
            self.0.turn().edge.end(false);
            self.0.turn().set_dispatch(DispatchKind::Idle);
        }
    }
}

/// One activation can drain several messages. Only a parked delivery
/// carries its stage into the next activation.
struct DeliveryGuard<'a>(&'a HewActor);

impl Drop for DeliveryGuard<'_> {
    fn drop(&mut self) {
        if let Some(native) = &self.0.native {
            if !crate::coro_exec::has_live_parked_cont(self.0) {
                native.turn.delivery.set(None);
            }
        }
    }
}

/// Activate an actor: CAS state to `Running`, drain messages up to budget,
/// then transition back to `Idle` or re-enqueue as `Runnable`.
#[expect(
    clippy::too_many_lines,
    reason = "actor activation state machine with multiple CAS transitions"
)]
pub(crate) fn activate_queued_actor(actor: *mut HewActor, base: Option<&TurnBase>) {
    if actor.is_null() {
        return;
    }
    // SAFETY: the dequeued pointer references a live actor box. `hew_actor_free`
    // latches the actor out of `Idle` into the `Stopped` terminal state *before*
    // `untrack_actor` (after detaching the reactor and scrubbing links/monitors).
    // Once `Stopped`, every waker's `CAS Idle->Runnable` fails, so no reactor,
    // link/monitor, or direct-send wake can enqueue the actor in the window
    // between that latch and untrack+free — closing the use-after-free class. (A
    // consumer-side LIVE_ACTORS membership check was considered but rejected: it
    // cannot defeat the untrack-before-free ABA window — a reused address can
    // pass a bare membership check — and it would add a registry-lock acquisition
    // to every activation. The producer-side latch is the cheaper, complete fix.)
    let a = unsafe { &*actor };

    #[cfg(test)]
    run_scheduler_queue_handoff_hook(&ACTIVATE_PRE_CLAIM_HOOK, actor);

    // The popped entry's lifetime reference stays with this activation until
    // it returns, after the ownership guard below has dropped, so a free path
    // or the last release of a retired actor cannot reach the box while any
    // of this frame still reads it. A self-reenqueue can be consumed before
    // its prior owner drops, so the claim waits while state remains Runnable;
    // duplicates that have already been claimed or terminalized fail closed
    // without clearing another worker's ownership.
    let _queue_ref = SchedulerQueueEntry { actor };
    let Some(activation_ownership) = ActivationOwnership::claim_dequeued(a, actor) else {
        return;
    };

    // Claim `dispatch_active` before the CAS; see `ActivationOwnership`.
    let state = a.actor_state.load(Ordering::Acquire);
    if state == HewActorState::Stopped as i32 || state == HewActorState::Crashed as i32 {
        drop(activation_ownership);
        return;
    }

    if a.actor_state
        .compare_exchange(
            HewActorState::Runnable as i32,
            HewActorState::Running as i32,
            Ordering::AcqRel,
            Ordering::Acquire,
        )
        .is_err()
    {
        drop(activation_ownership);
        return;
    }

    let _activation_ownership = activation_ownership;
    // Every turn from here counts, terminal cleanup and resumed continuations
    // included: a turn can end what a stalled program's scan waits for, and
    // the scan relies on the count moving when it does.
    let _activation_metrics = ActivationMetricsGuard::new();
    let _ended = ActivationEnd {
        without_completion: a.native_completion().is_none(),
        background: a.is_background(),
    };

    if !crate::actor_native::cleanup::handler_owns_turn(a) {
        // SAFETY: this worker owns the Running activation. Cleanup resumes
        // through the same incarnation wake protocol before another handler.
        if unsafe { crate::actor_native::cleanup::drive_actor_cleanup(a) } {
            return;
        }
    }

    #[cfg(test)]
    run_activate_post_cas_hook(actor);

    // Keep the last dispatch kind until the actor leaves Running. In
    // particular, a delivered reply must stay visible through bookkeeping
    // between messages. A fresh dispatch replaces it before entering user code.
    let _turn = DispatchTurn(a);

    // A live parked continuation means this activation is a resume rather
    // than a fresh dispatch.
    if crate::coro_exec::has_live_parked_cont(a) {
        let _delivery = DeliveryGuard(a);
        // Out-of-band stop, checked before the resume so a stopping actor never
        // runs more user code. The loop-top check below is not reached here.
        // SAFETY: mailbox pointer is valid for the lifetime of the actor.
        if unsafe { mailbox::mailbox_stop_requested(a.mailbox.cast::<HewMailbox>()) }
            // SAFETY: this worker owns the activation and invocation borrow.
            && !unsafe { crate::actor_native::cancel_checked_turn(a) }
            && a.actor_state
                .compare_exchange(
                    HewActorState::Running as i32,
                    HewActorState::Stopping as i32,
                    Ordering::AcqRel,
                    Ordering::Acquire,
                )
                .is_ok()
        {
            // SAFETY: this frame owns the activation (Running CAS held) and
            // just published `Stopping`.
            unsafe { cancel_parked_activation_for_stop(actor) };
            return;
        }
        // A stall cancelled the parked turn: it unwinds on this resume, and
        // the messages queued behind it are discarded. The actor goes on.
        // SAFETY: this worker owns the activation, its invocation borrow and
        // the mailbox's consumer side.
        if unsafe { mailbox::mailbox_take_turn_cancel(a.mailbox.cast::<HewMailbox>()) } {
            // SAFETY: as above.
            unsafe {
                crate::actor_native::cancel_checked_turn(a);
                mailbox::mailbox_discard_queued(a.mailbox.cast::<HewMailbox>());
            }
        }
        // SAFETY: `actor` is owned by this frame (we hold the Running CAS); the
        // parked handle is the executor-owned frame the suspend edge stored.
        unsafe { resume_suspended_activation(actor) };
        return;
    }

    let base_budget = {
        let b = a.budget.load(Ordering::Relaxed);
        if b > 0 {
            b
        } else {
            HEW_MSG_BUDGET
        }
    };
    // Scale budget by priority: high (0) = 2×, normal (1) = 1×, low (2) = ½×.
    // The single-thread driver takes one message per turn, so every other
    // ready participant gets a turn between an actor's messages.
    let budget = match a.priority.load(Ordering::Relaxed) {
        _ if crate::driver::active() => 1,
        actor::HEW_PRIORITY_HIGH => base_budget.saturating_mul(2),
        actor::HEW_PRIORITY_LOW => (base_budget / 2).max(1),
        _ => base_budget,
    };
    let mailbox = a.mailbox.cast::<HewMailbox>();

    let mut msgs_processed: u32 = 0;
    let mut crashed = false;

    if !mailbox.is_null() {
        for _ in 0..budget {
            // Out-of-band stop, checked before any receive. It is a latched
            // flag rather than a queued message, so it cannot be lost to a
            // failed node allocation, and it pre-empts any queued system
            // signal.
            // SAFETY: mailbox pointer is valid for the lifetime of the actor.
            if unsafe { mailbox::mailbox_stop_requested(mailbox) } {
                // The post-loop settle finalizes Stopping -> Stopped.
                let _ = a.actor_state.compare_exchange(
                    HewActorState::Running as i32,
                    HewActorState::Stopping as i32,
                    Ordering::AcqRel,
                    Ordering::Acquire,
                );
                break;
            }

            // SAFETY: mailbox pointer is valid for the lifetime of the actor.
            // Receive WITH provenance so a SYSTEM-queue lifecycle signal is not
            // confused with an application message that shares its value.
            let mailbox::RecvNode { node: msg, origin } =
                unsafe { mailbox::mailbox_try_recv_with_origin(mailbox) };
            if msg.is_null() {
                break;
            }
            // SAFETY: this activation owns the mailbox's consumer side.
            unsafe { mailbox::mailbox_begin_turn(mailbox) };

            // Route by the node's typed provenance, never by value. A
            // user-queue node is never intercepted here whatever its
            // `msg_type`: application tags are unrestricted `i32` in the public
            // C ABI (`hew_actor_send`) and are `SipHash` values in generated
            // code, so a user message carrying a `HewSysMsg` discriminant is a
            // real message that MUST reach the handler.
            let dispatch_target = match origin {
                Origin::Sys(kind) => {
                    let Some(sys_dispatch) = a.sys_dispatch else {
                        // Fail-closed: this actor registered no system entry
                        // point, so the signal has nowhere legitimate to go. It
                        // is NOT downgraded onto the user trampoline.
                        eprintln!(
                            "[scheduler] actor {} received system signal {kind:?} but \
                             registered no system dispatch; dropping",
                            crate::pid::hew_pid_serial(a.id)
                        );
                        // SAFETY: `msg` is exclusively owned by this worker.
                        unsafe { hew_msg_node_free(msg) };
                        continue;
                    };
                    DispatchTarget::Sys(sys_dispatch, kind)
                }
                Origin::User => {
                    let Some(dispatch) = a.dispatch else {
                        // SAFETY: `msg` is exclusively owned by this worker.
                        unsafe { hew_msg_node_free(msg) };
                        msgs_processed += 1;
                        continue;
                    };
                    DispatchTarget::User(dispatch)
                }
            };
            let link_target = match dispatch_target {
                // SAFETY: this worker owns the dequeued node and its payload.
                DispatchTarget::Sys(_, HewSysMsg::Exit) => unsafe { exit_target(msg) },
                _ => None,
            };
            if link_target.is_some_and(|target| !crate::link::claim_exit(a.id, target)) {
                // The actor unlinked after its target crashed.
                // SAFETY: `msg` is exclusively owned by this worker.
                unsafe { hew_msg_node_free(msg) };
                msgs_processed += 1;
                continue;
            }

            {
                let dispatch = dispatch_target;
                // Time the turn only for a configured consumer; reading the
                // clock twice per message is not free on every host.
                let t0 = (crate::observe::observe_hot_tier_enabled()
                    || crate::profiler::consumer_configured())
                .then(std::time::Instant::now);
                let began_ns = t0.map_or(0, |_| crate::clock::runtime_now_ns().max(1));
                // SAFETY: `msg` is exclusively owned by this worker.
                let msg_ref = unsafe { &*msg };
                #[cfg(not(target_arch = "wasm32"))]
                if msg_ref.reply_channel.is_null()
                    && msg_ref.caller.kind == 3
                    // Every peer request requires authenticated request state.
                    // Claim revalidates its grant at dispatch below.
                    // SAFETY: the worker owns the node and its optional envelope.
                    && !(unsafe { msg_ref.envelope.as_ref() })
                        .and_then(|envelope| envelope.request.as_ref())
                        .is_some_and(|state| state.has_authenticated_admission())
                {
                    // SAFETY: this unclaimed node and its payload belong to this worker.
                    unsafe { hew_msg_node_free(msg) };
                    msgs_processed += 1;
                    continue;
                }
                // The call owner may withdraw until this exact dispatch claim.
                // Once claimed, losing its select only tombstones the reply;
                // it does not cancel a handler that has already started.
                // SAFETY: this node retains its sender-side reply reference.
                if !unsafe {
                    crate::request_state::claim_message(
                        msg_ref.envelope,
                        msg_ref.reply_channel.cast(),
                    )
                } {
                    // SAFETY: this worker owns the unclaimed node and its typed
                    // request; normal node retirement settles the sender debt.
                    unsafe { hew_msg_node_free(msg) };
                    msgs_processed += 1;
                    continue;
                }
                // A timer's start claim races its one overdue deadline. Losing
                // the claim leaves this payload to ordinary node cleanup.
                // SAFETY: this worker owns the live envelope. Borrow only the
                // timer, since the node itself is embedded in the envelope.
                let timer = unsafe { (*msg_ref.envelope).timer.take() };
                let _delivery = DeliveryGuard(a);
                a.turn().set_began_ns(began_ns);
                a.turn().set_message(msg_ref.msg_type);
                a.turn().set_dispatch(match timer.as_deref() {
                    Some(crate::timer_actor::TimerDelivery::Periodic(_)) => DispatchKind::Periodic,
                    _ => DispatchKind::Ordinary,
                });
                let start = match timer.map(|token| *token) {
                    Some(crate::timer_actor::TimerDelivery::OneShot(timer)) => timer.start(),
                    Some(crate::timer_actor::TimerDelivery::Periodic(tick)) => {
                        drop(tick);
                        crate::program_end::periodic_work_remains()
                    }
                    None => true,
                };
                if !start {
                    // SAFETY: no handler has borrowed this request.
                    unsafe { hew_msg_node_free(msg) };
                    msgs_processed += 1;
                    continue;
                }
                let observe_dispatch_ticket = crate::observe::observe_dispatch_begin(
                    a.id,
                    a.dispatch.map_or(0, |dispatch| dispatch as usize),
                    msg_ref.msg_type,
                );
                if let DispatchTarget::User(receiver) = dispatch {
                    // SAFETY: this worker owns the live envelope.
                    let sent = unsafe { (*msg_ref.envelope).sent };
                    a.turn().edge.begin(
                        sent,
                        msg_ref.caller,
                        receiver as usize,
                        msg_ref.msg_type,
                        began_ns,
                    );
                }
                if crate::deterministic::check_crash_fault(a.id) {
                    crate::observe::observe_dispatch_abandon(observe_dispatch_ticket);
                    // SAFETY: `actor` is valid — we hold it via CAS.
                    // SAFETY: `msg` is exclusively owned by this worker.
                    unsafe { hew_msg_node_free(msg) };
                    let actor_id = a.id;
                    // SAFETY: this frame owns the actor activation and has
                    // already retired its in-flight message.
                    unsafe { crate::actor::hew_actor_trap_from_activation(actor, -1) };
                    // Do not read through `a` after trap notification can
                    // transfer the crashed incarnation to a supervisor.
                    crate::crash::record_injected_crash(actor_id);
                    crashed = true;
                    break;
                }

                // Open the cooperative cleanup domain before any
                // dispatch-adjacent fail-closed guard can call Hew panic.
                // The handler's state is fully initialized at this point.
                // SAFETY: this activation exclusively owns the live actor
                // state until the matching finish/recovery call.
                let crash_state_drop = if a.state_drop_borrowed.load(Ordering::Acquire) {
                    None
                } else {
                    match (a.state_clone_fn, a.state_drop_fn) {
                        (Some(_), Some(drop)) => Some(drop),
                        (None, None) => None,
                        _ => {
                            eprintln!("fatal: actor state has incomplete clone/drop registration");
                            std::process::abort();
                        }
                    }
                };
                // SAFETY: this activation exclusively owns the live actor
                // state until the matching finish/recovery call.
                if !unsafe {
                    crate::cont::begin_dispatch_crash_cleanup(
                        a.state,
                        a.state_size,
                        // The paired clone/drop classifier is also the
                        // relocation proof for byte-escrowing this state.
                        // Unsupported/interior-pointer layouts fall back
                        // to lexical cleanup only.
                        crash_state_drop,
                    )
                } {
                    eprintln!("fatal: could not establish actor dispatch crash cleanup");
                    std::process::abort();
                }

                // Every producer publishes one owned envelope. The generated
                // adapter takes each field and clears its typed owner bit.
                // SAFETY: this dequeued node owns its live envelope.
                let envelope = unsafe { &*msg_ref.envelope };
                let (dispatch_data, dispatch_size) = (envelope.payload, envelope.payload_size);

                // Snapshot the fields used across dispatch before taking the
                // sender. No node borrow survives the transfer or restoration.
                let (msg_type, caller, envelope_ptr) =
                    (msg_ref.msg_type, msg_ref.caller, msg_ref.envelope);
                let trace = msg_ref.trace_context;
                let incoming = crate::call_metadata::DeliveryContext {
                    trace,
                    metadata: envelope.delivery.metadata.clone(),
                };
                // SAFETY: the worker exclusively owns this field of the dequeued node.
                let reply_channel =
                    unsafe { std::mem::replace(&mut (*msg).reply_channel, std::ptr::null_mut()) };
                let mut execution_context = HewExecutionContext {
                    actor,
                    actor_id: a.id,
                    parent_supervisor: a.supervisor,
                    supervisor_child_index: a.supervisor_child_index,
                    flags: crate::execution_context::HEW_CTX_FLAG_UNWIND_BOUNDARY_INSTALLED,
                    cancel_token: std::ptr::null_mut(),
                    task_scope: std::ptr::null_mut(),
                    trace,
                    incoming,
                    prev_context: crate::execution_context::current_context(),
                    lock_seat: dispatch_lock_seat_for_actor(actor),
                    reply_channel,
                    checked_fault: crate::actor_native::CheckedActorFault::default(),
                    caller,
                    request_deadline: if reply_channel.is_null() {
                        // The sender's budget ended at one-way admission.
                        crate::request_deadline::RequestDeadline::default()
                    } else {
                        // SAFETY: this request node retains its owned envelope.
                        unsafe { crate::request_state::message_deadline(envelope_ptr) }
                    },
                    value_owner: std::ptr::null(),
                    actor_message_type: msg_type,
                    actor_link_target: link_target,
                    task_wait: std::ptr::null(),
                    deferred_actor_stream: crate::execution_context::DeferredActorStream::default(),
                };
                let prev_context = execution_context.prev_context;
                // Thread one raw pointer through every use. Capturing the
                // local by `&mut` (for example in the `catch_unwind` closure)
                // would issue a Unique retag that invalidates the pointer
                // already stored in the thread-local context slot, which is
                // Stacked Borrows UB on the post-dispatch read.
                let ec_ptr: *mut HewExecutionContext = &raw mut execution_context;
                let installed_prev = crate::execution_context::set_current_context(ec_ptr);
                debug_assert_eq!(installed_prev, prev_context);
                crate::tracing::hew_trace_begin(a.id, msg_type);

                // SAFETY: `execution_context` is the scheduler-owned stack
                // context for this dispatch and its lock seat came from the
                // actor's registered sidecar. The helper fails closed when
                // the seat is absent or poisoned.
                let lock_acquired =
                    unsafe { crate::actor::hew_actor_state_lock_acquire_for_context(ec_ptr) }
                        == crate::actor::HEW_ACTOR_STATE_LOCK_OK;
                if !lock_acquired {
                    // A refused state lock traps the actor: the same crash
                    // teardown, counted in flight from its first cleanup
                    // step for the same reason.
                    let _crash_publication = crate::exit_status::CrashPublication::begin();
                    // SAFETY: the handler was not entered; this activation
                    // exclusively owns the open dispatch cleanup scope.
                    let outcome =
                        unsafe { crate::cont::recover_dispatch_crash_cleanup_with_outcome(true) };
                    if outcome.state_authority_consumed {
                        // SAFETY: this activation exclusively owns actor.
                        unsafe { crate::actor::record_dispatch_state_drop_consumed(actor) };
                    }
                    // Refuse to enter the handler without the per-actor lock.
                    // SAFETY: `actor` is the actor currently owned by this
                    // scheduler frame.
                    unsafe {
                        crate::actor::hew_actor_trap_from_activation(
                            actor,
                            crate::actor::HEW_ACTOR_STATE_LOCK_ERR,
                        );
                    }
                    crate::tracing::hew_trace_end(a.id, msg_type);
                    // Read reply-channel state from the dispatch ctx
                    // BEFORE restoring `prev_context`, so the values come
                    // from this dispatch's frame.
                    let crash_reply = take_reply_sender_on(ec_ptr);
                    let restored_context =
                        crate::execution_context::set_current_context(prev_context);
                    debug_assert_eq!(restored_context, ec_ptr);

                    if !crash_reply.is_null() {
                        // SAFETY: crash_reply is a valid HewReplyChannel pointer.
                        // Classified as a handler trap (the lock-refused
                        // dispatch trapped the actor) so the waiter's null
                        // reply is status-bearing.
                        unsafe {
                            crate::reply_channel::hew_reply_channel_publish_crash_fallback(
                                crash_reply.cast(),
                            );
                        }
                    }
                    // SAFETY: msg is exclusively owned by this worker.
                    unsafe { hew_msg_node_free(msg) };
                    crate::observe::observe_dispatch_abandon(observe_dispatch_ticket);
                    crashed = true;
                    break;
                }

                // SAFETY: `dispatch`, `ctx`, and `a.state` are valid;
                // message fields come from a well-formed `HewMsgNode`.
                //
                // The trampoline returns a nullable `coro.begin` handle,
                // non-null when the handler suspended.
                // The ONE call site, with the entry point already chosen by
                // the node's typed origin. A system signal cannot reach the
                // user trampoline and an application message cannot reach
                // the system entry point — the discriminator is which arm
                // of `DispatchTarget` was built, not a value either callee
                // inspects.
                // Adapters consume their payload fields or lifecycle obligation
                // on entry. Until this claim, cancellation and failed checks
                // leave the same envelope responsible for typed cleanup.
                // The payload's slots become the handler's frame slots here.
                // SAFETY: this activation exclusively owns the envelope.
                unsafe {
                    (*envelope_ptr).ingress_drop = None;
                    crate::cow_envelope::release_slots_at_dispatch(envelope_ptr);
                }
                let dispatch_result = catch_unwind(AssertUnwindSafe(|| {
                    let _turn_code = crate::turn_poll::TurnCode::open(base);
                    match dispatch {
                        DispatchTarget::User(user_dispatch) =>
                        // SAFETY: `user_dispatch` is the actor's registered
                        // application trampoline; the arguments come from a
                        // exclusively owned payload envelope.
                        unsafe {
                            user_dispatch(
                                ec_ptr,
                                a.state,
                                msg_type,
                                dispatch_data,
                                dispatch_size,
                                // Both admitted adapters own their argument fields.
                                0,
                            )
                        },
                        DispatchTarget::Sys(sys_dispatch, kind) =>
                        // SAFETY: `sys_dispatch` is the actor's registered
                        // system entry point and `kind` decoded from the system
                        // queue. A lifecycle hook that suspended returns its
                        // continuation, parked below like a handler's.
                        unsafe {
                            sys_dispatch(
                                ec_ptr,
                                a.state,
                                kind.as_i32(),
                                dispatch_data,
                                dispatch_size,
                            )
                        },
                    }
                }));

                // SAFETY: `execution_context.lock_seat` was initialized from the
                // live actor immediately before the matching acquire.
                let release_result =
                    unsafe { crate::actor::hew_actor_state_lock_release_for_context(ec_ptr) };
                if release_result != crate::actor::HEW_ACTOR_STATE_LOCK_OK {
                    // A refused lock release traps the actor: the same
                    // crash teardown, counted in flight from its first
                    // cleanup step for the same reason.
                    let _crash_publication = crate::exit_status::CrashPublication::begin();
                    // SAFETY: dispatch returned and this activation owns
                    // the still-open cleanup scope.
                    let outcome =
                        unsafe { crate::cont::recover_dispatch_crash_cleanup_with_outcome(true) };
                    if outcome.state_authority_consumed {
                        // SAFETY: this activation exclusively owns actor.
                        unsafe { crate::actor::record_dispatch_state_drop_consumed(actor) };
                    }
                    // SAFETY: `actor` is the actor currently owned by this
                    // scheduler frame.
                    unsafe {
                        crate::actor::hew_actor_trap_from_activation(
                            actor,
                            crate::actor::HEW_ACTOR_STATE_LOCK_ERR,
                        );
                    }
                    crate::tracing::hew_trace_end(a.id, msg_type);
                    let crash_reply = take_reply_sender_on(ec_ptr);
                    let restored_context =
                        crate::execution_context::set_current_context(prev_context);
                    debug_assert_eq!(restored_context, ec_ptr);
                    // SAFETY: the failed dispatch owns the optional sender and the node.
                    unsafe {
                        crate::reply_channel::hew_reply_channel_publish_crash_fallback(
                            crash_reply.cast(),
                        );
                        hew_msg_node_free(msg);
                    }
                    crate::observe::observe_dispatch_abandon(observe_dispatch_ticket);
                    crashed = true;
                    break;
                }

                // The trampoline returns a non-null suspend handle when the
                // handler suspended; the suspend edge parks it below.
                // SAFETY: the returned callback relinquished this context's
                // checked completion slot to its sole scheduler activation.
                let dispatch_result =
                    unsafe { crate::actor_native::dispatch_result(ec_ptr, dispatch_result) };
                let suspend_handle: *mut c_void = match dispatch_result {
                    Ok(handle) => {
                        // SAFETY: normal dispatch return matches the cleanup
                        // scope opened immediately before handler entry.
                        if !unsafe { crate::cont::finish_dispatch_crash_cleanup() } {
                            eprintln!(
                                "fatal: actor dispatch returned with live crash-cleanup owners"
                            );
                            std::process::abort();
                        }
                        handle
                    }
                    Err(failure) => {
                        let _crash_publication = crate::exit_status::CrashPublication::begin();
                        // SAFETY: the activation owns the returned native
                        // completion or caught legacy unwind and its state seat.
                        let code =
                            unsafe { crate::actor_native::finish_dispatch_failure(actor, failure) };
                        set_last_error("actor dispatch failed");
                        crate::crash::record_logical_crash(
                            a.id,
                            code,
                            msg_type,
                            a.dispatch.map_or(0, |f| f as usize),
                            link_target,
                        );
                        // SAFETY: this scheduler frame exclusively owns the
                        // active actor and has completed stack cleanup.
                        unsafe {
                            crate::actor::hew_actor_trap_from_activation(actor, code);
                        }
                        crate::tracing::hew_trace_end(a.id, msg_type);
                        let crash_reply = take_reply_sender_on(ec_ptr);
                        // SAFETY: this activation owns `ec_ptr` until context restoration.
                        let crash_stream = unsafe { (*ec_ptr).deferred_actor_stream.take() };
                        let restored_context =
                            crate::execution_context::set_current_context(prev_context);
                        debug_assert_eq!(restored_context, ec_ptr);
                        let fault_snapshot = a
                            .native
                            .as_ref()
                            .and_then(crate::actor_native::NativeActor::fault_snapshot);
                        if !crash_reply.is_null() {
                            // SAFETY: the failed dispatch owns this live sender reference.
                            unsafe {
                                crate::reply_channel::publish_crash_fallback_with_failure(
                                    crash_reply.cast(),
                                    fault_snapshot.clone(),
                                );
                            }
                        }
                        if let Some(stream) = crash_stream {
                            stream.finish_actor_stream_trapped(code, fault_snapshot);
                        }
                        // SAFETY: msg is exclusively owned by this worker.
                        unsafe { hew_msg_node_free(msg) };
                        crate::observe::observe_dispatch_abandon(observe_dispatch_ticket);
                        crashed = true;
                        break;
                    }
                };

                let reply = take_reply_sender_on(ec_ptr);
                if !suspend_handle.is_null() {
                    if !reply.is_null() {
                        // Move the sender to the suspended handler. The shutdown
                        // scan needs its own reference to read cancellation even
                        // after the resumed handler has consumed the sender. Both
                        // stores precede publication of the Suspended state.
                        // SAFETY: the dispatch still owns the sender reference.
                        unsafe { crate::reply_channel::hew_reply_channel_retain(reply.cast()) };
                        a.parked_ask_channel.store(reply, Ordering::Release);
                        a.suspended_reply_channel.store(reply, Ordering::Release);
                    }
                    // SAFETY: `ec_ptr` points at the live dispatch-local
                    // context; reading `cancel_token` through it avoids
                    // re-borrowing the local (which would Unique-retag and
                    // invalidate the published thread-local pointer).
                    let cancel_token = unsafe { (*ec_ptr).cancel_token };
                    stash_suspended_cancel_token(a, cancel_token.cast());
                } else if !reply.is_null() {
                    let state = a.actor_state.load(Ordering::Acquire);
                    if state == HewActorState::Stopping as i32
                        || state == HewActorState::Stopped as i32
                    {
                        // Mailbox teardown publishes the orphaned reply after payload cleanup.
                        // SAFETY: the node remains exclusively owned until it is freed below.
                        unsafe { (*msg).reply_channel = reply };
                    } else {
                        // A silent return leaves the caller pending until its deadline
                        // or cancellation, but no handler remains to release the sender.
                        // SAFETY: the completed dispatch still owns this one reference.
                        unsafe { crate::reply_channel::hew_reply_channel_free(reply.cast()) };
                    }
                }

                if suspend_handle.is_null() {
                    a.turn().edge.end(true);
                }
                crate::tracing::hew_trace_end(a.id, msg_type);
                let restored_context = crate::execution_context::set_current_context(prev_context);
                debug_assert_eq!(restored_context, ec_ptr);

                #[expect(
                    clippy::cast_possible_truncation,
                    reason = "single message dispatch will never exceed u64::MAX nanoseconds"
                )]
                let elapsed_ns = t0.map_or(0, |t0| t0.elapsed().as_nanos() as u64);
                msgs_processed += 1;
                a.prof_messages_processed.fetch_add(1, Ordering::Relaxed);
                a.prof_processing_time_ns
                    .fetch_add(elapsed_ns, Ordering::Relaxed);
                crate::observe::record_actor_turn(elapsed_ns);
                crate::observe::hew_observe_probe_turn(
                    a.dispatch
                        .map_or(std::ptr::null(), |f| f as *const std::ffi::c_void),
                    msg_type,
                    elapsed_ns,
                );
                crate::observe::observe_dispatch_attributed(observe_dispatch_ticket);

                // SAFETY: `msg` was returned by `hew_mailbox_try_recv` and is
                // now exclusively owned by this worker.
                unsafe { hew_msg_node_free(msg) };

                // Suspend edge: park the frame and leave the message loop
                // without re-enqueuing; a wake later drives the resume.
                if !suspend_handle.is_null() {
                    // SAFETY: `actor` is owned by this frame (Running CAS held);
                    // `suspend_handle` is the live, suspended continuation the
                    // dispatch produced; the lock is released.
                    let parked = unsafe { park_suspended_activation(actor, suspend_handle) };
                    if parked {
                        // The resume re-entry owns the rest of this
                        // activation's lifecycle.
                        return;
                    }
                    clear_suspended_cancel_token(a);
                    // Park refused: no resume will consume the reply
                    // reference the suspend edge moved into the actor slot.
                    retire_suspended_reply_channel(a);
                }
            }

            let mid_state = a.actor_state.load(Ordering::Acquire);
            if mid_state == HewActorState::Stopping as i32
                || mid_state == HewActorState::Stopped as i32
                || mid_state == HewActorState::Crashed as i32
            {
                break;
            }
        }
    }

    // An external trap defers its mailbox drain while this frame owns the
    // consumer. `dispatch_active` prevents a supervisor from freeing the actor
    // until the activation-ownership guard drops, so retire any queued nodes
    // before releasing that ownership. Owned crash publication already drained
    // the queue; this second pass is harmless and keeps one exit invariant.
    let terminal_state = a.actor_state.load(Ordering::Acquire);
    if terminal_state == HewActorState::Stopped as i32
        || terminal_state == HewActorState::Crashed as i32
    {
        // SAFETY: this frame still owns the activation/mailbox consumer.
        unsafe { mailbox::mailbox_reclaim_queued_terminal(mailbox) };
    }

    if crashed {
        return;
    }

    // An idle native actor can be faulted before its first handler starts.
    // Its stop latch must publish that deferred crash after draining, rather
    // than finalizing the activation as an ordinary clean stop.
    if publish_deferred_external_trap(actor, a) {
        return;
    }

    let cur_state = a.actor_state.load(Ordering::Acquire);
    if cur_state == HewActorState::Stopping as i32 {
        // Reclaim anything still queued before the terminal state is
        // published: the loop can break on a stop with messages still queued,
        // and a queued ask holds the reply reference its caller is blocked on.
        //
        // SAFETY: this worker owns the activation and is the mailbox's sole
        // consumer; `Stopping` is not quiescent, so no concurrent
        // `hew_actor_free` can be freeing the mailbox underneath the drain.
        unsafe { mailbox::mailbox_reclaim_queued_terminal(mailbox) };
        if a.actor_state
            .compare_exchange(
                HewActorState::Stopping as i32,
                HewActorState::Stopped as i32,
                Ordering::AcqRel,
                Ordering::Acquire,
            )
            .is_ok()
        {
            crate::tracing::hew_trace_lifecycle(a.id, crate::tracing::SPAN_STOP);
            // A clean self-stop notifies monitors with `Stopped`, as a crash
            // trap does with `Crashed`; this is the only place
            // Stopping → Stopped completes.
            if a.native.is_none() {
                // Native completion publishes DOWN after typed state cleanup.
                crate::actor::notify_monitors_on_death(
                    ActorIncarnation::from_parts(a.id, a.local_pid_id),
                    crate::internal::types::ActorEndReason::from_terminal(
                        HewActorState::Stopped as i32,
                        // SAFETY: this terminal actor still owns its mailbox.
                        unsafe { crate::mailbox::mailbox_terminate_requested(a.mailbox.cast()) },
                    ),
                    0,
                    None,
                );
            }
            // SAFETY: actor just transitioned to Stopped; dispatch is finished.
            unsafe { crate::actor::call_terminate_fn(actor) };
        }
        return;
    }

    if cur_state == HewActorState::Stopped as i32 || cur_state == HewActorState::Crashed as i32 {
        return;
    }

    actor::update_hibernation_state(a, msgs_processed);

    #[cfg(test)]
    run_activate_pre_reenqueue_hook(actor);

    let cleanup_ready = a
        .native
        .as_ref()
        .is_some_and(|native| native.cleanup.has_work());
    let has_more = cleanup_ready
        || if mailbox.is_null() {
            false
        } else {
            // SAFETY: mailbox pointer is valid.
            unsafe { hew_mailbox_has_messages(mailbox) != 0 }
        };

    if has_more {
        // Only re-enqueue if the CAS succeeds; otherwise the actor was
        // stopped or freed concurrently.
        if a.actor_state
            .compare_exchange(
                HewActorState::Running as i32,
                HewActorState::Runnable as i32,
                Ordering::AcqRel,
                Ordering::Acquire,
            )
            .is_ok()
        {
            sched_requeue_self(actor);
        }
    } else {
        // No more messages: Running → Idle.
        if a.actor_state
            .compare_exchange(
                HewActorState::Running as i32,
                HewActorState::Idle as i32,
                Ordering::AcqRel,
                Ordering::Acquire,
            )
            .is_ok()
        {
            // A sender that pushed while we were Running failed its
            // Idle → Runnable CAS, so recheck.
            if !mailbox.is_null()
                // SAFETY: mailbox pointer is valid for the actor's lifetime.
                && (unsafe { hew_mailbox_has_messages(mailbox) != 0 }
                || a.native.as_ref().is_some_and(|native| native.cleanup.has_work()))
            {
                if a.actor_state
                    .compare_exchange(
                        HewActorState::Idle as i32,
                        HewActorState::Runnable as i32,
                        Ordering::AcqRel,
                        Ordering::Acquire,
                    )
                    .is_ok()
                {
                    sched_enqueue(actor);
                }
            } else if !mailbox.is_null()
                // SAFETY: mailbox pointer is valid for the actor's lifetime.
                && unsafe { mailbox::mailbox_is_closed(mailbox) }
            {
                // A producer admitted before close may still publish after
                // the empty recheck. Keep the consumer alive until the shared
                // admission state proves all such producers have exited.
                // SAFETY: the actor retains its mailbox through dispatch.
                if !unsafe { mailbox::mailbox_admissions_drained(mailbox) } {
                    if a.actor_state
                        .compare_exchange(
                            HewActorState::Idle as i32,
                            HewActorState::Runnable as i32,
                            Ordering::AcqRel,
                            Ordering::Acquire,
                        )
                        .is_ok()
                    {
                        sched_requeue_self(actor);
                    }
                    return;
                }
                if a.actor_state
                    .compare_exchange(
                        HewActorState::Idle as i32,
                        HewActorState::Stopped as i32,
                        Ordering::AcqRel,
                        Ordering::Acquire,
                    )
                    .is_ok()
                {
                    // Close can race a producer that already passed its open
                    // check. If its enqueue lands after the empty recheck and
                    // before its Idle -> Runnable CAS, this terminal CAS makes
                    // the wake fail; retire that late node while this worker
                    // still owns the live mailbox.
                    // SAFETY: this activation is the mailbox's sole consumer.
                    unsafe { mailbox::mailbox_reclaim_queued_terminal(mailbox) };
                    crate::tracing::hew_trace_lifecycle(a.id, crate::tracing::SPAN_STOP);
                    // SAFETY: actor just transitioned to Stopped; dispatch is finished.
                    unsafe { crate::actor::call_terminate_fn(actor) };
                }
            }
        }
    }
}
#[cfg(test)]
pub(crate) fn activate_actor_for_test(actor: *mut HewActor) {
    if actor.is_null() {
        return;
    }
    // Direct unit tests do not arrive through a deque, so mint the same single
    // queue reference the production entry consumes.
    // SAFETY: test caller guarantees a live actor for the call.
    let mut entry = unsafe { SchedulerQueueEntry::retain(actor) };
    entry.disarm();
    activate_queued_actor(actor, None);
}
#[cfg(test)]
pub(crate) unsafe fn release_scheduler_queue_ref_for_test(actor: *mut HewActor) {
    // SAFETY: caller guarantees one scheduler queue reference is owned.
    unsafe { release_scheduler_queue_ref(actor) };
}
#[cfg(test)]
pub(crate) fn activate_actor(actor: *mut HewActor) {
    activate_actor_for_test(actor);
}
/// The activation has published its actor's state. A cut that watches the
/// turn decides it from that state, and so does a supervisor's stop of an
/// actor without a native completion, which reports its end only there.
struct ActivationEnd {
    without_completion: bool,
    background: bool,
}
impl Drop for ActivationEnd {
    fn drop(&mut self) {
        if self.without_completion {
            crate::program_end::idle_edge();
        } else {
            crate::program_end::turn_left(self.background);
        }
    }
}
struct ActivationMetricsGuard;
impl ActivationMetricsGuard {
    fn new() -> Self {
        ACTIVE_ACTIVATIONS.fetch_add(1, Ordering::Relaxed);
        ACTIVATIONS_HERE.with(|here| here.set(here.get() + 1));
        Self
    }
}
impl Drop for ActivationMetricsGuard {
    fn drop(&mut self) {
        ACTIVATIONS_HERE.with(|here| here.set(here.get() - 1));
        ACTIVE_ACTIVATIONS.fetch_sub(1, Ordering::Relaxed);
        // Released after the turn published its actor's state: a waiter that
        // acquires the new count in its stamp also reads that state.
        ACTIVATIONS_COMPLETED.fetch_add(1, Ordering::Release);
    }
}

thread_local! {
    /// The activations running on this thread's current stack.
    static ACTIVATIONS_HERE: std::cell::Cell<u64> = const { std::cell::Cell::new(0) };
}

/// Take the count of this thread's running activations for a turn about to
/// park; they belong to the turn and travel with it.
pub(crate) fn take_for_park() -> u64 {
    ACTIVATIONS_HERE.with(|here| here.replace(0))
}

/// Give a resumed turn back the activations it parked with.
pub(crate) fn restore_after_park(held: u64) {
    ACTIVATIONS_HERE.with(|here| here.set(held));
}

/// A turn parked on a wait stops counting `held` activations as active, as
/// a coroutine turn that suspends returns from its activation, so the
/// program can see when only waits remain; `waiting` false counts them
/// again once it resumes.
pub(crate) fn note_waiting(held: u64, waiting: bool) {
    if held == 0 {
        return;
    }
    if waiting {
        ACTIVE_ACTIVATIONS.fetch_sub(held, Ordering::Relaxed);
    } else {
        ACTIVE_ACTIVATIONS.fetch_add(held, Ordering::Relaxed);
    }
}
#[cfg(any(test, debug_assertions))]
pub(crate) static INJECT_NULL_LOCK_SEAT_ONCE: AtomicBool = AtomicBool::new(false);
/// Drop the shutdown-drain gate's independently retained reply-channel
/// reference ([`HewActor::parked_ask_channel`]).
///
/// The swap runs under the live-actors registry lock
/// ([`crate::lifetime::live_actors::swap_slot_under_registry_lock`]) because
/// the drain scan dereferences the channel through this slot under that lock;
/// swapping first means a scan that observed a non-null pointer cannot have
/// its channel freed beneath it. The reference release itself happens outside
/// the lock — the final release may run the reply payload's registered
/// destructor, which must not execute under a global registry lock.
///
/// Idempotent (the swap yields null on a second visit), so overlapping
/// abandon routes settle to exactly one release.
pub(crate) fn release_parked_ask_channel(a: &HewActor) {
    // Fast path: most activations (including caller actors making asks) never
    // populate `parked_ask_channel`. Only the owning activation ever stores a
    // non-null pointer into this slot, so an empty Acquire load proves there is
    // no retained gate reference and no drain scan can dereference one here.
    if a.parked_ask_channel.load(Ordering::Acquire).is_null() {
        return;
    }
    let ch = crate::lifetime::live_actors::swap_slot_under_registry_lock(a, &a.parked_ask_channel);
    if !ch.is_null() {
        // SAFETY: the gate slot owned this retained reference, taken on the
        // suspend edge; the swap above transferred it to this call.
        unsafe { crate::reply_channel::hew_reply_channel_free(ch.cast()) };
    }
}
/// Settle a resumed activation whose continuation suspended again
/// (`ResumePoll::Pending`): re-park with `Running -> Suspended`, draining a
/// wake that fired during the resume window (FG3).
///
/// It also checks the out-of-band stop latch, which the resume path otherwise
/// never reaches. Without it, a continuation that was `Running` when
/// `hew_actor_stop` latched and then awaited again would re-park with the stop
/// pending and never reach `Stopped` if the await never wakes. The park is
/// cancelled rather than re-enqueued, which would busy-loop resume and re-park.
///
/// # Safety
///
/// `actor` is owned by the calling activation frame, which holds the `Running`
/// CAS, and its parked continuation just reported `Pending`.
pub(crate) unsafe fn settle_pending_resume(actor: *mut HewActor) {
    // SAFETY: caller owns `actor`.
    let a = unsafe { &*actor };
    let mailbox = a.mailbox.cast::<HewMailbox>();
    // Latch check BEFORE re-parking: the stopper observed `Running` while the
    // continuation was executing.
    // SAFETY: the mailbox pointer is valid for the actor's lifetime
    // (null-tolerant).
    if unsafe { mailbox::mailbox_stop_requested(mailbox) }
        // SAFETY: the caller owns this activation and its parked child state.
        && !unsafe { crate::actor_native::cancel_checked_turn(a) }
        && a.actor_state
            .compare_exchange(
                HewActorState::Running as i32,
                HewActorState::Stopping as i32,
                Ordering::AcqRel,
                Ordering::Acquire,
            )
            .is_ok()
    {
        // SAFETY: this frame owns the activation and just published `Stopping`.
        unsafe { cancel_parked_activation_for_stop(actor) };
        return;
    }

    if a.actor_state
        .compare_exchange(
            HewActorState::Running as i32,
            HewActorState::Suspended as i32,
            Ordering::AcqRel,
            Ordering::Acquire,
        )
        .is_ok()
    {
        crate::observe::record_coroutine_suspend();
        crate::observe::hew_observe_probe_suspend(
            a.dispatch
                .map_or(std::ptr::null(), |f| f as *const std::ffi::c_void),
        );
        // A stall's turn cancellation asked for while this resume ran found
        // `Running` and woke nobody: its requester latched, then failed its
        // own `Suspended -> Runnable`. This side publishes `Suspended`, then
        // reads the latch, so one of the two requeues the actor. The resume
        // that follows takes the cancellation, so this does not spin.
        std::sync::atomic::fence(Ordering::SeqCst);
        if (crate::coro_exec::take_pending_wake(a)
            // SAFETY: the activation keeps the mailbox live.
            || unsafe { mailbox::mailbox_turn_cancel_pending(mailbox) })
            && a.actor_state
                .compare_exchange(
                    HewActorState::Suspended as i32,
                    HewActorState::Runnable as i32,
                    Ordering::AcqRel,
                    Ordering::Acquire,
                )
                .is_ok()
        {
            sched_requeue_self(actor);
            return;
        }
        // Latch re-check AFTER publishing `Suspended`, mirroring the FG3 drain
        // above. Closes the window where the stopper observed `Running`, we
        // passed the check at the top, and the latch landed before the CAS. The
        // stopper's own latch-then-recheck covers the remaining direction (it
        // observed `Running`, we published `Suspended`, and it latched after
        // this load) by waking the actor so this path runs again.
        // SAFETY: the mailbox pointer is valid for the actor's lifetime.
        if unsafe { mailbox::mailbox_stop_requested(mailbox) }
        // SAFETY: the caller owns this activation and its parked child state.
        && !unsafe { crate::actor_native::cancel_checked_turn(a) }
            && a.actor_state
                .compare_exchange(
                    HewActorState::Suspended as i32,
                    HewActorState::Stopping as i32,
                    Ordering::AcqRel,
                    Ordering::Acquire,
                )
                .is_ok()
        {
            // SAFETY: winning the `Suspended -> Stopping` CAS makes this frame
            // the sole owner: a resume would have had to win
            // `Suspended -> Runnable` first.
            unsafe { cancel_parked_activation_for_stop(actor) };
        }
    } else {
        // Stopped/crashed under us -- destroy the parked frame once, and resolve
        // the ask the dead continuation will never answer.
        // SAFETY: no concurrent resume; we just observed Pending.
        let _ = unsafe { crate::coro_exec::destroy_parked(a) };
        retire_suspended_reply_channel(a);
        clear_suspended_cancel_token(a);
    }
}
/// Finish a checked failure or native unwind from a resumed continuation.
///
/// Both paths retire the parked reply and publish the actor fault through the
/// same terminal transition. Checked completion has already run source cleanup
/// and destroys its final frame normally. Native unwind instead recovers the
/// abandoned frame's owners before raw reclamation.
///
/// # Safety
///
/// Called after a checked body reaches final suspend or `catch_unwind` returns
/// `Err`. `actor` is owned by this frame (Running CAS held). `resume_context` is the
/// still-installed dispatch context (a live stack local in the caller frame);
/// the prior context is restored via `restore_current_context_after_dispatch`,
/// which walks `resume_context`'s `prev_context`.
unsafe fn finish_failed_resume(
    actor: *mut HewActor,
    resume_context: *mut HewExecutionContext,
    message_type: i32,
    failure: crate::actor_native::DispatchFailure,
) {
    // This frame is a crash teardown, and a crash teardown RELEASES OTHER
    // THREADS long before it reaches the trap that puts the crash on the
    // exit-status authority: the parked-ask gate release below, the crash
    // fallback that resolves the waiter's `await`, the mailbox close, the
    // queued-ask retirement. Count the crash as in flight from the first
    // instruction, so a thread woken by any of them cannot read a clean status
    // over a crash that is already under way.
    let _crash_publication = crate::exit_status::CrashPublication::begin();

    // SAFETY: caller owns `actor` via the Running CAS.
    let a = unsafe { &*actor };
    let checked = matches!(&failure, crate::actor_native::DispatchFailure::Checked(_));
    let code = match failure {
        crate::actor_native::DispatchFailure::Checked(fault) => {
            // SAFETY: the source cleanup returned normally; its actor state
            // escrow remains borrowed and the final frame has one destroy owner.
            if !unsafe { crate::cont::finish_dispatch_crash_cleanup() } {
                eprintln!("fatal: checked resumed actor failure retained crash-cleanup owners");
                std::process::abort();
            }
            crate::actor_native::report_actor_failure(a, *fault)
        }
        crate::actor_native::DispatchFailure::Unwind(payload) => {
            let code = payload
                .downcast_ref::<crate::actor::HewPanic>()
                .map_or(101, |panic| panic.code);
            crate::util::quarantine_panic_payload(payload);
            code
        }
    };
    // A cancellation reaching here while a requested shutdown is in flight
    // (SIGTERM/SIGINT or a program-exit drain) is expected termination, not a
    // fault: `hew_actor_trap_inner` below resolves it to `Stopped`, not
    // `Crashed`. Reporting it on the crash log/diagnostic line first would
    // call an expected stop a crash before that resolution ever runs. A
    // cancellation for any OTHER reason (a deadline, a lost select race, an
    // actor's own unrelated `.stop()`) still reports normally.
    let cancelled_by_shutdown = crate::fault::cancelled_by_shutdown(code);
    if !cancelled_by_shutdown {
        crate::crash::record_logical_crash(
            a.id,
            code,
            message_type,
            a.dispatch.map_or(0, |f| f as usize),
            // SAFETY: this context remains installed until teardown below.
            unsafe { (*resume_context).actor_link_target },
        );
    }

    // Generated dispatch wrappers acquire the actor-state lock before the
    // handler body; the unwind may bypass their explicit release edge, so release any
    // guard this dispatch held before the crash path notifies supervisors.
    // SAFETY: `actor` is the actor this frame is resuming; the release helper
    // tolerates an unheld/unregistered lock.
    unsafe {
        let _ = crate::actor::hew_actor_state_lock_release_after_panic(actor);
    }

    if !checked {
        // Restore reply routing before draining the dispatch-owned state escrow.
        crate::execution_context::reply_channel_swap_unwind();
        // SAFETY: this frame owns the activation whose resume unwound, and
        // `resume_context` is still installed.
        unsafe { crate::actor_native::retire_unwound_turn(a) };
        // SAFETY: catch_unwind proves the dispatch stack is abandoned and this recovery
        // path exclusively owns its cleanup scope.
        let outcome = unsafe { crate::cont::recover_dispatch_crash_cleanup_with_outcome(false) };
        if outcome.state_authority_consumed {
            // SAFETY: this recovery frame exclusively owns the crashed actor.
            unsafe { crate::actor::record_dispatch_state_drop_consumed(actor) };
        }
    }

    // Capture the crashed resume's reply-channel state from the still-installed
    // resume context (carrying the handler's stashed reply channel) before
    // restoring the previous context.
    let crash_reply = take_reply_sender_on(resume_context);
    // SAFETY: `resume_context` remains installed and exclusively owned here.
    let crash_stream = unsafe { (*resume_context).deferred_actor_stream.take() };
    restore_current_context_after_dispatch();

    // The resume's reply channel was a snapshot of the actor's stashed slot;
    // clear that slot + the drain gate's retained reference + the stashed
    // cancel token so a re-armed actor does not reuse the freed channel/token
    // (the crashed activation is terminal).
    release_parked_ask_channel(a);
    a.suspended_reply_channel
        .store(std::ptr::null_mut(), Ordering::Release);
    clear_suspended_cancel_token(a);

    // Transition `Running → Crashing` (accepting `Stopping` too, as a pending
    // self-stop is dominated by the crash) BEFORE any publication so a waiter in
    // `hew_actor_free` cannot observe the actor terminal and free the actor out
    // from under this worker. Fails only if already terminal / a state this
    // worker did not set.
    let took_crashing = loop {
        let cur = a.actor_state.load(Ordering::Acquire);
        if cur != HewActorState::Running as i32 && cur != HewActorState::Stopping as i32 {
            break false;
        }
        if a.actor_state
            .compare_exchange(
                cur,
                HewActorState::Crashing as i32,
                Ordering::AcqRel,
                Ordering::Acquire,
            )
            .is_ok()
        {
            break true;
        }
    };

    // Retire the frame before publishing a quiescent actor state. The checked
    // path reached Done; the unwind path abandoned a frame still tagged Resuming.
    if checked {
        // SAFETY: a returned checked fault has completed source cleanup and
        // reached final suspend. Reclaim it through its normal destroy outline.
        let _ = unsafe { crate::coro_exec::destroy_parked(a) };
    } else {
        // SAFETY: the native unwind abandoned a running frame; its typed
        // obligations were recovered above, so only raw reclamation remains.
        let _ = unsafe { crate::coro_exec::abandon_resuming_after_crash(a) };
    }

    // The crash's ruling is published before the fallback releases the caller,
    // so a request that follows the reply finds the role returning.
    if took_crashing {
        // SAFETY: this frame owns the crashing actor.
        unsafe { crate::actor::publish_supervised_crash_ruling(actor) };
    }

    // If the handler did not already deposit its reply, send the empty crash
    // fallback so the waiting `hew_actor_ask` caller resolves to `Err` rather
    // than deadlocking. Done before publishing `Crashed` so the channel-count
    // invariant is observable as soon as the actor is terminal.
    let fault_snapshot = a
        .native
        .as_ref()
        .and_then(crate::actor_native::NativeActor::fault_snapshot);
    if !crash_reply.is_null() {
        // SAFETY: `crash_reply` is a valid `HewReplyChannel` pointer.
        // Classified as a handler trap so the waiter's null reply is
        // status-bearing, never a bare null.
        unsafe {
            crate::reply_channel::publish_crash_fallback_with_failure(
                crash_reply.cast(),
                fault_snapshot.clone(),
            );
        }
    }
    if let Some(stream) = crash_stream {
        stream.finish_actor_stream_trapped(code, fault_snapshot);
    }

    // Publish terminal `Crashed` and run supervisor / link / monitor
    // notifications.
    if took_crashing {
        // SAFETY: per-activation cleanup (frame reclaim, late crash-reply)
        // has already run and this frame owns the actor.
        unsafe { crate::actor::hew_actor_trap_from_activation(actor, code) };
    }
}
/// Settle a completed runtime-owned cleanup turn through ordinary requeue rules.
/// # Safety
/// The scheduler owns the actor's Running activation.
pub(crate) unsafe fn settle_native_cleanup(actor: *mut HewActor) {
    settle_after_activation(actor, 0);
}

fn publish_deferred_external_trap(actor: *mut HewActor, a: &HewActor) -> bool {
    let Some(code) = crate::actor::take_deferred_external_trap(a) else {
        return false;
    };
    debug_assert!(
        a.checked_invocation.load(Ordering::Acquire).is_null(),
        "a deferred external trap must wait for the checked turn to drain"
    );
    // SAFETY: the activation has completed its checked cancellation and still
    // owns the mailbox consumer. The existing terminal path publishes both
    // the originally requested crash and its supervision outcome.
    unsafe { crate::actor::hew_actor_trap_from_activation(actor, code) };
    true
}

#[expect(
    clippy::too_many_lines,
    reason = "mailbox and consuming cleanup share one atomic idle recheck protocol"
)]
fn settle_after_activation(actor: *mut HewActor, msgs_processed: u32) {
    // SAFETY: caller owns `actor` via the Running CAS.
    let a = unsafe { &*actor };
    let mailbox = a.mailbox.cast::<HewMailbox>();

    if publish_deferred_external_trap(actor, a) {
        return;
    }

    let cur_state = a.actor_state.load(Ordering::Acquire);
    if cur_state == HewActorState::Stopped as i32 || cur_state == HewActorState::Crashed as i32 {
        // An external trap can publish the terminal state while this scheduler
        // frame still owns the mailbox consumer. The trap cannot drain safely
        // in that case; do it here before `dispatch_active` is released.
        // SAFETY: this activation remains the sole mailbox consumer.
        unsafe { mailbox::mailbox_reclaim_queued_terminal(mailbox) };
        return;
    }
    if cur_state == HewActorState::Stopping as i32 {
        // Reclaim anything still queued before the terminal state is
        // published; see `mailbox_reclaim_queued_terminal`.
        //
        // SAFETY: this worker owns the activation and is the mailbox's sole
        // consumer; `Stopping` is not quiescent, so no concurrent
        // `hew_actor_free` can be freeing the mailbox underneath the drain.
        unsafe { mailbox::mailbox_reclaim_queued_terminal(mailbox) };
        if a.actor_state
            .compare_exchange(
                HewActorState::Stopping as i32,
                HewActorState::Stopped as i32,
                Ordering::AcqRel,
                Ordering::Acquire,
            )
            .is_ok()
        {
            crate::tracing::hew_trace_lifecycle(a.id, crate::tracing::SPAN_STOP);
            // Clean self-stop notifies monitors, as in `activate_actor`.
            if a.native.is_none() {
                // Native completion publishes DOWN after typed state cleanup.
                crate::actor::notify_monitors_on_death(
                    ActorIncarnation::from_parts(a.id, a.local_pid_id),
                    crate::internal::types::ActorEndReason::from_terminal(
                        HewActorState::Stopped as i32,
                        // SAFETY: this terminal actor still owns its mailbox.
                        unsafe { crate::mailbox::mailbox_terminate_requested(a.mailbox.cast()) },
                    ),
                    0,
                    None,
                );
            }
            // SAFETY: actor just transitioned to Stopped; dispatch is finished.
            unsafe { crate::actor::call_terminate_fn(actor) };
        }
        return;
    }
    if cur_state == HewActorState::Stopped as i32 || cur_state == HewActorState::Crashed as i32 {
        return;
    }

    actor::update_hibernation_state(a, msgs_processed);

    let cleanup_ready = a
        .native
        .as_ref()
        .is_some_and(|native| native.cleanup.has_work());
    let has_more = cleanup_ready
        || if mailbox.is_null() {
            false
        } else {
            // SAFETY: mailbox pointer is valid for the actor's lifetime.
            unsafe { hew_mailbox_has_messages(mailbox) != 0 }
        };

    if has_more {
        if a.actor_state
            .compare_exchange(
                HewActorState::Running as i32,
                HewActorState::Runnable as i32,
                Ordering::AcqRel,
                Ordering::Acquire,
            )
            .is_ok()
        {
            sched_requeue_self(actor);
        }
    } else if a
        .actor_state
        .compare_exchange(
            HewActorState::Running as i32,
            HewActorState::Idle as i32,
            Ordering::AcqRel,
            Ordering::Acquire,
        )
        .is_ok()
    {
        if !mailbox.is_null()
            // SAFETY: mailbox pointer is valid for the actor's lifetime.
            && (unsafe { hew_mailbox_has_messages(mailbox) != 0 }
                || a.native.as_ref().is_some_and(|native| native.cleanup.has_work()))
        {
            if a.actor_state
                .compare_exchange(
                    HewActorState::Idle as i32,
                    HewActorState::Runnable as i32,
                    Ordering::AcqRel,
                    Ordering::Acquire,
                )
                .is_ok()
            {
                sched_enqueue(actor);
            }
        } else if !mailbox.is_null()
            // SAFETY: mailbox pointer is valid for the actor's lifetime.
            && unsafe { mailbox::mailbox_is_closed(mailbox) }
        {
            // SAFETY: the actor retains its mailbox through activation.
            if !unsafe { mailbox::mailbox_admissions_drained(mailbox) } {
                if a.actor_state
                    .compare_exchange(
                        HewActorState::Idle as i32,
                        HewActorState::Runnable as i32,
                        Ordering::AcqRel,
                        Ordering::Acquire,
                    )
                    .is_ok()
                {
                    sched_requeue_self(actor);
                }
                return;
            }
            if a.actor_state
                .compare_exchange(
                    HewActorState::Idle as i32,
                    HewActorState::Stopped as i32,
                    Ordering::AcqRel,
                    Ordering::Acquire,
                )
                .is_ok()
            {
                // A producer can have passed the mailbox's open check before close,
                // then publish its node after our empty recheck but before its own
                // wake CAS. Winning Idle -> Stopped makes that CAS fail, so this
                // worker is the last consumer that can retire the node.
                // SAFETY: this activation owns the mailbox consumer and the actor
                // remains live until the activation returns.
                unsafe { mailbox::mailbox_reclaim_queued_terminal(mailbox) };
                crate::tracing::hew_trace_lifecycle(a.id, crate::tracing::SPAN_STOP);
                // SAFETY: actor just transitioned to Stopped; dispatch is finished.
                unsafe { crate::actor::call_terminate_fn(actor) };
            }
        }
    }
}
/// RAII marker that an `activate_actor` frame owns an actor's in-flight
/// activation: `dispatch_active` is set before the `Runnable -> Running` CAS
/// and cleared on every exit.
///
/// An external `hew_actor_trap` can move the actor straight to a quiescent
/// `Crashed`/`Stopped` state while this worker still reads the actor and its
/// mailbox; `hew_actor_free` also waits on this flag, so it never frees under
/// an in-flight activation.
///
/// The claim runs before the CAS because a trap can only flip a `Running`
/// actor terminal: claiming after the CAS would leave a window in which the
/// actor is `Running` with the flag still `false`, and a free observing
/// `Crashed && !dispatch_active` could reclaim the box under the worker. A
/// lost state CAS drops the guard on the early-return path. A dequeuer that finds the flag already owned
/// must not discard a `Runnable` entry: the prior activation publishes its
/// self-reenqueue before its guard drops, so that overlap is the legitimate
/// activation handoff rather than a duplicate.
///
/// Queue-epoch invariant: every transition into `Runnable` is CAS-gated and
/// only its winner publishes a scheduler entry. A busy claim with state still
/// `Runnable` therefore denotes the prior owner's publish-before-release tail
/// (or a duplicate entry whose winner is about to leave `Runnable`), never
/// authority to discard the last runnable entry.
pub(crate) struct ActivationOwnership<'a> {
    pub(crate) actor: &'a HewActor,
    pub(crate) _code: Option<crate::code_owner::CodeRoot>,
}
impl<'a> ActivationOwnership<'a> {
    /// Mark the activation owned. Call before the `Runnable -> Running` CAS.
    pub(crate) fn claim(actor: &'a HewActor) -> Option<Self> {
        actor
            .dispatch_active
            .compare_exchange(false, true, Ordering::AcqRel, Ordering::Acquire)
            .ok()
            .map(|_| Self {
                actor,
                _code: actor
                    .native
                    .as_ref()
                    .and_then(|native| native.cleanup.code.clone()),
            })
    }

    /// Transfer a popped `Runnable` queue entry to exclusive activation
    /// ownership.
    ///
    /// A budget-exhausted activation performs `Running -> Runnable`, publishes
    /// the replacement queue entry, and only then drops its ownership guard.
    /// Another worker may dequeue in that short interval. It must retain the
    /// queue reference and wait for the old guard to release; dropping the
    /// entry would strand a Runnable actor with pending messages and no
    /// scheduler entry. If state leaves Runnable, another consumer or a
    /// terminal transition won the race and this entry is redundant.
    ///
    /// The retry intentionally has no fail-open timeout: abandoning this sole
    /// queue reference would recreate the strand. Every path that publishes
    /// `Runnable` while holding activation ownership proceeds directly to guard
    /// release; after a short spin, yielding lets that owner finish.
    fn claim_dequeued(
        actor: &'a HewActor,
        #[cfg(test)] actor_ptr: *mut HewActor,
        #[cfg(not(test))] _actor_ptr: *mut HewActor,
    ) -> Option<Self> {
        let mut attempts = 0_u32;
        loop {
            if let Some(ownership) = Self::claim(actor) {
                return Some(ownership);
            }
            if actor.actor_state.load(Ordering::Acquire) != HewActorState::Runnable as i32 {
                return None;
            }

            #[cfg(test)]
            run_scheduler_queue_handoff_hook(&ACTIVATE_CLAIM_BUSY_HOOK, actor_ptr);

            attempts = attempts.saturating_add(1);
            if attempts < 64 {
                std::hint::spin_loop();
            } else {
                std::thread::yield_now();
            }
        }
    }
}
impl Drop for ActivationOwnership<'_> {
    fn drop(&mut self) {
        #[cfg(test)]
        run_activation_hook(&ACTIVATION_PRE_TERMINAL_LOCK_HOOK, self.actor);

        // The activation's lifetime reference outlives this guard, so the
        // allocation stays live past `dispatch_active = false` for the
        // terminal finish below.
        let mut terminal = false;
        // Test terminal state, perform the final drain, and publish ownership
        // release under one terminal-reclaim lock. If an external trap gets the
        // lock first and observes this owner, this check must run afterward and
        // see its terminal publication. If this check runs first and sees
        // non-terminal, the ownership clear must precede the trap's locked
        // quiescence check, authorizing the trap to drain (and finish native
        // terminal cleanup).
        //
        // The same critical section closes the producer link handoff: a node
        // linked after this drain cannot observe ownership release until the
        // lock becomes available for its own conditional drain.
        //
        // SAFETY: this guard still publishes exclusive activation ownership.
        // The predicate authorizes a terminal drain only while that ownership
        // remains held; no actor free can run until the release callback.
        unsafe {
            mailbox::mailbox_reclaim_queued_terminal_if_then(
                self.actor.mailbox.cast::<HewMailbox>(),
                || {
                    let state = self.actor.actor_state.load(Ordering::Acquire);
                    let is_terminal = state == HewActorState::Stopped as i32
                        || state == HewActorState::Crashed as i32;
                    terminal |= is_terminal;
                    is_terminal
                },
                || {
                    // Release so a free path that subsequently observes the
                    // cleared flag also observes every write and queued-node
                    // retirement this activation made to the actor box.
                    self.actor.dispatch_active.store(false, Ordering::Release);
                    #[cfg(test)]
                    run_activation_hook(&ACTIVATION_RELEASED_HOOK, self.actor);
                },
            );
        }
        let actor = self.actor;
        if terminal && actor.native.is_some() && !actor.dispatch_active.load(Ordering::Acquire) {
            // SAFETY: the terminal state excludes future handler execution;
            // the activation's reference retains the allocation after
            // ownership release. All mailbox locks have been released before
            // invoking destructors.
            unsafe { crate::actor_native::finish_native_terminal(actor) };
        }
    }
}
/// The actor that a dequeued EXIT message reports, if the message carries one.
///
/// # Safety
///
/// `msg` is a live node owned by the caller, received as [`HewSysMsg::Exit`].
unsafe fn exit_target(
    msg: *const mailbox::HewMsgNode,
) -> Option<crate::monitor::HewNotificationTarget> {
    // SAFETY: the caller owns the live node.
    let msg = unsafe { &*msg };
    if msg.data.is_null() || msg.data_size != std::mem::size_of::<crate::link::ExitMessage>() {
        return None;
    }
    // SAFETY: a typed EXIT node owns a complete payload of this size.
    Some(unsafe { (*msg.data.cast::<crate::link::ExitMessage>()).target })
}

/// The dispatch entry point selected for one dequeued message.
///
/// Built from the node's [`Origin`] BEFORE any handler runs, so the choice of
/// callee is the provenance decision itself. There is no path that constructs
/// `Sys` from a user-queue node or `User` from a system-queue node.
#[derive(Clone, Copy)]
pub(crate) enum DispatchTarget {
    /// An application message for the actor's user trampoline.
    User(HewDispatchFn),
    /// A runtime lifecycle signal for the actor's system entry point.
    Sys(HewSysDispatchFn, HewSysMsg),
}
fn restore_current_context_after_dispatch() {
    let ctx = crate::execution_context::current_context();
    if !ctx.is_null() {
        // SAFETY: scheduler-installed contexts point to live stack slots until
        // the dispatch recovery path restores the previously active context.
        let prev = unsafe { (*ctx).prev_context };
        let _ = crate::execution_context::set_current_context(prev);
    }
}
/// Core resume-wake state machine for an actor whose liveness is already
/// guaranteed by the caller (either a held [`ActorPin`] or a `with_live_actor`
/// registry lock).
///
/// If the park has not yet stored a handle, the wake is recorded with
/// `mark_pending_wake` for the suspend edge to drain. Otherwise the wake
/// enqueues only on a successful `Suspended → Runnable` CAS.
///
/// Recorded and direct delivery are exclusive: a call that wins the CAS must
/// consume any `pending_wake` marker, including one it just recorded. A marker
/// left set survives into the next park cycle as a wake with no readiness
/// behind it, and a suspending `select` resumed that way fabricates a timeout.
/// Consuming before the enqueue is race-free because the actor is `Runnable`
/// but not yet queued.
///
/// This is private because addresses are recycled: readiness sources go
/// through [`enqueue_resume_by_incarnation`].
///
/// # Safety
///
/// `actor` must point to `a` and remain live for the duration of this call.
unsafe fn enqueue_resume_live(
    a: &HewActor,
    actor: *mut HewActor,
    cont: *mut c_void,
) -> (Option<SchedulerQueueEntry>, crate::runtime_id::RuntimeId) {
    // Capture the actor's owning-runtime id while the actor is guaranteed live.
    // The wake-routing check runs AFTER releasing any registry lock or pin, so
    // a trap never poisons a registry lock.
    let actor_runtime_id = a.runtime_id;
    // The suspend edge owns the slot write; never store the handle here.
    let parked = a.suspended_cont.load(Ordering::Acquire);
    if parked.is_null() {
        crate::coro_exec::mark_pending_wake(a);
        // The actor is not yet `Suspended`; the CAS below would fail anyway.
        // Re-check after marking: if the park JUST finished publishing
        // `Suspended` between our load and the mark, fall through to the CAS
        // so the wake is delivered now rather than waiting on the suspend
        // edge's pending-wake drain. (Two-phase park, both directions.)
        if a.actor_state.load(Ordering::Acquire) != HewActorState::Suspended as i32 {
            let _ = cont; // handle is owned by the suspend edge; nothing to store.
            return (None, actor_runtime_id);
        }
    }

    // Own the prospective queue entry before publishing Runnable. The caller's
    // pin or registry lock keeps the allocation live while this reference is
    // acquired; afterward the entry itself closes the pre-publish window.
    // SAFETY: caller guarantees `actor` is live for this call.
    let queue_entry = unsafe { SchedulerQueueEntry::retain(actor) };

    // CAS Suspended → Runnable; only enqueue on success (fail-closed against
    // a terminal or not-yet-parked actor). A competing wake can drive a
    // complete resume/park cycle between attempts, so every failed attempt
    // must close its own mark-after-drain window.
    loop {
        match a.actor_state.compare_exchange(
            HewActorState::Suspended as i32,
            HewActorState::Runnable as i32,
            Ordering::AcqRel,
            Ordering::Acquire,
        ) {
            Ok(_) => {
                // Consume the marker so recorded and direct delivery collapse
                // into one wake. Consuming a concurrent racer's marker is also
                // correct: its readiness deposit happens-before its mark, so
                // this wake's resume scan observes it too.
                let _ = crate::coro_exec::take_pending_wake(a);
                break (Some(queue_entry), actor_runtime_id);
            }
            Err(observed) if observed == HewActorState::Runnable as i32 => {
                // `Runnable`: a delivery is ALREADY enqueued — either the
                // park's FG3 drain (it consumed a marker and re-enqueued) or
                // another source's direct CAS win. Marking here would be the
                // stale-wake duplicate: if this call's own mark above was
                // already drained, a second mark survives into a later park
                // and fires with no readiness behind it. No wake is lost by
                // not marking:
                // - if the drain consumed OUR mark, its AcqRel swap reading
                //   our Release mark orders our readiness deposit before the
                //   drain's enqueue and hence before the resume's scan;
                // - if another source won directly, every enqueue_resume
                //   source settles a one-shot arbiter BEFORE waking — our
                //   source either won it (its readiness is published before
                //   the completion the resume edge observes, so the resume's
                //   status-gated re-scan finds it) or lost it (the winner
                //   carries the resume; our effect is resolved by the
                //   arbiter).
                break (None, actor_runtime_id);
            }
            Err(_) => {
                // `Running` (dispatch park not yet published — the FG3
                // window) or `Idle` (lifecycle park's Idle → Suspended
                // window): the wake could genuinely be missed — record it so
                // the park's drain delivers. Terminal actors
                // (`Stopped`/`Crashed`) also land here; the mark is inert (a
                // terminal actor never parks again).
                #[cfg(test)]
                run_enqueue_resume_cas_fail_hook(actor);
                crate::coro_exec::mark_pending_wake(a);
                // Mark-after-drain guard: the park can publish `Suspended`
                // AND run its ONE-SHOT drain inside the gap between our
                // failed CAS and the mark above. The mark then lands after
                // the only drain that would have consumed it, stranding the
                // actor `Suspended` with a set marker (the lifecycle park
                // has no second drain; the dispatch park's is equally
                // one-shot). Re-check: if the state now reads `Suspended`,
                // retry the CAS ourselves — the `Ok` arm consumes the
                // marker, so the retry self-cleans. A competing delivery can
                // run another park cycle before the retry's CAS. If that CAS
                // loses, its new mark needs the same post-mark recheck;
                // bounding retries can strand Suspended with a set marker.
                if a.actor_state.load(Ordering::Acquire) == HewActorState::Suspended as i32 {
                    #[cfg(test)]
                    if let Some(hook) = ENQUEUE_RESUME_RETRY_HOOK.access(|hook| *hook) {
                        hook(actor);
                    }
                    continue;
                }
                break (None, actor_runtime_id);
            }
        }
    }
}

#[cfg(test)]
pub(crate) unsafe fn enqueue_resume_pinned(actor: *mut HewActor, cont: *mut c_void) {
    if actor.is_null() {
        return;
    }

    // Raw-pointer entry point (used by scheduler unit tests, which keep the
    // actor allocated). The id-keyed lease proves it is still tracked and
    // holds registry authority across the wake.
    // SAFETY: the test caller keeps `actor` allocated for the call.
    let actor_id = unsafe { (*actor).id };
    let enqueued = crate::lifetime::live_actors::with_live_actor_by_id(actor_id, actor, |a| {
        // SAFETY: the lease holds registry authority for this actor.
        unsafe { enqueue_resume_live(a, actor, cont) }
    });

    if let Some((Some(entry), actor_runtime_id)) = enqueued {
        assert_wake_routes_to_owning_runtime(actor_runtime_id);
        sched_enqueue_owned(entry);
    }
}
/// Wake the exact actor incarnation a readiness source parked.
///
/// This is the single wake edge every readiness source calls: the reactor, the
/// reply slot, channels, task scopes, await-cancel, supervisor restart-await,
/// the wire reply, and mailbox block-send admission.
///
/// The source records an [`ActorIncarnation`] at park time, not a pointer.
/// Resolution here refuses two distinct failures and is silent about both,
/// because dropping the wake is the correct answer to each:
///
/// - the id is untracked — the actor died and its own teardown already
///   destroyed the continuation this wake would have resumed;
/// - the identity slot holds a later occupant — the address (or the slot)
///   belongs to a DIFFERENT incarnation, whose id differs. Waking
///   it would CAS a stranger `Suspended -> Runnable` with no readiness behind
///   it, and a suspending `select` resumed that way fabricates a timeout.
///
/// The refusal happens before any mutation of the resolved actor, so a stale
/// wake cannot leave a `pending_wake` marker on the wrong incarnation either.
/// The pin taken during resolution keeps this incarnation live across the wake
/// without re-scanning all `LIVE_ACTORS` shards.
pub(crate) fn enqueue_resume_by_incarnation(target: ActorIncarnation) {
    let enqueued = crate::lifetime::live_actors::with_live_incarnation(target, |pin| {
        // SAFETY: the pin keeps THIS incarnation's allocation live across the
        // wake; the free path drains `send_pin_count` before reclaiming it.
        // `cont` is null because the suspend edge owns the parked handle — the
        // resume edge reads it from `suspended_cont`, never from here.
        unsafe { enqueue_resume_live(pin.actor(), pin.as_ptr(), std::ptr::null_mut()) }
    });
    if let Some((Some(entry), actor_runtime_id)) = enqueued {
        assert_wake_routes_to_owning_runtime(actor_runtime_id);
        sched_enqueue_owned(entry);
    }
}
/// Verify that a wake uses the actor's owning runtime.
///
/// The scheduler wake path resolves its scheduler through [`get_scheduler`] →
/// [`runtime::rt_default`], independently of `rt_current()`, so an `enter()`
/// does not reroute the wake. A wake for
/// a non-default actor must therefore resolve to that actor's runtime before it
/// reaches the default scheduler.
///
/// This asserts that the resolved scheduler owns the actor before enqueueing.
/// A single-runtime (`RuntimeId::DEFAULT`) actor returns immediately because
/// `rt_default()` is its runtime.
#[inline]
fn assert_wake_routes_to_owning_runtime(actor_runtime_id: crate::runtime_id::RuntimeId) {
    if actor_runtime_id == crate::runtime_id::RuntimeId::DEFAULT {
        return;
    }
    #[cfg(target_arch = "wasm32")]
    panic!(
        "hew-runtime: enqueue_resume: a wake for an actor owned by runtime {} reached the one \
         wasm32 runtime; there is no second scheduler to route it to",
        actor_runtime_id.as_u64(),
    );
    #[cfg(not(target_arch = "wasm32"))]
    let resolved = crate::runtime::rt_default().map(|rt| rt.runtime_id());
    #[cfg(not(target_arch = "wasm32"))]
    assert_eq!(
        resolved,
        Some(actor_runtime_id),
        "hew-runtime: enqueue_resume: runtime {} owns this actor, but the wake resolved \
         to the default scheduler for runtime {:?}",
        actor_runtime_id.as_u64(),
        resolved.map(crate::runtime_id::RuntimeId::as_u64),
    );
}
#[cfg(test)]
pub(crate) fn run_scheduler_queue_handoff_hook(
    hook: &PoisonSafe<Option<SchedulerQueueHandoffHook>>,
    actor: *mut HewActor,
) {
    // SAFETY: both seams still hold the scheduler queue lifetime reference.
    let actor_id = unsafe { (*actor).id };
    let rendezvous = hook.access(|slot| {
        slot.as_ref().and_then(|(target, entered, release)| {
            (*target == actor_id).then(|| (entered.clone(), release.clone()))
        })
    });
    if let Some((entered, release)) = rendezvous {
        entered.wait();
        release.wait();
    }
}
#[cfg(test)]
fn run_activate_pre_reenqueue_hook(actor: *mut HewActor) {
    let hook = ACTIVATE_PRE_REENQUEUE_HOOK.access(|h| *h);
    if let Some(hook) = hook {
        hook(actor);
    }
}
#[cfg(test)]
fn run_activate_post_cas_hook(actor: *mut HewActor) {
    let hook = ACTIVATE_POST_CAS_HOOK.access(|h| *h);
    if let Some(hook) = hook {
        hook(actor);
    }
}
#[cfg(test)]
fn run_enqueue_resume_cas_fail_hook(actor: *mut HewActor) {
    let hook = ENQUEUE_RESUME_CAS_FAIL_HOOK.access(|h| *h);
    if let Some(hook) = hook {
        hook(actor);
    }
}
#[cfg(test)]
pub(crate) fn run_activation_hook(slot: &PoisonSafe<Option<ActivationHook>>, actor: &HewActor) {
    let rendezvous = slot.access(|hook| {
        hook.as_ref().and_then(|(actor_id, entered, release)| {
            (*actor_id == actor.id).then(|| (entered.clone(), release.clone()))
        })
    });
    if let Some((entered, release)) = rendezvous {
        entered.wait();
        release.wait();
    }
}
#[cfg(test)]
pub(crate) static ACTIVATE_PRE_REENQUEUE_HOOK: PoisonSafe<Option<fn(*mut HewActor)>> =
    PoisonSafe::new(None);
/// Fires inside `activate_actor` immediately after the worker wins the
/// `Runnable -> Running` CAS, so a test can fire an external trap there and
/// check `dispatch_active` is already set.
#[cfg(test)]
pub(crate) static ACTIVATE_POST_CAS_HOOK: PoisonSafe<Option<fn(*mut HewActor)>> =
    PoisonSafe::new(None);
/// Fires in `enqueue_resume_live`'s CAS-lose arm, between the failed
/// `Suspended -> Runnable` CAS and the pending-wake mark, where a park can
/// publish `Suspended` and run its one-shot drain before the mark lands.
#[cfg(test)]
pub(crate) static ENQUEUE_RESUME_CAS_FAIL_HOOK: PoisonSafe<Option<fn(*mut HewActor)>> =
    PoisonSafe::new(None);
/// A competing activation can run after the retry selected Suspended.
#[cfg(test)]
pub(crate) static ENQUEUE_RESUME_RETRY_HOOK: PoisonSafe<Option<fn(*mut HewActor)>> =
    PoisonSafe::new(None);
#[cfg(test)]
pub(crate) static ACTIVATE_PRE_CLAIM_HOOK: PoisonSafe<Option<SchedulerQueueHandoffHook>> =
    PoisonSafe::new(None);
/// Rendezvous after a dequeued actor observes a still-active prior activation
/// while the actor is already `Runnable`. This is the self-reenqueue handoff:
/// the prior activation published the queue entry before releasing
/// `dispatch_active`.
#[cfg(test)]
pub(crate) static ACTIVATE_CLAIM_BUSY_HOOK: PoisonSafe<Option<SchedulerQueueHandoffHook>> =
    PoisonSafe::new(None);
#[cfg(test)]
pub(crate) static ACTIVATION_PRE_TERMINAL_LOCK_HOOK: PoisonSafe<Option<ActivationHook>> =
    PoisonSafe::new(None);
/// Rendezvous after an activation clears `dispatch_active`, while it still
/// holds the mailbox's terminal-reclaim lock.
#[cfg(test)]
pub(crate) static ACTIVATION_RELEASED_HOOK: PoisonSafe<Option<ActivationHook>> =
    PoisonSafe::new(None);
