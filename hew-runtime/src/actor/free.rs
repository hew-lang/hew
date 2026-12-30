//! Actor drain, finalize, cleanup and free machinery.
#[allow(
    clippy::wildcard_imports,
    reason = "submodule split from a single large file; re-exports its parent scope"
)]
use super::*;

/// Typed outcome for draining a set of actors to quiescence.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DrainOutcome {
    /// Every requested actor was already gone or drained successfully.
    Drained,
    /// At least one requested actor was still live or crashed at the deadline.
    Incomplete {
        still_live: Vec<ActorId>,
        crashed: Vec<ActorId>,
    },
}

/// C ABI representation of [`DrainOutcome`].
#[repr(C)]
#[derive(Debug, Default)]
pub struct DrainOutcomeRepr {
    pub still_live_ptr: *mut ActorId,
    pub still_live_len: usize,
    pub crashed_ptr: *mut ActorId,
    pub crashed_len: usize,
}

#[inline]
pub(crate) fn actor_free_state_is_quiescent(state: i32) -> bool {
    state == HewActorState::Stopped as i32
        || state == HewActorState::Crashed as i32
        || state == HewActorState::Idle as i32
}

/// Quiesce actor-owned wake producers before retiring a quiescent actor.
///
/// All teardown paths cancel actor timers here. Native processes also retire
/// named node bindings. Local link and monitor relationships are scrubbed
/// after the actor's admitted pins drain.
///
/// # Safety
///
/// `actor` must be valid and quiescent. Callers that run while the scheduler
/// is still live must invoke this *before* untracking the actor from
/// `LIVE_ACTORS` so an in-flight reactor delivery can be drained safely.
/// Callers that run after the runtime has been shut down (such as
/// `cleanup_all_actors`) may call this whether or not the actor is still
/// tracked, because no concurrent dispatch is possible.
pub(crate) unsafe fn prepare_quiescent_actor_for_cleanup(actor: *mut HewActor) {
    // SAFETY: caller guarantees the actor is valid and quiescent.
    let actor_id = unsafe { (*actor).id };
    crate::timer_periodic::cancel_all_timers_for_actor(actor);
    // SAFETY: name retirement requires only the actor identity.
    unsafe {
        crate::platform::host_io::unregister_actor_names(actor_id);
    }
    // SAFETY: caller guarantees the actor is valid and quiescent.
    unsafe { (*actor).parse_errors.clear_all() };
}

/// Remove semantic relationships after actor retirement and pin drain.
///
/// Stable-handle link/monitor operations pin every participating actor before
/// mutating these registries. Removing the actor from `LIVE_ACTORS` prevents
/// new operations from taking a pin; waiting for the existing pins to drain
/// establishes the single retirement linearization. This final scrub must run
/// only after that wait, otherwise an already-pinned operation can resume after
/// the scrub and reinsert a retired `ActorId`.
///
/// # Safety
///
/// `actor` must remain allocated, must no longer be tracked in `LIVE_ACTORS`,
/// and its `send_pin_count` must be zero.
pub(crate) unsafe fn scrub_actor_relationships_after_pin_drain(actor: *mut HewActor) {
    {
        // SAFETY: the caller guarantees the allocation remains valid.
        let actor_id = unsafe { (*actor).id };
        // A remote link taken from the monitor registry leaves its exit pending
        // in the link table, so the registry goes first.
        crate::monitor::remove_all_monitors_for_actor(actor_id, actor);
        crate::link::remove_all_links_for_actor(actor_id, actor);
    }
}

/// Close a retiring actor's mailbox before its free waits out lifetime
/// references. A C producer blocked for capacity on a `Block` mailbox sleeps
/// under its pin, and only the close wakes it (with `Closed`): a free that
/// waited for that pin first would wait for a sender nothing wakes. Closing
/// first also keeps the mailbox allocated until the woken sender has released
/// its locks and its pin.
///
/// # Safety
///
/// `actor` is valid, terminal or being freed, and never receives again.
unsafe fn close_mailbox_before_reference_drain(actor: *mut HewActor) {
    // SAFETY: the caller keeps the actor and its mailbox live.
    unsafe { mailbox::mailbox_close((*actor).mailbox.cast()) };
}

/// Whether no pin, queue entry or activation can still reach `a`'s box: the
/// one free gate for every path that waits out lifetime references. An
/// activation holds its dequeued reference until it returns, so the count
/// covers it too.
fn lifetime_quiescent(a: &HewActor) -> bool {
    a.send_pin_count.load(Ordering::Acquire) & live_actors::LIFETIME_REFS == 0
}

/// Retire a runtime-owned actor whose terminal cleanup has just published its
/// completion: end its liveness and identity route, after which the release
/// of its last lifetime reference frees the allocation.
///
/// External actors (the raw spawn API and supervised children) are left to
/// their owner.
///
/// # Safety
///
/// `actor` has finished terminal cleanup, and the caller keeps it live for the
/// call.
pub(crate) unsafe fn retire_terminal_runtime_actor(actor: &HewActor) {
    // Pairs with the fence in [`release_after_end`]: an owner that hands the
    // actor back reads its terminal state, or this reads the hand-back.
    std::sync::atomic::fence(Ordering::SeqCst);
    if !live_actors::begin_retirement(actor) {
        return;
    }
    let raw = std::ptr::from_ref(actor).cast_mut();
    // Quiesce wake producers before liveness ends, as every free path does.
    // SAFETY: the actor is terminal and still tracked.
    unsafe {
        prepare_quiescent_actor_for_cleanup(raw);
        close_mailbox_before_reference_drain(raw);
    }
    if !live_actors::untrack_actor(raw) {
        // Not tracked by this thread's runtime: keep it runtime-owned so its
        // own runtime's cleanup frees it, rather than free a tracked actor.
        live_actors::abandon_retirement(actor);
        return;
    }
    // SAFETY: the actor is retiring, untracked and kept live by the caller.
    unsafe { live_actors::finish_retirement(raw) };
}

/// Hand an actor its owner has detached back to the runtime, which frees it
/// once its end has run and its last holder lets go. The owner never waits
/// for an end it has asked for; one already over is freed here.
///
/// # Safety
///
/// `actor` is live and owned by the caller, which does not use it afterwards.
pub(crate) unsafe fn release_after_end(actor: *mut HewActor) {
    // Once the runtime owns the actor, an end running on another thread may
    // retire and free it, so the hand-back holds a reference while it reads.
    // SAFETY: the caller owns the live allocation.
    let pin = unsafe { live_actors::pin_owned(actor) };
    let a = pin.actor();
    live_actors::mark_runtime_owned(a);
    #[cfg(test)]
    RELEASE_AFTER_END_HOOK.with(|hook| {
        if let Some(hook) = hook.take() {
            hook();
        }
    });
    // Pairs with the fence in [`retire_terminal_runtime_actor`].
    std::sync::atomic::fence(Ordering::SeqCst);
    let state = a.actor_state.load(Ordering::Acquire);
    let ended = state == HewActorState::Stopped as i32 || state == HewActorState::Crashed as i32;
    // An end that passed retirement before the hand-back left the actor for
    // its owner: take the allocation back and free it. Once retirement has
    // claimed it, the runtime frees it when the last reference, perhaps this
    // pin, lets go.
    if ended && live_actors::claim_allocation(a) {
        drop(pin);
        // SAFETY: the allocation is the caller's again, and no longer used.
        let _ = unsafe { hew_actor_free(actor) };
    }
}

#[cfg(test)]
std::thread_local! {
    /// Runs once on this thread after the next hand-back gives the actor to
    /// the runtime and before it reads the actor's state.
    pub(crate) static RELEASE_AFTER_END_HOOK: std::cell::Cell<Option<Box<dyn FnOnce()>>> =
        const { std::cell::Cell::new(None) };
}

#[cfg(test)]
std::thread_local! {
    /// Runs once on this thread after the next release of an ended
    /// incarnation gives it to the runtime and before it claims retirement.
    pub(crate) static RELEASE_ENDED_HOOK: std::cell::Cell<Option<Box<dyn FnOnce()>>> =
        const { std::cell::Cell::new(None) };
}

/// Hand a supervised incarnation whose end has finished back to the runtime,
/// which frees it once its last lifetime reference is released: a pin held by
/// a caller, or the activation that published the end. A supervisor's stop
/// runs as scheduled work, so it never waits for those holders here.
///
/// # Safety
///
/// `actor` is a detached supervised incarnation whose terminal cleanup has
/// finished, owned by the caller, which does not use it afterwards.
pub(crate) unsafe fn release_ended_actor(actor: *mut HewActor) {
    // Once the runtime owns the actor, the end of its last turn, still
    // running on another thread, may retire and free it, so the hand-back
    // holds a reference until retirement is decided.
    // SAFETY: the caller owns the live allocation.
    let pin = unsafe { live_actors::pin_owned(actor) };
    live_actors::mark_runtime_owned(pin.actor());
    #[cfg(test)]
    RELEASE_ENDED_HOOK.with(|hook| {
        if let Some(hook) = hook.take() {
            hook();
        }
    });
    let retiring = live_actors::begin_retirement(pin.actor());
    // An end that retired it first frees it as this reference lets go.
    drop(pin);
    if !retiring {
        return;
    }
    // SAFETY: the retirement this release claimed keeps it from being freed.
    let a = unsafe { &*actor };
    // SAFETY: its terminal cleanup has finished, and it is still tracked.
    unsafe {
        prepare_quiescent_actor_for_cleanup(actor);
        close_mailbox_before_reference_drain(actor);
    }
    if !live_actors::untrack_actor(actor) {
        live_actors::abandon_retirement(a);
        return;
    }
    // SAFETY: retiring and untracked; with no holder left this owner frees
    // it here, holding no lock its teardown takes.
    if unsafe { live_actors::finish_retirement_in_place(actor) } {
        // SAFETY: as above.
        unsafe { reclaim_retired_actor(actor) };
    }
}

/// Free a retired actor whose last lifetime reference was just released.
///
/// # Safety
///
/// `actor` is retired and untracked, no reference to it remains, and the
/// caller holds no lock its teardown takes.
pub(crate) unsafe fn reclaim_retired_actor(actor: *mut HewActor) {
    // The leak oracle's counterfactual omits one free here as in the shutdown
    // sweep, since most actors of a compiled program are freed here.
    if crate::actor_balance::take_selftest_free_omission() {
        return;
    }
    // Retirement prevented new pins and every admitted one has dropped, so no
    // relationship operation can reinsert this identity after the scrub.
    // SAFETY: the allocation is untracked and unreferenced.
    unsafe { scrub_actor_relationships_after_pin_drain(actor) };
    // SAFETY: as above; its terminal state is final.
    let state = unsafe { (*actor).actor_state.load(Ordering::Acquire) };
    // SAFETY: the actor is terminal, untracked and owned by this release.
    unsafe { finalize_quiescent_actor_cleanup(actor, state) };
}

/// Release the continuation frame of an actor that is being abandoned mid-suspend,
/// discharge the reply that activation still owed, and latch the actor out of the
/// non-quiescent `Suspended` window.
///
/// `Suspended` is not quiescent, so a teardown path that only finalizes
/// quiescent actors would otherwise have to leak the frame and the box.
/// Winning `destroy_parked`'s single `… → Destroyed` CAS serializes this
/// against a concurrent resume, and also makes this teardown the owner of the
/// unanswered `ask` reply the parked handler still holds, so the retire sits
/// in the same branch. A resume that won the CAS answers its own reply.
///
/// Ordering is load-bearing: the `coro.destroy` outline re-enters the runtime
/// (a frame parked on `sleep` cancels through the periodic timer wheel), so
/// this may only run before `hew_periodic_shutdown` and `reactor_shutdown`,
/// and after the workers are joined. [`retire_parked_activations`] runs in
/// that window. `cleanup_all_actors` and `free_actor_resources` run after it
/// and must never call this; they swap the reply slot directly instead.
///
/// A no-op for an actor that never suspended.
pub(crate) fn abandon_parked_activation(a: &HewActor) {
    if !a.checked_invocation.load(Ordering::Acquire).is_null() {
        // A checked turn owns scoped work that may still be cleaning up. Its
        // scheduler activation must cancel and drain before reclaiming it.
        // SAFETY: the caller keeps this actor live throughout teardown.
        unsafe {
            crate::actor::begin_end(
                std::ptr::from_ref(a).cast_mut(),
                crate::actor_native::EndCause::Terminate,
            );
        }
        return;
    }
    if !crate::coro_exec::has_live_parked_cont(a) {
        return;
    }
    // SAFETY: `a` is the actor being torn down; `destroy_parked`'s CAS guards
    // serialize against any concurrent resume (FG1/FG2).
    let destroyed = unsafe { crate::coro_exec::destroy_parked(a) };
    if !destroyed.is_ok() {
        // A concurrent resume holds the handle, or the frame was already
        // reclaimed. Leave the state alone: latching a resuming actor to
        // `Stopped` would strand its activation.
        return;
    }
    a.turn().edge.end(false);
    clear_suspended_cancel_token(a);
    // Retiring here releases the asker as soon as abandonment commits, rather
    // than after `hew_actor_free_inner`'s quiescence wait. The swap inside
    // keeps it exactly once against `free_actor_resources`' later sweep.
    crate::activation::retire_suspended_reply_channel(a);
    let _ = a.actor_state.compare_exchange(
        HewActorState::Suspended as i32,
        HewActorState::Stopped as i32,
        Ordering::AcqRel,
        Ordering::Acquire,
    );
}

/// Abandon every activation still parked at a suspend point, before the rest of
/// runtime cleanup runs.
///
/// Called once, at the head of `hew_runtime_cleanup`. No worker survives to
/// resume a parked activation, so releasing the frames here hands
/// `cleanup_all_actors` quiescent actors it can reclaim rather than leak.
///
/// It is not folded into `cleanup_all_actors` because of the ordering note on
/// [`abandon_parked_activation`]. The actors stay tracked, so
/// `cleanup_all_actors` still owns reclamation; this pass owns only the frames.
///
/// # Safety
///
/// All worker threads must be joined (the documented precondition of
/// `hew_runtime_cleanup`), so no activation can be resumed concurrently.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) unsafe fn retire_parked_activations() {
    for actor in crate::lifetime::live_actors::snapshot_live_actor_ptrs() {
        if actor.is_null() {
            continue;
        }
        // SAFETY: the pointer came from the live-actor registry and workers are
        // joined, so nothing can free it underneath this call.
        abandon_parked_activation(unsafe { &*actor });
    }
}

/// Outcome of [`decide_finalize_by_latch`] — the canonical "is it safe to
/// finalize this quiescent-but-possibly-re-enqueued actor?" decision.
pub(crate) enum FinalizeDecision {
    /// Safe to finalize. The state only selects whether terminate runs
    /// (`Crashed` skips it).
    Finalize(i32),
    /// Queued, dispatching or holding a parked frame; the caller must leave
    /// the actor allocated.
    Skip,
}

/// Decide whether a quiescent-but-possibly-re-enqueued actor is safe to
/// finalize, using the CAS RESULT (the actual state at decision time) rather
/// than any pre-loaded snapshot.
///
/// Both `cleanup_all_actors` and `drain_actors` use this decision. A drain
/// can retry while time remains. The final shutdown sweep must skip any
/// straggler. `hew_actor_free_inner` uses the same CAS discipline inline.
///
/// A snapshot is unsafe: between loading `actor_state` and acting on it, a
/// pinned by-ID sender can win `CAS Idle→Runnable` and re-enqueue the actor.
/// Branching on the CAS result instead:
///
/// - `Ok(_)` ⇒ latched `Idle → Stopped`, so every waker's CAS now fails;
///   finalize as a clean stop (`Finalize(Idle)`).
/// - `Err(s)` with a quiescent `s` ⇒ already `Stopped`/`Crashed`; finalize
///   under it.
/// - `Err(s)` otherwise ⇒ `Skip`: never free a queued, active or parked actor.
/// - a crash waits in the actor's slot ⇒ queue it to be published, and `Skip`.
pub(crate) fn decide_finalize_by_latch(a: &HewActor) -> FinalizeDecision {
    if !a.checked_invocation.load(Ordering::Acquire).is_null()
        || a.native_completion()
            .is_some_and(|c| c.cleanup_in_progress())
    {
        return FinalizeDecision::Skip;
    }
    // SAFETY: the caller keeps the actor live.
    match unsafe { end_idle(std::ptr::from_ref(a).cast_mut()) } {
        IdleEnd::Stopped => FinalizeDecision::Finalize(HewActorState::Idle as i32),
        IdleEnd::Crashed => FinalizeDecision::Finalize(HewActorState::Crashed as i32),
        IdleEnd::Lost => match a.actor_state.load(Ordering::Acquire) {
            s if s != HewActorState::Idle as i32 && actor_free_state_is_quiescent(s) => {
                FinalizeDecision::Finalize(s)
            }
            _ => FinalizeDecision::Skip,
        },
    }
}

/// Finish the `hew_actor_free` cleanup path after the actor has been untracked.
///
/// # Safety
///
/// `actor` must be valid, quiescent, and no longer tracked in `LIVE_ACTORS`.
pub(crate) unsafe fn finalize_quiescent_actor_cleanup(actor: *mut HewActor, state: i32) {
    if state != HewActorState::Crashed as i32 {
        // SAFETY: caller guarantees the actor is quiescent and not dispatching.
        unsafe { call_terminate_fn(actor) };
    }

    // SAFETY: caller guarantees the actor remains valid and is no longer dispatching.
    unsafe { free_actor_resources(actor) };
}

/// Free all remaining tracked actors. Called during scheduler shutdown
/// after all worker threads have been joined.
///
/// # Safety
///
/// Must only be called after all worker threads have stopped (native)
/// or when no dispatch is in progress (WASM).
#[cfg(not(target_arch = "wasm32"))]
pub(crate) unsafe fn cleanup_all_actors() {
    // The reactor and timer threads have joined too. A pin dropped after the
    // workers left handed its retired actor to a queue no worker drains;
    // release those entries so the actor is freed here.
    crate::scheduler::release_late_global_queue_refs();

    // Close the publication gate and wait for every spawn that reserved a
    // route to either publish a fully initialized actor or roll back. No actor
    // in LIVE_ACTORS can therefore carry an invalid or uncommitted token.
    crate::lifetime::local_handles::begin_current_shutdown();
    let actors = live_actors::drain_all_for_cleanup();
    // After drain_all_for_cleanup no new send pins can be taken; in-flight
    // pins are drained per actor below, without holding LIVE_ACTORS.

    for live_actors::ActorPtr(actor) in actors.into_values() {
        if actor.is_null() {
            continue;
        }
        // Counterfactual for the actor-box balance oracle: with
        // `HEW_ACTOR_LEAK_SELFTEST=skip-free` armed, omit the process's first
        // actor free. The same program must then exit `HEW_EXIT_ACTOR_LEAK`;
        // if it still exits cleanly, the accounting in `actor_balance` has
        // stopped proving anything and the corpus gate that relies on it
        // fails. Inert unless `HEW_ACTOR_LEAK_CHECK=1` is also set — see
        // `actor_balance`.
        if crate::actor_balance::take_selftest_free_omission() {
            continue;
        }
        // SAFETY: actor is valid (from LIVE_ACTORS); scheduler is shut down.
        let a = unsafe { &*actor };
        // A tracked actor has not begun retiring, so cleanup can always take
        // a runtime-owned allocation from the runtime.
        let claimed = live_actors::claim_allocation(a);
        debug_assert!(claimed, "a tracked actor is not retiring at cleanup");

        // Quiesce timers and other actor-owned wake producers before the
        // wake-proof decision. Relationship registries are scrubbed only after
        // the already-completed global retirement and pin drain below.
        // SAFETY: actor is quiescent (scheduler is shut down) and the helper
        // tolerates already-untracked actors when no concurrent dispatch is
        // possible.
        unsafe { prepare_quiescent_actor_for_cleanup(actor) };

        // Test-only rendezvous before the finalize decision, where a test
        // races a by-ID send's `Idle→Runnable` CAS.
        #[cfg(all(test, not(target_arch = "wasm32")))]
        run_cleanup_post_prepare_hook(actor);

        // A pinned by-ID sender can still re-enqueue the actor, so decide by
        // the CAS result (see `decide_finalize_by_latch`) and leak rather than
        // finalize a queued actor.
        //
        // Parked actors were normally already released by
        // `retire_parked_activations` (or its wasm counterpart); one whose
        // frame survived still owns the actor, so leaking it is correct.
        let finalize_state = match decide_finalize_by_latch(a) {
            FinalizeDecision::Finalize(state) => Some(state),
            FinalizeDecision::Skip => {
                eprintln!(
                    "hew: runtime error: actor {} was non-quiescent at \
                     shutdown cleanup (re-enqueued/active after a concurrent \
                     send beat the wake-proof latch, or parked at a suspend \
                     point); actor leaked to avoid UAF",
                    crate::pid::hew_pid_serial(a.id)
                );
                // Leak the memory, but still answer a parked `ask`: otherwise
                // its caller blocks in `hew_reply_wait` forever. Retiring only
                // swaps the slot and touches neither the frame nor the box.
                retire_parked_activation_reply(a);
                if let Some(native) = &a.native {
                    native.tell_refused();
                }
                None
            }
        };

        // Existing pin holders can no longer re-enqueue, but must still finish
        // their send closures before finalizing; the close wakes any blocked
        // for capacity.
        // SAFETY: the scheduler is shut down and the actor is still allocated.
        unsafe { close_mailbox_before_reference_drain(actor) };
        // SAFETY: LIVE_ACTORS is not held here; no deadlock risk.
        {
            let pin_deadline = std::time::Instant::now() + std::time::Duration::from_secs(10);
            let mut pinned = false;
            loop {
                if lifetime_quiescent(a) {
                    break;
                }
                if std::time::Instant::now() >= pin_deadline {
                    eprintln!(
                        "hew: runtime error: actor {} lifetime pins or dispatch \
                         ownership did not drain during shutdown cleanup; actor \
                         leaked to avoid UAF",
                        crate::pid::hew_pid_serial(a.id)
                    );
                    pinned = true;
                    break;
                }
                #[cfg(not(target_arch = "wasm32"))]
                std::thread::yield_now();
            }
            if pinned {
                // Do not scrub while a pin is outstanding: it may be a
                // relationship operation that has not inserted yet. The
                // allocation and any semantic entries remain leaked together
                // rather than claiming a false post-retirement cleanup.
                continue;
            }
        }

        // ActorId retirement is now visible and every operation that pinned
        // before it has completed. This is the final semantic-registry scrub:
        // no stable-handle link/monitor operation can reinsert this identity.
        // SAFETY: drain_all_for_cleanup retired the actor and the loop above
        // proved that every ActorPin has dropped.
        unsafe { scrub_actor_relationships_after_pin_drain(actor) };

        let Some(finalize_state) = finalize_state else {
            continue;
        };

        // SAFETY: actor is quiescent, no longer tracked, wake-proofed (latched
        // out of Idle, or already terminal), and all send pins have drained.
        unsafe { finalize_quiescent_actor_cleanup(actor, finalize_state) };
    }
    // Freeing those actors can release the last reference of a retired one,
    // whose hand-off then waits in the queue no worker drains: free it here.
    crate::scheduler::release_late_global_queue_refs();
    // Handles that outlive the runtime may still name retired identities; no
    // live route may survive.
    live_actors::assert_current_actor_routes_retired();
}

/// Free an actor's resources without untracking.
///
/// Typed state teardown is decided only by the incarnation's explicit
/// provenance and one-shot `state_drop_consumed` authority. Supervisor restart
/// context is not evidence that state was consumed: init thunks and clone
/// callbacks produce fresh independently-owned state, ordinary stops never open
/// crash escrow, and a crash can occur before escrow takes ownership. Every
/// free route therefore converges here and atomically consumes whichever owned
/// authority remains; shallow-template borrowers never acquire one.
///
/// # Safety
///
/// `actor` must be a valid pointer to a live `HewActor` that is not
/// currently being dispatched.
pub(crate) unsafe fn free_actor_resources(actor: *mut HewActor) {
    // SAFETY: Caller guarantees `actor` is valid.
    let a = unsafe { &*actor };

    if !a.checked_invocation.load(Ordering::Acquire).is_null() {
        // Terminal state cannot revoke a live checked frame's ownership of
        // state and child work. Retain it if terminal teardown raced its drain.
        crate::set_last_error("checked actor cleanup has not completed");
        return;
    }

    // Answer a parked `ask` first, ahead of the terminate wait and its
    // quarantine early return, which would hold the asker for the duration or
    // forever. This covers free routes that bypass `hew_actor_free_inner`.
    crate::activation::retire_suspended_reply_channel(a);

    // Bounded wait for an in-progress terminate callback on another thread.
    let terminate_deadline = std::time::Instant::now() + TERMINATE_WAIT_TIMEOUT;
    let mut terminate_timed_out = false;
    while a.terminate_called.load(Ordering::Acquire)
        && !a.terminate_finished.load(Ordering::Acquire)
    {
        let now = std::time::Instant::now();
        if now >= terminate_deadline {
            eprintln!(
                "hew: warning: actor {} terminate callback did not finish within 5s, quarantining actor",
                crate::pid::hew_pid_serial(a.id)
            );
            terminate_timed_out = true;
            break;
        }
        record_terminate_wait_poll_tick();
        std::thread::sleep(TERMINATE_WAIT_POLL_INTERVAL.min(terminate_deadline - now));
    }

    // Terminate still running elsewhere: quarantine (leak) the actor rather
    // than free state in use.
    if terminate_timed_out {
        return;
    }

    // Lifecycle state is not drop authority: an actor can be marked Crashed
    // before any escrow touched its state, and in-dispatch recovery sets
    // `state_drop_consumed` only after taking the escrow. That atomic bit is
    // the once-only authority.
    //
    // `state_drop_fn` never runs on `a.init_state`: it is a byte copy of the
    // same wrapper as `a.state`, so its field pointers alias `a.state`'s and
    // walking them again would double-free. Only its wrapper bytes are freed.
    // Supervisor restarts use their own independent copy in the child spec.
    //
    // A pipe sink among the state fields learns here whether its owner
    // crashed, so the consumer observes a fault rather than a clean EOF.
    let crashed = a.actor_state.load(Ordering::Acquire) == HewActorState::Crashed as i32;
    crate::fault::release_actor_state(a.id, crashed, || {
        // A never-woken `Suspended` actor still owns its coroutine frame;
        // destroy it before reclaiming the box. This runs inside the
        // disclosure window because the frame's owners are the crashed
        // actor's too: a sink released outside it would publish a clean EOF
        // where the crash belongs.
        if crate::coro_exec::has_live_parked_cont(a) {
            // SAFETY: `a` is the actor being freed; the caller guarantees
            // exclusive access (no concurrent dispatch), so no resume can
            // race this teardown.
            let _ = unsafe { crate::coro_exec::destroy_parked(a) };
        }
        // SAFETY: terminal teardown owns every remaining state field.
        unsafe { drop_initialized_actor_state(a) };
    });
    // SAFETY: all native state fields are released before publishing completion.
    unsafe { crate::actor_native::finish_native_terminal(a) };

    // SAFETY: state came from deep_copy_state's sized-block allocation.
    unsafe {
        crate::mem::buf_free(a.state);
        crate::mem::buf_free(a.init_state);
    }

    // Snapshot remaining fields before mutating `*actor` so no `&HewActor`
    // reference overlaps later field writes or `Box::from_raw(actor)`.
    let mb = a.mailbox.cast::<HewMailbox>();

    if !mb.is_null() {
        // Observation point for the teardown-ordering proof. This is the last
        // instruction before the actor's system queue is destroyed, so a test
        // reading actor_state and live-actor tracking here reads exactly the
        // state that holds AT destruction rather than around it.
        #[cfg(all(test, not(target_arch = "wasm32")))]
        run_pre_queue_destroy_hook(actor);
        // Null the mailbox slot before freeing as defense in depth
        // (`raii-null-after-move`).
        // SAFETY: caller guarantees exclusive access to `actor` during free.
        unsafe { (*actor).mailbox = std::ptr::null_mut() };
        // SAFETY: Mailbox was allocated by hew_mailbox_new.
        unsafe { mailbox::hew_mailbox_free(mb) };
    }

    // The single site that reclaims an actor box; the balancing half of the
    // `record_actor_box_alloc` in `spawn_actor_internal`.
    crate::actor_balance::record_actor_box_free();
    // SAFETY: Actor was allocated with Box::new / Box::into_raw.
    drop(unsafe { Box::from_raw(actor) });
}

// ── Terminate callback invocation ───────────────────────────────────────

/// Release initialized state once, shared by native terminal completion and free.
///
/// # Safety
/// No active handler or lifecycle callback may borrow the actor's state.
pub(crate) unsafe fn drop_initialized_actor_state(a: &HewActor) {
    let state_drop_consumed = a.state_drop_consumed.swap(true, Ordering::AcqRel);
    if !a.state_drop_borrowed.load(Ordering::Acquire) && !state_drop_consumed {
        if let Some(state_drop_fn) = a.state_drop_fn {
            if !a.state.is_null() {
                // SAFETY: `a.state` is the live state allocation;
                // `state_drop_fn` is a codegen-emitted function that walks
                // owned fields after the completed activation releases its borrows.
                unsafe { state_drop_fn(a.state) };
            }
        }
    }
}

/// Run the actor's terminate callback exactly once, with crash recovery.
///
/// Sets up the actor lane and catches Hew language panics unwinding from the
/// terminate block. Hardware synchronous faults remain process-fatal.
///
/// Called at terminal state transitions (→ Stopped), **not** at free time.
///
/// # Safety
///
/// `actor` must be a valid pointer to a live [`HewActor`] in a terminal
/// state (`Stopped`) that is not currently being dispatched.
pub(crate) unsafe fn call_terminate_fn(actor: *mut HewActor) {
    // SAFETY: caller guarantees `actor` is valid.
    let a = unsafe { &*actor };

    // Guard: only run once across all terminal-transition paths.
    if a.terminate_called.swap(true, Ordering::AcqRel) {
        return;
    }
    // SAFETY: forwarded from this function's contract.
    unsafe { run_terminate_fn(actor) };
    if a.native.is_none() {
        // An actor that freed itself during its end was handed back to the
        // runtime, which frees it once its last holder lets go. Any other
        // raw-spawn actor is its holder's to free, and this does nothing.
        // SAFETY: terminal cleanup has just finished; the caller keeps the
        // actor live for the call.
        unsafe { retire_terminal_runtime_actor(a) };
    }
}

/// The body of [`call_terminate_fn`] once its guard has claimed the call.
///
/// # Safety
///
/// As for [`call_terminate_fn`].
unsafe fn run_terminate_fn(actor: *mut HewActor) {
    // SAFETY: caller guarantees `actor` is valid.
    let a = unsafe { &*actor };

    // Forceful termination owns state release but never runs authored stop
    // hooks. The mailbox flag is the same cancellation decision observed by
    // the suspended-turn and dispatch paths.
    // SAFETY: the actor retains its mailbox until terminal cleanup finishes.
    if unsafe { mailbox::mailbox_terminate_requested(a.mailbox.cast::<HewMailbox>()) } {
        // SAFETY: no lifecycle callback borrows this terminal state.
        unsafe { crate::actor_native::finish_native_terminal_after_terminate(a) };
        a.terminate_finished.store(true, Ordering::Release);
        return;
    }

    let Some(terminate_fn) = a.terminate_fn else {
        // SAFETY: no lifecycle callback or handler borrows this terminal state.
        unsafe { crate::actor_native::finish_native_terminal_after_terminate(a) };
        a.terminate_finished.store(true, Ordering::Release);
        return;
    };

    if a.state.is_null() {
        // SAFETY: no lifecycle callback or handler borrows this terminal state.
        unsafe { crate::actor_native::finish_native_terminal_after_terminate(a) };
        a.terminate_finished.store(true, Ordering::Release);
        return;
    }

    let state = a.state;
    let mut execution_context = crate::execution_context::HewExecutionContext {
        actor,
        actor_id: a.id,
        flags: crate::execution_context::HEW_CTX_FLAG_UNWIND_BOUNDARY_INSTALLED,
        prev_context: crate::execution_context::current_context(),
        ..crate::execution_context::HewExecutionContext::default()
    };
    let prev_context = execution_context.prev_context;
    let installed_prev = crate::execution_context::set_current_context(&raw mut execution_context);
    debug_assert_eq!(installed_prev, prev_context);

    // User `on(stop)` code can spawn or send, so bind this thread to the
    // owning runtime for the terminate body; this matters for terminate paths
    // reached without a worker `enter()`. The guard lives until the context
    // restore at the end, covering every exit edge.
    //
    // SAFETY: `rt_default()` borrows the installed default runtime, which is
    // process-lifetime once `install_default` has run (it is detached only by
    // `take_default` at cleanup, after all workers join). It therefore outlives
    // this guard and every `rt_current()` deref taken through it during the
    // terminate body, satisfying `enter`'s lifetime obligation.
    #[cfg(not(target_arch = "wasm32"))]
    let rt_owner = crate::runtime::rt_default();
    #[cfg(not(target_arch = "wasm32"))]
    let _rt_guard = rt_owner.as_deref().map(|rt| {
        // SAFETY: `rt_owner` pins the installed default runtime until after
        // `_rt_guard` drops at the end of this function.
        unsafe { crate::runtime::enter(rt) }
    });

    // The emitted terminate callback acquires the actor-state lock. Structured
    // unwinding runs generated lexical cleanups; this boundary releases the
    // state lock and contains the lifecycle failure.
    let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        // SAFETY: terminate_fn and state are valid; actor is not dispatched.
        unsafe { terminate_fn(state) };
    }));
    if let Err(panic_payload) = result {
        // SAFETY: actor is valid; the registry tolerates an unheld lock.
        unsafe {
            let _ = hew_actor_state_lock_release_after_panic(actor);
        }
        crate::util::quarantine_panic_payload(panic_payload);
    }

    // SAFETY: the lifecycle callback has returned and the native turn is finished.
    unsafe { crate::actor_native::finish_native_terminal_after_terminate(a) };
    let restored_context = crate::execution_context::set_current_context(prev_context);
    debug_assert_eq!(restored_context, &raw mut execution_context);
    a.terminate_finished.store(true, Ordering::Release);
}

/// Free an actor and all associated resources.
///
/// Spin-waits until the actor reaches a terminal state, then frees state,
/// mailbox, and the actor itself.
///
/// # Safety
///
/// - `actor` must have been returned by a spawn function.
/// - The actor must not be used after this call.
#[must_use = "a refused free leaks the actor"]
pub unsafe extern "C" fn hew_actor_free(actor: *mut HewActor) -> c_int {
    // An explicit free takes the allocation from the runtime's terminal
    // reclamation, unless that has already claimed it.
    // SAFETY: a non-null caller pointer names an actor the caller owns.
    if !actor.is_null() && !live_actors::claim_allocation(unsafe { &*actor }) {
        crate::set_last_error("hew_actor_free: the runtime is reclaiming this actor");
        return -1;
    }
    // SAFETY: caller forwards the same invariants the inner requires.
    unsafe { hew_actor_free_inner(actor) }
}

/// An actor that frees itself cannot wait for its own end. Hand the
/// allocation back to the runtime: the end under way retires it, and the
/// release of the last reference, the running turn's included, frees it.
fn hand_back_self(a: &HewActor) {
    live_actors::mark_runtime_owned(a);
    let ended = actor_free_state_is_quiescent(a.actor_state.load(Ordering::Acquire))
        && (!a.terminate_called.load(Ordering::Acquire)
            || a.terminate_finished.load(Ordering::Acquire));
    if ended {
        // Its end finished before the hand-back, so nothing else retires it.
        // SAFETY: terminal cleanup has finished and the caller's turn keeps
        // the actor live.
        unsafe { retire_terminal_runtime_actor(a) };
    }
}

unsafe fn hew_actor_free_inner(actor: *mut HewActor) -> c_int {
    if actor.is_null() {
        crate::set_last_error("hew_actor_free: null actor pointer");
        return -1;
    }

    // SAFETY: Caller guarantees `actor` is valid.
    let a = unsafe { &*actor };

    if hew_actor_self() == actor {
        let state = a.actor_state.load(Ordering::Acquire);
        if state == HewActorState::Stopping as i32 || actor_free_state_is_quiescent(state) {
            if live_actors::is_actor_live_with_id(a.id, actor) {
                hand_back_self(a);
            }
            // Otherwise retirement already gave reclamation to the outer
            // finalizer.
            return 0;
        }
        crate::set_last_error("hew_actor_free: current actor is still dispatching");
        return -2;
    }

    // Drive the actor to a wake-proof terminal state, then free. The reactor
    // and non-reactor wakers (link/monitor propagation, direct sends) can
    // re-enqueue an `Idle` actor via `CAS Idle->Runnable` until it is
    // untracked, and scrubbing tables does not drain an already-snapshotted
    // propagation. Latching `Idle -> Stopped` before untracking makes every
    // waker's CAS fail.
    //
    //   1. Wait (bounded) until `actor_state` is quiescent (Idle/Stopped/Crashed).
    //   2. Quiesce pre-retirement producers. `reactor_detach_actor` waits out an
    //      in-flight reactor delivery; relationship cleanup is deferred until
    //      retirement has prevented new pins and all admitted pins have drained.
    //   3. Re-load `actor_state` after cleanup, then *latch*:
    //        - `Idle`    → `CAS Idle->Stopped`. Success ⇒ wake-proof; free under
    //                      `Stopped`. Loss ⇒ a waker won the race (now
    //                      Runnable/Running and queued); do NOT free, loop back so
    //                      the queued activation drains it to `Idle`.
    //        - `Stopped`/`Crashed` → already wake-proof (no CAS needed; preserves
    //                      the `Crashed` => skip-terminate path in finalize).
    //      A continuously-woken actor returns `-2` at the shared deadline
    //      (fail-closed; the caller leaks rather than frees a queued actor).
    //
    // A `Suspended` actor is not quiescent, so release its parked frame before
    // the wait, which would otherwise spin to its deadline and leak both.
    abandon_parked_activation(a);

    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(2);
    let state = loop {
        // Step 1: wait until the actor first looks quiescent (bounded).
        loop {
            let state = a.actor_state.load(Ordering::Acquire);
            // A terminal state alone is not enough: an external trap can move
            // a still-dispatching actor to `Crashed`/`Stopped` while its worker
            // still reads it, so also wait for `dispatch_active` to clear
            // (Acquire pairs with the guard's Release).
            //
            // Pins are not checked here: untracking first and draining pins
            // afterward makes pin and free mutually exclusive.
            if actor_free_state_is_quiescent(state)
                && !a.dispatch_active.load(Ordering::Acquire)
                && a.checked_invocation.load(Ordering::Acquire).is_null()
            {
                break;
            }
            if std::time::Instant::now() >= deadline {
                crate::set_last_error("actor still running after timeout");
                return -2;
            }
            if crate::driver::active() {
                crate::driver::step();
            } else {
                std::thread::yield_now();
            }
        }

        // Test-only rendezvous: the actor just looked quiescent, but detach has
        // not run yet. A test uses this point to force a reactor delivery to wake
        // + enqueue the actor during the detach window below.
        #[cfg(all(test, not(target_arch = "wasm32")))]
        run_free_pre_detach_hook(actor);

        // Step 2: cancel periodic timers and detach reactor registrations before
        // untracking. `reactor_detach_actor` may wait out an in-flight delivery
        // that re-wakes the actor (see above); this call is idempotent across
        // retries. Link/monitor cleanup must wait until after retirement and pin
        // drain so an admitted stable-handle registration cannot reinsert state.
        // SAFETY: the wait loop proved the actor was quiescent and still tracked.
        unsafe { prepare_quiescent_actor_for_cleanup(actor) };

        // Test hook: a stable-handle registration holding its pins registers
        // late, and the final scrub must remove it.
        #[cfg(all(test, not(target_arch = "wasm32")))]
        run_registration_retirement_hook(&FREE_PRE_LATCH_REGISTRATION_HOOK, a.id);

        // Step 3: re-load after cleanup, then latch the actor out of `Idle`,
        // branching on the CAS result as `decide_finalize_by_latch` does.
        let state = a.actor_state.load(Ordering::Acquire);
        if state == HewActorState::Idle as i32 {
            // No SPAN_STOP event: this is a free, not a user-visible stop.
            // SAFETY: the actor is live until this free latches it.
            match unsafe { end_idle(actor) } {
                IdleEnd::Stopped => break HewActorState::Stopped as i32,
                IdleEnd::Crashed => break HewActorState::Crashed as i32,
                IdleEnd::Lost => {}
            }
            // Loop until the queued activation drains it back to Idle, or
            // publishes its crash.
        } else if state == HewActorState::Stopped as i32 || state == HewActorState::Crashed as i32 {
            break state;
        }

        // Either the post-detach reload was non-quiescent (a wake landed during
        // cleanup) or the Idle->Stopped latch lost to a wake. Do NOT free; loop
        // back so the queued activation drains the actor to Idle, then retry.
        if std::time::Instant::now() >= deadline {
            crate::set_last_error("actor still running after timeout");
            return -2;
        }
        if crate::driver::active() {
            crate::driver::step();
        } else {
            std::thread::yield_now();
        }
    };

    // Test-only rendezvous after the latch and before untracking, where a test
    // fires a non-reactor wake that must fail its CAS.
    #[cfg(all(test, not(target_arch = "wasm32")))]
    run_free_post_latch_hook(actor);

    clear_suspended_cancel_token(a);

    // Remove from live tracking. If the actor was already consumed by
    // cleanup_all_actors (returns false), skip freeing to avoid
    // double-free.
    if !live_actors::untrack_actor(actor) {
        crate::set_last_error("hew_actor_free: actor already freed or not tracked");
        return -1;
    }

    // Deterministic watcher-retirement proof hook: the actor is retired, but a
    // previously admitted monitor operation still holds its pin and may insert
    // watcher-owned state before the pin drain and final scrub below.
    #[cfg(all(test, not(target_arch = "wasm32")))]
    run_registration_retirement_hook(&FREE_POST_RETIRE_REGISTRATION_HOOK, a.id);

    // SAFETY: the actor is latched terminal and untracked, so it never
    // receives again.
    unsafe { close_mailbox_before_reference_drain(actor) };

    if !drain_lifetime_refs_after_untrack(a) {
        // An outstanding pin may still insert a relationship, so no final
        // scrub is safe on this fail-closed allocation leak.
        crate::set_last_error(
            "hew_actor_free: lifetime pins or dispatch ownership did not drain after timeout",
        );
        return -2;
    }

    // Actor retirement prevents new pins; the drain above waited out every
    // stable-handle operation that began before retirement. Scrub only now so
    // no paused registration can reinsert this ActorId afterward.
    // SAFETY: actor is untracked, allocated, and has no remaining pins.
    unsafe { scrub_actor_relationships_after_pin_drain(actor) };

    #[cfg(all(test, not(target_arch = "wasm32")))]
    run_free_progress_hook(a.id, FreeProgress::Finalizing);

    // SAFETY: actor is quiescent (re-verified after detach), no longer tracked,
    // all send pins drained, and not being dispatched.
    unsafe { finalize_quiescent_actor_cleanup(actor, state) };
    0
}

/// Wait for the lifetime references taken before `a` was untracked: by-id and
/// held-pointer pins, queue entries and a finishing activation. No new one can
/// be taken. No registry lock is held, so pinned senders can take one. The
/// wait has its own deadline, since the quiescence wait may have used most of
/// the free's; false when it passes.
fn drain_lifetime_refs_after_untrack(a: &HewActor) -> bool {
    #[cfg(all(test, not(target_arch = "wasm32")))]
    if !lifetime_quiescent(a) {
        run_free_progress_hook(a.id, FreeProgress::WaitingForReferences);
    }
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(2);
    while !lifetime_quiescent(a) {
        if std::time::Instant::now() >= deadline {
            return false;
        }
        if crate::driver::active() {
            crate::driver::step();
        } else {
            std::thread::yield_now();
        }
    }
    true
}

mod drain {
    use std::collections::HashSet;
    use std::time::{Duration, Instant};

    use super::{
        actor_free_state_is_quiescent, decide_finalize_by_latch, finalize_quiescent_actor_cleanup,
        live_actors, prepare_quiescent_actor_for_cleanup, ptr,
        scrub_actor_relationships_after_pin_drain, ActorId, DrainOutcome, DrainOutcomeRepr,
        FinalizeDecision, HewActorState, Ordering,
    };
    #[cfg(all(test, not(target_arch = "wasm32")))]
    use super::{
        run_registration_retirement_hook, DRAIN_POST_PIN_PRE_STOP_HOOK,
        DRAIN_POST_STATE_PRE_CLEANUP_HOOK,
    };

    /// Cooperatively stop a set of actors and wait for quiescence with a shared deadline.
    #[must_use]
    pub fn drain_actors(ids: &[ActorId], deadline: Instant) -> DrainOutcome {
        drain_until(ids, || deadline.saturating_duration_since(Instant::now()))
    }

    pub(super) fn drain_until(ids: &[ActorId], remaining: impl Fn() -> Duration) -> DrainOutcome {
        let mut seen = HashSet::with_capacity(ids.len());
        let mut pending = Vec::with_capacity(ids.len());
        for actor_id in ids.iter().copied().filter(|id| seen.insert(*id)) {
            let Some(pin) = live_actors::pin_actor_by_id(actor_id) else {
                continue;
            };
            let actor = pin.as_ptr();
            #[cfg(all(test, not(target_arch = "wasm32")))]
            run_registration_retirement_hook(&DRAIN_POST_PIN_PRE_STOP_HOOK, actor_id);

            // SAFETY: the pin keeps this exact allocation live across stop.
            unsafe { crate::actor::begin_end(actor, crate::actor_native::EndCause::Stop) };
            pending.push((actor_id, actor));
        }

        let mut crashed = Vec::new();
        let mut backoff = Duration::from_millis(1);
        loop {
            // Observe even an expired drain once. Retired actors are complete,
            // and a crash remains the caller's responsibility to clean up.
            pending.retain(|&(id, expected)| {
                let Some(pin) = live_actors::pin_actor_by_id(id).filter(|p| p.as_ptr() == expected)
                else {
                    return false;
                };
                let state = pin.actor().actor_state.load(Ordering::Acquire);
                if state == HewActorState::Crashed as i32 {
                    crashed.push(id);
                    return false;
                }
                if !actor_free_state_is_quiescent(state) {
                    return true;
                }
                #[cfg(all(test, not(target_arch = "wasm32")))]
                run_registration_retirement_hook(&DRAIN_POST_STATE_PRE_CLEANUP_HOOK, id);

                // Only the latch can prove a concurrently woken actor safe to
                // retire. Keep the pin from observation through retirement.
                let FinalizeDecision::Finalize(state) = decide_finalize_by_latch(pin.actor())
                else {
                    return true;
                };
                if state == HewActorState::Crashed as i32 {
                    crashed.push(id);
                    return false;
                }
                // SAFETY: the pin protects the wake-proof actor through cleanup.
                unsafe { prepare_quiescent_actor_for_cleanup(expected) };
                let Some(actor) = live_actors::try_take_for_drain(id, pin) else {
                    // Another owner may have retired this actor. Outstanding
                    // references otherwise keep it tracked for the next pass.
                    return live_actors::is_actor_live_with_id(id, expected);
                };
                // SAFETY: retirement consumed the last pin. The drain now owns
                // the untracked allocation and no activation can reach it.
                unsafe {
                    scrub_actor_relationships_after_pin_drain(actor);
                    finalize_quiescent_actor_cleanup(actor, state);
                }
                false
            });

            let wait = remaining();
            if pending.is_empty() || wait.is_zero() {
                break;
            }
            if crate::driver::active() {
                if !crate::driver::advance_wait(wait) {
                    break;
                }
            } else {
                // Native workers advance independently of this caller.
                std::thread::sleep(backoff.min(wait));
                backoff = (backoff * 2).min(Duration::from_millis(50));
            }
        }

        if pending.is_empty() && crashed.is_empty() {
            return DrainOutcome::Drained;
        }
        let mut still_live: Vec<_> = pending.into_iter().map(|(id, _)| id).collect();
        still_live.sort_unstable();
        crashed.sort_unstable();
        DrainOutcome::Incomplete {
            still_live,
            crashed,
        }
    }

    fn actor_ids_to_malloc(ids: &[ActorId]) -> Result<*mut ActorId, &'static str> {
        if ids.is_empty() {
            return Ok(ptr::null_mut());
        }

        let Some(bytes) = ids.len().checked_mul(std::mem::size_of::<ActorId>()) else {
            return Err("hew_actor_drain_set: actor id list size overflow");
        };
        // SAFETY: malloc returns an allocation large enough for `ids.len()` ActorIds or null on failure.
        let out = crate::mem::buf_try_alloc(bytes).cast::<ActorId>();
        if out.is_null() {
            return Err("hew_actor_drain_set: failed to allocate outcome buffer");
        }

        // SAFETY: `out` points to `ids.len()` initialized ActorId slots allocated above.
        unsafe { ptr::copy_nonoverlapping(ids.as_ptr(), out, ids.len()) };
        Ok(out)
    }

    pub(super) fn write_drain_outcome_repr(
        out: &mut DrainOutcomeRepr,
        outcome: DrainOutcome,
    ) -> Result<(), &'static str> {
        *out = DrainOutcomeRepr::default();
        let (still_live, crashed) = match outcome {
            DrainOutcome::Drained => (Vec::new(), Vec::new()),
            DrainOutcome::Incomplete {
                still_live,
                crashed,
            } => (still_live, crashed),
        };

        let still_live_ptr = actor_ids_to_malloc(&still_live)?;
        let crashed_ptr = match actor_ids_to_malloc(&crashed) {
            Ok(ptr) => ptr,
            Err(err) => {
                // SAFETY: `still_live_ptr` came from `actor_ids_to_malloc` in this function.
                unsafe { crate::mem::buf_free(still_live_ptr.cast()) };
                return Err(err);
            }
        };

        out.still_live_ptr = still_live_ptr;
        out.still_live_len = still_live.len();
        out.crashed_ptr = crashed_ptr;
        out.crashed_len = crashed.len();
        Ok(())
    }
}

pub use drain::drain_actors;

/// Free buffers allocated by [`hew_actor_drain_set`].
///
/// # Safety
///
/// `out` must point to an initialized [`DrainOutcomeRepr`] from this runtime.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_drain_outcome_free(out: *mut DrainOutcomeRepr) {
    if out.is_null() {
        return;
    }

    // SAFETY: caller guarantees `out` points to a valid DrainOutcomeRepr.
    let out = unsafe { &mut *out };
    // SAFETY: the buffers were allocated by `actor_ids_to_malloc`; null is allowed.
    unsafe {
        crate::mem::buf_free(out.still_live_ptr.cast());
        crate::mem::buf_free(out.crashed_ptr.cast());
    }
    *out = DrainOutcomeRepr::default();
}

/// Drain a set of actors using a caller-supplied timeout in nanoseconds.
///
/// The timeout is measured relative to `Instant::now()` on entry. A
/// cooperative driver runs one turn at a time and returns incomplete if
/// nothing can advance the remaining actors. A timeout never interrupts a
/// running turn. Already retired IDs are complete, and the caller keeps
/// responsibility for crashed actors.
///
/// # Safety
///
/// - `ids_ptr` must point to `ids_len` actor IDs when `ids_len > 0`.
/// - `out` must be a valid mutable pointer to writable [`DrainOutcomeRepr`] storage.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_drain_set(
    ids_ptr: *const ActorId,
    ids_len: usize,
    timeout_ns: u64,
    out: *mut DrainOutcomeRepr,
) -> i32 {
    if out.is_null() {
        crate::set_last_error("hew_actor_drain_set: null outcome pointer");
        return -1;
    }

    let ids = if ids_len == 0 {
        &[]
    } else if ids_ptr.is_null() {
        crate::set_last_error("hew_actor_drain_set: null ids pointer");
        return -1;
    } else {
        // SAFETY: caller guarantees `ids_ptr` points to `ids_len` readable ActorIds.
        unsafe { std::slice::from_raw_parts(ids_ptr, ids_len) }
    };

    // Subtraction keeps the full u64 timeout range representable on WASI.
    let started = std::time::Instant::now();
    let timeout = std::time::Duration::from_nanos(timeout_ns);
    let outcome = drain::drain_until(ids, || timeout.saturating_sub(started.elapsed()));
    // SAFETY: caller guarantees `out` points to writable storage.
    let out = unsafe { &mut *out };
    if let Err(err) = drain::write_drain_outcome_repr(out, outcome) {
        crate::set_last_error(err);
        // SAFETY: `out` points to initialized repr storage owned by the caller.
        unsafe { hew_actor_drain_outcome_free(out) };
        return -1;
    }

    0
}

// ── Budget API ──────────────────────────────────────────────────────────

/// Set the per-actor message processing budget.
///
/// A budget of `0` resets to the default ([`HEW_MSG_BUDGET`]).
///
/// # Safety
///
/// `actor` must be a valid pointer returned by a spawn function.
pub unsafe extern "C" fn hew_actor_set_budget(actor: *mut HewActor, budget: u32) {
    cabi_guard!(actor.is_null());
    // SAFETY: Caller guarantees `actor` is valid.
    let a = unsafe { &*actor };
    #[expect(
        clippy::cast_possible_wrap,
        reason = "budget values are small positive integers, well within i32 range"
    )]
    if budget == 0 {
        a.budget.store(HEW_MSG_BUDGET, Ordering::Relaxed);
    } else {
        a.budget.store(budget as i32, Ordering::Relaxed);
    }
}

/// Query the current per-actor message processing budget.
///
/// # Safety
///
/// `actor` must be a valid pointer returned by a spawn function.
pub unsafe extern "C" fn hew_actor_get_budget(actor: *const HewActor) -> u32 {
    cabi_guard!(actor.is_null(), 0);
    // SAFETY: Caller guarantees `actor` is valid.
    let a = unsafe { &*actor };
    #[expect(
        clippy::cast_sign_loss,
        reason = "budget is always set to a positive value"
    )]
    let result = a.budget.load(Ordering::Relaxed) as u32;
    result
}

/// Register the actor's SYSTEM dispatch entry point.
///
/// The second dispatch channel: nodes dequeued with
/// [`crate::mailbox_header::Origin::Sys`] are routed here, and nodes dequeued
/// with `Origin::User` are routed to `dispatch`. Neither can reach the other,
/// so the application `msg_type` namespace and the lifecycle-signal namespace
/// are disjoint by construction rather than by a reserved-value convention.
///
/// Generated code emits this immediately after `hew_actor_spawn` /
/// `hew_actor_spawn_opts` for every actor type, alongside the state
/// clone/drop registration. Passing `None` leaves the actor with no system
/// entry point, in which case an arriving lifecycle signal is dropped with a
/// diagnostic (fail-closed) rather than routed to the user trampoline.
///
/// # Safety
///
/// - `actor` may be null (no-op); if non-null it must be a valid pointer
///   returned by a spawn function.
/// - `sys_dispatch` must match [`HewSysDispatchFn`] exactly.
pub unsafe extern "C" fn hew_actor_set_sys_dispatch(
    actor: *mut HewActor,
    sys_dispatch: Option<HewSysDispatchFn>,
) {
    cabi_guard!(actor.is_null());
    // SAFETY: caller guarantees `actor` is valid and exclusively owned during
    // post-spawn registration.
    unsafe {
        (*actor).sys_dispatch = sys_dispatch;
    }
}

/// Register a terminate callback on an actor.
///
/// The terminate function is called with the actor's state pointer when
/// the actor transitions to the Stopped state (or at process exit for
/// actors still idle). Panics inside the callback are caught and do not
/// prevent cleanup.
///
/// # Safety
///
/// - `actor` must be a valid pointer returned by a spawn function.
/// - `terminate_fn` must point to a function with C ABI that accepts
///   a single `*mut c_void` (the actor state).
pub unsafe extern "C" fn hew_actor_set_terminate(
    actor: *mut HewActor,
    terminate_fn: unsafe extern "C-unwind" fn(*mut c_void),
) {
    cabi_guard!(actor.is_null());
    // SAFETY: Caller guarantees `actor` is valid.
    let a = unsafe { &mut *actor };
    a.terminate_fn = Some(terminate_fn);
}

/// Register a state-drop callback on an actor.
///
/// The state-drop function is called with the actor's live state pointer
/// (`a.state`) immediately before `crate::mem::buf_free(a.state)` in
/// `free_actor_resources`. Codegen emits one such function per actor that
/// walks every owned field and invokes its `impl Drop`. Types that do not
/// participate in RAII generate an empty body — calling state-drop is a
/// no-op for actors with only value-type fields.
///
/// State-drop runs after every `#[on(stop)]` hook and only on `a.state`;
/// `a.init_state` aliases the same field pointers and is freed as bare bytes.
///
/// **Calling window**: between a successful spawn and the first message
/// dispatch; calling later is a data race on `state_drop_fn`.
///
/// [`hew_supervisor_set_child_state_drop`] calls this on the already-spawned
/// actor and re-applies it to each restart.
///
/// # Safety
///
/// - `actor` must be a valid pointer returned by a spawn function.
/// - `state_drop_fn` must point to a function with C ABI that accepts a
///   single `*mut c_void` (the actor state), and must be safe to call once
///   on that allocation immediately before it is freed. The function pointer
///   must remain valid for the entire lifetime of the actor — it is stored
///   in the actor struct and invoked during teardown without further
///   lifetime checks.
/// - `actor` may be null (an OOM spawn); this is then a no-op.
pub unsafe extern "C" fn hew_actor_set_state_drop(
    actor: *mut HewActor,
    state_drop_fn: unsafe extern "C" fn(*mut c_void),
) {
    cabi_guard!(actor.is_null());
    // SAFETY: Caller guarantees `actor` is valid.
    let a = unsafe { &mut *actor };
    a.state_drop_fn = Some(state_drop_fn);
}

/// Register the typed queued-message destructor on a spawned actor.
///
/// # Safety
///
/// `actor` must be a live actor pointer or null. `message_drop_fn` must match
/// every handler payload layout for the actor and remain valid for its lifetime.
#[cfg(not(target_arch = "wasm32"))]
pub unsafe extern "C" fn hew_actor_set_message_drop(
    actor: *mut HewActor,
    message_drop_fn: unsafe extern "C" fn(i32, *mut c_void, usize),
) {
    cabi_guard!(actor.is_null());
    // SAFETY: caller guarantees `actor` is valid.
    let mailbox_ptr = unsafe { (*actor).mailbox };
    #[cfg(not(target_arch = "wasm32"))]
    // SAFETY: the actor owns a live native mailbox and the callback lifetime is
    // guaranteed by the caller.
    unsafe {
        mailbox::hew_mailbox_set_message_drop_fn(mailbox_ptr.cast(), Some(message_drop_fn));
    }
}

/// Register the codegen-emitted deep-clone callback on a spawned actor.
///
/// Symmetric to [`hew_actor_set_state_drop`]; the supervisor back-fills this
/// slot from its child spec after every restart.
///
/// # Safety
///
/// - `actor` must be a valid pointer returned by a spawn function, or null
///   (null is a no-op for OOM-spawn parity with [`hew_actor_set_state_drop`]).
/// - `state_clone_fn` must point to a function matching the [`HewStateCloneFn`]
///   contract: reads `init_state_size` bytes from `src`, returns a freshly
///   `malloc`-compatible heap-allocated wrapper with independent owned-field
///   clones, or null on allocation failure. The function pointer must remain
///   valid for the entire lifetime of the actor.
pub unsafe extern "C" fn hew_actor_set_state_clone(
    actor: *mut HewActor,
    state_clone_fn: HewStateCloneFn,
) {
    cabi_guard!(actor.is_null());
    // SAFETY: Caller guarantees `actor` is valid.
    let a = unsafe { &mut *actor };
    a.state_clone_fn = Some(state_clone_fn);
}

/// Update hibernation tracking after an activation cycle.
///
/// - If no messages were processed and the threshold is set, increments the
///   idle counter and sets the hibernating flag once the threshold is reached.
/// - If messages were processed, resets both the idle counter and the flag.
/// - If neither condition applies (threshold == 0 and msgs == 0), does nothing.
#[inline]
pub(crate) fn update_hibernation_state(a: &HewActor, msgs_processed: u32) {
    let hib_threshold = a.hibernation_threshold.load(Ordering::Relaxed);
    if msgs_processed == 0 && hib_threshold > 0 {
        let prev_idle = a.idle_count.fetch_add(1, Ordering::Relaxed);
        if prev_idle + 1 >= hib_threshold {
            a.hibernating.store(1, Ordering::Relaxed);
        }
    } else if msgs_processed > 0 {
        a.idle_count.store(0, Ordering::Relaxed);
        a.hibernating.store(0, Ordering::Relaxed);
    }
}
///
/// - 0 = high priority (gets 2× message budget)
/// - 1 = normal priority (default)
/// - 2 = low priority (gets ½ message budget)
///
/// Values outside 0-2 are clamped.
///
/// # Safety
///
/// `actor` must be a valid pointer returned by a spawn function.
pub unsafe extern "C" fn hew_actor_set_priority(actor: *mut HewActor, priority: c_int) {
    cabi_guard!(actor.is_null());
    // SAFETY: Caller guarantees `actor` is valid.
    let a = unsafe { &*actor };
    let clamped = priority.clamp(HEW_PRIORITY_HIGH, HEW_PRIORITY_LOW);
    a.priority.store(clamped, Ordering::Relaxed);
}

/// Query the current scheduling priority.
///
/// Returns 0 (high), 1 (normal), or 2 (low).
///
/// # Safety
///
/// `actor` must be a valid pointer returned by a spawn function.
pub unsafe extern "C" fn hew_actor_get_priority(actor: *const HewActor) -> c_int {
    cabi_guard!(actor.is_null(), HEW_PRIORITY_NORMAL);
    // SAFETY: Caller guarantees `actor` is valid.
    let a = unsafe { &*actor };
    a.priority.load(Ordering::Relaxed)
}

// ── Internal send helper ────────────────────────────────────────────────

/// Send a message, returning a runtime error code.
///
/// # Safety
///
/// Same requirements as [`hew_actor_send`].
/// Fail-closed cross-runtime boundary check for the held-actor-pointer send /
/// ask / by-id paths.
///
/// Returns `true` when `a` is owned by the runtime currently bound on this
/// thread, so the send may proceed. Returns `false` when the calling runtime
/// and the target actor's stamped `runtime_id` disagree — a foreign pointer
/// reached a send path. The caller refuses the operation (`ErrForeignRuntime`)
/// rather than routing it: the runtime ids are compared as plain discriminants,
/// so nothing in the foreign runtime is dereferenced to make the decision.
///
/// In a single-runtime program every actor carries `RuntimeId::DEFAULT` and the
/// thread resolves the same default runtime, so this always returns `true` and
/// the check is invisible. It becomes load-bearing once more than one runtime
/// can exist in one process (the multi-runtime / `:reset` milestone), where it
/// is the wall that keeps two runtimes' actors from accepting each other's
/// pointers. A mismatch is a logic error, not a normal outcome, so it is logged
/// once at the boundary before the refusal.
#[inline]
pub(crate) fn actor_runtime_matches(a: &HewActor) -> bool {
    crate::platform::executor::actor_runtime_matches(a.id, a.runtime_id)
}

/// Terminal-state send gate: `true` once the actor has been published into a
/// terminal state (`Crashed`/`Stopped`) by [`hew_actor_trap`]'s authoritative
/// CAS, so the send path must reject before touching the mailbox.
///
/// `hew_actor_trap` takes the terminal CAS BEFORE closing the mailbox (the
/// lost-crash-notify fix: making the trap the authoritative terminator so the
/// worker's settle CAS cannot self-stop the actor out from under it). That
/// reorder leaves a window — terminal CAS done, mailbox not yet closed — in
/// which the mailbox is still open. Without this gate a send racing that window
/// observes the open mailbox and enqueues an undeliverable node (or, for the
/// alias path, consumes the caller's refcount into one), reporting false
/// success into an actor that will never dispatch it. The mailbox-closed check
/// alone does not cover this window because the close has not happened yet.
///
/// The gate closes it: the trap publishes terminal with a release CAS, so a
/// sender's acquire-load that observes the terminal state rejects exactly as a
/// send to a closed mailbox would — same outcome, releasing the alias envelope
/// and returning `ErrActorStopped`, so no send succeeds after terminal
/// publication. A sender that loads non-terminal proceeds to the mailbox, where
/// the existing closed check rejects it once the trap's close lands; the only
/// node that can still land is one whose enqueue linearizes before BOTH the
/// gate observes terminal and the close runs — the inherent "sent the instant
/// before the crash" case, drained by `hew_mailbox_free`, identical to every
/// prior ordering.
#[inline]
pub(crate) fn actor_send_is_terminal(a: &HewActor) -> bool {
    let state = a.actor_state.load(Ordering::Acquire);
    state == HewActorState::Crashed as i32 || state == HewActorState::Stopped as i32
}

/// Send from a held actor pointer (fire-and-forget).
///
/// # Safety
///
/// `actor` must be null or point to a live actor on entry; see
/// [`actor_send_result_internal_reply`].
pub(crate) unsafe fn actor_send_result_internal(
    actor: *mut HewActor,
    msg_type: i32,
    data: *mut c_void,
    size: usize,
) -> i32 {
    // SAFETY: forwarded from this function's contract.
    unsafe {
        actor_send_result_internal_reply(
            actor,
            msg_type,
            data,
            size,
            ptr::null_mut(),
            crate::actor_caller::local_sender(),
        )
    }
}

/// Send through a held actor pointer, with an optional reply channel set on
/// the message node (for the ask pattern).
///
/// The pointer is only guaranteed live on entry. Once a node is linked the
/// actor can run it, end and be freed by its owner while this sender is still
/// inside the mailbox call or its wake, so the send first pins the actor
/// through its identity and runs under that pin ([`actor_send_pinned_reply`]).
/// An actor that is no longer tracked under its id refuses as stopped.
///
/// # Safety
///
/// `actor` must be null or point to a live actor on entry. `data` must cover
/// `size` readable bytes, and a non-null `reply_channel` must be live.
pub(crate) unsafe fn actor_send_result_internal_reply(
    actor: *mut HewActor,
    msg_type: i32,
    data: *mut c_void,
    size: usize,
    reply_channel: *mut c_void,
    caller: crate::actor_caller::HewCallerStamp,
) -> i32 {
    cabi_guard!(actor.is_null(), HewError::ErrActorStopped as i32);
    // A foreign actor is tracked by its own runtime, never this one's, so the
    // routing check runs on the entry pointer before the pin.
    // SAFETY: the caller guarantees `actor` is live on entry.
    if !actor_runtime_matches(unsafe { &*actor }) {
        return HewError::ErrForeignRuntime as i32;
    }
    // SAFETY: as above.
    let Some(pin) = (unsafe { live_actors::pin_held_actor(actor) }) else {
        return HewError::ErrActorStopped as i32;
    };
    // SAFETY: `pin` keeps the actor live; the rest is this function's contract.
    unsafe { actor_send_pinned_reply(&pin, msg_type, data, size, reply_channel, caller) }
}

/// Fire-and-forget form of [`actor_send_pinned_reply`].
///
/// # Safety
///
/// `data` must cover `size` readable bytes, or be null when `size` is 0.
pub(crate) unsafe fn actor_send_pinned(
    pin: &live_actors::ActorPin,
    msg_type: i32,
    data: *mut c_void,
    size: usize,
) -> i32 {
    // SAFETY: forwarded from this function's contract.
    unsafe {
        actor_send_pinned_reply(
            pin,
            msg_type,
            data,
            size,
            ptr::null_mut(),
            crate::actor_caller::local_sender(),
        )
    }
}

/// The one native send core. `pin` holds a lifetime reference across the
/// enqueue and the wake, so the actor's reaction to this message (a crash and
/// its supervisor's free included) cannot free it under the sender: a free
/// untracks first and then waits for every reference to drain.
///
/// # Safety
///
/// `data` must cover `size` readable bytes, or be null when `size` is 0, and
/// a non-null `reply_channel` must be live.
pub(crate) unsafe fn actor_send_pinned_reply(
    pin: &live_actors::ActorPin,
    msg_type: i32,
    data: *mut c_void,
    size: usize,
    reply_channel: *mut c_void,
    caller: crate::actor_caller::HewCallerStamp,
) -> i32 {
    let actor = pin.as_ptr();
    let a = pin.actor();

    // Fail closed if this actor belongs to a different runtime than the caller
    // (the single routing authority for held-pointer send/ask/by-id; by-id and
    // wire delivery both funnel through here). Never fires single-runtime.
    if !actor_runtime_matches(a) {
        return HewError::ErrForeignRuntime as i32;
    }

    let Ok(_ingress) = crate::platform::executor::admit_external_work() else {
        return HewError::ErrActorStopped as i32;
    };

    // Terminal-state send gate (see `actor_send_is_terminal`): reject once the
    // actor is terminal, even if its mailbox is not yet closed — closes the
    // trap's terminal-CAS-before-mailbox-close window so no copy-mode send
    // enqueues into, or reports false success against, a terminal actor.
    if actor_send_is_terminal(a) {
        return HewError::ErrActorStopped as i32;
    }

    // Check for injected drop fault (testing only). The message is discarded
    // without reaching the queue, which is the same observable outcome as a
    // declared-policy loss: report it as loss, never as delivery.
    if crate::deterministic::check_drop_fault(a.id) {
        return HEW_ACTOR_SEND_MESSAGE_LOST;
    }

    let mb = a.mailbox.cast::<HewMailbox>();

    if reply_channel.is_null() {
        // A no-reply send still preserves the raw policy outcome so checked
        // language sends can distinguish delivery from declared loss. A
        // DropNew outcome queued nothing and therefore must not wake the
        // actor; DropOld and Coalesce did leave runnable work behind.
        // SAFETY: the pin keeps the mailbox live; data/size from caller.
        return match unsafe {
            mailbox::hew_mailbox_send_fire_and_forget(mb, msg_type, data, size, caller)
        } {
            mailbox::SendOutcome::Enqueued => {
                // SAFETY: the pin keeps `actor` live through the wake; a node
                // actually reached the queue, so the actor may be scheduled.
                unsafe { schedule_actor_after_enqueue(actor, a, msg_type) };
                HewError::Ok as i32
            }
            mailbox::SendOutcome::Coalesced | mailbox::SendOutcome::DroppedOld => {
                // A node reached the queue (or was updated in place), so the
                // actor must run even though this send reports visible loss.
                // SAFETY: `actor` and `a` remain pinned and valid for this send.
                unsafe { schedule_actor_after_enqueue(actor, a, msg_type) };
                HEW_ACTOR_SEND_MESSAGE_LOST
            }
            // DropNew consumed the incoming payload but queued nothing.
            mailbox::SendOutcome::Dropped => HEW_ACTOR_SEND_MESSAGE_LOST,
            mailbox::SendOutcome::Closed | mailbox::SendOutcome::ShuttingDown => {
                HewError::ErrActorStopped as i32
            }
            // `Fail`-policy overflow is a genuine, caller-visible failure —
            // never silently dropped.
            mailbox::SendOutcome::Failed
            | mailbox::SendOutcome::WouldWait
            | mailbox::SendOutcome::TransferPending => HewError::ErrMailboxFull as i32,
            mailbox::SendOutcome::Oom => HewError::ErrOom as i32,
        };
    }

    // Ask (reply channel attached): every overflow outcome, including a
    // policy-drop, must stay caller-visible — a silently dropped ask would
    // leave the caller waiting forever for a reply that will never arrive.
    // SAFETY: the pin keeps the mailbox live; reply_channel is non-null and valid.
    // Suspending asks must not park a scheduler worker while waiting for
    // bounded `Block` capacity. A pending ask stays suspended on its reply
    // channel; mailbox admission transfers its queued node to the actor FIFO.
    let result = unsafe {
        mailbox::mailbox_send_with_reply_cooperative(
            mb,
            msg_type,
            data,
            size,
            reply_channel,
            caller,
        )
    };
    if result != 0 {
        return result;
    }

    // SAFETY: the pin keeps `actor` live through the wake; the message is
    // enqueued so the actor may be scheduled to run.
    unsafe { schedule_actor_after_enqueue(actor, a, msg_type) };

    HewError::Ok as i32
}

/// Retire an enqueue that completed after a terminal drain but before the
/// producer attempted its wake CAS.
///
/// # Safety
///
/// `a` must remain live through the terminal-state and dispatch-owner probes.
pub(crate) unsafe fn reclaim_terminal_enqueue_if_unowned(a: &HewActor) {
    // SAFETY: production always closes the dispatch-owner handoff.
    unsafe { reclaim_terminal_enqueue_if_unowned_inner(a, true) };
}

/// Implementation seam for [`reclaim_terminal_enqueue_if_unowned`].
///
/// `close_dispatch_handoff = false` executes the omission counterfactual in
/// the delayed-link test.
///
/// # Safety
///
/// Same contract as [`reclaim_terminal_enqueue_if_unowned`].
unsafe fn reclaim_terminal_enqueue_if_unowned_inner(a: &HewActor, close_dispatch_handoff: bool) {
    // A terminal publisher may have drained before this producer, which had
    // already passed the mailbox-open check, completed its enqueue. Once the
    // wake CAS loses to terminal and no activation owns the consumer, this
    // producer is the only remaining site guaranteed to run. Help with a
    // serialized terminal drain so the late node cannot remain stranded.
    if !actor_send_is_terminal(a) {
        return;
    }

    if a.dispatch_active.load(Ordering::Acquire) && !close_dispatch_handoff {
        return;
    }

    // Test dispatch ownership under the activation's terminal-reclaim lock:
    // either the owner drains after this enqueue, or its cleared flag
    // authorizes this producer to drain. A self-send observes its own active
    // frame and defers to its final drain, so it cannot deadlock.
    //
    // SAFETY: terminal state prevents a new activation from winning. A false
    // dispatch-active predicate proves no existing activation consumes the
    // mailbox. The lock serializes other terminal helpers. Every producer holds
    // a lifetime reference (a send pin, construction pin or activation) through
    // this point.
    unsafe {
        mailbox::mailbox_reclaim_queued_terminal_if(a.mailbox.cast::<HewMailbox>(), || {
            !a.dispatch_active.load(Ordering::Acquire)
        });
    }
}

/// Complete the one post-link handoff shared by every native mailbox producer.
///
/// A successful `Idle -> Runnable` transition publishes one scheduler entry.
/// Every other outcome still passes through terminal handoff so a producer
/// that completed a delayed MPSC predecessor link cannot strand its node after
/// the last activation drain.
///
/// # Safety
///
/// `actor` must be live for the call and `a` must borrow the same allocation.
pub(crate) unsafe fn finish_mailbox_enqueue(actor: *mut HewActor, a: &HewActor) {
    // SAFETY: production always includes terminal handoff.
    unsafe { finish_mailbox_enqueue_inner(actor, a, true) };
}

/// Test seam for the canonical post-link handoff.
///
/// `close_terminal_handoff = false` executes the exact omission: the producer
/// still performs its wake CAS but does not help reclaim after terminal wins.
///
/// # Safety
///
/// Same contract as [`finish_mailbox_enqueue`].
pub(crate) unsafe fn finish_mailbox_enqueue_inner(
    actor: *mut HewActor,
    a: &HewActor,
    close_terminal_handoff: bool,
) {
    let observed = a.actor_state.load(Ordering::Acquire);
    let observed = if observed == HewActorState::Constructing as i32 {
        // Pair the completed enqueue with construction publication's AcqRel
        // swap. It either acquires this release sequence and sees our work,
        // or this CAS observes Idle and takes the ordinary wake path below.
        match a.actor_state.compare_exchange(
            HewActorState::Constructing as i32,
            HewActorState::Constructing as i32,
            Ordering::AcqRel,
            Ordering::Acquire,
        ) {
            Ok(state) | Err(state) => state,
        }
    } else {
        observed
    };
    if observed != HewActorState::Idle as i32 {
        if close_terminal_handoff {
            // SAFETY: this producer just completed an enqueue against `a`.
            unsafe { reclaim_terminal_enqueue_if_unowned(a) };
        }
        return;
    }

    // Own the prospective queue entry before publishing Runnable. If the CAS
    // loses, dropping the unused entry releases the reference; if it wins,
    // ownership moves through the queue into `dispatch_active`.
    // SAFETY: the function contract guarantees the actor is live.
    let queue_entry = unsafe { crate::activation::SchedulerQueueEntry::retain(actor) };
    if a.actor_state
        .compare_exchange(
            HewActorState::Idle as i32,
            HewActorState::Runnable as i32,
            Ordering::AcqRel,
            Ordering::Acquire,
        )
        .is_ok()
    {
        a.idle_count.store(0, Ordering::Relaxed);
        a.hibernating.store(0, Ordering::Relaxed);
        crate::resume::sched_enqueue_owned(queue_entry);
    } else {
        drop(queue_entry);
        if close_terminal_handoff {
            // SAFETY: this producer just completed an enqueue against `a`.
            unsafe { reclaim_terminal_enqueue_if_unowned(a) };
        }
    }
}

/// Enqueue one typed runtime system signal and perform the canonical post-link
/// wake/terminal handoff.
///
/// # Safety
///
/// `actor` must be a non-null live actor pointer for the call. `data` must
/// point to `size` readable bytes (or be null when `size == 0`).
pub(crate) unsafe fn send_system_message(
    actor: *mut HewActor,
    kind: crate::mailbox_header::HewSysMsg,
    data: *mut c_void,
    size: usize,
) -> bool {
    if actor.is_null() {
        return false;
    }
    // SAFETY: caller guarantees a live actor.
    let a = unsafe { &*actor };
    let mailbox = a.mailbox.cast::<HewMailbox>();
    if mailbox.is_null() {
        return false;
    }
    // SAFETY: actor ownership keeps the mailbox live and caller supplies data.
    if !unsafe { mailbox::mailbox_send_sys_checked(mailbox, kind, data, size) } {
        return false;
    }
    // SAFETY: the system node is fully linked and actor remains live.
    unsafe { finish_mailbox_enqueue(actor, a) };
    true
}

/// Record the send and wake the actor, or retire a late enqueue if a terminal
/// transition already won.
///
/// # Safety
///
/// `actor` must be a valid pointer and `a` must borrow the same actor.
pub(crate) unsafe fn schedule_actor_after_enqueue(
    actor: *mut HewActor,
    a: &HewActor,
    msg_type: i32,
) {
    let sender = hew_actor_self();
    let (source_actor_id, source_spawn_serial, source_dispatch_ptr) = if sender.is_null() {
        (None, None, 0)
    } else {
        // SAFETY: the scheduler installs a live actor during dispatch.
        let sender = unsafe { &*sender };
        (
            Some(sender.id),
            Some(sender.spawn_serial()),
            sender.dispatch.map_or(0, |dispatch| dispatch as usize),
        )
    };
    crate::tracing::record_send(
        source_actor_id,
        source_spawn_serial,
        source_dispatch_ptr,
        a.id,
        a.spawn_serial(),
        a.dispatch.map_or(0, |dispatch| dispatch as usize),
        msg_type,
    );

    // Deterministic ownership seam: the message (and an ask's retained sender
    // reference) is already owned by the mailbox, but this sender has not yet
    // attempted its wake CAS.
    #[cfg(test)]
    run_send_post_enqueue_pre_wake_hook(a);

    // SAFETY: this producer fully linked a node and still owns actor lifetime.
    unsafe { finish_mailbox_enqueue(actor, a) };
}

/// Send a message, returning `true` on success.
///
/// # Safety
///
/// Same requirements as [`hew_actor_send`].
pub(crate) unsafe fn actor_send_internal(
    actor: *mut HewActor,
    msg_type: i32,
    data: *mut c_void,
    size: usize,
) -> bool {
    // SAFETY: same preconditions as actor_send_result_internal; we only
    // translate its error code into a boolean success/failure result.
    unsafe { actor_send_result_internal(actor, msg_type, data, size) == HewError::Ok as i32 }
}

#[cfg(not(target_arch = "wasm32"))]
#[derive(Clone, Copy)]
enum AskReplyChannelFailureCleanup {
    FreeCreatorRef,
    KeepCreatorRef,
}

#[cfg(not(target_arch = "wasm32"))]
unsafe fn submit_ask_with_reply_channel<F>(
    ch: *mut HewReplyChannel,
    failure_cleanup: AskReplyChannelFailureCleanup,
    send: F,
) -> i32
where
    F: FnOnce(*mut HewReplyChannel) -> i32,
{
    if ch.is_null() {
        // Classify the refusal before returning the raw code: with-channel
        // callers read the failure kind from `hew_actor_ask_take_last_error`.
        record_ask_error(send_err_to_ask_err(HewError::ErrOom as i32));
        return HewError::ErrOom as i32;
    }

    // Retain a sender-side reference before enqueueing so mailbox teardown and
    // successful replies consume the queued ref while the caller keeps its own.
    // DROP-SAFETY: send failure must release both references for owned ask
    // channels and only the queued retain for caller-provided channels.
    unsafe { reply_channel::hew_reply_channel_retain(ch) };

    let send_result = send(ch);
    if send_result != HewError::Ok as i32 {
        // Suspending callers surface their Err through
        // `hew_actor_ask_take_last_error`; an unwritten slot would misreport
        // the failure as `AskError::None`.
        record_ask_error(send_err_to_ask_err(send_result));
        if send_result == HewError::ErrOom as i32 {
            // Mirror `alloc_reply_buffer`: record allocation failure before the
            // error cleanup path releases the channel.
            // SAFETY: `ch` is still live until the cleanup frees below.
            unsafe { reply_channel::hew_reply_channel_mark_allocation_failed(ch) };
        }
        // SAFETY: release the queued sender-side reference retained above.
        unsafe { reply_channel::hew_reply_channel_free(ch) };
        if matches!(
            failure_cleanup,
            AskReplyChannelFailureCleanup::FreeCreatorRef
        ) {
            // SAFETY: owned ask paths must also release the creator reference.
            unsafe { reply_channel::hew_reply_channel_free(ch) };
        }
    }

    send_result
}

/// Submit an ask with a caller-owned reply channel to an actor the caller has
/// pinned (the stable-role path: `hew_supervisor_role_ask_with_channel` pins
/// the resolved incarnation).
///
/// Channel-reference discipline is identical to
/// [`hew_actor_ask_with_channel`]: the queued sender-side ref is retained here
/// and released on a failed submission; the caller-provided creator ref
/// survives failure so the caller can still free the channel.
///
/// # Safety
///
/// `data` and `ch` must satisfy [`hew_actor_ask_with_channel`]'s contract.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) unsafe fn ask_with_channel_pinned(
    pin: &live_actors::ActorPin,
    msg_type: i32,
    data: *mut c_void,
    size: usize,
    ch: *mut c_void,
) -> i32 {
    // SAFETY: `pin` keeps the actor live; channel/data follow this fn's contract.
    unsafe {
        submit_ask_with_reply_channel(
            ch.cast(),
            AskReplyChannelFailureCleanup::KeepCreatorRef,
            |ch| {
                actor_send_pinned_reply(
                    pin,
                    msg_type,
                    data,
                    size,
                    ch.cast(),
                    crate::actor_caller::local_sender(),
                )
            },
        )
    }
}

// ── Ask (request-response) ──────────────────────────────────────────────
// Native asks block on threaded reply channels; WASM asks cooperate by
// driving the single-threaded scheduler in bounded ticks.

/// Send a synchronous request and block until a reply arrives.
///
/// The reply channel pointer is **packed at the end** of the message
/// data, matching the C runtime convention:
/// `[original_data | reply_channel_ptr]`
///
/// Returns the reply value (caller must free with `buf_free`), or
/// null if no reply was produced.
///
/// # Safety
///
/// - `actor` must be a valid actor pointer.
/// - `data` must point to at least `size` readable bytes, or be null.
///
#[cfg(not(target_arch = "wasm32"))]
pub unsafe extern "C" fn hew_actor_ask(
    actor: *mut HewActor,
    msg_type: i32,
    data: *mut c_void,
    size: usize,
) -> *mut c_void {
    let ch = reply_channel::hew_reply_channel_new();

    // SAFETY: `ch` is a live reply channel owned by this ask call and the
    // closure uses the same actor/data preconditions as this function.
    let send_result = unsafe {
        submit_ask_with_reply_channel(ch, AskReplyChannelFailureCleanup::FreeCreatorRef, |ch| {
            // Send the message with the reply channel in the HewMsgNode
            // field (not packed in the data buffer).
            actor_send_result_internal_reply(
                actor,
                msg_type,
                data,
                size,
                ch.cast(),
                crate::actor_caller::local_sender(),
            )
        })
    };

    if send_result != HewError::Ok as i32 {
        return actor_ask_null(send_err_to_ask_err(send_result));
    }

    // SAFETY: ch is valid, single-reader.
    let result = unsafe { reply_channel::hew_reply_wait(ch) };

    if result.is_null() {
        // Distinguish an orphaned ask (mailbox teardown before reply) from a
        // legitimate null reply deposited by the handler.
        // SAFETY: ch is still live — we hold the caller-side reference.
        let is_orphaned = unsafe { (*ch).orphaned.load(Ordering::Acquire) };
        // SAFETY: ch was created by hew_reply_channel_new.
        unsafe { reply_channel::hew_reply_channel_free(ch) };
        if is_orphaned {
            return actor_ask_null(AskError::OrphanedAsk);
        }
        // Legitimate null reply — clear any stale error.
        actor_ask_clear();
    } else {
        // SAFETY: ch was created by hew_reply_channel_new.
        unsafe { reply_channel::hew_reply_channel_free(ch) };
        actor_ask_clear();
    }

    result
}

/// Send a message and block until the actor replies or the timeout
/// expires.
///
/// Returns the reply value, or null on timeout.
///
/// # Safety
///
/// Same requirements as [`hew_actor_ask`].
///
#[cfg(not(target_arch = "wasm32"))]
pub unsafe extern "C" fn hew_actor_ask_timeout(
    actor: *mut HewActor,
    msg_type: i32,
    data: *mut c_void,
    size: usize,
    timeout_ms: i32,
) -> *mut c_void {
    let ch = reply_channel::hew_reply_channel_new();

    // SAFETY: `ch` is a live reply channel owned by this ask call and the
    // closure uses the same actor/data preconditions as this function.
    let send_result = unsafe {
        submit_ask_with_reply_channel(ch, AskReplyChannelFailureCleanup::FreeCreatorRef, |ch| {
            actor_send_result_internal_reply(
                actor,
                msg_type,
                data,
                size,
                ch.cast(),
                crate::actor_caller::local_sender(),
            )
        })
    };

    if send_result != HewError::Ok as i32 {
        return actor_ask_null(send_err_to_ask_err(send_result));
    }

    // SAFETY: ch is valid, single-reader.
    let result = unsafe { reply_channel::hew_reply_wait_timeout(ch, timeout_ms) };

    if result.is_null() {
        // Distinguish timeout (channel not ready) from legitimate null reply or orphan.
        // SAFETY: ch is still live — we hold the caller-side reference.
        let is_ready = unsafe { reply_channel::hew_reply_channel_is_ready(ch) };
        if !is_ready {
            // Deadline elapsed before any reply arrived.
            // Mark the channel as cancelled so the late replier handles cleanup.
            // SAFETY: ch is still live while the caller-side reference is released.
            unsafe { reply_channel::hew_reply_channel_cancel(ch) };
            // SAFETY: release the caller-side reference after recording cancellation.
            unsafe { reply_channel::hew_reply_channel_free(ch) };
            return actor_ask_null(AskError::Timeout);
        }
        // Channel is ready but value is null — could be orphaned or legitimate.
        // SAFETY: ch is still live — we hold the caller-side reference.
        let is_orphaned = unsafe { (*ch).orphaned.load(Ordering::Acquire) };
        // SAFETY: ch was created by hew_reply_channel_new.
        unsafe { reply_channel::hew_reply_channel_free(ch) };
        if is_orphaned {
            return actor_ask_null(AskError::OrphanedAsk);
        }
        actor_ask_clear();
    } else {
        // Got a non-null reply — release the caller-side reference.
        // SAFETY: ch was created by hew_reply_channel_new.
        unsafe { reply_channel::hew_reply_channel_free(ch) };
        actor_ask_clear();
    }

    result
}

/// Send a message with a caller-provided reply channel.
///
/// The reply channel is packed into the message data.
/// The caller is responsible for waiting on and freeing `ch`.
///
/// # Safety
///
/// - `actor` must be a valid actor pointer.
/// - `data` must point to at least `size` readable bytes, or be null.
/// - `ch` must be a valid reply channel pointer.
///
/// Returns `0` ([`HewError::Ok`]) on success, or a negative [`HewError`] code
/// if the ask could not be submitted. Callers must handle failures explicitly
/// instead of waiting on `ch`, because no reply will ever arrive in that case.
///
#[cfg(not(target_arch = "wasm32"))]
pub unsafe extern "C" fn hew_actor_ask_with_channel(
    actor: *mut HewActor,
    msg_type: i32,
    data: *mut c_void,
    size: usize,
    ch: *mut HewReplyChannel,
) -> i32 {
    // SAFETY: `ch` is caller-provided and valid per this function's contract;
    // the closure forwards the same actor/data preconditions.
    unsafe {
        submit_ask_with_reply_channel(ch, AskReplyChannelFailureCleanup::KeepCreatorRef, |ch| {
            actor_send_result_internal_reply(
                actor,
                msg_type,
                data,
                size,
                ch.cast(),
                crate::actor_caller::local_sender(),
            )
        })
    }
}

/// Perform a blocking ask against one exact incarnation.
///
/// Pins the incarnation, packs a reply channel into the message, and waits for
/// the reply. Returns null if the incarnation is gone or the send fails.
///
/// # Safety
///
/// `data` must point to at least `size` readable bytes, or be null when `size`
/// is 0.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) unsafe fn ask_incarnation(
    target: live_actors::ActorIncarnation,
    msg_type: i32,
    data: *mut c_void,
    size: usize,
) -> *mut c_void {
    let ch = reply_channel::hew_reply_channel_new();

    // SAFETY: `ch` is a live reply channel owned by this ask call and the
    // closure preserves the same actor-ID/data preconditions.
    let send_result_code = unsafe {
        submit_ask_with_reply_channel(ch, AskReplyChannelFailureCleanup::FreeCreatorRef, |ch| {
            // The untrack-first free path cannot finalize while this pin is
            // held, and an actor that reused the slot carries a different id,
            // so a stale incarnation fails closed here instead of at a later
            // deref.
            let dispatch = |pin: &live_actors::ActorPin| {
                // SAFETY: the pin keeps the allocation valid for the closure.
                // `ch` is a live reply channel retained above. Same data/size
                // preconditions as hew_actor_ask.
                actor_send_pinned_reply(
                    pin,
                    msg_type,
                    data,
                    size,
                    ch.cast(),
                    crate::actor_caller::local_sender(),
                )
            };
            live_actors::with_live_incarnation(target, dispatch)
                .unwrap_or(HewError::ErrActorStopped as i32)
        })
    };

    if send_result_code != HewError::Ok as i32 {
        return actor_ask_null(send_err_to_ask_err(send_result_code));
    }

    let mut reply_size: usize = 0;
    // SAFETY: ch is valid and single-reader; reply_size is a valid stack pointer.
    let result = unsafe { reply_channel::hew_reply_wait_with_size(ch, &raw mut reply_size) };

    if result.is_null() {
        // SAFETY: ch is still live — we hold the caller-side reference.
        let is_orphaned = unsafe { (*ch).orphaned.load(Ordering::Acquire) };
        // SAFETY: ch was created by hew_reply_channel_new.
        unsafe { reply_channel::hew_reply_channel_free(ch) };
        if is_orphaned {
            return actor_ask_null(AskError::OrphanedAsk);
        }
        actor_ask_clear();
    } else {
        // SAFETY: ch was created by hew_reply_channel_new.
        unsafe { reply_channel::hew_reply_channel_free(ch) };
        actor_ask_clear();
    }

    result
}

/// Send a synchronous request through a stable local actor identity.
///
/// # Safety
/// `data` must be readable for `size` bytes, or null when `size` is zero.
#[cfg(not(target_arch = "wasm32"))]
pub unsafe extern "C" fn hew_local_pid_ask(
    token: crate::lifetime::local_handles::HewLocalPidId,
    msg_type: i32,
    data: *mut c_void,
    size: usize,
) -> *mut c_void {
    let Some(target) = crate::lifetime::local_handles::resolve_current_actor(token) else {
        return actor_ask_null(AskError::OrphanedAsk);
    };
    // SAFETY: the ask pins the resolved incarnation for its send phase.
    unsafe { ask_incarnation(target, msg_type, data, size) }
}

/// Submit an ask with a caller-owned reply channel through a stable identity.
///
/// # Safety
/// `data` and `ch` must satisfy [`hew_actor_ask_with_channel`]'s contract.
#[cfg(not(target_arch = "wasm32"))]
pub unsafe extern "C" fn hew_local_pid_ask_with_channel(
    token: crate::lifetime::local_handles::HewLocalPidId,
    msg_type: i32,
    data: *mut c_void,
    size: usize,
    ch: *mut c_void,
) -> i32 {
    let Some(pin) = live_actors::pin_actor(token) else {
        record_ask_error(AskError::ActorStopped);
        return HewError::ErrActorStopped as i32;
    };
    // SAFETY: actor is pinned; channel and data follow this function's contract.
    unsafe {
        submit_ask_with_reply_channel(
            ch.cast(),
            AskReplyChannelFailureCleanup::KeepCreatorRef,
            |ch| {
                actor_send_pinned_reply(
                    &pin,
                    msg_type,
                    data,
                    size,
                    ch.cast(),
                    crate::actor_caller::local_sender(),
                )
            },
        )
    }
}

// ── Trap / Error ────────────────────────────────────────────────────────

/// Publish a DOWN notification after terminal cleanup. `code` is the crash
/// code of a crashed end and is ignored for a clean one.
pub(crate) fn notify_monitors_on_death(
    actor: live_actors::ActorIncarnation,
    end: crate::internal::types::ActorEndReason,
    code: i32,
    close_fault: Option<&(i32, String)>,
) {
    crate::monitor::notify_monitors_on_end(
        actor,
        crate::monitor::TerminalMonitorReason::new(end, code),
        close_fault,
    );
}

/// Trap (panic) an actor: store an error code, close the mailbox, and
/// transition to a terminal state. If the actor has a supervisor, notify it.
///
/// The trap pins the actor first: once it closes the mailbox or publishes the
/// end, the actor's activation can finish and its owner free it while this
/// call still reads it. An actor no longer tracked has already ended, so the
/// trap does nothing.
///
/// # Safety
///
/// `actor` must be null or a live actor pointer on entry.
pub unsafe extern "C" fn hew_actor_trap(actor: *mut HewActor, error_code: i32) {
    cabi_guard!(actor.is_null());
    // SAFETY: the caller guarantees `actor` is live on entry.
    let Some(pin) = (unsafe { live_actors::pin_held_actor(actor) }) else {
        return;
    };
    // SAFETY: the pin keeps the actor live for the whole trap.
    unsafe { trap_live_actor(pin.as_ptr(), error_code) };
}

/// [`hew_actor_trap`] for a caller that already keeps the actor live for the
/// whole call: a pin, or the activation that owns it. Returns whether a crash
/// ends the actor, this one or an earlier one; false when it ended cleanly
/// first.
///
/// The crash may not be published yet. Only the activation that publishes it
/// tells the supervisor and closes the mailbox, so this takes none of their
/// locks and may be called under any other. A caller that owes a reply hands
/// it to [`crate::actor_native::NativeActor::answer_refused`].
///
/// # Safety
///
/// `actor` must stay live until this call returns.
pub(crate) unsafe fn trap_live_actor(actor: *mut HewActor, error_code: i32) -> bool {
    // A checked turn owns its coroutine frame and state borrow while running
    // or parked. Drain it before publishing a terminal crash, so a
    // supervisor cannot reclaim an incarnation with a live invocation.
    if error_code != 0 {
        // SAFETY: the caller keeps `actor` live throughout this terminal
        // request.
        if let Some(crashes) = unsafe { defer_external_trap_until_checked_drain(actor, error_code) }
        {
            return crashes;
        }
    }
    // SAFETY: the caller keeps the actor live. An external trap may race a live
    // activation, so it drains only when no scheduler frame owns the mailbox
    // consumer. Otherwise that frame observes the terminal state and performs
    // the deferred drain before releasing `dispatch_active`.
    unsafe {
        hew_actor_trap_inner(actor, error_code, TrapMailboxReclaim::IfQuiescent);
        (*actor).actor_state.load(Ordering::Acquire) == HewActorState::Crashed as i32
    }
}

/// Request a terminal crash through the native activation owner.
///
/// The same fault slot and stop latch cover computing, parked and idle turns.
/// The activation publishes the fault only after checked cancellation drains.
/// `None` when the actor's state leaves the crash to a direct trap; otherwise
/// whether a crash ends the actor.
///
/// # Safety
///
/// `actor` must be valid for the duration of this call.
unsafe fn defer_external_trap_until_checked_drain(
    actor: *mut HewActor,
    error_code: i32,
) -> Option<bool> {
    if actor.is_null() {
        return None;
    }
    // SAFETY: caller guarantees a live actor allocation.
    let a = unsafe { &*actor };
    let native = a.native.as_ref()?;
    if native.cleanup.terminal_in_progress() {
        // Cleanup runs under `Runnable` and `Running` again. A published crash
        // must not be published a second time from there.
        return a.external_trap.is_crash().then_some(true);
    }
    let state = a.actor_state.load(Ordering::Acquire);
    if state == HewActorState::Crashing as i32 {
        // The frame that took `Crashing` publishes that crash.
        return Some(true);
    }
    if ![
        HewActorState::Idle as i32,
        HewActorState::Runnable as i32,
        HewActorState::Running as i32,
        HewActorState::Suspended as i32,
        // The clean end under way closes the slot, or finds the crash in it.
        HewActorState::Stopping as i32,
        HewActorState::Constructing as i32,
    ]
    .contains(&state)
    {
        return None;
    }
    // The first request owns the diagnostic. Safepoints observe the existing
    // stop latch; only the activation owner touches its checked invocation.
    let request = native.claim_external_trap(
        &a.external_trap,
        error_code,
        a.id,
        a.spawn_serial(),
        a.dispatch.map_or(0, |dispatch| dispatch as usize),
    );
    if request == TrapRequest::Stopped {
        return Some(false);
    }
    if request != TrapRequest::Accepted {
        return Some(true);
    }
    // The mailbox stays open until the crash is published. A sender refused by
    // a closed one asks the role whether it returns, and the role does not
    // know of the crash yet.
    // SAFETY: the caller pins this actor and its mailbox.
    unsafe { mailbox::mailbox_request_stop(a.mailbox.cast()) };
    crate::actor_native::wait_graph::withdraw_for_crash(a);
    // A turn that waits in an ordinary function observes the latch itself.
    crate::turn_poll::wake_waiting_turn(a);
    if native.cancel_construction(error_code) {
        return Some(true);
    }
    // Latch then recheck: a Running turn may have parked or become idle while
    // the request was published. Queue it rather than terminalizing it here.
    loop {
        let state = a.actor_state.load(Ordering::SeqCst);
        if state != HewActorState::Idle as i32 && state != HewActorState::Suspended as i32 {
            break;
        }
        if a.actor_state
            .compare_exchange(
                state,
                HewActorState::Runnable as i32,
                Ordering::AcqRel,
                Ordering::Acquire,
            )
            .is_ok()
        {
            crate::resume::sched_enqueue(actor);
            break;
        }
    }
    Some(true)
}

/// How [`end_idle`] left an actor.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum IdleEnd {
    /// The caller moved the actor to `Stopped` and owns what follows.
    Stopped,
    /// The actor ended with the crash that waited, which is published.
    Crashed,
    /// A worker or another thread has the actor.
    Lost,
}

/// End an idle actor outside an activation. One that a crash waits for is
/// handed to a worker, whose activation publishes the crash. Once no worker
/// runs nobody can, and the actor is trapped here.
///
/// # Safety
///
/// `actor` is live.
pub(crate) unsafe fn end_idle(actor: *mut HewActor) -> IdleEnd {
    // SAFETY: forwarded from this function's contract.
    let a = unsafe { &*actor };
    match end_cleanly(&a.actor_state, &a.external_trap, HewActorState::Idle) {
        CleanEnd::Stopped => return IdleEnd::Stopped,
        CleanEnd::Lost => return IdleEnd::Lost,
        CleanEnd::CrashWaits => {}
    }
    if !crate::driver::active() && !crate::platform::executor::actor_progress_available() {
        // The slot keeps the code, which the trap reads from it.
        // SAFETY: forwarded; no activation owns an idle actor.
        unsafe { hew_actor_trap_inner(actor, 0, TrapMailboxReclaim::IfQuiescent) };
        if a.actor_state.load(Ordering::Acquire) == HewActorState::Crashed as i32 {
            return IdleEnd::Crashed;
        }
        // Its cleanup needs a turn, as after any other crash.
        return IdleEnd::Lost;
    }
    // A direct trap may have published the crash itself in between.
    if a.actor_state
        .compare_exchange(
            HewActorState::Stopping as i32,
            HewActorState::Runnable as i32,
            Ordering::AcqRel,
            Ordering::Acquire,
        )
        .is_ok()
    {
        crate::resume::sched_enqueue(actor);
    }
    IdleEnd::Lost
}

/// Consume a deferred external terminal request after its checked turn drains.
pub(crate) fn take_deferred_external_trap(a: &HewActor) -> Option<i32> {
    a.external_trap.take()
}

#[derive(Clone, Copy)]
pub(crate) enum TrapMailboxReclaim {
    /// The caller is the scheduler frame that owns the mailbox consumer.
    OwnedActivation,
    /// Drain only if no scheduler frame owns the mailbox consumer.
    IfQuiescent,
    /// Omission counterfactual used by the ownership witness.
    #[cfg(test)]
    OmitForTest,
}

/// Trap publication from the scheduler frame that owns this actor's active
/// mailbox consumer.
///
/// # Safety
///
/// `actor` must be the live actor whose activation the calling scheduler frame
/// owns.
pub(crate) unsafe fn hew_actor_trap_from_activation(actor: *mut HewActor, error_code: i32) {
    // SAFETY: forwarded contract; the caller supplies the sole-consumer proof.
    unsafe { hew_actor_trap_inner(actor, error_code, TrapMailboxReclaim::OwnedActivation) };
}

/// Put a crash on the exit-status authority BEFORE anything can observe it.
///
/// Called the moment `hew_actor_trap_inner` wins the terminal CAS, before the
/// mailbox close or queued-ask reclaim can wake another thread; a woken thread
/// that immediately calls `exit(0)` must already see the crash.
///
/// An unsupervised crash is unrecovered by construction. A supervised one gets
/// its record opened here, and the caller carries the id to the supervisor
/// notification.
fn publish_crash_fault_record(
    actor: live_actors::ActorIncarnation,
    #[cfg_attr(
        not(unix),
        expect(unused_variables, reason = "code reload is Unix only")
    )]
    dispatch: Option<HewDispatchFn>,
    terminal: i32,
    error_code: i32,
    supervisor: *mut c_void,
    supervisor_child_index: i32,
) -> crate::exit_status::FaultRecord {
    if terminal != HewActorState::Crashed as i32 {
        return crate::exit_status::FaultRecord::NONE;
    }
    if supervisor.is_null() {
        // A cancellation during a requested shutdown is expected termination,
        // not an unrecovered fault.
        let cancelled_by_shutdown = crate::fault::cancelled_by_shutdown(error_code);
        if !cancelled_by_shutdown {
            crate::crash::note_unrecovered_crash();
            #[cfg(unix)]
            crate::reload::note_unsupervised_crash(dispatch);
            crate::exit_status::record_unrecovered_actor_fault();
        }
        return crate::exit_status::FaultRecord::NONE;
    }
    let Ok(child_index) = u32::try_from(supervisor_child_index) else {
        return crate::exit_status::open_supervised_fault();
    };
    // The crash frame published the ruling and opened the record before it
    // released any caller; this finds that record, or publishes both now for
    // a crash that reached no frame.
    // SAFETY: the back-pointer was set by `hew_supervisor_add_child` and the
    // supervisor outlives the child that names it.
    unsafe { crate::supervisor::publish_crash_ruling(supervisor.cast(), child_index, actor) }
}

/// Publish a supervised crash's ruling from the frame that took `Crashing`,
/// before it releases any caller; the terminal publication finds the record
/// this opens.
///
/// # Safety
///
/// `actor` is live and owned by the calling crash frame.
pub(crate) unsafe fn publish_supervised_crash_ruling(actor: *mut HewActor) {
    // SAFETY: forwarded from this function's contract.
    let a = unsafe { &*actor };
    let Ok(index) = u32::try_from(a.supervisor_child_index) else {
        return;
    };
    if a.supervisor.is_null() {
        return;
    }
    // SAFETY: the supervisor outlives the child that names it.
    unsafe {
        crate::supervisor::publish_crash_ruling(
            a.supervisor.cast(),
            index,
            live_actors::ActorIncarnation::from_parts(a.id, a.local_pid_id),
        );
    }
}

/// Retained terminal observation, published only after native state cleanup.
#[derive(Debug)]
pub(crate) struct TerminalNotification {
    actor: live_actors::ActorIncarnation,
    terminal: i32,
    end_reason: crate::internal::types::ActorEndReason,
    error_code: i32,
    supervisor: *mut c_void,
    supervisor_child_index: i32,
    fault_record: crate::exit_status::FaultRecord,
}

// SAFETY: the terminal actor retains its supervisor until cleanup completes;
// only the unique terminal owner transfers this notice to its scheduler turn.
unsafe impl Send for TerminalNotification {}

impl TerminalNotification {
    /// The end and crash code this notification publishes.
    pub(crate) fn reason(&self) -> crate::monitor::TerminalMonitorReason {
        crate::monitor::TerminalMonitorReason::new(self.end_reason, self.error_code)
    }

    /// Publish after cleanup while the actor still retains its supervisor.
    pub(crate) unsafe fn publish_terminal_notification(self, close_fault: Option<&(i32, String)>) {
        let reason = self.reason();
        let Self {
            actor,
            terminal,
            end_reason,
            error_code,
            supervisor,
            supervisor_child_index,
            fault_record,
        } = self;
        let actor_id = actor.actor_id();
        let lifecycle_event = if terminal == HewActorState::Crashed as i32 {
            crate::tracing::SPAN_CRASH
        } else {
            crate::tracing::SPAN_STOP
        };
        crate::tracing::hew_trace_lifecycle(actor_id, lifecycle_event);

        // Test-only crash ledger (cross-node link probe): record the TERMINAL STATE so a
        // two-process link fixture can confirm a LOCAL linked actor actually crashed
        // (terminal Crashed == 5) after a cross-node link-down, surviving the actor's
        // free. Gated by HEW_LINK_PROBE so production pays nothing.
        crate::platform::host_io::record_link_probe_terminal(actor_id, terminal);

        // Propagate exit to linked actors and notify monitors.
        // Do this BEFORE notifying supervisor to ensure proper ordering.
        run_crash_teardown_order_hook(HEW_ACTOR_CRASH_TEARDOWN_BEFORE_EXIT_PROPAGATION);
        crate::link::propagate_exit_to_links(
            actor_id,
            (terminal == HewActorState::Crashed as i32).then_some(error_code),
        );
        run_crash_teardown_order_hook(HEW_ACTOR_CRASH_TEARDOWN_AFTER_EXIT_PROPAGATION);
        crate::monitor::notify_monitors_on_end(actor, reason, close_fault);

        // Notify supervisor if one exists. An actor whose supervisor index was
        // never assigned (the `-1` initial value) is not a supervised child, so
        // there is nothing to notify — the `u32` parameter makes that case a
        // conversion failure here rather than a negative index the supervisor has
        // to reinterpret.
        if !supervisor.is_null() {
            if let Ok(child_index) = u32::try_from(supervisor_child_index) {
                // The record opened at the terminal CAS counts as failing until
                // the supervisor rules, so a stopping supervisor or an early
                // shutdown leaves it failing rather than silently successful.
                let record = fault_record;
                // SAFETY: supervisor back-pointer was set by hew_supervisor_add_child.
                let notified = unsafe {
                    crate::supervisor::notify_child_actor_end_event(
                        supervisor.cast(),
                        child_index,
                        actor_id,
                        terminal,
                        end_reason,
                        error_code,
                        record.as_raw(),
                    )
                };
                if !notified {
                    // The supervisor never received the event — a null supervisor
                    // actor, or a mailbox that refused it. The record reached no
                    // authority, so it is settled here rather than left to time out
                    // in the shutdown quiesce.
                    crate::exit_status::settle_supervised_fault(
                        record,
                        crate::exit_status::FaultRuling::Unrecovered,
                    );
                }
            } else if terminal == HewActorState::Crashed as i32 {
                // A supervisor back-pointer with no usable child index names no
                // roster entry, so no supervisor can ever rule on this crash. That
                // is the same "no recovery authority" case as an unsupervised
                // crash: settle the record opened above rather than leave it open
                // forever for a supervisor that can never be reached.
                crate::exit_status::settle_supervised_fault(
                    fault_record,
                    crate::exit_status::FaultRuling::Unrecovered,
                );
            }
        }
    }
}

/// Publish the supervised ruling of a crash the actor's own activation
/// raises while the actor still admits sends, as the unwinding crash frame
/// does: the terminal state that follows refuses every sender, and a refusal
/// must find a returning role returning (spec 5.10.3). Taking `Crashing`
/// first means any terminal that follows is this crash's.
///
/// Only a crash raised under [`TrapMailboxReclaim::OwnedActivation`] is
/// published here.
///
/// # Safety
///
/// `actor` is live.
unsafe fn publish_owned_crash_ruling(
    actor: *mut HewActor,
    mailbox_reclaim: TrapMailboxReclaim,
    terminal: i32,
) {
    if !matches!(mailbox_reclaim, TrapMailboxReclaim::OwnedActivation)
        || terminal != HewActorState::Crashed as i32
    {
        return;
    }
    // SAFETY: forwarded from this function's contract.
    let a = unsafe { &*actor };
    let crashing = [HewActorState::Running, HewActorState::Stopping]
        .into_iter()
        .any(|from| {
            a.actor_state
                .compare_exchange(
                    from as i32,
                    HewActorState::Crashing as i32,
                    Ordering::AcqRel,
                    Ordering::Acquire,
                )
                .is_ok()
        });
    if crashing {
        // SAFETY: as above.
        unsafe { publish_supervised_crash_ruling(actor) };
    }
}

/// Implementation seam for [`hew_actor_trap`].
///
/// Tests use `OmitForTest` to omit only the queued-mailbox reclaim edge.
///
/// # Safety
///
/// Same contract as [`hew_actor_trap`].
pub(crate) unsafe fn hew_actor_trap_inner(
    actor: *mut HewActor,
    error_code: i32,
    mailbox_reclaim: TrapMailboxReclaim,
) {
    cabi_guard!(actor.is_null());
    // SAFETY: Caller guarantees `actor` is valid.
    let a = unsafe { &*actor };

    // A parked checked turn may already have accepted an external trap and be
    // racing a separate terminal edge while it drains. Preserve that first
    // cause if this caller wins publication before the scheduler consumes it.
    let error_code = a.external_trap.code().unwrap_or(error_code);

    // A shutdown-cancelled frame still takes `Crashed` here; whether it counts
    // as an unrecovered fault is decided in `publish_crash_fault_record`.
    let terminal = if error_code != 0 {
        HewActorState::Crashed as i32
    } else {
        HewActorState::Stopped as i32
    };

    // SAFETY: Caller guarantees `actor` is valid.
    unsafe { publish_owned_crash_ruling(actor, mailbox_reclaim, terminal) };

    // Read supervisor fields before setting terminal state to avoid a race
    // where the supervisor on another thread frees the actor between the
    // state transition and the supervisor field reads.
    let supervisor = a.supervisor;
    let supervisor_child_index = a.supervisor_child_index;
    let actor_id = a.id;

    // Claim the terminal transition before closing the mailbox. Closing first
    // lets a concurrently dispatching worker observe the closed mailbox and
    // self-stop the actor `Idle -> Stopped` without notifying the supervisor;
    // this trap would then see it already terminal and the crash notification
    // would be lost. Once terminal, the worker's settle CAS fails.
    //
    // The crash code is stored before the CAS: readers load `actor_state`
    // first and then `error_code`, so the CAS's release publishes the code to
    // every observer of the terminal state. The store sits after the
    // already-terminal check so a settled actor's reason is never overwritten.
    //
    // Two traps racing the CAS with different codes leave the last store, not
    // the winner's. Today the only external trap site passes
    // `HEW_TRAP_ACTOR_SEND_FAILED`, so the codes agree; a second site with its
    // own code would need state and code packed into one atomic claimed by a
    // single compare_exchange.
    loop {
        let current = a.actor_state.load(Ordering::Acquire);
        if current == HewActorState::Stopped as i32 || current == HewActorState::Crashed as i32 {
            return;
        }
        a.error_code.store(error_code, Ordering::Release);
        if a.actor_state
            .compare_exchange(current, terminal, Ordering::AcqRel, Ordering::Acquire)
            .is_ok()
        {
            // This terminal edge has consumed any deferred request. The
            // scheduler may now only observe its already-published terminal.
            a.external_trap
                .close(terminal == HewActorState::Crashed as i32);
            break;
        }
    }
    // A supervisor adopting this actor concurrently refuses it only once it
    // sees the terminal state; otherwise its edge is visible past this fence.
    // Read the edge again so the end reaches whichever roster committed.
    let (supervisor, supervisor_child_index) = if supervisor.is_null() {
        std::sync::atomic::fence(Ordering::SeqCst);
        (a.supervisor, a.supervisor_child_index)
    } else {
        (supervisor, supervisor_child_index)
    };

    if terminal == HewActorState::Crashed as i32 {
        crate::fault::note_actor_crash(actor_id);
    }

    let fault_record = publish_crash_fault_record(
        live_actors::ActorIncarnation::from_parts(actor_id, a.local_pid_id),
        a.dispatch,
        terminal,
        error_code,
        supervisor,
        supervisor_child_index,
    );
    let notice = TerminalNotification {
        actor: live_actors::ActorIncarnation::from_parts(actor_id, a.local_pid_id),
        terminal,
        end_reason: crate::internal::types::ActorEndReason::from_terminal(
            terminal,
            // SAFETY: the actor retains its mailbox through this terminal edge.
            unsafe { mailbox::mailbox_terminate_requested(a.mailbox.cast()) },
        ),
        error_code,
        supervisor,
        supervisor_child_index,
        fault_record,
    };
    let notice = if let Some(native) = &a.native {
        native.defer_terminal_notification(notice);
        // The supervisor has the crash now, so its callers may hear of it.
        native.tell_refused();
        None
    } else {
        Some(notice)
    };
    run_crash_teardown_order_hook(HEW_ACTOR_CRASH_TEARDOWN_BEFORE_FIRST_WAKE);

    // Close mailbox to reject new messages and wake any blocked senders. Safe
    // after the terminal CAS: sends are already rejected by the terminal state.
    let mb = a.mailbox.cast::<HewMailbox>();
    if !mb.is_null() {
        // SAFETY: mailbox is valid for actor's lifetime.
        unsafe { mailbox::mailbox_close(mb) };
    }

    // This is the last crash site that still owns a live actor and mailbox.
    // Drain BEFORE exit propagation or supervisor notification: either can
    // hand the terminal incarnation to another thread for replacement/free.
    // Returning to `scheduler::activate_actor` to reclaim would therefore read
    // through ownership that this function has already transferred.
    match mailbox_reclaim {
        TrapMailboxReclaim::OwnedActivation => {
            // SAFETY: the calling activation owns the mailbox consumer.
            unsafe { mailbox::mailbox_reclaim_queued_terminal(mb) };
        }
        TrapMailboxReclaim::IfQuiescent => {
            // Under the same terminal-reclaim lock as `ActivationOwnership`,
            // either this path sees quiescence and drains, or the activation
            // observes the terminal publication and drains before clearing
            // ownership.
            //
            // SAFETY: a true predicate proves there is no active scheduler
            // consumer. The actor remains live through the notification tail.
            unsafe {
                mailbox::mailbox_reclaim_queued_terminal_if(mb, || {
                    !a.dispatch_active.load(Ordering::Acquire)
                });
            }
        }
        #[cfg(test)]
        TrapMailboxReclaim::OmitForTest => {}
    }

    if terminal == HewActorState::Crashed as i32 {
        let scope = crate::task_scope::current_task_scope();
        if !scope.is_null() {
            // SAFETY: the task-scope lane is installed only while the scope is live.
            unsafe { crate::task_scope::checked::hew_checked_scope_cancel(scope) };
        }
    }
    if matches!(mailbox_reclaim, TrapMailboxReclaim::OwnedActivation)
        || !a.dispatch_active.load(Ordering::Acquire)
    {
        // SAFETY: the trap owns completed dispatch cleanup or observes a
        // quiescent terminal actor; the checked-frame guard retains live turns.
        unsafe { crate::actor_native::finish_native_terminal(a) };
    }

    if terminal == HewActorState::Crashed as i32 && a.native.is_none() {
        // A raw actor handed back to the runtime is freed once its crash has
        // run; one its holder still owns is left to that holder.
        // SAFETY: the crash's terminal cleanup has run, and the trap keeps the
        // actor live for the call.
        unsafe { retire_terminal_runtime_actor(a) };
    }
    if let Some(notice) = notice {
        // SAFETY: legacy terminal publication retains the same supervisor
        // lifetime through this tail as the original trap activation.
        unsafe { notice.publish_terminal_notification(None) };
    }
}

/// Return the error code stored on an actor (0 = no error).
///
/// # Safety
///
/// `actor` must be a valid pointer to a [`HewActor`].
#[no_mangle]
pub unsafe extern "C" fn hew_actor_get_error(actor: *const HewActor) -> i32 {
    cabi_guard!(actor.is_null(), 0);
    // SAFETY: Caller guarantees `actor` is valid.
    unsafe { &*actor }.error_code.load(Ordering::Acquire)
}

// ── Self (canonical context) ────────────────────────────────────────────

/// Return the actor currently installed in the canonical execution context.
///
/// Returns null if called outside of a dispatch context.
#[must_use]
pub extern "C" fn hew_actor_self() -> *mut HewActor {
    let ctx = crate::execution_context::require_current_context();
    if ctx.is_null() {
        return ptr::null_mut();
    }
    // SAFETY: a non-null canonical context points to a live context slot owned
    // by the current dispatch/scope boundary.
    unsafe { (*ctx).actor }
}

/// Return the current actor's id, or -1 outside a dispatch context.
///
/// Test-introspection probe: a linker actor reports its own id so a
/// two-process link fixture can poll its terminal state after a cross-node
/// link-down. Not part of the user surface; the compiler emits no calls to this
/// symbol. Callable from `.hew` via
/// `extern "C" { fn hew_actor_self_id() -> i64; }`.
#[no_mangle]
pub extern "C" fn hew_actor_self_id() -> i64 {
    let actor = hew_actor_self();
    if actor.is_null() {
        return -1;
    }
    #[expect(
        clippy::cast_possible_wrap,
        reason = "actor ids are a monotonic counter far below i64::MAX; the Hew side reads i64"
    )]
    // SAFETY: hew_actor_self returned a non-null live actor pointer.
    unsafe {
        (*actor).id as i64
    }
}

/// Typed payload propagated through generated LLVM cleanup landing pads to the
/// scheduler's actor-dispatch `catch_unwind` boundary.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct HewPanic {
    pub(crate) code: i32,
}

/// Whether a panic-hook invocation is the typed language unwind that the
/// current runtime boundary is about to catch.
///
/// Rust invokes the process-global panic hook before `catch_unwind`. Printing
/// the default `panicked at ...` diagnostic for this internal control-flow
/// payload makes a successfully isolated actor crash look like a process abort
/// to external runners. Ordinary Rust panics and Hew panics without a proven
/// catch boundary must retain the host's prior hook unchanged.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn is_caught_hew_panic(payload: &(dyn std::any::Any + Send)) -> bool {
    payload.is::<HewPanic>() && crate::execution_context::current_context_can_unwind()
}

/// Install the process-global filter for typed Hew language unwinds.
///
/// The filter is installed once before scheduler workers start. Its decision
/// is thread-local through [`crate::execution_context::current_context_can_unwind`],
/// so unrelated threads and lifecycle/main contexts continue through the hook
/// that was installed before the runtime initialized.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn install_hew_panic_hook() {
    static INSTALL: std::sync::Once = std::sync::Once::new();
    INSTALL.call_once(|| {
        let previous = std::panic::take_hook();
        std::panic::set_hook(Box::new(move |info| {
            if is_caught_hew_panic(info.payload()) {
                return;
            }
            previous(info);
        }));
    });
}

/// Trigger a panic in the current execution context.
///
/// On a native target this Rust-unwinds through the MIR-authored LLVM cleanup
/// edges whenever a scheduler dispatch catch boundary encloses the stack, so
/// drop obligations discharge and `#[resource]` closes run. Hardware signals
/// never use this path. On wasm32 it stamps the panic sentinel and terminates
/// the module because portable WASM EH is not enabled by the shipped target.
///
/// With no catch boundary at all - a synchronous lifecycle hook running on the
/// spawning stack - process termination is the ownership boundary and the OS
/// reclaims what is left.
///
/// This function never returns.
#[no_mangle]
pub extern "C-unwind" fn hew_panic() {
    crate::cont::abort_if_crash_cleanup_finalizer_trap("Hew panic");

    {
        // The stamp publishes the crash code to the actor the scheduler is about
        // to transition to Crashed. Outside an actor it is a no-op read of a
        // null actor lane, so it never gates the unwind decision.
        let _ = crate::trap_code::stamp_current_actor_error_code(101);
        if crate::execution_context::current_context_can_unwind() {
            crate::fault::raise_trap(101);
            std::panic::panic_any(HewPanic { code: 101 });
        }
        // No catch boundary encloses this stack, and unwinding through a frame
        // that cannot catch fails with an unwinder error instead of Hew's
        // panic status. Exit with `1`: an unrecovered panic is a fault
        // (HEW-SPEC-2026 5.8), and its text has already reached stderr.
        let _ = std::io::Write::flush(&mut std::io::stdout());
        let _ = std::io::Write::flush(&mut std::io::stderr());
        std::process::exit(1);
    }
}

/// Crash the current actor after printing a message.
///
/// # Safety
///
/// `msg` must be a valid null-terminated C string.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_panic_msg(msg: *const std::ffi::c_char) {
    if !msg.is_null() {
        // SAFETY: msg is non-null (checked above) and caller guarantees valid C string.
        let s = unsafe { std::ffi::CStr::from_ptr(msg) };
        if let Ok(text) = s.to_str() {
            if !text.is_empty() {
                eprintln!("{text}");
            }
        }
    }
    hew_panic();
}

/// Return the PID of the given actor.
///
/// # Safety
///
/// `actor` must be a valid pointer to a [`HewActor`].
pub unsafe extern "C" fn hew_actor_pid(actor: *mut HewActor) -> u64 {
    cabi_guard!(actor.is_null(), 0);
    // SAFETY: Caller guarantees `actor` is valid.
    unsafe { &*actor }.id
}

/// Return the PID of the actor currently installed in the canonical execution
/// context.
///
/// Returns `0` if called outside of a dispatch context.
#[must_use]
pub extern "C" fn hew_actor_self_pid() -> u64 {
    let actor = hew_actor_self();
    if actor.is_null() {
        return 0;
    }
    // SAFETY: The canonical context only installs valid actor pointers during dispatch.
    unsafe { &*actor }.id
}

/// Return an owned `self` value from the checked invocation, including init and start.
/// # Safety
/// `state` is the live invocation executing this actor body.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_self_token(
    state: *const crate::coro_state::HewCoroState,
) -> usize {
    cabi_guard!(state.is_null(), 0);
    // SAFETY: the generated call retains its invocation throughout this read.
    let target = unsafe { &*state }.execution().actor_turn;
    crate::lifetime::live_actors::with_live_incarnation(target, |actor| {
        usize::from(crate::lifetime::local_handles::hew_actor_handle_retain(
            actor.actor().local_pid_id,
        ))
    })
    .unwrap_or(0)
}

/// Self-stop: the currently running actor requests its own shutdown.
///
/// Closes the mailbox and CAS transitions from `Running` to `Stopping`.
/// The scheduler will handle the final transition to `Stopped` after
/// dispatch returns.
#[cfg(not(target_arch = "wasm32"))]
pub extern "C" fn hew_actor_self_stop() {
    let actor = hew_actor_self();
    if actor.is_null() {
        return;
    }
    // SAFETY: the installed actor context pins this actor for the turn.
    let a = unsafe { &*actor };
    if !a.checked_invocation.load(Ordering::Acquire).is_null() {
        // Checked turns must cancel and release their scoped work first.
        // SAFETY: this is the current, exclusively owned actor activation.
        unsafe {
            crate::actor::begin_end(actor, crate::actor_native::EndCause::Terminate);
            crate::actor_native::cancel_checked_turn(a);
        }
        return;
    }
    let mb = a.mailbox.cast::<HewMailbox>();
    if !mb.is_null() {
        // SAFETY: the mailbox belongs to this live actor.
        unsafe { mailbox::mailbox_close(mb) };
    }
    let _ = a.actor_state.compare_exchange(
        HewActorState::Running as i32,
        HewActorState::Stopping as i32,
        Ordering::AcqRel,
        Ordering::Acquire,
    );
}
