//! Releases of values that the runtime gives up, on a fault's path rather than
//! from the frame that owned them.

use crate::release_walker::{held_fault, HewReleaseCursor, ReleaseDriver};

/// Release what `cursor` holds where a `close` in it may suspend.
///
/// # Safety
/// The caller transfers a cursor that has not started.
pub(crate) unsafe fn release_abandoned(cursor: *mut HewReleaseCursor) {
    let owner = crate::owned_value_budget::current_owner();
    if let Some(cleanup) = crate::actor_native::open_cleanup_queue() {
        // SAFETY: `cursor` was detached above and is exclusively owned here.
        unsafe { (*cursor).set_value_owner(owner.or_else(|| cleanup.value_owner.clone())) };
        cleanup.enqueue(cursor);
        return;
    }
    // Fallback for test or non-native unwind contexts without an open native
    // cleanup inbox: drive the detached cursor via a local `ReleaseDriver` so
    // `release_start` completes without aborting the process or leaking.
    // SAFETY: forwarded exclusive ownership.
    unsafe { release_abandoned_here(cursor, owner) };
}

/// Release what `cursor` holds before returning. A `close` never waits for an
/// event, so one that suspends has only yielded and resumes at once: nothing
/// else may run in the middle of the operation that gave the value up. Only a
/// release that waits for other work, such as a stream's last delivery, is left
/// to the actor's cleanup queue.
///
/// # Safety
/// The caller transfers a cursor that has not started.
pub(crate) unsafe fn release_abandoned_here(
    cursor: *mut HewReleaseCursor,
    owner: Option<crate::owned_value_budget::ValueOwner>,
) {
    let (readiness, waker) = crate::wake::blocking::Readiness::new();
    let mut driver = ReleaseDriver::with_value_owner(cursor, owner.clone());
    // SAFETY: a published invocation is live while its segment runs, and
    // `waker.descriptor()` stays valid until `state` is freed below.
    let state = unsafe {
        crate::coro_state::hew_coro_state_detached_cleanup(
            crate::turn_poll::published_invocation(),
            waker.descriptor(),
        )
    };
    // SAFETY: `driver` and `state` remain exclusively owned until completion.
    unsafe {
        while !driver.poll(state) {
            if readiness.take_ready() {
                continue;
            }
            if let Some(cleanup) = crate::actor_native::open_cleanup_queue() {
                let waiting = driver.take_waiting();
                if waiting.is_null() {
                    cleanup.retire_without_release();
                } else {
                    (*waiting).set_value_owner(owner.or_else(|| cleanup.value_owner.clone()));
                    cleanup.enqueue(waiting);
                    break;
                }
            }
            readiness.wait();
        }
        let fault = driver.take_fault();
        if !fault.is_null() && !held_fault((*fault).code(), fault) {
            crate::fault::hew_fault_drop(fault);
        }
        crate::coro_state::hew_coro_state_free(state);
    }
}
