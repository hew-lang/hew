//! Supervisor resource cleanup and top-level crash handling.
#[allow(
    clippy::wildcard_imports,
    reason = "submodule split from a single large file; re-exports its parent scope"
)]
use super::*;

/// Free a supervisor struct without stopping actors or spin-waiting.
///
/// Used during post-shutdown cleanup when worker threads are already
/// joined. Nulls the `self_actor`'s state pointer to prevent a double-free
/// in [`crate::actor::cleanup_all_actors`], then drops the Box to free
/// child spec resources via their Drop impls.
///
/// # Safety
///
/// `sup` must be a valid, non-null pointer to a `HewSupervisor`.
/// Worker threads must have been joined before calling.
///
/// Returns `false` when the supervisor has no access control to close; the
/// tree then stays registered rather than being freed unsafely.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) unsafe fn free_supervisor_resources(sup: *mut HewSupervisor) -> bool {
    // Workers have joined, so canonical cleanup exclusively owns any pending
    // constructor. Its cancellation cleanup must release retained role pins
    // before access closure can wait for those pins.
    publish_supervisor_cancellation(sup);
    // SAFETY: canonical post-worker cleanup owns this live parent and its
    // constructor.
    unsafe { teardown::drain_builder(sup) };
    // ROSTER-EXCLUSIVE: runtime cleanup runs after workers join and closes
    // supervisor access before traversing or dropping roster storage.
    // SAFETY: canonical cleanup still owns a live raw supervisor allocation.
    let Some(access) = (unsafe { close_supervisor_access(sup) }) else {
        set_last_error("runtime cleanup found no access control for a supervisor");
        // SAFETY: canonical cleanup still owns this live top-level root.
        unsafe { roots::hew_shutdown_register_supervisor(sup) };
        return false;
    };
    // SAFETY: every pin drained above; canonical cleanup now has exclusive
    // access to the supervisor allocation.
    let self_actor = unsafe { (*sup).self_actor() };
    if !self_actor.is_null() {
        // Null out state so cleanup_all_actors won't buf_free it
        // (state points to the supervisor Box, not a sized-block allocation).
        // SAFETY: self_actor is non-null (checked above) and valid for the supervisor's lifetime.
        unsafe {
            (*self_actor).state = ptr::null_mut();
            (*self_actor).state_size = 0;
        }
    }

    // Free the nested supervisors. One that cannot close its access becomes a
    // root of its own.
    let nested: Vec<_> = {
        // SAFETY: as above.
        let mut roster = unsafe { &(*sup).roster }.lock_or_recover();
        roster.nested.drain(..).collect()
    };
    let mut complete = true;
    for role in nested {
        let child = crate::lifetime::local_handles::pin_current_supervisor(role.token)
            .map(|pin| pin.supervisor());
        if let Some(child) = child {
            // SAFETY: workers are joined, and only its parent owned the child.
            complete &= unsafe { free_supervisor_resources(child) };
        }
    }
    // Drop the Box — child spec Drop impls free names + init_state.
    // SAFETY: sup was allocated with Box::into_raw and is valid per caller contract.
    drop(unsafe { Box::from_raw(sup) }); // ALLOCATOR-PAIRING: GlobalAlloc
    finish_supervisor_reclamation(&access);
    complete
}
