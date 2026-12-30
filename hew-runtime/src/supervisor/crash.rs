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
    unsafe { teardown::drain_cancelled_native_group(sup) };
    // ROSTER-EXCLUSIVE: runtime cleanup runs after workers join and closes
    // supervisor access before traversing or dropping roster storage.
    // SAFETY: canonical cleanup still owns a live raw supervisor allocation.
    let Some(access) = (unsafe { close_supervisor_access(sup) }) else {
        set_last_error("runtime cleanup found no access control for a supervisor");
        // SAFETY: canonical cleanup still owns this live top-level root.
        unsafe { roots::hew_shutdown_register_supervisor(sup) };
        return false;
    };
    // A delayed-restart timer carries the token, not the address, so a
    // cancelled one never reaches this allocation.
    publish_supervisor_cancellation(sup);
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

    // Recursively free child supervisors. A child that cannot drain its
    // restart timer becomes an independent root before its parent Box is
    // dropped, so it never retains a dangling parent pointer.
    let mut complete = true;
    for (child_sup, _child_token, _child_spec) in take_nested_supervisor_roster(sup) {
        if !child_sup.is_null() {
            // SAFETY: child_sup is non-null (checked above), workers are joined,
            // and the parent still owns the child supervisor allocation.
            unsafe { (*child_sup).set_parent(ptr::null_mut()) };
            // SAFETY: ownership was detached above; the child either frees now
            // or re-registers itself as an independent retained root.
            complete &= unsafe { free_supervisor_resources(child_sup) };
        }
    }
    // Drop the Box — child spec Drop impls free names + init_state.
    // SAFETY: sup was allocated with Box::into_raw and is valid per caller contract.
    drop(unsafe { Box::from_raw(sup) }); // ALLOCATOR-PAIRING: GlobalAlloc
    finish_supervisor_reclamation(&access);
    complete
}
