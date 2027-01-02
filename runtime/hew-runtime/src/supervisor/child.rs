//! Declared child lookup.
#[allow(
    clippy::wildcard_imports,
    reason = "submodule split from a single large file; re-exports its parent scope"
)]
use super::*;

/// Look up a static child by its compile-time-assigned slot index.
///
/// Non-blocking. Acquires `roster` briefly to read the slot pointer
/// and discriminator fields atomically, then releases it and returns a
/// [`ChildLookupResult`] reflecting the slot state at observation time.
///
/// Discrimination logic (in priority order):
///
/// 1. Null or invalid `sup` → `Dead(SupervisorShutdown)`.
/// 2. `cancelled || running == 0` → `Dead(SupervisorShutdown)`.
/// 3. `key >= child_count` → `Dead(UnknownSlot)` (codegen bug; fail closed).
/// 4. Slot is non-null → `Live(handle)`.
/// 5. Slot is null, the spec is spent → `Dead(BudgetExhausted)`.
/// 6. Slot is null, `next_restart_time_ns > now` → `Transient(BackoffDelay)`.
/// 7. Slot is null, otherwise → `Transient(Restarting)`.
///
/// `BudgetExhausted` names every ruling in which this supervisor will not
/// restart the role while itself staying up: restart budget, a
/// `temporary`/`transient` policy decline, or an on-crash hook answering
/// `GiveUp`. A ruling that also stops the supervisor
/// reaches `running == 0` first and reads `SupervisorShutdown`.
///
/// # Safety
///
/// `sup` must be a live supervisor.
///
/// A `Live` result's `handle` is an unpinned `*mut HewActor` valid only while that
/// incarnation runs, and freed by the restart or teardown that follows its
/// end. A caller that must outlive a restart uses
/// [`hew_local_pid_supervisor_child_get`], whose token fails closed once the
/// incarnation retires.
///
/// # C ABI
///
/// This function is part of the static-child lookup surface; its runtime-call
/// row lives in `compiler/hew-types/src/runtime_call/family_row.rs`.
#[no_mangle]
pub unsafe extern "C" fn hew_supervisor_child_get(
    sup: *mut HewSupervisor,
    key: u32,
) -> ChildLookupResult {
    if sup.is_null() {
        return ChildLookupResult::dead(ChildSlotReason::SupervisorShutdown);
    }
    child_get_from_supervisor(sup, key, ChildHandleKind::RawPointer)
}

#[derive(Clone, Copy, Debug)]
enum ChildHandleKind {
    RawPointer,
    StableLocalPid,
}

/// Resolve one static child while the supervisor allocation is known live.
///
/// Both public lookup ABIs share this discriminator authority. The stable form
/// copies the current incarnation's opaque actor token while `roster` is
/// held, so no caller can retain or dereference the child allocation after the
/// restart machinery replaces it.
fn child_get_from_supervisor(
    sup: *mut HewSupervisor,
    key: u32,
    handle_kind: ChildHandleKind,
) -> ChildLookupResult {
    // The role's ruling classifies the slot (spec 5.10.1), read under one
    // `roster` critical section with the occupant it names.
    // SAFETY: caller keeps `sup` live through the classified roster lookup.
    let roster = unsafe { &(*sup).roster }.lock_or_recover();
    // SAFETY: the same guard retains the child until its token is copied.
    let (ruling, slot) = unsafe { role::actor_slot_lookup(sup, &roster, key) };
    if ruling != role::Ruling::Live {
        return ruling.lookup();
    }
    let handle = match handle_kind {
        ChildHandleKind::RawPointer => slot,
        ChildHandleKind::StableLocalPid => {
            // SAFETY: a live occupant was read under the roster; its token is
            // immutable. Actor publication installs the token before
            // publishing the slot; an invalid token is an invariant failure
            // and must fail closed rather than exposing the allocation
            // address.
            let token = unsafe { (*slot).local_pid_id };
            if token == crate::lifetime::local_handles::HewLocalPidId::INVALID {
                return ChildLookupResult::dead(ChildSlotReason::UnknownSlot);
            }
            usize::from(token) as *mut HewActor
        }
    };
    ChildLookupResult::live(handle)
}

/// Look up a static child through a stable supervisor identity.
///
/// The returned `handle` word encodes the current child's opaque actor
/// token, never a child allocation pointer. Supervisor access is pinned for the
/// complete classified lookup; the child token is copied under `roster`.
/// A restart after return retires that exact token, so a subsequent token send
/// fails closed instead of retargeting reused storage.
#[no_mangle]
pub extern "C" fn hew_local_pid_supervisor_child_get(
    token: crate::lifetime::local_handles::HewLocalPidId,
    key: u32,
) -> ChildLookupResult {
    let Some(pin) = crate::lifetime::local_handles::pin_current_supervisor(token) else {
        return ChildLookupResult::dead(ChildSlotReason::SupervisorShutdown);
    };
    let sup = pin.supervisor();
    let result = child_get_from_supervisor(sup, key, ChildHandleKind::StableLocalPid);
    drop(pin);
    result
}
