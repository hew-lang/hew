//! Small supervisor trees for the runtime's own tests, built through the
//! construction interface compiled programs use. Their children are plain
//! actors: no compiled state, and no completion of their own.

use super::*;
use crate::coro_state::HewCoroState;
use crate::fault::HewFault;
use crate::lifetime::local_handles::{self, HewLocalPidId};

pub(crate) unsafe extern "C-unwind" fn noop_child_dispatch(
    _ctx: *mut crate::execution_context::HewExecutionContext,
    _state: *mut c_void,
    _msg_type: i32,
    _data: *mut c_void,
    _size: usize,
    _borrow_mode: i32,
) -> *mut c_void {
    ptr::null_mut()
}

/// Finish a role's construction with the occupant `token` names.
///
/// # Safety
/// The arguments are those of a running child constructor, and `token` is an
/// owned handle.
pub(crate) unsafe fn finish_construction(
    owner: HewLocalPidId,
    token: HewLocalPidId,
    result: *mut HewLocalPidId,
    state: *mut HewCoroState,
) -> *mut c_void {
    // SAFETY: the invocation lends its output slot and state, and transfers
    // one owner handle.
    unsafe {
        *result = token;
        local_handles::hew_actor_handle_release(owner);
        crate::coro_state::hew_coro_state_finish(state, 0);
    }
    ptr::null_mut()
}

/// A role's constructor around `build`, which returns a fresh plain actor.
macro_rules! child_constructor {
    ($(#[$meta:meta])* $vis:vis $name:ident, $build:expr) => {
        $(#[$meta])*
        $vis unsafe extern "C-unwind" fn $name(
            owner: crate::lifetime::local_handles::HewLocalPidId,
            _config: *const std::ffi::c_void,
            result: *mut crate::lifetime::local_handles::HewLocalPidId,
            _fault: *mut *mut crate::fault::HewFault,
            state: *mut crate::coro_state::HewCoroState,
        ) -> *mut std::ffi::c_void {
            // SAFETY: the build returns a live actor its runtime owns, and the
            // rest is the constructor's own contract.
            unsafe {
                let actor: *mut crate::actor::HewActor = $build;
                let token = crate::lifetime::local_handles::hew_actor_handle_retain(
                    (*actor).local_pid_id,
                );
                $crate::supervisor::test_tree::finish_construction(owner, token, result, state)
            }
        }
    };
}
pub(crate) use child_constructor;

child_constructor!(
    /// A child with no state whose handler does nothing.
    pub(crate) spawn_plain,
    actor::hew_actor_spawn(ptr::null_mut(), 0, Some(noop_child_dispatch))
);

/// A declared role with no delay and no stop deadline of its own.
pub(crate) fn role(
    role_kind: c_int,
    restart_policy: c_int,
    startup_rank: u32,
    spawn: HewNativeChildSpawnFn,
) -> HewNativeChildSpec {
    HewNativeChildSpec {
        restart_policy,
        role_kind,
        spawn: Some(spawn),
        initial_count: 0,
        unbounded: 0,
        member_max: 0,
        name: ptr::null(),
        stop_ns: -1,
        startup_rank,
        dispatch: Some(noop_child_dispatch),
        backoff_initial_ns: 0,
        backoff_maximum_ns: 0,
    }
}

/// Build and start a supervisor over `roles`, whose restart window is a
/// minute.
///
/// # Safety
/// The roles' constructors finish without waiting.
pub(crate) unsafe fn spawn_tree(
    strategy: c_int,
    max_restarts: i64,
    roles: &[HewNativeChildSpec],
) -> *mut HewSupervisor {
    let mut fault: *mut HewFault = ptr::null_mut();
    // SAFETY: the descriptors are live for the call and carry no config.
    let token = unsafe {
        native::native_spawn_for_test(
            strategy,
            max_restarts,
            60_000_000_000,
            ptr::null_mut(),
            None,
            roles.as_ptr(),
            roles.len(),
            &raw mut fault,
        )
    };
    assert!(fault.is_null(), "the tree starts");
    let sup = local_handles::pin_current_supervisor(token)
        .expect("the tree is live")
        .supervisor();
    local_handles::hew_actor_handle_release(token);
    sup
}

/// A started supervisor over one `temporary` plain child, with that child and
/// the supervisor's own actor.
///
/// # Safety
/// The caller owns the tree and ends it.
pub(crate) unsafe fn make_supervisor_with_child(
) -> (*mut HewSupervisor, *mut HewActor, *mut HewActor) {
    // SAFETY: the constructor never waits, and the tree is this caller's.
    unsafe {
        let sup = spawn_tree(
            STRATEGY_ONE_FOR_ONE,
            1,
            &[role(ROLE_KIND_ACTOR, RESTART_TEMPORARY, 0, spawn_plain)],
        );
        let child = (*sup).roster.lock_or_recover().children[0];
        (sup, child, (*sup).self_actor())
    }
}

/// Give `parent` the started root `child` as a further `temporary` role.
///
/// # Safety
/// Both are live and owned by the caller; `child` has no parent.
pub(crate) unsafe fn attach_nested(parent: *mut HewSupervisor, child: *mut HewSupervisor) {
    // SAFETY: forwarded from this function's contract.
    unsafe {
        let index = (*parent).roster.lock_or_recover().push_nested(
            &(*parent).book,
            ptr::null_mut(),
            HewLocalPidId::INVALID,
            None,
        );
        assert!(
            declaration::adopt_native_child(
                parent,
                index,
                ROLE_KIND_SUPERVISOR,
                (*child).local_pid_id,
            ),
            "the parent takes the nested tree"
        );
    }
}

/// A supervisor with no roles that has not started.
pub(crate) fn unstarted() -> *mut HewSupervisor {
    lifecycle::new_supervisor(STRATEGY_ONE_FOR_ALL, 3, 60_000_000_000)
}
