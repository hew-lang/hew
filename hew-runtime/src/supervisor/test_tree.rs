//! Small supervisor trees for the runtime's own tests, built through the
//! construction interface compiled programs use. Their children are native
//! actors without compiled state.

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

/// Give the fresh `actor` the completion a supervisor follows, and the runtime
/// its allocation, as native construction does.
///
/// # Safety
/// Nothing else reads `actor` yet.
pub(crate) unsafe fn make_native(actor: *mut HewActor) {
    // SAFETY: forwarded from this function's contract.
    unsafe {
        if (*actor).native.is_none() {
            (*actor).native = Some(crate::actor_native::NativeActor::default());
            crate::lifetime::live_actors::retain_completion_for_test(&*actor);
        }
        crate::lifetime::live_actors::mark_runtime_owned(&*actor);
    }
}

unsafe extern "C-unwind" fn clone_state(_state: *const c_void) -> *mut c_void {
    crate::mem::buf_alloc(1)
}

/// Build one published native actor with a byte of state for the constructor
/// `state` runs, as a compiled one does: the actor's first turn waits until
/// the supervisor has taken it in. `prepare` sees the actor before anyone can
/// reach it. `None` when a cancellation refused the publication, which rolls
/// the actor back.
///
/// # Safety
/// `state` is the constructor's live state, and the callbacks obey the native
/// construction ABI.
pub(crate) unsafe fn build_native(
    state: *mut HewCoroState,
    dispatch: HewDispatchFn,
    release_state: unsafe extern "C" fn(*mut c_void),
    prepare: impl FnOnce(*mut HewActor),
) -> Option<HewLocalPidId> {
    let mut fault = ptr::null_mut();
    let mut construction = std::mem::MaybeUninit::uninit();
    // SAFETY: forwarded from this function's contract; the actor is fresh and
    // this construction owns it until its publication.
    unsafe {
        crate::coro_state::hew_coro_state_init_construction(construction.as_mut_ptr(), state);
        let construction = construction.as_mut_ptr();
        let token = crate::actor::hew_actor_construct_native(
            crate::mem::buf_alloc(1),
            1,
            dispatch,
            release_state,
            clone_state,
            None,
            0,
            0,
            0,
            0,
            None,
            None,
            &raw mut fault,
            None,
            0,
            None,
            ptr::null_mut(),
            construction,
            0,
            ptr::null(),
        );
        prepare(
            crate::lifetime::live_actors::pin_actor(token)
                .expect("the fresh actor is live")
                .as_ptr(),
        );
        let refused = crate::actor::hew_actor_publish_native(
            token,
            ptr::null(),
            0,
            construction,
            &raw mut fault,
        ) != 0;
        if refused {
            crate::actor::hew_actor_abort_construction(token, construction, &raw const fault);
            crate::fault::hew_fault_drop(fault);
            local_handles::hew_actor_handle_release(token);
        }
        crate::coro_state::hew_coro_state_free(construction);
        (!refused).then_some(token)
    }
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
                $crate::supervisor::test_tree::make_native(actor);
                let token = crate::lifetime::local_handles::hew_actor_handle_retain(
                    (*actor).local_pid_id,
                );
                $crate::supervisor::test_tree::finish_construction(owner, token, result, state)
            }
        }
    };
}
pub(crate) use child_constructor;

/// A role's constructor that builds a nested supervisor over one `temporary`
/// child, which `$child` constructs.
macro_rules! nested_constructor {
    ($name:ident, $child:ident) => {
        unsafe extern "C-unwind" fn $name(
            owner: crate::lifetime::local_handles::HewLocalPidId,
            _config: *const std::ffi::c_void,
            result: *mut crate::lifetime::local_handles::HewLocalPidId,
            _fault: *mut *mut crate::fault::HewFault,
            state: *mut crate::coro_state::HewCoroState,
        ) -> *mut std::ffi::c_void {
            // SAFETY: the child's constructor never waits, and the rest is
            // this constructor's own contract.
            unsafe {
                let token = $crate::supervisor::test_tree::spawn_under(
                    true,
                    $crate::supervisor::STRATEGY_ONE_FOR_ONE,
                    1,
                    &[$crate::supervisor::test_tree::role(
                        $crate::supervisor::ROLE_KIND_ACTOR,
                        $crate::supervisor::RESTART_TEMPORARY,
                        0,
                        $child,
                    )],
                );
                $crate::supervisor::test_tree::finish_construction(owner, token, result, state)
            }
        }
    };
}
pub(crate) use nested_constructor;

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
/// minute: in the role under construction when `nested`, else on its own.
///
/// # Safety
/// The roles' constructors finish without waiting.
pub(crate) unsafe fn spawn_under(
    nested: bool,
    strategy: c_int,
    max_restarts: i64,
    roles: &[HewNativeChildSpec],
) -> HewLocalPidId {
    let mut fault: *mut HewFault = ptr::null_mut();
    let (ready, waker) = crate::wake::blocking::Readiness::new();
    // SAFETY: the descriptors are live for the call and carry no config, and
    // this host polls the operation to its end.
    let token = unsafe {
        let op = hew_supervisor_native_spawn_new(
            strategy,
            max_restarts,
            60_000_000_000,
            ptr::null_mut(),
            None,
            roles.as_ptr(),
            roles.len(),
            waker.descriptor(),
            ptr::null(),
            ptr::null(),
            c_int::from(nested),
        );
        while hew_supervisor_native_spawn_poll(op, 0) == 0 {
            ready.wait();
        }
        let token = hew_supervisor_native_spawn_take(op, &raw mut fault);
        hew_supervisor_native_spawn_free(op);
        token
    };
    assert!(fault.is_null(), "the tree starts");
    token
}

/// The stable handle of the first actor role of `sup`.
///
/// # Safety
/// `sup` is live.
pub(crate) unsafe fn first_actor_role(sup: *mut HewSupervisor) -> HewLocalPidId {
    // SAFETY: forwarded from this function's contract.
    let owner = unsafe { (*sup).local_pid_id };
    local_handles::current_supervisor_role_owner(owner, 0, local_handles::SupervisorRoleKind::Actor)
}

/// Wait for a restart delay in the tree of `sup`, and end it now. A role is
/// vacant before its delay is on the wheel.
///
/// # Safety
/// `sup` is live.
pub(crate) unsafe fn end_delays(sup: *mut HewSupervisor) {
    // SAFETY: forwarded from this function's contract.
    let book = unsafe { &(*sup).book };
    while !book.tree.has_armed() {
        std::thread::yield_now();
    }
    book.tree.end_delays(book.node);
}

/// Build and start a top-level supervisor over `roles`.
///
/// # Safety
/// The roles' constructors finish without waiting.
pub(crate) unsafe fn spawn_tree(
    strategy: c_int,
    max_restarts: i64,
    roles: &[HewNativeChildSpec],
) -> *mut HewSupervisor {
    // SAFETY: forwarded from this function's contract.
    let token = unsafe { spawn_under(false, strategy, max_restarts, roles) };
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

/// A supervisor with no roles that has not started.
pub(crate) fn unstarted() -> *mut HewSupervisor {
    lifecycle::new_supervisor(STRATEGY_ONE_FOR_ALL, 3, 60_000_000_000, None)
}
