//! A `temporary` nested supervisor that gives up while its parent's stop is
//! taking it apart.
//!
//! The tree is `Root` over the `temporary` role `Inner`, with `Inner` over
//! `leaf` and no restarts to spend. `Root` stops; its teardown takes
//! `Inner`'s slot and is held there, before it claims `Inner`. `leaf` then
//! crashes, so `Inner` gives up and escalates to a parent that is stopping.
//! The role was declared to stay down, so the run must not fail.

use super::order_hooks::{self as order, Point};
use super::*;
use crate::coro_state::{self, HewCoroState};
use crate::fault::HewFault;
use crate::lifetime::local_handles::{self, HewLocalPidId};

/// The message that crashes the leaf.
const FAIL: i32 = 1;

/// The leaf's incarnations, the latest last.
static LEAVES: Mutex<Vec<HewLocalPidId>> = Mutex::new(Vec::new());

unsafe extern "C-unwind" fn leaf_dispatch(
    _ctx: *mut crate::execution_context::HewExecutionContext,
    _state: *mut c_void,
    msg_type: i32,
    _data: *mut c_void,
    _size: usize,
    _borrow_mode: i32,
) -> *mut c_void {
    if msg_type == FAIL {
        crate::actor::hew_panic();
    }
    ptr::null_mut()
}

unsafe extern "C" fn release_state(_state: *mut c_void) {}

unsafe extern "C-unwind" fn clone_state(_state: *const c_void) -> *mut c_void {
    crate::mem::buf_alloc(1)
}

/// The leaf's constructor: it builds a published native actor at once.
unsafe extern "C-unwind" fn spawn_leaf(
    owner: HewLocalPidId,
    _config: *const c_void,
    result: *mut HewLocalPidId,
    _fault: *mut *mut HewFault,
    state: *mut HewCoroState,
) -> *mut c_void {
    let mut fault = ptr::null_mut();
    let (_ready, waker) = crate::wake::blocking::Readiness::new();
    // SAFETY: the callbacks and the fresh one-byte state obey the native
    // construction ABI; the invocation lends its output slot and state, and
    // transfers one owner handle.
    unsafe {
        let construction = coro_state::hew_coro_state_new(waker.descriptor(), ptr::null_mut());
        let token = crate::actor::hew_actor_construct_native(
            crate::mem::buf_alloc(1),
            1,
            leaf_dispatch,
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
        assert_eq!(
            crate::actor::hew_actor_publish_native(
                token,
                ptr::null(),
                0,
                construction,
                &raw mut fault
            ),
            0
        );
        coro_state::hew_coro_state_free(construction);
        assert!(fault.is_null());
        LEAVES.lock_or_recover().push(token);
        *result = token;
        local_handles::hew_actor_handle_release(owner);
        coro_state::hew_coro_state_finish(state, 0);
    }
    ptr::null_mut()
}

fn role_of(
    role_kind: c_int,
    restart_policy: c_int,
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
        stop_ns: 0,
        startup_rank: 0,
        dispatch: None,
        backoff_initial_ns: 0,
        backoff_maximum_ns: 0,
    }
}

/// Build a `one_for_one` supervisor and wait for its children to start.
///
/// # Safety
/// `waker` obeys its retained descriptor contract.
unsafe fn spawn_supervisor(
    max_restarts: i64,
    children: &[HewNativeChildSpec],
    waker: *const crate::wake::HewWaker,
) -> HewLocalPidId {
    // SAFETY: the descriptors are readable for the call and no config is
    // transferred.
    unsafe {
        let op = hew_supervisor_native_spawn_new(
            STRATEGY_ONE_FOR_ONE,
            max_restarts,
            60_000_000_000,
            ptr::null_mut(),
            None,
            children.as_ptr(),
            children.len(),
            waker,
            ptr::null(),
            ptr::null(),
        );
        assert!(!op.is_null());
        // A start runs on a worker; nothing here waits on a wake.
        while hew_supervisor_native_spawn_poll(op, 0) == 0 {
            std::thread::sleep(std::time::Duration::from_millis(1));
        }
        let mut fault = ptr::null_mut();
        let token = hew_supervisor_native_spawn_take(op, &raw mut fault);
        hew_supervisor_native_spawn_free(op);
        assert!(fault.is_null(), "construction faulted");
        token
    }
}

/// `Inner`'s constructor: a supervisor over `leaf` that gives up at once.
unsafe extern "C-unwind" fn spawn_inner(
    owner: HewLocalPidId,
    _config: *const c_void,
    result: *mut HewLocalPidId,
    _fault: *mut *mut HewFault,
    state: *mut HewCoroState,
) -> *mut c_void {
    let leaf = [role_of(ROLE_KIND_ACTOR, RESTART_PERMANENT, spawn_leaf)];
    // SAFETY: the invocation lends its output slot and state, and transfers
    // one owner handle; its state's waker outlives this synchronous build.
    unsafe {
        *result = spawn_supervisor(0, &leaf, coro_state::hew_coro_state_waker(state));
        local_handles::hew_actor_handle_release(owner);
        coro_state::hew_coro_state_finish(state, 0);
    }
    ptr::null_mut()
}

#[test]
fn a_temporary_role_that_gives_up_while_its_slot_is_taken_stays_down() {
    let _rt = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::RealSchedulerForTest::install_with_workers(4);
    let _hooks = order::Reset::install();
    crate::exit_status::reset_process_exit_status();
    LEAVES.lock_or_recover().clear();
    let (_ready, waker) = crate::wake::blocking::Readiness::new();
    let roles = [role_of(
        ROLE_KIND_SUPERVISOR,
        RESTART_TEMPORARY,
        spawn_inner,
    )];
    // SAFETY: this test owns the tree until its stop, and reads only the
    // root, which the stop keeps live while it is held.
    let root = unsafe { spawn_supervisor(5, &roles, waker.descriptor()) };
    let who = local_handles::pin_current_supervisor(root)
        .expect("the root is live")
        .supervisor() as usize;
    let leaf = *LEAVES.lock_or_recover().last().expect("the leaf was built");
    let leaf_id = {
        let pin = crate::lifetime::live_actors::pin_actor(leaf).expect("the leaf is live");
        usize::try_from(pin.actor().id).expect("an actor id fits usize")
    };

    // `leaf` crashes, and its end waits to be published, before `Inner`
    // hears of the crash.
    order::hold(Point::ActorEnd, leaf_id);
    let pin = crate::lifetime::live_actors::pin_actor(leaf).expect("the leaf is live");
    // SAFETY: the pin keeps the leaf live for the send.
    unsafe { crate::actor::hew_actor_send(pin.as_ptr(), FAIL, ptr::null_mut(), 0) };
    drop(pin);
    order::wait_held(Point::ActorEnd);

    // `Root` stops, and its teardown takes `Inner`'s slot.
    order::hold(Point::NestedSlotTaken, who);
    let stop = std::thread::spawn(move || {
        let _ = stop_local_supervisor(root);
    });
    order::wait_held(Point::NestedSlotTaken);

    // `Inner` gives up and escalates while the slot is taken and unclaimed.
    order::release(Point::ActorEnd);
    order::wait_hits(Point::EscalationSent, who, 1);

    order::release(Point::NestedSlotTaken);
    stop.join().expect("the stop thread");
    crate::supervisor::lifecycle::tests::wait_for_published_stops();
    let code = crate::exit_status::final_exit_code(0);
    crate::exit_status::reset_process_exit_status();
    assert_eq!(
        code, 0,
        "the temporary role stays down without failing the run"
    );
}
