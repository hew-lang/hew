//! A `temporary` nested supervisor that gives up while its parent's stop is
//! taking it apart.
//!
//! The tree is `Root` over the `temporary` role `Inner`, with `Inner` over
//! `leaf` and no restarts to spend. `leaf` crashes and its end is held; then
//! `Root` stops, and its teardown is held at a point of taking `Inner` apart
//! while `Inner` hears of the crash and gives up. The role was declared to
//! stay down, so in every order the run must not fail.

use super::order_hooks::{self as order, Point};
use super::*;
use crate::coro_state::{self, HewCoroState};
use crate::fault::HewFault;
use crate::lifetime::local_handles::{self, HewLocalPidId};

/// The message that crashes the leaf.
pub(super) const FAIL: i32 = 1;

/// The leaf's incarnations, the latest last.
pub(super) static LEAVES: Mutex<Vec<HewLocalPidId>> = Mutex::new(Vec::new());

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
pub(super) unsafe extern "C-unwind" fn spawn_leaf(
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

pub(super) fn role_of(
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

/// Build a supervisor and wait for its children to start.
///
/// # Safety
/// `waker` obeys its retained descriptor contract.
pub(super) unsafe fn spawn_supervisor(
    strategy: c_int,
    max_restarts: i64,
    children: &[HewNativeChildSpec],
    waker: *const crate::wake::HewWaker,
) -> HewLocalPidId {
    // SAFETY: the descriptors are readable for the call and no config is
    // transferred.
    unsafe {
        let op = hew_supervisor_native_spawn_new(
            strategy,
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
        *result = spawn_supervisor(
            STRATEGY_ONE_FOR_ONE,
            0,
            &leaf,
            coro_state::hew_coro_state_waker(state),
        );
        local_handles::hew_actor_handle_release(owner);
        coro_state::hew_coro_state_finish(state, 0);
    }
    ptr::null_mut()
}

/// Where `Root`'s teardown is held while `Inner` gives up.
#[derive(Clone, Copy)]
enum Held {
    /// `Inner`'s slot is taken and `Inner` not yet claimed: `Inner` still
    /// escalates to `Root`.
    SlotTaken,
    /// `Inner` is claimed and detached: it has no parent to escalate to.
    Detached,
}

fn a_temporary_role_that_gives_up_while_root_stops(held: Held) {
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
    // SAFETY: this test owns the tree until its stop, and reads `Inner` only
    // while `Root`'s held teardown keeps it live.
    let root = unsafe { spawn_supervisor(STRATEGY_ONE_FOR_ONE, 5, &roles, waker.descriptor()) };
    let who = local_handles::pin_current_supervisor(root)
        .expect("the root is live")
        .supervisor();
    // SAFETY: as above.
    let inner = unsafe { (*who).roster.lock_or_recover().child_supervisors[0] };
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

    // `Root` stops, and its teardown goes as far as the row's point.
    let point = match held {
        Held::SlotTaken => {
            order::hold(Point::NestedSlotTaken, who as usize);
            Point::NestedSlotTaken
        }
        Held::Detached => {
            order::hold(Point::NestedDetached, inner as usize);
            Point::NestedDetached
        }
    };
    let stop = std::thread::spawn(move || {
        let _ = stop_local_supervisor(root);
    });
    order::wait_held(point);

    // `Inner` gives up while `Root` is held.
    order::release(Point::ActorEnd);
    match held {
        Held::SlotTaken => order::wait_hits(Point::EscalationSent, who as usize, 1),
        // With no parent, nothing is sent; `Inner` has given up once it no
        // longer runs, and the claim's stop has not yet begun.
        // SAFETY: the held claim keeps `Inner` live.
        Held::Detached => unsafe {
            while (*inner).running.load(Ordering::Acquire) != 0 {
                std::thread::sleep(std::time::Duration::from_millis(1));
            }
        },
    }

    order::release(point);
    stop.join().expect("the stop thread");
    crate::supervisor::lifecycle::tests::wait_for_published_stops();
    // `Root` can end while its last activation still holds `Inner`'s
    // escalation, whose crash counts against the run until it is settled. A
    // program's end waits for that.
    crate::scheduler::quiesce_before_exit_status_read();
    let code = crate::exit_status::final_exit_code(0);
    crate::exit_status::reset_process_exit_status();
    assert_eq!(
        code, 0,
        "the temporary role stays down without failing the run"
    );
}

#[test]
fn a_temporary_role_that_gives_up_while_its_slot_is_taken_stays_down() {
    a_temporary_role_that_gives_up_while_root_stops(Held::SlotTaken);
}

#[test]
fn a_temporary_role_that_gives_up_once_detached_stays_down() {
    a_temporary_role_that_gives_up_while_root_stops(Held::Detached);
}
