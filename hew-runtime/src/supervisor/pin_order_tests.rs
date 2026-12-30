//! A pin on a nested supervisor held across the teardown that its parent's
//! restart begins: for one call, as the stall check holds one while it reads
//! the tree, and past the call, as a set member's start holds its
//! reservation.
//!
//! The tree is `Rest` (`rest_for_one`) over `before`, `Branch`, `after` and
//! `last`, with `Branch` over `leaf`. `leaf` crashes until `Branch` gives up.

use super::order_hooks::{self as order, Point};
use super::*;
use crate::coro_state::{self, HewCoroState};
use crate::fault::HewFault;
use crate::lifetime::local_handles::{self, HewLocalPidId};
use std::sync::atomic::AtomicUsize;

const BEFORE: usize = 0;
const LEAF: usize = 1;
const AFTER: usize = 2;
const BRANCH: usize = 3;
const LAST: usize = 4;

/// The message that crashes a counter.
const FAIL: i32 = 1;

/// Every incarnation built for each role, the latest last.
static BUILT: Mutex<[Vec<HewLocalPidId>; 5]> = Mutex::new([const { Vec::new() }; 5]);
/// How many counter states were released.
static RELEASED: AtomicUsize = AtomicUsize::new(0);

fn built(role: usize) -> usize {
    BUILT.lock_or_recover()[role].len()
}

fn latest(role: usize) -> HewLocalPidId {
    *BUILT.lock_or_recover()[role]
        .last()
        .expect("the role was built")
}

unsafe extern "C-unwind" fn counter_dispatch(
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

unsafe extern "C" fn release_state(_state: *mut c_void) {
    RELEASED.fetch_add(1, Ordering::AcqRel);
}

unsafe extern "C-unwind" fn clone_state(_state: *const c_void) -> *mut c_void {
    crate::mem::buf_alloc(1)
}

/// Build one published native counter, as a compiled constructor does.
fn build_counter() -> HewLocalPidId {
    let mut fault = ptr::null_mut();
    let (_ready, waker) = crate::wake::blocking::Readiness::new();
    // SAFETY: the callbacks and the fresh one-byte state obey the native
    // construction ABI, and the descriptor outlives this synchronous build.
    unsafe {
        let construction = coro_state::hew_coro_state_new(waker.descriptor(), ptr::null_mut());
        let token = crate::actor::hew_actor_construct_native(
            crate::mem::buf_alloc(1),
            1,
            counter_dispatch,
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
        token
    }
}

/// A declared actor role's constructor: it builds its counter at once.
unsafe extern "C-unwind" fn spawn_counter<const ROLE: usize>(
    owner: HewLocalPidId,
    _config: *const c_void,
    result: *mut HewLocalPidId,
    _fault: *mut *mut HewFault,
    state: *mut HewCoroState,
) -> *mut c_void {
    let token = build_counter();
    BUILT.lock_or_recover()[ROLE].push(token);
    // SAFETY: the invocation lends its output slot and state, and transfers
    // one owner handle.
    unsafe {
        *result = token;
        local_handles::hew_actor_handle_release(owner);
        coro_state::hew_coro_state_finish(state, 0);
    }
    ptr::null_mut()
}

/// A declared role, started in declaration order at `rank`.
fn role_of(role_kind: c_int, rank: u32, spawn: HewNativeChildSpawnFn) -> HewNativeChildSpec {
    HewNativeChildSpec {
        restart_policy: RESTART_PERMANENT,
        role_kind,
        spawn: Some(spawn),
        initial_count: 0,
        unbounded: 0,
        member_max: 0,
        name: ptr::null(),
        stop_ns: 0,
        startup_rank: rank,
        dispatch: None,
        backoff_initial_ns: 0,
        backoff_maximum_ns: 0,
    }
}

/// Build a supervisor and wait for its children to start.
///
/// # Safety
/// `waker` obeys its retained descriptor contract.
unsafe fn spawn_supervisor(
    strategy: c_int,
    max_restarts: i64,
    children: &[HewNativeChildSpec],
    waker: *const crate::wake::HewWaker,
    nested: bool,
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
            c_int::from(nested),
        );
        assert!(!op.is_null());
        // A counter's start runs on a worker; nothing here waits on a wake.
        while hew_supervisor_native_spawn_poll(op, 0) == 0 {
            std::thread::sleep(std::time::Duration::from_millis(1));
        }
        let mut fault = ptr::null_mut();
        let token = hew_supervisor_native_spawn_take(op, &raw mut fault);
        hew_supervisor_native_spawn_free(op);
        assert!(
            fault.is_null(),
            "strategy {strategy} construction faulted with {}",
            (*fault).code()
        );
        token
    }
}

/// The `Branch` role's constructor: a supervisor over `leaf` that gives up on
/// the second crash.
unsafe extern "C-unwind" fn spawn_branch(
    owner: HewLocalPidId,
    _config: *const c_void,
    result: *mut HewLocalPidId,
    _fault: *mut *mut HewFault,
    state: *mut HewCoroState,
) -> *mut c_void {
    let leaf = [role_of(ROLE_KIND_ACTOR, 0, spawn_counter::<LEAF>)];
    // SAFETY: the invocation lends its output slot and state, and transfers
    // one owner handle; its state's waker outlives this synchronous build.
    unsafe {
        let token = spawn_supervisor(
            STRATEGY_ONE_FOR_ONE,
            1,
            &leaf,
            coro_state::hew_coro_state_waker(state),
            true,
        );
        BUILT.lock_or_recover()[BRANCH].push(token);
        *result = token;
        local_handles::hew_actor_handle_release(owner);
        coro_state::hew_coro_state_finish(state, 0);
    }
    ptr::null_mut()
}

fn fail(actor: HewLocalPidId) {
    let pin = crate::lifetime::live_actors::pin_actor(actor).expect("the actor is live");
    // SAFETY: the pin keeps the actor live for the send.
    unsafe { crate::actor::hew_actor_send(pin.as_ptr(), FAIL, ptr::null_mut(), 0) };
}

/// Wait until `condition` holds, failing the test after 20 s.
fn wait_for(what: &str, mut condition: impl FnMut() -> bool) {
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(20);
    while !condition() {
        assert!(
            std::time::Instant::now() < deadline,
            "no {what} within 20 s"
        );
        std::thread::sleep(std::time::Duration::from_millis(1));
    }
}

/// How the pin on `Branch` is held across its teardown.
#[derive(Clone, Copy, PartialEq, Eq)]
enum PinHold {
    /// For one runtime call, as the stall check holds it.
    Call,
    /// Past the call that took it, as a set member's start holds its
    /// reservation while `init` runs.
    PastTheCall,
}

#[test]
fn a_pin_held_for_a_call_across_the_nested_teardown_leaves_the_program_moving() {
    assert!(
        pin_held_across_the_nested_teardown(PinHold::Call).while_held,
        "a teardown waiting for a pin its call releases is not a stall"
    );
}

#[test]
fn a_pin_held_past_its_call_across_the_nested_teardown_can_stall_the_program() {
    assert!(
        !pin_held_across_the_nested_teardown(PinHold::PastTheCall).while_held,
        "only program work releases a pin held past its call"
    );
}

#[test]
fn a_teardown_whose_pin_for_a_call_drained_moves_before_the_edge_is_raised() {
    assert!(
        pin_held_across_the_nested_teardown(PinHold::Call).drained,
        "the drained pins' edge is still to come"
    );
}

#[test]
fn a_teardown_whose_pin_held_past_its_call_drained_moves_before_the_edge_is_raised() {
    assert!(
        pin_held_across_the_nested_teardown(PinHold::PastTheCall).drained,
        "the drained pins' edge is still to come"
    );
}

/// Whether the program could progress with every worker asleep on
/// `Branch`'s teardown.
struct Moving {
    /// While the pin is held.
    while_held: bool,
    /// Once its release drained `Branch`'s pins, before it raised the edge.
    drained: bool,
}

/// Run the escalation with a pin on `Branch` held across the teardown that
/// the escalation's restart begins, and report whether the program can still
/// progress once every worker sleeps on that teardown: while the pin is held,
/// and once its release has drained `Branch`'s pins and not yet raised the
/// edge that says so.
fn pin_held_across_the_nested_teardown(hold: PinHold) -> Moving {
    let _rt = crate::runtime_test_guard();
    let _hooks = order::Reset::install();
    let _scheduler = crate::scheduler::RealSchedulerForTest::install_with_workers(2);
    crate::exit_status::reset_process_exit_status();
    *BUILT.lock_or_recover() = [const { Vec::new() }; 5];
    RELEASED.store(0, Ordering::Release);
    let (_ready, waker) = crate::wake::blocking::Readiness::new();
    let roles = [
        role_of(ROLE_KIND_ACTOR, 0, spawn_counter::<BEFORE>),
        role_of(ROLE_KIND_SUPERVISOR, 1, spawn_branch),
        role_of(ROLE_KIND_ACTOR, 2, spawn_counter::<AFTER>),
        role_of(ROLE_KIND_ACTOR, 3, spawn_counter::<LAST>),
    ];
    // SAFETY: this test owns the tree until it stops it.
    let moving = unsafe {
        let rest_token =
            spawn_supervisor(STRATEGY_REST_FOR_ONE, 5, &roles, waker.descriptor(), false);
        let rest = local_handles::pin_current_supervisor(rest_token)
            .expect("the root is live")
            .supervisor();
        // The stall check pins each supervisor on an armed restart's chain to
        // read its group restart. This pin on `Branch` stays held while the
        // teardown below closes `Branch`'s handles.
        let pin = local_handles::pin_current_supervisor(latest(BRANCH)).expect("Branch is live");
        let branch =
            local_handles::current_supervisor_control_for_raw(latest(BRANCH), pin.supervisor())
                .expect("Branch has a control");
        let branch_sup = pin.supervisor() as usize;
        let (call, past_the_call) = match hold {
            PinHold::Call => (Some(pin), None),
            PinHold::PastTheCall => (None, Some(pin.hold())),
        };

        // `leaf` crashes twice: `Branch` gives up and escalates, and the
        // restart `Rest` begins stops `last` and `after`, then `Branch`,
        // whose teardown closes its handles and waits for the pin.
        fail(latest(LEAF));
        wait_for("restart of leaf", || built(LEAF) == 2);
        fail(latest(LEAF));
        wait_for("idle program with Branch closing", || {
            branch.is_closing()
                && !crate::scheduler::worker_awake()
                && !crate::scheduler::has_runnable_work()
                && !crate::program_end::waking_parked()
        });

        // Every worker sleeps and the restart waits on `Branch`'s teardown,
        // which waits on the pin. Dropping it is what moves the program next.
        let while_held = crate::shutdown::can_progress();
        order::hold(Point::PinsDrained, branch_sup);
        let release = std::thread::spawn(move || drop((call, past_the_call)));
        order::wait_held(Point::PinsDrained);
        let drained = crate::shutdown::can_progress();
        order::release(Point::PinsDrained);
        release.join().expect("the release raises its edge");

        wait_for("rebuilt tree", || {
            built(BRANCH) == 2 && built(LEAF) == 3 && !crate::exit_status::has_armed_restarts()
        });
        assert_eq!(built(BEFORE), 1, "rest_for_one keeps the earlier sibling");
        assert_eq!((built(AFTER), built(LAST)), (2, 2));
        hew_supervisor_stop(rest);
        Moving {
            while_held,
            drained,
        }
    };
    local_handles::wait_for_current_supervisor_teardowns();
    let all_built = built(BEFORE) + built(LEAF) + built(AFTER) + built(LAST);
    wait_for("released counters", || {
        RELEASED.load(Ordering::Acquire) == all_built
    });
    crate::exit_status::reset_process_exit_status();
    moving
}
