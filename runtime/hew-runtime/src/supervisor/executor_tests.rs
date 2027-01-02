//! Carrying out what a tree decided, against the threads it meets there: a
//! waiting sender, an `init` a worker is running, a child that ends before its
//! supervisor takes it in, and runtime cleanup.

use std::sync::atomic::{AtomicI32, AtomicUsize};
use std::sync::Barrier;

use super::order_hooks::{self as order, Point};
use super::test_tree::{
    build_native, child_constructor, finish_construction, first_actor_role, make_native,
    noop_child_dispatch, role, spawn_plain, spawn_tree, spawn_under,
};
use super::*;
use crate::actor_native::EndCause;
use crate::coro_state::{self, HewCoroState};
use crate::fault::HewFault;
use crate::lifetime::local_handles::{self, HewLocalPidId};
use crate::supervision::{Event, Request, RoleIx};

/// A restart delay that only a test ends.
const HOUR_NS: i64 = 3_600_000_000_000;
/// How often the constructor under test has run.
static BUILDS: AtomicUsize = AtomicUsize::new(0);
/// How many of its actors ran their stop hook.
static STOP_HOOKS: AtomicUsize = AtomicUsize::new(0);
/// Where a thread meets its test: once as it arrives, once to go on.
static GATE: Mutex<Option<Arc<Barrier>>> = Mutex::new(None);

fn reset() -> Arc<Barrier> {
    BUILDS.store(0, Ordering::Release);
    STOP_HOOKS.store(0, Ordering::Release);
    let gate = Arc::new(Barrier::new(2));
    *GATE.lock_or_recover() = Some(Arc::clone(&gate));
    gate
}

fn meet() {
    let gate = GATE.lock_or_recover().clone().expect("a gate");
    gate.wait();
    gate.wait();
}

fn wait_until(mut condition: impl FnMut() -> bool) {
    while !condition() {
        std::thread::sleep(std::time::Duration::from_millis(1));
    }
}

unsafe extern "C-unwind" fn count_stop_hook(_state: *mut c_void) {
    STOP_HOOKS.fetch_add(1, Ordering::AcqRel);
}

unsafe extern "C-unwind" fn meet_in_stop_hook(_state: *mut c_void) {
    meet();
}

/// An actor with a stop hook, which only an actor with state runs.
unsafe fn hooked(hook: unsafe extern "C-unwind" fn(*mut c_void)) -> *mut HewActor {
    let mut state = 0_u64;
    // SAFETY: the spawn copies the state, and the actor is fresh.
    unsafe {
        let actor = actor::hew_actor_spawn(
            (&raw mut state).cast(),
            std::mem::size_of::<u64>(),
            Some(noop_child_dispatch),
        );
        actor::hew_actor_set_terminate(actor, hook);
        actor
    }
}

unsafe extern "C" fn keep_nothing(_state: *mut c_void) {}

/// Builds a member with a stop hook the way compiled code does, so its first
/// turn waits for its supervisor.
unsafe extern "C-unwind" fn spawn_held(
    owner: HewLocalPidId,
    _config: *const c_void,
    result: *mut HewLocalPidId,
    _fault: *mut *mut HewFault,
    state: *mut HewCoroState,
) -> *mut c_void {
    // SAFETY: these are the constructor's own live arguments.
    unsafe {
        let token = build_native(state, noop_child_dispatch, keep_nothing, |actor| {
            actor::hew_actor_set_terminate(actor, count_stop_hook);
        });
        let token = token.expect("nothing cancels this build");
        finish_construction(owner, token, result, state)
    }
}

/// Whether the `init` that met the test had been cancelled by then.
static CANCELLED: AtomicBool = AtomicBool::new(false);

/// The first incarnation starts at once. Each later one meets the test in its
/// `init`, which returns an actor even when it was cancelled.
unsafe extern "C-unwind" fn spawn_meeting(
    owner: HewLocalPidId,
    _config: *const c_void,
    result: *mut HewLocalPidId,
    _fault: *mut *mut HewFault,
    state: *mut HewCoroState,
) -> *mut c_void {
    // SAFETY: these are the constructor's own live arguments.
    unsafe {
        if BUILDS.fetch_add(1, Ordering::AcqRel) > 0 {
            meet();
            CANCELLED.store(
                coro_state::hew_coro_state_is_cancelled(state) != 0,
                Ordering::Release,
            );
        }
        let actor = hooked(if MEET_IN_HOOK.load(Ordering::Acquire) {
            meet_in_stop_hook
        } else {
            count_stop_hook
        });
        make_native(actor);
        let token = local_handles::hew_actor_handle_retain((*actor).local_pid_id);
        *LAST_BUILT.lock_or_recover() = token;
        finish_construction(owner, token, result, state)
    }
}

/// Whether the actors of `spawn_meeting` meet the test in their stop hook.
static MEET_IN_HOOK: AtomicBool = AtomicBool::new(false);
static LAST_BUILT: Mutex<HewLocalPidId> = Mutex::new(HewLocalPidId::INVALID);

/// A replacement that came too late for its role is in its stop hook when its
/// supervisor tears down. How `stop` ends that supervisor cuts the hook, as it
/// would a sibling's.
fn a_late_replacements_stop_is_cut(stop: impl FnOnce(HewLocalPidId)) {
    let _rt = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::RealSchedulerForTest::install_with_workers(2);
    let gate = reset();
    MEET_IN_HOOK.store(true, Ordering::Release);
    // SAFETY: the test owns the tree until its stop.
    unsafe {
        let sup = spawn_tree(
            STRATEGY_ONE_FOR_ONE,
            5,
            &[role(ROLE_KIND_ACTOR, RESTART_PERMANENT, 0, spawn_meeting)],
        );
        let (token, end) = ((*sup).local_pid_id, Arc::clone(&(*sup).completion));
        let child = (*sup).roster.lock_or_recover().children[0];
        actor::hew_actor_trap(child, 1);
        gate.wait();
        tree::program_end();
        gate.wait();
        // The replacement's stop hook.
        gate.wait();
        let late = *LAST_BUILT.lock_or_recover();
        let (late, _) = crate::lifetime::live_actors::token_completion(late).expect("it runs");
        assert_eq!(late.cause(), Some(EndCause::Stop));
        stop(token);
        wait_until(|| late.cause() != Some(EndCause::Stop));
        gate.wait();
        wait_until(|| end.is_finished());
    }
    MEET_IN_HOOK.store(false, Ordering::Release);
    tree::resume_restarts();
    crate::exit_status::reset_process_exit_status();
}

#[test]
fn a_terminate_cuts_the_stop_of_a_replacement_no_role_took() {
    a_late_replacements_stop_is_cut(|sup| {
        hew_supervisor_stop_native(sup);
        hew_supervisor_terminate_native(sup);
    });
}

#[test]
fn a_bound_above_cuts_the_stop_of_a_replacement_no_role_took() {
    a_late_replacements_stop_is_cut(|sup| {
        // SAFETY: the supervisor above has no children and ends here.
        unsafe {
            let above = spawn_tree(STRATEGY_ONE_FOR_ONE, 1, &[]);
            let end = Arc::clone(&(*above).completion);
            let control = |sup| local_handles::current_supervisor_control(sup).expect("live");
            control(sup).inherit_stops(control((*above).local_pid_id));
            control(sup).bound_stop(1_000_000);
            hew_supervisor_stop_native(sup);
            hew_supervisor_stop(above);
            wait_until(|| end.is_finished());
        }
    });
}

/// `over` ends restarts while a worker runs a replacement's `init`, which
/// hears that it was cancelled and returns all the same. Then the actor's stop
/// hook runs, unless `over` cuts what it ends (spec 5.3).
fn a_running_init_is_cancelled(over: fn(), hooks: usize) {
    let _rt = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::RealSchedulerForTest::install_with_workers(1);
    let gate = reset();
    CANCELLED.store(false, Ordering::Release);
    // SAFETY: the test owns the tree until its stop.
    unsafe {
        let sup = spawn_tree(
            STRATEGY_ONE_FOR_ONE,
            5,
            &[role(ROLE_KIND_ACTOR, RESTART_PERMANENT, 0, spawn_meeting)],
        );
        let end = Arc::clone(&(*sup).completion);
        let child = (*sup).roster.lock_or_recover().children[0];
        actor::hew_actor_trap(child, 1);
        gate.wait();
        over();
        gate.wait();
        hew_supervisor_stop(sup);
        wait_until(|| end.is_finished());
    }
    assert!(CANCELLED.load(Ordering::Acquire), "the running init hears");
    assert_eq!(
        STOP_HOOKS.load(Ordering::Acquire),
        hooks,
        "stop hooks of a replacement nobody waits for"
    );
    tree::resume_restarts();
    crate::exit_status::reset_process_exit_status();
}

#[test]
fn the_program_end_cancels_a_running_init_and_stops_what_it_returns() {
    a_running_init_is_cancelled(tree::program_end, 1);
}

#[test]
fn the_cut_of_restarts_cancels_a_running_init_and_terminates_what_it_returns() {
    a_running_init_is_cancelled(|| tree::cut_restarts().carry_out(), 0);
}

/// The first incarnation starts at once. The second meets the test in its
/// `init`, which then fails on its own, cancelled or not.
unsafe extern "C-unwind" fn spawn_failing_after_meeting(
    owner: HewLocalPidId,
    config: *const c_void,
    result: *mut HewLocalPidId,
    fault: *mut *mut HewFault,
    state: *mut HewCoroState,
) -> *mut c_void {
    // SAFETY: these are the constructor's own live arguments.
    unsafe {
        if BUILDS.load(Ordering::Acquire) == 0 {
            return spawn_meeting(owner, config, result, fault, state);
        }
        meet();
        assert_eq!(coro_state::hew_coro_state_is_cancelled(state), 1);
        local_handles::hew_actor_handle_release(owner);
        let code = crate::internal::types::HEW_TRAP_USER_PANIC;
        *fault = crate::fault::hew_fault_new(code);
        coro_state::hew_coro_state_finish(state, code);
    }
    ptr::null_mut()
}

#[test]
fn a_crash_in_an_init_that_a_stop_cancelled_counts() {
    let _rt = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::RealSchedulerForTest::install_with_workers(1);
    let gate = reset();
    crate::exit_status::reset_process_exit_status();
    // SAFETY: the test owns the tree until its stop.
    unsafe {
        let sup = spawn_tree(
            STRATEGY_ONE_FOR_ONE,
            5,
            &[role(
                ROLE_KIND_ACTOR,
                RESTART_PERMANENT,
                0,
                spawn_failing_after_meeting,
            )],
        );
        let end = Arc::clone(&(*sup).completion);
        let child = (*sup).roster.lock_or_recover().children[0];
        // No crash so far: a permanent child that stops comes back.
        actor::begin_end(child, EndCause::Stop);
        gate.wait();
        hew_supervisor_stop(sup);
        gate.wait();
        wait_until(|| end.is_finished());
    }
    assert!(crate::exit_status::unrecovered_actor_fault());
    crate::exit_status::reset_process_exit_status();
}

/// Notes whether `main` was cancelled each time a wait for a role is woken.
struct Looks {
    tree: Arc<tree::Tree>,
    /// The tree has told its waiters of the delay. It does so after the delay
    /// is armed, and that wake is none of the wait under test.
    told: AtomicBool,
    token: usize,
    cancelled: Mutex<Vec<bool>>,
    main: crate::wake::OwnedWaker,
}

impl crate::wake::WakeTarget for Looks {
    fn owned_waker(&self) -> &crate::wake::OwnedWaker {
        &self.main
    }

    fn wake(&self) {
        if !self.told.load(Ordering::Acquire) {
            self.told.store(self.tree.has_armed(), Ordering::Release);
            return;
        }
        let token = self.token as *mut crate::cancel_token::HewCancellationToken;
        // SAFETY: the test keeps the token until nothing wakes this.
        let requested = unsafe { crate::cancel_token::hew_cancel_token_is_requested(token) };
        self.cancelled.lock_or_recover().push(requested != 0);
        self.main.wake();
    }
}

/// `main` waits for a role that a restart delay brings back, and `end` ends the
/// program. The restart is given up, so the role is gone, but `main` hears of
/// its own cancellation first: it does not run on as if its wait were over.
fn main_is_cancelled_before_its_role_is_gone(end: fn()) {
    let _rt = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::RealSchedulerForTest::install_with_workers(1);
    crate::exit_status::reset_process_exit_status();
    // SAFETY: the test owns the tree, the token and the root until they end.
    unsafe {
        let delayed = HewNativeChildSpec {
            backoff_initial_ns: HOUR_NS,
            backoff_maximum_ns: HOUR_NS,
            ..role(ROLE_KIND_ACTOR, RESTART_PERMANENT, 0, spawn_plain)
        };
        let sup = spawn_tree(STRATEGY_ONE_FOR_ONE, 5, &[delayed]);
        let finished = Arc::clone(&(*sup).completion);
        let token = crate::cancel_token::hew_cancel_token_new_child(ptr::null_mut());
        let (readiness, waker) = crate::wake::blocking::Readiness::new();
        let book = &(*sup).book;
        let tree = Arc::clone(&book.tree);
        let looks = Arc::new(Looks {
            tree: Arc::clone(&tree),
            told: AtomicBool::new(false),
            token: token as usize,
            cancelled: Mutex::default(),
            main: waker,
        });
        tree.register(&looks);
        actor::hew_actor_trap((*sup).roster.lock_or_recover().children[0], 1);
        wait_until(|| looks.told.load(Ordering::Acquire));
        let main = crate::program_end::MainRoot::enter(token, &readiness).expect("main");
        std::thread::scope(|scope| {
            scope.spawn(|| {
                crate::program_end::tests::await_main_parked();
                end();
            });
            main.park(&readiness);
        });
        let seen = looks.cancelled.lock_or_recover().clone();
        assert!(!seen.is_empty(), "the end of the restart is told");
        assert!(seen.iter().all(|cancelled| *cancelled), "{seen:?}");
        main.finish(true);
        hew_supervisor_stop(sup);
        wait_until(|| finished.is_finished());
        crate::cancel_token::hew_cancel_token_release(token);
    }
    tree::resume_restarts();
    crate::program_end::finish_root();
    crate::program_end::reset();
    crate::exit_status::reset_process_exit_status();
}

#[test]
fn a_stall_cancels_main_before_the_role_it_waits_for_is_gone() {
    main_is_cancelled_before_its_role_is_gone(|| {
        let _ = crate::program_end::recover_stall(|| true);
    });
}

#[test]
fn a_deadline_cancels_main_before_the_role_it_waits_for_is_gone() {
    main_is_cancelled_before_its_role_is_gone(|| {
        crate::program_end::tests::claim_for_test();
        crate::program_end::run_cut();
    });
}

/// The first incarnation starts; every later `init` faults.
unsafe extern "C-unwind" fn spawn_once(
    owner: HewLocalPidId,
    config: *const c_void,
    result: *mut HewLocalPidId,
    fault: *mut *mut HewFault,
    state: *mut HewCoroState,
) -> *mut c_void {
    // SAFETY: these are the constructor's own live arguments.
    unsafe {
        if BUILDS.fetch_add(1, Ordering::AcqRel) == 0 {
            return spawn_plain(owner, config, result, fault, state);
        }
        *fault = crate::fault::hew_fault_new(1);
        local_handles::hew_actor_handle_release(owner);
        coro_state::hew_coro_state_finish(state, 1);
    }
    ptr::null_mut()
}

/// A replacement whose `init` faults is a crash of its role, also when no
/// crash led to the restart: a stop that finds it unanswered fails the program.
#[test]
fn an_init_fault_after_a_requested_stop_is_a_crash() {
    let _rt = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::RealSchedulerForTest::install_with_workers(1);
    reset();
    crate::exit_status::reset_process_exit_status();
    // SAFETY: the test owns the tree until its stop.
    unsafe {
        let faulting = HewNativeChildSpec {
            backoff_initial_ns: HOUR_NS,
            backoff_maximum_ns: HOUR_NS,
            ..role(ROLE_KIND_ACTOR, RESTART_PERMANENT, 0, spawn_once)
        };
        let sup = spawn_tree(STRATEGY_ONE_FOR_ONE, 5, &[faulting]);
        let end = Arc::clone(&(*sup).completion);
        let book = &(*sup).book;
        let child = RoleIx((*sup).roster.lock_or_recover().child_specs[0].identity);
        let role = hew_supervisor_native_role_owner((*sup).local_pid_id, 0, false);
        crate::actor_native::hew_actor_stop_native(role);
        wait_until(|| {
            book.tree.ruling(book.node, child)
                == crate::supervision::Ruling::Returning { delayed: true }
        });
        assert_eq!(BUILDS.load(Ordering::Acquire), 2);
        hew_supervisor_stop(sup);
        wait_until(|| end.is_finished());
    }
    assert!(crate::exit_status::unrecovered_actor_fault());
    crate::exit_status::reset_process_exit_status();
}

/// `restarted` reads a role that runs until a sibling's delay ends, and the
/// delay ends before it asks what the role waits for.
#[test]
fn a_restart_wait_sees_a_group_restart_that_begins_while_it_reads() {
    let _rt = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::RealSchedulerForTest::install_with_workers(2);
    let _hooks = order::Reset::install();
    let (_ready, waker) = crate::wake::blocking::Readiness::new();
    crate::exit_status::reset_process_exit_status();
    // SAFETY: the test owns the tree until its stop.
    unsafe {
        let failing = HewNativeChildSpec {
            backoff_initial_ns: HOUR_NS,
            backoff_maximum_ns: HOUR_NS,
            ..role(ROLE_KIND_ACTOR, RESTART_PERMANENT, 0, spawn_plain)
        };
        let sibling = role(ROLE_KIND_ACTOR, RESTART_PERMANENT, 1, spawn_plain);
        let sup = spawn_tree(STRATEGY_ONE_FOR_ALL, 5, &[failing, sibling]);
        let end = Arc::clone(&(*sup).completion);
        let token = (*sup).local_pid_id;
        let book = &(*sup).book;
        let (failed, crashing) = {
            let roster = (*sup).roster.lock_or_recover();
            (RoleIx(roster.child_specs[0].identity), roster.children[0])
        };
        actor::hew_actor_trap(crashing, 1);
        wait_until(|| {
            book.tree.ruling(book.node, failed)
                == crate::supervision::Ruling::Returning { delayed: true }
                && book.tree.has_armed()
                && nothing_moves()
        });
        order::hold(Point::RoleRead, token.as_usize());
        order::hold(Point::Constructing, sup as usize);
        let wait = role::restart_wait(token, role_book::Slot::actor(1), waker.descriptor());
        let shared = wait as usize;
        let polled = std::thread::spawn(move || {
            hew_supervisor_native_restart_wait_poll(shared as *const HewNativeRestartWait)
        });
        order::wait_held(Point::RoleRead);
        book.tree.end_delays(book.node);
        order::wait_held(Point::Constructing);
        order::release(Point::RoleRead);
        assert_eq!(polled.join().unwrap(), 0, "the role is being replaced");
        order::release(Point::Constructing);
        wait_until(|| hew_supervisor_native_restart_wait_poll(wait) == 1);
        hew_supervisor_native_restart_wait_free(wait);
        hew_supervisor_stop(sup);
        wait_until(|| end.is_finished());
    }
    crate::exit_status::reset_process_exit_status();
}

/// An observer finds a role's child, which is freed before the observer can hold
/// it. However often that happens, it observes the child the role holds then.
#[test]
fn an_observer_keeps_up_with_children_freed_as_it_looks() {
    use crate::lifetime::live_actors::pin_incarnation;
    let _rt = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::RealSchedulerForTest::install_with_workers(2);
    let _hooks = order::Reset::install();
    crate::exit_status::reset_process_exit_status();
    // SAFETY: the test owns the tree until its stop.
    unsafe {
        let child = role(ROLE_KIND_ACTOR, RESTART_PERMANENT, 0, spawn_plain);
        let sup = spawn_tree(STRATEGY_ONE_FOR_ONE, 5, &[child]);
        let end = Arc::clone(&(*sup).completion);
        let token = first_actor_role(sup);
        let holds = || match current_actor_role(token) {
            RoleOccupant::Occupied(actor) => Some(actor),
            RoleOccupant::Vacant(_) => None,
        };
        let hold_at = |actor: crate::lifetime::live_actors::ActorIncarnation| {
            order::hold(
                Point::RoleObserved,
                usize::try_from(actor.actor_id()).unwrap(),
            );
        };
        let mut found = holds().expect("the first child");
        hold_at(found);
        let observer = std::thread::spawn(move || {
            role::pin_current_actor_role(token).map(|(actor, _pin)| actor)
        });
        for _ in 0..3 {
            order::wait_held(Point::RoleObserved);
            let ended = found;
            {
                let pin = pin_incarnation(ended).expect("a live child");
                actor::hew_actor_trap(pin.as_ptr(), 1);
            }
            wait_until(|| pin_incarnation(ended).is_none());
            wait_until(|| holds().is_some_and(|now| now != ended));
            found = holds().expect("its replacement");
            hold_at(found);
        }
        order::wait_held(Point::RoleObserved);
        order::release(Point::RoleObserved);
        assert_eq!(observer.join().unwrap(), Ok(found));
        hew_supervisor_stop(sup);
        wait_until(|| end.is_finished());
    }
    crate::exit_status::reset_process_exit_status();
}

/// Whether every turn is over, and every order carried out.
fn nothing_moves() -> bool {
    !tree::orders_under_way(false) && crate::scheduler::drain_is_idle()
}

/// Whether the program goes on: it neither ends nor looks stalled.
fn goes_on() -> bool {
    crate::shutdown::work_remains()
        && crate::shutdown::can_progress()
        // A program with a `#[background]` actor looks for its work here.
        && crate::program_end::foreground_work_remains()
}

/// A tree over `roles` in a program that does nothing else.
fn with_idle_tree(roles: &[HewNativeChildSpec], test: impl FnOnce(*mut HewSupervisor)) {
    with_idle_tree_under(STRATEGY_ONE_FOR_ONE, roles, test);
}

fn with_idle_tree_under(
    strategy: c_int,
    roles: &[HewNativeChildSpec],
    test: impl FnOnce(*mut HewSupervisor),
) {
    let _rt = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::RealSchedulerForTest::install_with_workers(2);
    let _hooks = order::Reset::install();
    crate::exit_status::reset_process_exit_status();
    // SAFETY: the test owns the tree until its stop.
    unsafe {
        let sup = spawn_tree(strategy, 5, roles);
        let end = Arc::clone(&(*sup).completion);
        wait_until(|| !crate::shutdown::work_remains());
        test(sup);
        wait_until(|| !crate::shutdown::work_remains());
        hew_supervisor_stop(sup);
        wait_until(|| end.is_finished());
    }
    crate::exit_status::reset_process_exit_status();
}

/// A child that waits out a delay before it returns.
fn delayed_child(restart: c_int) -> HewNativeChildSpec {
    HewNativeChildSpec {
        backoff_initial_ns: HOUR_NS,
        backoff_maximum_ns: HOUR_NS,
        ..role(ROLE_KIND_ACTOR, restart, 0, spawn_plain)
    }
}

/// The child in the first role of `sup`.
fn first_child(sup: *mut HewSupervisor) -> crate::lifetime::live_actors::ActorIncarnation {
    // SAFETY: the test keeps the tree live.
    match current_actor_role(unsafe { first_actor_role(sup) }) {
        RoleOccupant::Occupied(actor) => actor,
        RoleOccupant::Vacant(_) => panic!("the child runs"),
    }
}

fn crash(actor: crate::lifetime::live_actors::ActorIncarnation) {
    let pin = crate::lifetime::live_actors::pin_incarnation(actor).expect("a live child");
    // SAFETY: the pin keeps the child live.
    unsafe { actor::hew_actor_trap(pin.as_ptr(), 1) };
}

/// A child crashed and its supervisor has yet to hear of its end.
#[test]
fn a_crash_is_work_until_its_supervisor_rules() {
    with_idle_tree(
        &[role(ROLE_KIND_ACTOR, RESTART_PERMANENT, 0, spawn_plain)],
        |sup| {
            let child = first_child(sup);
            order::hold(Point::ActorEnd, usize::try_from(child.actor_id()).unwrap());
            crash(child);
            order::wait_held(Point::ActorEnd);
            assert!(goes_on());
            order::release(Point::ActorEnd);
        },
    );
}

const FAIL: i32 = 1;
const WATCH: i32 = 3;

/// Meets the test in every turn. It crashes in the one for [`FAIL`], and waits
/// for the shutdown in the one for [`WATCH`].
unsafe extern "C-unwind" fn meeting_dispatch(
    _context: *mut crate::execution_context::HewExecutionContext,
    _state: *mut c_void,
    message: i32,
    _data: *mut c_void,
    _size: usize,
    _borrow_mode: i32,
) -> *mut c_void {
    if message == WATCH {
        let observer = crate::program_end::observe_close(|| {});
        crate::turn_wait::mark_waiting(Some(crate::turn_poll::test_wait_signal()));
        meet();
        crate::turn_wait::mark_waiting(None);
        drop(observer);
        return ptr::null_mut();
    }
    meet();
    if message == FAIL {
        actor::hew_panic();
    }
    ptr::null_mut()
}

/// Every replacement meets the test in its `init`, where it sends itself a
/// message.
unsafe extern "C-unwind" fn spawn_self_starting(
    owner: HewLocalPidId,
    _config: *const c_void,
    result: *mut HewLocalPidId,
    _fault: *mut *mut HewFault,
    state: *mut HewCoroState,
) -> *mut c_void {
    // SAFETY: these are the constructor's own live arguments, and the actor is
    // fresh.
    unsafe {
        let token = build_native(state, meeting_dispatch, keep_nothing, |actor| {
            if BUILDS.fetch_add(1, Ordering::AcqRel) > 0 {
                meet();
                actor::hew_actor_send(actor, FAIL + 1, ptr::null_mut(), 0);
            }
        });
        let token = token.expect("nothing cancels this build");
        finish_construction(owner, token, result, state)
    }
}

/// A child crashes after a shutdown request reached the supervisors and before
/// the request has closed admission: its restart runs as usual.
#[test]
fn a_restart_that_begins_as_a_shutdown_closes_admission_runs() {
    reset();
    with_idle_tree(
        &[role(ROLE_KIND_ACTOR, RESTART_PERMANENT, 0, spawn_plain)],
        |sup| {
            let child = first_child(sup);
            order::hold(Point::AdmissionClosing, 0);
            order::hold(Point::Constructing, sup as usize);
            let request = std::thread::spawn(|| {
                crate::program_end::request(crate::program_end::Origin::Program, None);
            });
            order::wait_held(Point::AdmissionClosing);
            crash(child);
            order::wait_held(Point::Constructing);
            order::release(Point::AdmissionClosing);
            request.join().unwrap();
            order::release(Point::Constructing);
            wait_until(nothing_moves);
            // SAFETY: the test keeps the tree live.
            let now = unsafe { (*sup).roster.lock_or_recover().children[0] };
            assert!(!now.is_null(), "the replacement runs");
        },
    );
    crate::program_end::reset();
}

/// A child's turn crashes, and its supervisor restarts it after a delay. The
/// test stops a thread at each step between the message that fails and the
/// replacement's first turn.
#[test]
fn a_crash_is_work_at_every_step_to_the_replacements_first_turn() {
    let gate = reset();
    let child = HewNativeChildSpec {
        spawn: Some(spawn_self_starting),
        ..delayed_child(RESTART_PERMANENT)
    };
    with_idle_tree(&[child], |sup| {
        let meets = |step: &str| {
            gate.wait();
            assert!(goes_on(), "{step}");
            gate.wait();
        };
        let passes = |point: Point| {
            order::wait_held(point);
            assert!(goes_on(), "{point:?}");
            order::release(point);
        };
        let child = first_child(sup);
        let id = usize::try_from(child.actor_id()).unwrap();
        // SAFETY: the test keeps the tree live.
        let (token, book) = unsafe { ((*sup).local_pid_id.as_usize(), &(*sup).book) };
        for (point, who) in [
            (Point::TurnCrashed, id),
            (Point::ActorEnd, id),
            (Point::DelayArming, token),
            (Point::TurnOver, id),
            (Point::RestartDecided, token),
            (Point::Constructing, sup as usize),
            (Point::Replaced, sup as usize),
        ] {
            order::hold(point, who);
        }
        let pin = crate::lifetime::live_actors::pin_incarnation(child).expect("a live child");
        // SAFETY: the pin keeps the child live.
        unsafe { actor::hew_actor_send(pin.as_ptr(), FAIL, ptr::null_mut(), 0) };
        drop(pin);
        meets("its turn");
        passes(Point::TurnCrashed);
        passes(Point::ActorEnd);
        passes(Point::DelayArming);
        passes(Point::TurnOver);
        wait_until(|| book.tree.has_armed() && nothing_moves());
        assert!(goes_on(), "its delay");
        let at = sup as usize;
        let timer = std::thread::spawn(move || {
            // SAFETY: as above.
            unsafe { super::test_tree::end_delays(at as *mut HewSupervisor) };
        });
        passes(Point::RestartDecided);
        passes(Point::Constructing);
        meets("its replacement's init");
        passes(Point::Replaced);
        meets("its replacement's first turn");
        timer.join().unwrap();
    });
}

/// A look for ordinary work finds no restart while a child is in its turn.
/// Before it looks at the actors, the child crashes and is gone, and its
/// restart waits out a delay.
#[test]
fn a_turn_that_becomes_a_restart_is_not_overlooked() {
    let gate = reset();
    let child = HewNativeChildSpec {
        spawn: Some(spawn_self_starting),
        ..delayed_child(RESTART_PERMANENT)
    };
    with_idle_tree(&[child], |sup| {
        let child = first_child(sup);
        let pin = crate::lifetime::live_actors::pin_incarnation(child).expect("a live child");
        // SAFETY: the pin keeps the child live.
        unsafe { actor::hew_actor_send(pin.as_ptr(), FAIL, ptr::null_mut(), 0) };
        drop(pin);
        gate.wait();
        order::hold(Point::TurnsSought, 0);
        let look = std::thread::spawn(crate::program_end::foreground_work_remains);
        order::wait_held(Point::TurnsSought);
        gate.wait();
        // SAFETY: the test keeps the tree live.
        let book = unsafe { &(*sup).book };
        wait_until(|| book.tree.has_armed() && nothing_moves());
        order::release(Point::TurnsSought);
        assert!(look.join().unwrap(), "the child waits to return");
        let at = sup as usize;
        // SAFETY: as above.
        unsafe { super::test_tree::end_delays(at as *mut HewSupervisor) };
        gate.wait();
        gate.wait();
        gate.wait();
        gate.wait();
    });
}

/// An actor without a supervisor crashed, and its observers have yet to hear.
#[test]
fn an_unsupervised_crash_is_work_until_it_is_published() {
    with_idle_tree(&[], |_| {
        // SAFETY: the fresh actor is live until its end is released.
        let actor = unsafe {
            let actor = actor::hew_actor_spawn(ptr::null_mut(), 0, Some(noop_child_dispatch));
            make_native(actor);
            actor
        };
        // SAFETY: as above.
        order::hold(
            Point::ActorEnd,
            usize::try_from(unsafe { (*actor).id }).unwrap(),
        );
        // SAFETY: as above.
        unsafe { actor::hew_actor_trap(actor, 1) };
        order::wait_held(Point::ActorEnd);
        assert!(goes_on());
        order::release(Point::ActorEnd);
    });
}

/// Runs `test` with an actor without a supervisor that meets the test in its
/// one turn, for `message`, and with the actor's id.
fn with_actor_in_its_turn(message: i32, test: impl FnOnce(&Barrier, *mut HewActor, usize)) {
    let gate = reset();
    with_idle_tree(&[], |_| {
        // SAFETY: the fresh actor is live until the test lets it end.
        unsafe {
            let actor = actor::hew_actor_spawn(ptr::null_mut(), 0, Some(meeting_dispatch));
            make_native(actor);
            let id = usize::try_from((*actor).id).unwrap();
            actor::hew_actor_send(actor, message, ptr::null_mut(), 0);
            gate.wait();
            test(&gate, actor, id);
        }
    });
}

/// An actor crashed and has cleanup to run, which goes back to the scheduler.
/// The look reads the actor's turn before that and its end after it.
#[test]
fn a_crash_is_work_while_its_cleanup_is_queued() {
    with_actor_in_its_turn(FAIL, |gate, actor, id| {
        // SAFETY: the actor lives until its cleanup ends, which waits for this
        // owner.
        let actor = unsafe { &*actor };
        let cleanup = &actor.native.as_ref().unwrap().cleanup;
        assert!(cleanup.register());
        order::hold(Point::TurnCrashed, id);
        order::hold(Point::TurnSought, id);
        order::hold(Point::CleanupQueueing, id);
        gate.wait();
        order::wait_held(Point::TurnCrashed);
        let look = std::thread::spawn(crate::program_end::foreground_work_remains);
        order::wait_held(Point::TurnSought);
        order::release(Point::TurnCrashed);
        order::wait_held(Point::CleanupQueueing);
        order::release(Point::TurnSought);
        assert!(look.join().unwrap(), "its end is yet to be published");
        cleanup.retire_without_release();
        order::release(Point::CleanupQueueing);
    });
}

/// An actor that was asked to stop in its last turn is idle for a moment before
/// its worker sees the request.
#[test]
fn a_stop_is_work_before_the_worker_sees_it() {
    with_actor_in_its_turn(FAIL + 1, |gate, actor, id| {
        order::hold(Point::TurnSettled, id);
        // SAFETY: the actor is in its turn.
        unsafe { actor::hew_actor_stop(actor) };
        gate.wait();
        order::wait_held(Point::TurnSettled);
        assert!(crate::program_end::foreground_work_remains());
        order::release(Point::TurnSettled);
    });
}

/// A turn that only waits for the shutdown holds no program. Once its actor is
/// terminated it is about to unwind, and the actor's end is still to come.
#[test]
fn a_turn_that_waits_for_the_shutdown_is_work_once_it_is_cut() {
    with_actor_in_its_turn(WATCH, |gate, actor, _| {
        let holds = crate::program_end::foreground_work_remains;
        assert!(!holds());
        // SAFETY: the actor is in its turn.
        unsafe { actor::hew_actor_stop(actor) };
        assert!(!holds(), "a stop lets the turn finish");
        // SAFETY: as above.
        unsafe { actor::hew_actor_terminate(actor) };
        assert!(holds());
        gate.wait();
    });
}

/// The actor `pass_on` sends to.
static RECEIVER: std::sync::atomic::AtomicPtr<HewActor> =
    std::sync::atomic::AtomicPtr::new(ptr::null_mut());

unsafe extern "C-unwind" fn pass_on(
    _context: *mut crate::execution_context::HewExecutionContext,
    _state: *mut c_void,
    _message: i32,
    _data: *mut c_void,
    _size: usize,
    _borrow_mode: i32,
) -> *mut c_void {
    // SAFETY: the test keeps the receiver live.
    unsafe { actor::hew_actor_send(RECEIVER.load(Ordering::Acquire), 1, ptr::null_mut(), 0) };
    ptr::null_mut()
}

/// A turn sends the program's last message, which is in the mailbox while no
/// queue holds its receiver yet.
#[test]
fn a_message_is_work_between_two_mailboxes() {
    with_idle_tree(&[], |_| {
        // SAFETY: both actors live until runtime cleanup.
        unsafe {
            let receiver = actor::hew_actor_spawn(ptr::null_mut(), 0, Some(noop_child_dispatch));
            let sender = actor::hew_actor_spawn(ptr::null_mut(), 0, Some(pass_on));
            RECEIVER.store(receiver, Ordering::Release);
            let (hook, entered, release) =
                crate::scheduler::SchedulerQueueHandoffHookGuard::install_enqueue_pre_publish(
                    (*receiver).id,
                );
            actor::hew_actor_send(sender, 1, ptr::null_mut(), 0);
            entered.wait();
            assert!(goes_on());
            release.wait();
            drop(hook);
        }
    });
}

/// A restart is to wait out a delay that is not on the wheel yet, and then the
/// delay is over and nobody was asked for the build yet. `end` ends the child.
fn a_delay_is_work_at_both_ends(
    restart: c_int,
    end: fn(crate::lifetime::live_actors::ActorIncarnation),
) {
    with_idle_tree(&[delayed_child(restart)], |sup| {
        // SAFETY: the test keeps the tree live.
        let token = unsafe { (*sup).local_pid_id }.as_usize();
        order::hold(Point::DelayArming, token);
        end(first_child(sup));
        order::wait_held(Point::DelayArming);
        assert!(goes_on());
        order::release(Point::DelayArming);
        order::hold(Point::Constructing, sup as usize);
        let sup = sup as usize;
        let timer = std::thread::spawn(move || {
            // SAFETY: as above.
            unsafe { super::test_tree::end_delays(sup as *mut HewSupervisor) };
        });
        order::wait_held(Point::Constructing);
        assert!(goes_on());
        order::release(Point::Constructing);
        timer.join().unwrap();
    });
}

/// A `#[background]` child's crash, delay and restart are no work at any step
/// (HEW-SPEC-2026 §5.9.1), unless the restart takes another child with it.
#[test]
fn a_background_restart_is_no_work_unless_it_takes_another_child() {
    for (strategy, holds) in [(STRATEGY_ONE_FOR_ONE, false), (STRATEGY_ONE_FOR_ALL, true)] {
        let plain = role(ROLE_KIND_ACTOR, RESTART_PERMANENT, 1, spawn_plain);
        let background = HewNativeChildSpec {
            dispatch: Some(background_dispatch),
            ..delayed_child(RESTART_PERMANENT)
        };
        crate::actor_names::register_background_addr(background_dispatch as *const () as usize);
        with_idle_tree_under(strategy, &[background, plain], |sup| {
            // SAFETY: the test keeps the tree live.
            let token = unsafe { (*sup).local_pid_id }.as_usize();
            let foreground = crate::supervisor::orders_issued(true);
            order::hold(Point::DelayArming, token);
            crash(first_child(sup));
            order::wait_held(Point::DelayArming);
            assert!(!crate::supervisor::orders_under_way(true));
            order::release(Point::DelayArming);
            // SAFETY: as above.
            let book = unsafe { &(*sup).book };
            wait_until(|| book.tree.has_armed() && nothing_moves());
            assert!(!crate::program_end::foreground_work_remains());
            assert_eq!(crate::supervisor::orders_issued(true), foreground);
            order::hold(Point::Constructing, sup as usize);
            let sup = sup as usize;
            let timer = std::thread::spawn(move || {
                // SAFETY: as above.
                unsafe { super::test_tree::end_delays(sup as *mut HewSupervisor) };
            });
            order::wait_held(Point::Constructing);
            assert_eq!(
                crate::supervisor::orders_issued(true) != foreground,
                holds,
                "{strategy}"
            );
            // The background child is under construction, the other still gone.
            assert_eq!(
                crate::program_end::foreground_work_remains(),
                holds,
                "{strategy}"
            );
            order::release(Point::Constructing);
            timer.join().unwrap();
        });
    }
}

unsafe extern "C-unwind" fn spawn_background(
    owner: HewLocalPidId,
    _config: *const c_void,
    result: *mut HewLocalPidId,
    _fault: *mut *mut HewFault,
    state: *mut HewCoroState,
) -> *mut c_void {
    // SAFETY: these are the constructor's own live arguments.
    unsafe {
        let token = build_native(state, background_dispatch, keep_nothing, |_| {});
        let token = token.expect("nothing cancels this build");
        finish_construction(owner, token, result, state)
    }
}

/// A program ends by itself. By the time a wait for the shutdown wakes, each
/// `#[background]` actor is terminated, for good, so none that waits for it
/// runs on (HEW-SPEC-2026 §5.9.1).
#[test]
fn a_program_that_ends_terminates_background_actors_before_it_closes() {
    let background = HewNativeChildSpec {
        dispatch: Some(background_dispatch),
        ..role(ROLE_KIND_ACTOR, RESTART_PERMANENT, 0, spawn_background)
    };
    let plain = role(ROLE_KIND_ACTOR, RESTART_PERMANENT, 1, spawn_plain);
    crate::actor_names::register_background_addr(background_dispatch as *const () as usize);
    with_idle_tree(&[background, plain], |sup| {
        let ends = [0, 1].map(|index| {
            // SAFETY: the test keeps the tree and its idle children live.
            unsafe {
                let child = (*sup).roster.lock_or_recover().children[index];
                Arc::clone((*child).native_completion().expect("it was spawned"))
            }
        });
        let woken = Arc::new(Mutex::new(None));
        let observer = crate::program_end::CloseObserver::new({
            let (ends, woken) = (ends.clone(), Arc::clone(&woken));
            move || *woken.lock_or_recover() = Some(ends.each_ref().map(|end| end.cause()))
        });
        crate::program_end::settle();
        drop(observer);
        assert_eq!(
            *woken.lock_or_recover(),
            Some([Some(EndCause::Terminate), None])
        );
        wait_until(|| ends[0].is_finished() && nothing_moves());
        // SAFETY: as above.
        let now = unsafe { (*sup).roster.lock_or_recover().children[0] };
        assert!(now.is_null(), "nothing restarts it");
    });
    crate::program_end::reset();
}

unsafe extern "C-unwind" fn background_dispatch(
    _context: *mut crate::execution_context::HewExecutionContext,
    _state: *mut c_void,
    _message: i32,
    _data: *mut c_void,
    _size: usize,
    _borrow_mode: i32,
) -> *mut c_void {
    ptr::null_mut()
}

#[test]
fn a_delay_after_a_crash_is_work_at_both_ends() {
    a_delay_is_work_at_both_ends(RESTART_PERMANENT, crash);
}

#[test]
fn a_delay_after_a_terminated_child_is_work_at_both_ends() {
    a_delay_is_work_at_both_ends(RESTART_TRANSIENT, |child| {
        let pin = crate::lifetime::live_actors::pin_incarnation(child).expect("a live child");
        // SAFETY: the pin keeps the child live.
        unsafe { actor::begin_end(pin.as_ptr(), EndCause::Terminate) };
    });
}

/// A nested supervisor gave up, and its stop has yet to begin. Then that stop
/// has yet to reach a worker.
#[test]
fn an_escalation_is_work_until_the_supervisor_above_restarts() {
    with_idle_tree(
        &[role(
            ROLE_KIND_SUPERVISOR,
            RESTART_PERMANENT,
            0,
            spawn_fragile,
        )],
        |sup| {
            // SAFETY: the test keeps the tree live.
            let nested = unsafe { (*sup).roster.lock_or_recover().nested[0].token };
            let (inner, child) = {
                let pin = local_handles::pin_current_supervisor(nested).expect("it runs");
                (pin.supervisor() as usize, first_child(pin.supervisor()))
            };
            order::hold(Point::GiveUpDecided, nested.as_usize());
            order::hold(Point::TeardownQueueing, inner);
            order::hold(Point::Constructing, sup as usize);
            crash(child);
            for point in [
                Point::GiveUpDecided,
                Point::TeardownQueueing,
                Point::Constructing,
            ] {
                order::wait_held(point);
                assert!(goes_on(), "{point:?}");
                order::release(point);
            }
        },
    );
}

/// A look for work finds no turn while a restart waits out its delay. Before it
/// looks at the restarts, the delay ends, the child returns and has a turn.
#[test]
fn a_restart_that_becomes_a_turn_is_not_overlooked() {
    MEET_IN_HOOK.store(true, Ordering::Release);
    let gate = reset();
    // The constructor meets the test in every `init` but the first.
    let child = HewNativeChildSpec {
        spawn: Some(spawn_meeting),
        ..delayed_child(RESTART_PERMANENT)
    };
    with_idle_tree(&[child], |sup| {
        crash(first_child(sup));
        // SAFETY: the test keeps the tree live.
        let book = unsafe { &(*sup).book };
        wait_until(|| book.tree.has_armed() && nothing_moves());
        order::hold(Point::WorkSought, 0);
        // A look ends early while an idle worker looks for a turn to run.
        let before = order::arrivals(Point::WorkSought, 0);
        let look = std::thread::spawn(move || loop {
            let found = crate::shutdown::work_remains();
            if order::arrivals(Point::WorkSought, 0) != before {
                return found;
            }
            std::thread::yield_now();
        });
        order::wait_held(Point::WorkSought);
        let at = sup as usize;
        let timer = std::thread::spawn(move || {
            // SAFETY: as above.
            unsafe { super::test_tree::end_delays(at as *mut HewSupervisor) };
        });
        gate.wait();
        gate.wait();
        timer.join().unwrap();
        wait_until(|| !crate::exit_status::has_armed_restarts());
        crate::actor_native::hew_actor_stop_native(*LAST_BUILT.lock_or_recover());
        gate.wait();
        order::release(Point::WorkSought);
        assert!(look.join().unwrap(), "the child is in its stop hook");
        MEET_IN_HOOK.store(false, Ordering::Release);
        gate.wait();
        // It is permanent, so it returns from this end as well, at once.
        gate.wait();
        gate.wait();
    });
}

/// A supervisor that gives up says so, though a terminate from another thread
/// ends it between the decision and the report.
#[test]
fn a_terminated_supervisor_still_reports_that_it_gave_up() {
    let _rt = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::RealSchedulerForTest::install_with_workers(2);
    let _hooks = order::Reset::install();
    crate::exit_status::reset_process_exit_status();
    let before = crate::observe::supervisor_giveups();
    // SAFETY: the test owns the tree until its stop.
    unsafe {
        let sup = spawn_tree(
            STRATEGY_ONE_FOR_ONE,
            0,
            &[role(ROLE_KIND_ACTOR, RESTART_PERMANENT, 0, spawn_plain)],
        );
        let end = Arc::clone(&(*sup).completion);
        let token = (*sup).local_pid_id;
        let child = (*sup).roster.lock_or_recover().children[0];
        order::hold(Point::GiveUpDecided, token.as_usize());
        actor::hew_actor_trap(child, 1);
        order::wait_held(Point::GiveUpDecided);
        let book = &(*sup).book;
        book.tree.report(Event::RequestNode {
            node: book.node,
            request: Request::Terminate,
        });
        lifecycle::end_node(token, Request::Terminate, true);
        assert!(!end.is_finished(), "it ends before its report");
        order::release(Point::GiveUpDecided);
        wait_until(|| end.is_finished());
    }
    assert_eq!(
        crate::observe::supervisor_giveups(),
        before + 1,
        "the give-up was not reported"
    );
    crate::exit_status::reset_process_exit_status();
}

/// An exit writes a give-up that was decided, though the thread that decided it
/// has yet to report it.
#[test]
fn an_exit_writes_the_reports_that_are_due() {
    let _rt = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::RealSchedulerForTest::install_with_workers(2);
    let _hooks = order::Reset::install();
    crate::exit_status::reset_process_exit_status();
    let before = crate::observe::supervisor_giveups();
    // SAFETY: the test owns the tree until its stop.
    unsafe {
        let child = role(ROLE_KIND_ACTOR, RESTART_PERMANENT, 0, spawn_plain);
        let sup = spawn_tree(STRATEGY_ONE_FOR_ONE, 0, &[child]);
        let end = Arc::clone(&(*sup).completion);
        let token = (*sup).local_pid_id;
        let child = (*sup).roster.lock_or_recover().children[0];
        order::hold(Point::GiveUpDecided, token.as_usize());
        actor::hew_actor_trap(child, 1);
        order::wait_held(Point::GiveUpDecided);
        write_reports();
        let written = crate::observe::supervisor_giveups();
        order::release(Point::GiveUpDecided);
        wait_until(|| end.is_finished());
        assert_eq!(written, before + 1, "the exit lost the report");
    }
    assert_eq!(
        crate::observe::supervisor_giveups(),
        before + 1,
        "it is written once"
    );
    crate::exit_status::reset_process_exit_status();
}

/// A nested supervisor with one child, whose first crash it gives up on.
unsafe extern "C-unwind" fn spawn_fragile(
    owner: HewLocalPidId,
    _config: *const c_void,
    result: *mut HewLocalPidId,
    _fault: *mut *mut HewFault,
    state: *mut HewCoroState,
) -> *mut c_void {
    // SAFETY: these are the constructor's own live arguments.
    unsafe {
        let child = role(ROLE_KIND_ACTOR, RESTART_PERMANENT, 0, spawn_plain);
        let token = spawn_under(true, STRATEGY_ONE_FOR_ONE, 0, &[child]);
        finish_construction(owner, token, result, state)
    }
}

/// A supervisor restarts the nested one that gave up, and then a crash of its
/// other child is one too many. The thread that decided the restart is slower
/// to report it than the thread that decided the give-up, and the trace still
/// tells them in the order they were decided.
#[test]
fn a_restart_is_reported_before_the_give_up_decided_after_it() {
    use crate::tracing::{SPAN_SUPERVISOR_MAX_RESTARTS, SPAN_SUPERVISOR_RESTART};
    let _rt = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::RealSchedulerForTest::install_with_workers(3);
    let _hooks = order::Reset::install();
    crate::exit_status::reset_process_exit_status();
    crate::tracing::hew_trace_reset();
    crate::tracing::hew_trace_enable(1);
    let before = crate::observe::supervisor_giveups();
    // SAFETY: the test owns the tree until its stop.
    unsafe {
        let sup = spawn_tree(
            STRATEGY_ONE_FOR_ONE,
            1,
            &[
                role(ROLE_KIND_SUPERVISOR, RESTART_PERMANENT, 0, spawn_fragile),
                role(ROLE_KIND_ACTOR, RESTART_PERMANENT, 1, spawn_plain),
            ],
        );
        let end = Arc::clone(&(*sup).completion);
        let token = (*sup).local_pid_id;
        let (nested, sibling) = {
            let roster = (*sup).roster.lock_or_recover();
            (roster.nested[0].token, roster.children[0])
        };
        let child = {
            let pin = local_handles::pin_current_supervisor(nested).expect("it runs");
            let roster = (*pin.supervisor()).roster.lock_or_recover();
            roster.children[0]
        };
        order::hold(Point::RestartDecided, token.as_usize());
        actor::hew_actor_trap(child, 1);
        order::wait_held(Point::RestartDecided);
        actor::hew_actor_trap(sibling, 1);
        wait_until(|| crate::observe::supervisor_giveups() == before + 2);
        order::release(Point::RestartDecided);
        wait_until(|| end.is_finished());
    }
    let decisions: Vec<_> = crate::tracing::drain_events(usize::MAX)
        .iter()
        .map(|event| event.event_type)
        .filter(|kind| [SPAN_SUPERVISOR_RESTART, SPAN_SUPERVISOR_MAX_RESTARTS].contains(kind))
        .collect();
    crate::tracing::hew_trace_enable(0);
    crate::tracing::hew_trace_reset();
    crate::exit_status::reset_process_exit_status();
    assert_eq!(
        decisions,
        [
            SPAN_SUPERVISOR_MAX_RESTARTS,
            SPAN_SUPERVISOR_RESTART,
            SPAN_SUPERVISOR_MAX_RESTARTS
        ],
        "the nested give-up, its restart, then the give-up above"
    );
}

child_constructor!(
    spawn_trapping,
    actor::hew_actor_spawn(ptr::null_mut(), 0, Some(noop_child_dispatch))
);

/// The first nested supervisor gives up and ends before its constructor
/// returns; the next one stays.
unsafe extern "C-unwind" fn spawn_giving_up(
    owner: HewLocalPidId,
    _config: *const c_void,
    result: *mut HewLocalPidId,
    _fault: *mut *mut HewFault,
    state: *mut HewCoroState,
) -> *mut c_void {
    // SAFETY: these are the constructor's own live arguments, and the pin
    // keeps the fresh supervisor until its child has crashed.
    unsafe {
        let child = role(ROLE_KIND_ACTOR, RESTART_PERMANENT, 0, spawn_trapping);
        let token = spawn_under(true, STRATEGY_ONE_FOR_ONE, 0, &[child]);
        if BUILDS.fetch_add(1, Ordering::AcqRel) == 0 {
            let end = local_handles::current_supervisor_completion(token).expect("it runs");
            let pin = local_handles::pin_current_supervisor(token).expect("it runs");
            let child = (*pin.supervisor()).roster.lock_or_recover().children[0];
            actor::hew_actor_trap(child, 1);
            drop(pin);
            wait_until(|| end.is_finished());
        }
        finish_construction(owner, token, result, state)
    }
}

/// A nested supervisor that ended before its parent took it in still ends its
/// role there, which restarts it.
#[test]
fn a_nested_supervisor_that_ends_before_it_is_taken_in_is_restarted() {
    let _rt = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::RealSchedulerForTest::install_with_workers(2);
    reset();
    crate::exit_status::reset_process_exit_status();
    // SAFETY: the test owns the tree until its stop.
    unsafe {
        let sup = spawn_tree(
            STRATEGY_ONE_FOR_ONE,
            5,
            &[role(
                ROLE_KIND_SUPERVISOR,
                RESTART_TRANSIENT,
                0,
                spawn_giving_up,
            )],
        );
        let end = Arc::clone(&(*sup).completion);
        let book = &(*sup).book;
        let node = book.node;
        let up = || {
            let role = (*sup).roster.lock_or_recover().nested[0].spec.identity;
            BUILDS.load(Ordering::Acquire) == 2
                && book.tree.ruling(node, RoleIx(role)) == crate::supervision::Ruling::Live
                // The crash settles just after the role is seen back.
                && !crate::exit_status::has_unsettled_faults()
        };
        let started = std::time::Instant::now();
        while !up() {
            assert!(started.elapsed().as_secs() < 60, "the role is lost");
            std::thread::sleep(std::time::Duration::from_millis(1));
        }
        assert!(
            !crate::exit_status::unrecovered_actor_fault(),
            "the restart answers the crash below"
        );
        hew_supervisor_stop(sup);
        wait_until(|| end.is_finished());
    }
    crate::exit_status::reset_process_exit_status();
}

/// Tells whether the tree's lock was free each time a waiting sender woke.
static PROBED: Mutex<Option<Arc<Tree>>> = Mutex::new(None);
static WOKEN_UNLOCKED: AtomicI32 = AtomicI32::new(-1);

unsafe extern "C" fn probe_tree(_context: *mut c_void) {
    let probed = PROBED.lock_or_recover().clone().expect("a tree");
    WOKEN_UNLOCKED.store(i32::from(probed.is_unlocked()), Ordering::Release);
}

unsafe extern "C" fn leave_context(_context: *mut c_void) {}

child_constructor!(spawn_bounded, super::teardown_tests::bounded_child());

/// Ending a child wakes the senders waiting for room in its mailbox only once
/// its tree is unlocked: what a wake runs may ask the tree something.
#[test]
fn a_waiting_sender_is_woken_outside_the_tree() {
    use crate::mailbox::native::{
        hew_actor_send_wait_free, hew_actor_send_wait_new, hew_actor_send_wait_poll,
    };
    unsafe extern "C" fn drop_empty(_payload: *mut c_void) {}
    let _rt = crate::runtime_test_guard();
    let sched = crate::scheduler::NoWorkerSchedulerForTest::install();
    let waker = crate::wake::HewWaker {
        context: ptr::null_mut(),
        wake: probe_tree,
        retain: leave_context,
        release: leave_context,
    };
    // SAFETY: the worker-less fixture owns the supervisor and its child.
    unsafe {
        let sup = spawn_tree(
            STRATEGY_ONE_FOR_ONE,
            1,
            &[role(ROLE_KIND_ACTOR, RESTART_TEMPORARY, 0, spawn_bounded)],
        );
        *PROBED.lock_or_recover() = {
            let book = &(*sup).book;
            Some(Arc::clone(&book.tree))
        };
        WOKEN_UNLOCKED.store(-1, Ordering::Release);
        let child = (*sup).roster.lock_or_recover().children[0];
        let mailbox = (*child).mailbox.cast::<crate::mailbox::HewMailbox>();
        assert_eq!(
            crate::mailbox::hew_mailbox_send(mailbox, 1, ptr::null_mut(), 0),
            0
        );
        let role = hew_supervisor_native_role_owner((*sup).local_pid_id, 0, false);
        let caller = crate::actor_caller::HewSender::local();
        let wait = hew_actor_send_wait_new(
            role,
            7,
            ptr::null_mut(),
            0,
            drop_empty,
            &raw const waker,
            None,
            1,
            &raw const caller,
            ptr::null(),
        );
        assert_eq!(
            hew_actor_send_wait_poll(wait),
            crate::actor_native::HewSubmitStatus::Pending as i32
        );
        crate::actor_native::hew_actor_stop_native(role);
        assert_eq!(WOKEN_UNLOCKED.load(Ordering::Acquire), 1);
        hew_actor_send_wait_free(wait);
        while sched.activate_one_global() {}
        hew_supervisor_stop(sup);
    }
    *PROBED.lock_or_recover() = None;
}

child_constructor!(spawn_stopping_slowly, hooked(meet_in_stop_hook));

unsafe extern "C-unwind" fn spawn_over_slow(
    owner: HewLocalPidId,
    _config: *const c_void,
    result: *mut HewLocalPidId,
    _fault: *mut *mut HewFault,
    state: *mut HewCoroState,
) -> *mut c_void {
    let child = role(ROLE_KIND_ACTOR, RESTART_PERMANENT, 0, spawn_plain_or_slow);
    // SAFETY: these are the constructor's own live arguments.
    unsafe {
        let token = spawn_under(true, STRATEGY_ONE_FOR_ONE, 1, &[child]);
        finish_construction(owner, token, result, state)
    }
}

/// Only the first incarnation meets the test in its stop hook.
unsafe extern "C-unwind" fn spawn_plain_or_slow(
    owner: HewLocalPidId,
    config: *const c_void,
    result: *mut HewLocalPidId,
    fault: *mut *mut HewFault,
    state: *mut HewCoroState,
) -> *mut c_void {
    // SAFETY: forwarded from this constructor's contract.
    unsafe {
        if BUILDS.fetch_add(1, Ordering::AcqRel) == 0 {
            spawn_stopping_slowly(owner, config, result, fault, state)
        } else {
            spawn_plain(owner, config, result, fault, state)
        }
    }
}

/// A group restart gives a nested supervisor the time its `stop:` clause says.
#[test]
fn a_group_restart_bounds_the_stop_of_a_nested_supervisor() {
    let _rt = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::RealSchedulerForTest::install_with_workers(2);
    let gate = reset();
    // SAFETY: the test owns the tree until its stop.
    unsafe {
        let nested = HewNativeChildSpec {
            stop_ns: HOUR_NS,
            ..role(ROLE_KIND_SUPERVISOR, RESTART_PERMANENT, 1, spawn_over_slow)
        };
        let sup = spawn_tree(
            STRATEGY_ONE_FOR_ALL,
            5,
            &[
                role(ROLE_KIND_ACTOR, RESTART_PERMANENT, 0, spawn_plain),
                nested,
            ],
        );
        let end = Arc::clone(&(*sup).completion);
        let (sibling, token) = {
            let roster = (*sup).roster.lock_or_recover();
            (roster.children[0], roster.nested[0].token)
        };
        let control = local_handles::current_supervisor_control(token).expect("it runs");
        assert_eq!(control.remaining_stop_ms(), None);
        actor::hew_actor_trap(sibling, 1);
        gate.wait();
        let remaining = control.remaining_stop_ms();
        gate.wait();
        assert!(
            remaining.is_some_and(|left| left <= 3_600_000),
            "{remaining:?}"
        );
        hew_supervisor_stop(sup);
        wait_until(|| end.is_finished());
    }
    crate::exit_status::reset_process_exit_status();
}

static RELEASED: AtomicUsize = AtomicUsize::new(0);

unsafe extern "C" fn count_release(_state: *mut c_void) {
    RELEASED.fetch_add(1, Ordering::AcqRel);
}

unsafe fn counted() -> *mut HewActor {
    let mut state = 7_u64;
    // SAFETY: the spawn copies the state, and the actor is fresh.
    unsafe {
        let actor = actor::hew_actor_spawn(
            (&raw mut state).cast(),
            std::mem::size_of::<u64>(),
            Some(noop_child_dispatch),
        );
        actor::hew_actor_set_state_drop(actor, count_release);
        actor
    }
}

child_constructor!(spawn_counted, counted());

unsafe extern "C-unwind" fn spawn_over_counted(
    owner: HewLocalPidId,
    _config: *const c_void,
    result: *mut HewLocalPidId,
    _fault: *mut *mut HewFault,
    state: *mut HewCoroState,
) -> *mut c_void {
    let child = role(ROLE_KIND_ACTOR, RESTART_PERMANENT, 0, spawn_counted);
    // SAFETY: these are the constructor's own live arguments.
    unsafe {
        let token = spawn_under(true, STRATEGY_ONE_FOR_ONE, 1, &[child]);
        finish_construction(owner, token, result, state)
    }
}

/// Runtime cleanup of a tree nobody stopped frees every supervisor and every
/// child below it, once.
#[test]
fn runtime_cleanup_frees_a_whole_running_tree() {
    let _rt = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::RealSchedulerForTest::install_with_workers(1);
    RELEASED.store(0, Ordering::Release);
    // SAFETY: the constructors never wait; cleanup owns the tree.
    unsafe {
        spawn_tree(
            STRATEGY_ONE_FOR_ONE,
            1,
            &[
                role(ROLE_KIND_ACTOR, RESTART_PERMANENT, 0, spawn_counted),
                role(
                    ROLE_KIND_SUPERVISOR,
                    RESTART_PERMANENT,
                    1,
                    spawn_over_counted,
                ),
            ],
        );
    }
    crate::scheduler::hew_sched_shutdown();
    crate::scheduler::hew_runtime_cleanup();
    assert_eq!(RELEASED.load(Ordering::Acquire), 2);
    assert_eq!(local_handles::current_supervisor_counts_for_test(), (0, 0));
}

/// A member of a set that stops its members at once is cut, also when the stop
/// is decided as the member joins, before it knows its set.
#[test]
fn a_stop_of_a_joining_member_heeds_its_zero_bound() {
    let _rt = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::RealSchedulerForTest::install_with_workers(1);
    let _hooks = order::Reset::install();
    reset();
    let (_ready, waker) = crate::wake::blocking::Readiness::new();
    // SAFETY: the test owns the tree and the start.
    unsafe {
        let set = HewNativeChildSpec {
            stop_ns: 0,
            initial_count: -1,
            member_max: 4,
            spawn: None,
            ..role(ROLE_KIND_SET, RESTART_TEMPORARY, 0, spawn_held)
        };
        let sup = spawn_tree(STRATEGY_ONE_FOR_ONE, 1, &[set]);
        let end = Arc::clone(&(*sup).completion);
        let book = &(*sup).book;
        let (node, tree) = (book.node, Arc::clone(&book.tree));
        order::hold(Point::MemberAdmitted, sup as usize);
        let owner = local_handles::hew_actor_handle_retain((*sup).local_pid_id);
        let start = crate::send_ptr::SendPtr::new(member::hew_supervisor_member_new(
            owner,
            0,
            spawn_held,
            ptr::null_mut(),
            None,
            waker.descriptor(),
            ptr::null(),
        ));
        let joining = std::thread::spawn(move || {
            let start = start.as_ptr();
            assert_eq!(member::hew_supervisor_member_poll(start, 0), 1);
            let mut token = HewLocalPidId::INVALID;
            let mut info = ptr::null();
            let outcome = member::hew_supervisor_member_take(start, &raw mut token, &raw mut info);
            member::hew_supervisor_member_free(start);
            (outcome, token)
        });
        order::wait_held(Point::MemberAdmitted);
        tree.report(Event::RequestRole {
            node,
            path: vec![RoleIx(1)],
            request: Request::Stop,
        });
        // The one worker has run whatever was scheduled before this.
        let settle = || {
            let after = actor::hew_actor_spawn(ptr::null_mut(), 0, Some(noop_child_dispatch));
            actor::hew_actor_stop(after);
            wait_until(|| {
                (*after).actor_state.load(Ordering::Acquire) == HewActorState::Stopped as i32
            });
            assert_eq!(actor::hew_actor_free(after), 0);
        };
        settle();
        // The member can run before its start carries out the stop.
        order::hold(Point::MemberReleased, sup as usize);
        order::release(Point::MemberAdmitted);
        order::wait_held(Point::MemberReleased);
        settle();
        order::release(Point::MemberReleased);
        let (outcome, token) = joining.join().expect("the start");
        assert_eq!(outcome, 0, "it joined before it was stopped");
        let (member, _) = crate::lifetime::live_actors::token_completion(token)
            .expect("the handle keeps the completion");
        wait_until(|| member.is_finished());
        assert_eq!(member.cause(), Some(EndCause::Bound));
        assert_eq!(STOP_HOOKS.load(Ordering::Acquire), 0, "a cut runs no hook");
        local_handles::hew_actor_handle_release(token);
        hew_supervisor_stop(sup);
        wait_until(|| end.is_finished());
    }
}
