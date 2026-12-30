//! A supervisor's teardown and lookups against the other owners of its tree:
//! the operations that pin it, a second stop, the shutdown sweep and runtime
//! cleanup.

use std::sync::atomic::AtomicUsize;
use std::time::Duration;

use super::test_tree::{
    child_constructor, make_supervisor_with_child, nested_constructor, noop_child_dispatch, role,
    spawn_plain, spawn_tree,
};
use super::*;
use crate::execution_context::{HewExecutionContext, TestExecutionContext};
use crate::scheduler;

const HOUR_NS: i64 = 3_600_000_000_000;

/// The labels of the children that stopped, in order.
static CHILD_STOP_ORDER: Mutex<Vec<u64>> = Mutex::new(Vec::new());

unsafe extern "C-unwind" fn record_child_stop(state: *mut c_void) {
    // SAFETY: each labelled child owns its label.
    let label = unsafe { *state.cast::<u64>() };
    CHILD_STOP_ORDER.lock_or_recover().push(label);
}

static TEARDOWN_RACE_STATE: u64 = 17;
static TEARDOWN_RACE_DROP_COUNT: AtomicUsize = AtomicUsize::new(0);

nested_constructor!(spawn_over_plain, spawn_plain);
nested_constructor!(spawn_over_second, spawn_second);
nested_constructor!(spawn_over_counted, spawn_counted);

/// The supervisor in `sup`'s first nested role.
///
/// # Safety
/// The caller owns the live tree and keeps it for as long as it uses the
/// result.
unsafe fn nested_supervisor(sup: *mut HewSupervisor) -> *mut HewSupervisor {
    // SAFETY: forwarded from this function's contract.
    let token = unsafe { (*sup).roster.lock_or_recover().nested[0].token };
    crate::lifetime::local_handles::pin_current_supervisor(token)
        .expect("the nested supervisor runs")
        .supervisor()
}

/// The lease a stop takes before it claims `sup`'s teardown.
///
/// # Safety
/// `sup` is live.
unsafe fn begin_teardown(
    sup: *mut HewSupervisor,
) -> Option<crate::lifetime::local_handles::SupervisorTeardownLease> {
    // SAFETY: forwarded from this function's contract; its handles outlive it.
    unsafe { (*sup).handles.as_ref() }?.begin_supervisor_teardown()
}

/// A child labelled with its declaration's number, which it reports when
/// it stops, with a completion as compiled actors have.
unsafe fn labelled_child(mut label: u64) -> *mut HewActor {
    // SAFETY: the spawn copies the label, and the fresh actor is still
    // unpublished.
    unsafe {
        let child = actor::hew_actor_spawn(
            (&raw mut label).cast(),
            std::mem::size_of::<u64>(),
            Some(noop_child_dispatch),
        );
        actor::hew_actor_set_terminate(child, record_child_stop);
        child
    }
}

child_constructor!(spawn_first, labelled_child(1));

child_constructor!(spawn_second, labelled_child(2));

child_constructor!(spawn_third, labelled_child(3));

/// A started `one_for_all` supervisor whose permanent children report
/// their stops, as `1`, `2` and on in declaration order.
unsafe fn make_group(count: usize, max_restarts: i64) -> *mut HewSupervisor {
    let spawns: [HewNativeChildSpawnFn; 3] = [spawn_first, spawn_second, spawn_third];
    let roles: Vec<_> = spawns[..count]
        .iter()
        .zip(0..)
        .map(|(&spawn, rank)| role(ROLE_KIND_ACTOR, RESTART_PERMANENT, rank, spawn))
        .collect();
    // SAFETY: the constructors never wait, and the tree is the caller's.
    unsafe { spawn_tree(STRATEGY_ONE_FOR_ALL, max_restarts, &roles) }
}

#[test]
fn mixed_child_kinds_stop_in_reverse_declaration_order() {
    let _guard = crate::runtime_test_guard();
    CHILD_STOP_ORDER.lock_or_recover().clear();
    // SAFETY: the test owns the tree until it stops it.
    unsafe {
        let parent = spawn_tree(
            STRATEGY_ONE_FOR_ONE,
            1,
            &[
                role(ROLE_KIND_ACTOR, RESTART_TEMPORARY, 0, spawn_first),
                role(
                    ROLE_KIND_SUPERVISOR,
                    RESTART_TEMPORARY,
                    1,
                    spawn_over_second,
                ),
                role(ROLE_KIND_ACTOR, RESTART_TEMPORARY, 2, spawn_third),
            ],
        );
        hew_supervisor_stop(parent);
    }
    assert_eq!(*CHILD_STOP_ORDER.lock_or_recover(), [3, 2, 1]);
}

#[test]
fn worker_less_group_restart_stops_each_sibling_at_once() {
    let sched = crate::scheduler::NoWorkerSchedulerForTest::install();
    CHILD_STOP_ORDER.lock_or_recover().clear();
    // SAFETY: the test owns the tree and drives its restart as the
    // supervisor's workers would.
    unsafe {
        let sup = make_group(3, 5);
        let before: Vec<u64> = (*sup)
            .roster
            .lock_or_recover()
            .children
            .iter()
            .map(|&child| (*child).id)
            .collect();
        let failed = (*sup).roster.lock_or_recover().children[0];
        actor::hew_actor_trap(failed, 1);
        while sched.activate_one_global() || sched.poll_one_task() {}
        // The failed child is gone already; its siblings stop in turn.
        assert_eq!(*CHILD_STOP_ORDER.lock_or_recover(), [3, 2]);
        assert!((*sup)
            .roster
            .lock_or_recover()
            .children
            .iter()
            .zip(&before)
            .all(|(&now, &old)| !now.is_null() && (*now).id != old));
        hew_supervisor_stop(sup);
    }
    assert_eq!(*CHILD_STOP_ORDER.lock_or_recover(), [3, 2, 3, 2, 1]);
}

unsafe fn teardown_is_claimed(sup: *mut HewSupervisor) -> bool {
    // SAFETY: callers pass a test-owned live supervisor.
    let token = unsafe { (*sup).local_pid_id };
    crate::lifetime::local_handles::current_supervisor_control_for_raw(token, sup)
        .is_some_and(|control| control.teardown_is_claimed())
}

/// Poll `condition` until it holds. The pass condition is the event
/// itself; the test runner's timeout is the only hang guard.
fn wait_until(mut condition: impl FnMut() -> bool) {
    while !condition() {
        std::thread::sleep(std::time::Duration::from_millis(1));
    }
}

#[test]
fn supervisor_teardown_waits_for_each_ownership_edge_without_a_limit() {
    let _rt = crate::runtime_test_guard();
    // SAFETY: this test owns the fresh tree and hands it to the teardown.
    unsafe {
        let (sup, _child, self_actor) = make_supervisor_with_child();
        let teardown = begin_teardown(sup).expect("teardown lease");
        assert_eq!(
            claim_supervisor_teardown(sup),
            crate::lifetime::local_handles::TeardownClaim::Won
        );
        // An operation that still holds the supervisor pinned.
        let pin = crate::lifetime::local_handles::pin_current_supervisor((*sup).local_pid_id)
            .expect("live supervisor pin");
        let mut stop = SupervisorTeardown::new(sup, teardown);
        // The self actor's last turn is still running.
        (*self_actor)
            .actor_state
            .store(HewActorState::Running as i32, Ordering::Release);
        assert!(matches!(
            stop.poll(),
            TeardownPoll::Waiting { moved: false }
        ));
        assert!(!stop.can_advance(), "a running turn holds the teardown");

        (*self_actor)
            .actor_state
            .store(HewActorState::Stopped as i32, Ordering::Release);
        assert!(stop.can_advance());
        assert!(matches!(stop.poll(), TeardownPoll::Waiting { moved: true }));
        assert!(
            !stop.can_advance(),
            "the operation's pin holds the teardown"
        );

        drop(pin);
        assert!(stop.can_advance());
        assert!(matches!(stop.poll(), TeardownPoll::Done));
    }
    assert_eq!(
        crate::lifetime::local_handles::current_supervisor_counts_for_test(),
        (0, 0)
    );
}

/// A linked actor's exit is queued before the supervisor hears of the
/// crash, so no restart can come between the two.
#[test]
fn a_crash_reaches_linked_actors_before_the_supervisor() {
    let sched = crate::scheduler::NoWorkerSchedulerForTest::install();
    // SAFETY: the test owns the tree and the linked actor, and runs their
    // turns itself.
    unsafe {
        let (sup, child, self_actor) = make_supervisor_with_child();
        while sched.activate_one_global() {}
        let linked = actor::hew_actor_spawn(ptr::null_mut(), 0, Some(noop_child_dispatch));
        crate::link::hew_actor_link(linked, child);
        actor::hew_actor_trap(child, 1);
        let mut woken = Vec::new();
        while let Some(next) = sched.take_global_with_queue_ref() {
            woken.push(next);
            crate::activation::activate_queued_actor(next, None);
        }
        assert_eq!(woken, [linked, self_actor]);
        hew_supervisor_stop(sup);
    }
}

/// A restart is exported as a trace event of its own, in a sampled trace.
#[cfg(feature = "profiler")]
#[test]
fn a_restart_is_traced_in_a_sampled_trace() {
    let sched = crate::scheduler::NoWorkerSchedulerForTest::install();
    crate::tracing::hew_trace_reset();
    crate::tracing::hew_trace_enable(1);
    // SAFETY: the test owns the tree and runs its turns itself.
    unsafe {
        let sup = spawn_tree(
            STRATEGY_ONE_FOR_ONE,
            1,
            &[role(ROLE_KIND_ACTOR, RESTART_PERMANENT, 0, spawn_plain)],
        );
        let child = (*sup).roster.lock_or_recover().children[0];
        actor::hew_actor_trap(child, 1);
        while sched.activate_one_global() {}
        hew_supervisor_stop(sup);
    }
    let events: Vec<serde_json::Value> =
        serde_json::from_str(&crate::tracing::drain_events_json()).expect("valid JSON");
    crate::tracing::hew_trace_enable(0);
    crate::tracing::hew_trace_reset();
    let restarts: Vec<_> = events
        .iter()
        .filter(|event| event["event_type"] == "supervisor_restart")
        .collect();
    assert_eq!(restarts.len(), 1, "{events:?}");
    let trace = restarts[0]["trace_id"].as_str().expect("a trace id");
    assert!(trace.chars().any(|digit| digit != '0'), "{}", restarts[0]);
}

unsafe extern "C" fn count_teardown_race_state_drop(_state: *mut c_void) {
    TEARDOWN_RACE_DROP_COUNT.fetch_add(1, Ordering::SeqCst);
}

unsafe fn counted_child() -> *mut HewActor {
    // SAFETY: the spawn copies the state, and the fresh actor is still
    // unpublished.
    unsafe {
        let child = actor::hew_actor_spawn(
            (&raw const TEARDOWN_RACE_STATE).cast_mut().cast(),
            std::mem::size_of::<u64>(),
            Some(noop_child_dispatch),
        );
        actor::hew_actor_set_state_drop(child, count_teardown_race_state_drop);
        child
    }
}

child_constructor!(spawn_counted, counted_child());

fn assert_cleanup_waits_for_synchronous_stop_owner(stop_by_token: bool) {
    let _rt = crate::runtime_test_guard();
    TEARDOWN_RACE_DROP_COUNT.store(0, Ordering::SeqCst);
    let mut roles = vec![role(ROLE_KIND_ACTOR, RESTART_TEMPORARY, 0, spawn_counted)];
    if stop_by_token {
        // Exercise recursive supervisor destruction after cleanup has closed
        // new teardown admission. The child must share the parent's lease.
        roles.push(role(
            ROLE_KIND_SUPERVISOR,
            RESTART_TEMPORARY,
            1,
            spawn_over_counted,
        ));
    }
    // SAFETY: the constructors never wait, and the test owns the tree.
    let sup = unsafe { spawn_tree(STRATEGY_ONE_FOR_ONE, 1, &roles) };
    // SAFETY: this top-level root remains live until the stop owner or
    // canonical cleanup consumes it.
    unsafe { roots::hew_shutdown_register_supervisor(sup) };
    // SAFETY: the supervisor remains live until one of the joined owners
    // reclaims it.
    let token = unsafe { hew_supervisor_direct_id(sup) };

    let teardown_entered = Arc::new(std::sync::Barrier::new(2));
    let teardown_release = Arc::new(std::sync::Barrier::new(2));
    let entered_hook = teardown_entered.clone();
    let release_hook = teardown_release.clone();
    let paused = Arc::new(AtomicBool::new(false));
    let paused_hook = paused.clone();
    let _hook = install_supervisor_teardown_hook_for_test(Arc::new(move || {
        if !paused_hook.swap(true, Ordering::AcqRel) {
            entered_hook.wait();
            release_hook.wait();
        }
    }));

    let sup_addr = sup as usize;
    let stop = std::thread::spawn(move || {
        if stop_by_token {
            hew_local_pid_supervisor_stop(token)
        } else {
            // SAFETY: the test keeps the registered allocation live until
            // this raw stop has acquired its teardown lease.
            unsafe { hew_supervisor_stop(sup_addr as *mut HewSupervisor) };
            0
        }
    });
    teardown_entered.wait();

    assert!(!crate::shutdown::is_supervisor_registered_for_test(sup));
    assert_eq!(
        crate::lifetime::local_handles::current_supervisor_counts_for_test(),
        if stop_by_token { (1, 2) } else { (0, 1) }
    );
    assert_eq!(
        crate::lifetime::local_handles::current_supervisor_teardown_state_for_test(),
        (true, 1)
    );

    let drain_entered = Arc::new(std::sync::Barrier::new(2));
    let drain_release = Arc::new(std::sync::Barrier::new(2));
    crate::lifetime::local_handles::install_current_supervisor_teardown_drain_hook_for_test(
        drain_entered.clone(),
        drain_release.clone(),
    );
    let (cleanup_done_tx, cleanup_done_rx) = std::sync::mpsc::channel();
    let cleanup = std::thread::spawn(move || {
        crate::scheduler::hew_runtime_cleanup();
        cleanup_done_tx
            .send(())
            .expect("cleanup completion receiver");
    });
    drain_entered.wait();
    assert_eq!(
        crate::lifetime::local_handles::current_supervisor_teardown_state_for_test(),
        (false, 1)
    );
    assert!(matches!(
        cleanup_done_rx.try_recv(),
        Err(std::sync::mpsc::TryRecvError::Empty)
    ));
    assert_eq!(TEARDOWN_RACE_DROP_COUNT.load(Ordering::SeqCst), 0);

    teardown_release.wait();
    assert_eq!(stop.join().expect("stop thread"), 0);
    drain_release.wait();
    cleanup.join().expect("cleanup thread");
    cleanup_done_rx.recv().expect("cleanup completion");
    assert_eq!(
        TEARDOWN_RACE_DROP_COUNT.load(Ordering::SeqCst),
        if stop_by_token { 2 } else { 1 }
    );
    assert_eq!(
        crate::lifetime::local_handles::current_supervisor_counts_for_test(),
        (0, 0)
    );
}

#[test]
fn runtime_cleanup_waits_for_synchronous_token_stop_owner() {
    assert_cleanup_waits_for_synchronous_stop_owner(true);
}

#[test]
fn runtime_cleanup_waits_for_synchronous_raw_stop_owner() {
    assert_cleanup_waits_for_synchronous_stop_owner(false);
}

/// Resolve a supervisor route through a pin, as a live caller does, and
/// report whether it is running. The access hook runs while the pin is held.
fn resolve_supervisor_running(token: crate::lifetime::local_handles::HewLocalPidId) -> c_int {
    let Some(pin) = crate::lifetime::local_handles::pin_current_supervisor(token) else {
        return 0;
    };
    run_supervisor_access_hook_for_test();
    let sup = pin.supervisor();
    // SAFETY: the pin keeps the supervisor allocation live.
    c_int::from(!unsafe { (*sup).cancelled.load(Ordering::Acquire) })
}

/// The stop request returns at once; the published teardown reclaims the
/// tree only once the operation that pinned it has finished.
#[test]
fn direct_supervisor_pin_blocks_stop_reclamation_until_use_finishes() {
    let _rt = crate::runtime_test_guard();
    let _sched = crate::scheduler::RealSchedulerForTest::install();
    let sup = new_supervisor(STRATEGY_ONE_FOR_ONE, 1, 1_000_000_000, None);
    assert!(!sup.is_null());
    // SAFETY: sup is a live supervisor created above.
    let token = unsafe { hew_supervisor_direct_id(sup) };

    let entered = Arc::new(std::sync::Barrier::new(2));
    let release = Arc::new(std::sync::Barrier::new(2));
    let entered_hook = entered.clone();
    let release_hook = release.clone();
    let hook = install_supervisor_access_hook_for_test(Arc::new(move || {
        entered_hook.wait();
        release_hook.wait();
    }));
    let resolver = std::thread::spawn(move || resolve_supervisor_running(token));
    entered.wait();

    assert_eq!(hew_local_pid_supervisor_stop(token), 0);
    assert_eq!(
        crate::lifetime::local_handles::current_supervisor_counts_for_test().0,
        0,
        "the stop retires the route at once"
    );
    assert!(
        crate::lifetime::local_handles::current_supervisor_teardowns_in_flight(),
        "the teardown waits for the pinned use"
    );

    release.wait();
    assert_eq!(resolver.join().expect("resolver thread"), 0);
    drop(hook);
    crate::lifetime::local_handles::wait_for_current_supervisor_teardowns();
    assert_eq!(hew_local_pid_supervisor_stop(token), 1);
    assert_eq!(
        crate::lifetime::local_handles::current_supervisor_counts_for_test(),
        (0, 0)
    );
}

#[test]
fn supervisor_close_wins_before_late_resolver_pin() {
    let _rt = crate::runtime_test_guard();
    let sup = new_supervisor(STRATEGY_ONE_FOR_ONE, 1, 1_000_000_000, None);
    assert!(!sup.is_null());
    // SAFETY: sup is live.
    let token = unsafe { hew_supervisor_direct_id(sup) };

    let close_entered = Arc::new(std::sync::Barrier::new(2));
    let close_release = Arc::new(std::sync::Barrier::new(2));
    let entered_hook = close_entered.clone();
    let release_hook = close_release.clone();
    let _close_hook = install_supervisor_close_hook_for_test(Arc::new(move || {
        entered_hook.wait();
        release_hook.wait();
    }));
    let access_ran = Arc::new(AtomicBool::new(false));
    let access_ran_hook = access_ran.clone();
    let _access_hook = install_supervisor_access_hook_for_test(Arc::new(move || {
        access_ran_hook.store(true, Ordering::Release);
    }));

    let stop = std::thread::spawn(move || hew_local_pid_supervisor_stop(token));
    close_entered.wait();
    assert_eq!(resolve_supervisor_running(token), 0);
    assert!(!access_ran.load(Ordering::Acquire));
    close_release.wait();
    assert_eq!(stop.join().expect("stop thread"), 0);
    assert_eq!(
        crate::lifetime::local_handles::current_supervisor_counts_for_test(),
        (0, 0)
    );
}

#[test]
fn runtime_cleanup_waits_for_supervisor_pin_then_empties_controls() {
    let _rt = crate::runtime_test_guard();
    let sup = new_supervisor(STRATEGY_ONE_FOR_ONE, 1, 1_000_000_000, None);
    assert!(!sup.is_null());
    // SAFETY: sup is live and registered as a cleanup root below.
    let token = unsafe { hew_supervisor_direct_id(sup) };
    // SAFETY: this fresh supervisor remains live until cleanup consumes it.
    unsafe { roots::hew_shutdown_register_supervisor(sup) };

    let entered = Arc::new(std::sync::Barrier::new(2));
    let release = Arc::new(std::sync::Barrier::new(2));
    let entered_hook = entered.clone();
    let release_hook = release.clone();
    let _hook = install_supervisor_access_hook_for_test(Arc::new(move || {
        entered_hook.wait();
        release_hook.wait();
    }));
    // The resolver stands in for a running thread that holds the pin:
    // cleanup waits for it rather than finding the program stalled.
    let resolving = crate::shutdown::HostSource::register();
    let resolver = std::thread::spawn(move || resolve_supervisor_running(token));
    entered.wait();

    let (done_tx, done_rx) = std::sync::mpsc::channel();
    let cleanup = std::thread::spawn(move || {
        crate::scheduler::hew_runtime_cleanup();
        done_tx.send(()).expect("cleanup completion receiver");
    });
    // Cleanup retires the supervisor routes before it waits for the pin.
    wait_until(|| crate::lifetime::local_handles::current_supervisor_counts_for_test().0 == 0);
    assert!(matches!(
        done_rx.try_recv(),
        Err(std::sync::mpsc::TryRecvError::Empty)
    ));

    release.wait();
    resolver.join().expect("resolver thread");
    drop(resolving);
    cleanup.join().expect("cleanup thread");
    done_rx.recv().expect("cleanup completion");
}

#[test]
fn owned_stop_returns_root_to_cleanup_when_access_close_fails() {
    let _rt = crate::runtime_test_guard();
    let sup = new_supervisor(STRATEGY_ONE_FOR_ONE, 1, 1_000_000_000, None);
    assert!(!sup.is_null());
    // Mirror the deferred/token handoff: canonical cleanup ownership is
    // removed only after teardown admission and the exact owner claim.
    // SAFETY: `sup` remains live through this fail-closed handoff.
    unsafe { roots::hew_shutdown_register_supervisor(sup) };
    // SAFETY: `sup` is a live supervisor in the current runtime.
    let teardown = unsafe { begin_teardown(sup) }.expect("teardown lease");
    assert_eq!(
        claim_supervisor_teardown(sup),
        crate::lifetime::local_handles::TeardownClaim::Won
    );
    // SAFETY: the teardown owner now holds the allocation exclusively.
    unsafe { roots::hew_shutdown_unregister_supervisor(sup) };

    FAIL_NEXT_SUPERVISOR_ACCESS_CLOSE.with(|slot| slot.set(true));
    // SAFETY: the exact teardown owner hands over the live allocation; a
    // worker-less runtime runs the teardown here.
    unsafe { teardown::publish_teardown(sup, teardown.clone()) };

    assert!(
        crate::shutdown::is_supervisor_registered_for_test(sup),
        "failed access close must return the top-level allocation to cleanup"
    );
    // The handoff remains claimed until canonical post-worker cleanup so a
    // racing worker cannot become a second destructor.
    // SAFETY: the restored root keeps `sup` live until cleanup below.
    assert!(unsafe { teardown_is_claimed(sup) });
    drop(teardown);
    crate::scheduler::hew_runtime_cleanup();
}

#[test]
fn refused_stop_keeps_a_handed_back_root_for_cleanup() {
    let _rt = crate::runtime_test_guard();
    let sup = new_supervisor(STRATEGY_ONE_FOR_ONE, 1, 1_000_000_000, None);
    assert!(!sup.is_null());
    // A teardown owner that ran out of time hands the allocation back to
    // canonical cleanup as a root and keeps its claim.
    assert_eq!(
        claim_supervisor_teardown(sup),
        crate::lifetime::local_handles::TeardownClaim::Won
    );
    // SAFETY: the claimed allocation stays live through this handback.
    unsafe { return_supervisor_to_runtime_cleanup(sup) };
    // Shutdown takes each root before stopping it; the claim refuses.
    let taken = roots::take_supervisor_roots();
    assert_eq!(taken.len(), 1);
    assert!(!crate::shutdown::is_supervisor_registered_for_test(sup));
    for root in taken {
        root.stop();
    }
    assert!(
        crate::shutdown::is_supervisor_registered_for_test(sup),
        "a refused stop must leave the handed-back root to canonical cleanup"
    );
    // Cleanup asserts that no supervisor control survives it.
    crate::scheduler::hew_runtime_cleanup();
    assert!(
        crate::runtime::default_runtime_ptr(Ordering::Acquire).is_null(),
        "cleanup must reclaim the handed-back supervisor and the runtime"
    );
}

/// A stop request returns at once, even from the dispatch of a child it
/// stops. A runtime without workers runs the teardown to the wait it can
/// never leave and hands the tree back to runtime cleanup, which
/// reclaims it.
#[test]
fn worker_less_stop_hands_a_tree_it_cannot_finish_back_to_cleanup() {
    let _rt = crate::runtime_test_guard();
    // SAFETY: this test owns the supervisor tree and only mutates the
    // current actor context within the test thread.
    unsafe {
        let (sup, child, _self_actor) = make_supervisor_with_child();
        roots::hew_shutdown_register_supervisor(sup);
        let child_id = (*child).id;
        (*child)
            .actor_state
            .store(HewActorState::Running as i32, Ordering::Release);

        let ctx = TestExecutionContext::install(HewExecutionContext {
            actor: child,
            actor_id: child_id,
            ..HewExecutionContext::default()
        });
        hew_supervisor_stop(sup);
        assert!(
            actor::is_actor_live_with_id(child_id, child),
            "the stop returns while the child's turn still runs"
        );
        assert!(
            crate::shutdown::is_supervisor_registered_for_test(sup),
            "the tree no worker can finish goes back to runtime cleanup"
        );
        assert!(teardown_is_claimed(sup), "cleanup is its only destructor");

        drop(ctx);
        (*child)
            .actor_state
            .store(HewActorState::Stopped as i32, Ordering::Release);
        crate::scheduler::hew_runtime_cleanup();
        assert!(crate::runtime::default_runtime_ptr(Ordering::Acquire).is_null());
    }
}

#[test]
fn stop_supervisor_from_child_terminate_returns_at_once() {
    let _rt = crate::runtime_test_guard();
    // SAFETY: the unfinished terminate keeps the child allocated until its
    // owner releases the gate after observing the reentrant stop return.
    unsafe {
        let (sup, child, _self_actor) = make_supervisor_with_child();
        roots::hew_shutdown_register_supervisor(sup);
        let child_id = (*child).id;
        (*child)
            .actor_state
            .store(HewActorState::Stopped as i32, Ordering::Release);
        (*child).terminate_called.store(true, Ordering::Release);
        (*child).terminate_finished.store(false, Ordering::Release);

        let (returned_tx, returned_rx) = std::sync::mpsc::channel();
        let supervisor_addr = sup as usize;
        let child_addr = child as usize;
        let callback = std::thread::spawn(move || {
            let _ctx = TestExecutionContext::install(HewExecutionContext {
                actor: child_addr as *mut HewActor,
                actor_id: child_id,
                ..HewExecutionContext::default()
            });
            hew_supervisor_stop(supervisor_addr as *mut HewSupervisor);
            returned_tx.send(()).unwrap();
        });
        let returned = returned_rx.recv_timeout(Duration::from_secs(2));
        (*child).terminate_finished.store(true, Ordering::Release);
        callback.join().unwrap();
        assert!(
            returned.is_ok(),
            "reentrant supervisor stop must return before terminate completes"
        );
        // No worker runs the rest: the tree went back to runtime cleanup.
        assert!(crate::shutdown::is_supervisor_registered_for_test(sup));
        crate::scheduler::hew_runtime_cleanup();
        assert!(crate::runtime::default_runtime_ptr(Ordering::Acquire).is_null());
    }
}

// The report is written once for a program, so the stall is forced in a
// process of its own.
#[cfg(all(feature = "stall-dump", not(miri)))]
#[test]
fn a_stall_report_is_followed_by_the_stall_dump() {
    const CHILD: &str = "HEW_TEST_STALL_DUMP";
    let _rt = crate::runtime_test_guard();
    if std::env::var_os(CHILD).is_some() {
        // SAFETY: this process owns the supervisor tree and exits with it.
        unsafe {
            make_supervisor_with_child();
        }
        let _ = crate::program_end::recover_stall(|| true);
        crate::output::flush();
        std::process::exit(0);
    }
    let child = std::process::Command::new(std::env::current_exe().unwrap())
        .args([
            "--exact",
            "supervisor::teardown_tests::a_stall_report_is_followed_by_the_stall_dump",
            "--nocapture",
        ])
        .env(CHILD, "1")
        .output()
        .unwrap();
    assert!(child.status.success(), "child exited with {}", child.status);
    let stderr = String::from_utf8_lossy(&child.stderr);
    let report = stderr
        .find("hew: program cannot finish")
        .unwrap_or_else(|| panic!("no stall report in {stderr}"));
    let dump = &stderr[report..];
    assert!(
        dump.contains("stall-dump: ") && dump.contains("Forest"),
        "the dump shows what the tree holds: {stderr}"
    );
}

#[test]
fn child_get_live_returns_handle() {
    let _rt = crate::runtime_test_guard();
    // SAFETY: test owns the supervisor tree; cleans up after assertions.
    unsafe {
        let (sup, child, _self_actor) = make_supervisor_with_child();

        let result = hew_supervisor_child_get(sup, 0);
        assert_eq!(result.tag, 0, "expected Live (tag=0)");
        assert_eq!(result.reason, ChildSlotReason::Ok as u8);
        assert_eq!(result.handle, child);

        hew_supervisor_stop(sup);
    }
}

/// Stable role lookup returns the child's semantic identity, never its
/// allocation address, and the supervisor token fails closed after stop.
#[test]
fn local_pid_child_get_returns_token_and_rejects_retired_supervisor() {
    let _rt = crate::runtime_test_guard();
    // SAFETY: the test owns the complete tree and retains only stable scalar
    // identities after stop reclaims the raw allocations.
    unsafe {
        let (sup, child, _self_actor) = make_supervisor_with_child();
        let supervisor_token = (*sup).local_pid_id;
        let child_token = (*child).local_pid_id;

        let live = hew_local_pid_supervisor_child_get(supervisor_token, 0);
        assert_eq!(live.tag, 0);
        assert_eq!(live.reason, ChildSlotReason::Ok as u8);
        assert_eq!(live.handle as usize, usize::from(child_token));
        assert_ne!(
            live.handle, child,
            "stable lookup exposed a raw child pointer"
        );

        let unknown = hew_local_pid_supervisor_child_get(supervisor_token, 1);
        assert_eq!(unknown.tag, 2);
        assert_eq!(unknown.reason, ChildSlotReason::UnknownSlot as u8);
        assert!(unknown.handle.is_null());

        hew_supervisor_stop(sup);
        let retired = hew_local_pid_supervisor_child_get(supervisor_token, 0);
        assert_eq!(retired.tag, 2);
        assert_eq!(retired.reason, ChildSlotReason::SupervisorShutdown as u8);
        assert!(retired.handle.is_null());
    }
}

unsafe fn bounded_child() -> *mut HewActor {
    // SAFETY: the options are live for the call and name no state.
    unsafe {
        let opts = actor::HewActorOpts {
            init_state: ptr::null_mut(),
            state_size: 0,
            dispatch: Some(noop_child_dispatch),
            mailbox_capacity: 1,
            overflow: crate::internal::types::HewOverflowPolicy::Block as i32,
            coalesce_match_fn: None,
            coalesce_fallback: 0,
            budget: 0,
            cycle_capable: 0,
            message_drop_fn: None,
        };
        actor::hew_actor_spawn_opts(&raw const opts)
    }
}

child_constructor!(spawn_bounded, bounded_child());

#[test]
fn native_capacity_wait_follows_a_replaced_supervised_role() {
    use crate::mailbox::native::{
        hew_actor_send_wait_free, hew_actor_send_wait_new, hew_actor_send_wait_poll,
    };
    use crate::wake::blocking::Readiness;
    unsafe extern "C" fn drop_empty(_payload: *mut c_void) {}
    let _rt = crate::runtime_test_guard();
    let sched = crate::scheduler::NoWorkerSchedulerForTest::install();
    let (ready, waker) = Readiness::new();
    // SAFETY: the worker-less fixture owns the supervisor and both incarnations.
    unsafe {
        let sup = spawn_tree(
            STRATEGY_ONE_FOR_ONE,
            1,
            &[role(ROLE_KIND_ACTOR, RESTART_PERMANENT, 0, spawn_bounded)],
        );
        let old_child = (*sup).roster.lock_or_recover().children[0];
        let old_id = (*old_child).id;
        let role = hew_supervisor_native_role_owner((*sup).local_pid_id, 0, false);
        let old_mailbox = (*old_child).mailbox.cast::<crate::mailbox::HewMailbox>();
        assert_eq!(
            crate::mailbox::hew_mailbox_send(old_mailbox, 1, ptr::null_mut(), 0),
            0
        );
        let caller = crate::actor_caller::HewSender::local();
        let wait = hew_actor_send_wait_new(
            role,
            7,
            ptr::null_mut(),
            0,
            drop_empty,
            waker.descriptor(),
            None,
            1,
            &raw const caller,
            core::ptr::null(),
        );
        assert_eq!(
            hew_actor_send_wait_poll(wait),
            crate::actor_native::HewSubmitStatus::Pending as i32
        );
        assert!(!ready.take_ready());
        actor::hew_actor_trap(old_child, 1);
        while sched.activate_one_global() {}
        assert!(
            ready.take_ready(),
            "retiring the old mailbox wakes its waiter"
        );
        let replacement = (*sup).roster.lock_or_recover().children[0];
        assert_ne!((*replacement).id, old_id);
        let replacement_mailbox = (*replacement).mailbox.cast::<crate::mailbox::HewMailbox>();
        assert_eq!(
            crate::mailbox::hew_mailbox_send(replacement_mailbox, 2, ptr::null_mut(), 0),
            0
        );
        assert_eq!(
            hew_actor_send_wait_poll(wait),
            crate::actor_native::HewSubmitStatus::Pending as i32
        );
        assert!(!ready.take_ready());
        let filler = crate::mailbox::hew_mailbox_try_recv(replacement_mailbox);
        assert!(!filler.is_null());
        crate::mailbox::hew_msg_node_free(filler);
        assert!(
            ready.take_ready(),
            "the same role waiter must subscribe to its new mailbox"
        );
        assert_eq!(
            hew_actor_send_wait_poll(wait),
            crate::actor_native::HewSubmitStatus::Accepted as i32
        );
        let request = crate::mailbox::hew_mailbox_try_recv(replacement_mailbox);
        assert!(!request.is_null());
        assert_eq!((*request).msg_type, 7);
        crate::mailbox::hew_msg_node_free(request);
        hew_actor_send_wait_free(wait);
        assert!(scheduler::discard_queued_actor_for_test(replacement));
        (*replacement)
            .actor_state
            .store(HewActorState::Idle as i32, Ordering::Release);
        hew_supervisor_stop(sup);
    }
    drop(waker);
    assert_eq!(Arc::strong_count(&ready), 1);
}

/// An out-of-range key returns Dead(UnknownSlot).
#[test]
fn child_get_unknown_key_returns_dead_unknown_slot() {
    let _rt = crate::runtime_test_guard();
    // SAFETY: test owns the supervisor tree.
    unsafe {
        let (sup, _child, _self_actor) = make_supervisor_with_child();

        // Key 1 is out of range (only key 0 is declared).
        let result = hew_supervisor_child_get(sup, 1);
        assert_eq!(result.tag, 2, "expected Dead (tag=2)");
        assert_eq!(result.reason, ChildSlotReason::UnknownSlot as u8);
        assert!(result.handle.is_null());

        hew_supervisor_stop(sup);
    }
}

/// A null supervisor pointer returns Dead(SupervisorShutdown).
#[test]
fn child_get_null_sup_returns_dead_supervisor_shutdown() {
    // SAFETY: null pointer is the input we are testing; the function must
    // handle it gracefully and return Dead(SupervisorShutdown) without UB.
    let result = unsafe { hew_supervisor_child_get(ptr::null_mut(), 0) };
    assert_eq!(result.tag, 2, "expected Dead (tag=2)");
    assert_eq!(result.reason, ChildSlotReason::SupervisorShutdown as u8);
    assert!(result.handle.is_null());
}

#[test]
fn native_restart_wait_returns_once_a_fault_rules_the_role_gone() {
    let _rt = crate::runtime_test_guard();
    let (ready, waker) = crate::wake::blocking::Readiness::new();
    // SAFETY: no workers run, and the test owns the tree.
    let (healthy, ruled, notified) = unsafe {
        let (sup, child, _self_actor) = make_supervisor_with_child();
        let wait = role::restart_wait(
            (*sup).local_pid_id,
            role_book::Slot::actor(0),
            waker.descriptor(),
        );
        let healthy = hew_supervisor_native_restart_wait_poll(wait);
        actor::hew_actor_trap(child, 1);
        let notified = ready.take_ready();
        let ruled = hew_supervisor_native_restart_wait_poll(wait);
        hew_supervisor_native_restart_wait_free(wait);
        hew_supervisor_stop(sup);
        crate::exit_status::reset_process_exit_status();
        (healthy, ruled, notified)
    };
    assert_eq!(healthy, 1, "a healthy occupant needs no restart wait");
    assert!(notified, "the ruling's write wakes the registered observer");
    assert_eq!(
        ruled, 1,
        "a temporary role a fault rules gone is settled at once"
    );
}

#[test]
fn native_restart_wait_survives_supervisor_reclamation() {
    let _rt = crate::runtime_test_guard();
    let (ready, waker) = crate::wake::blocking::Readiness::new();
    // SAFETY: the test owns the tree and observer. No worker runs, and the
    // observer must use its stable identity after teardown frees the tree.
    unsafe {
        let sup = spawn_tree(
            STRATEGY_ONE_FOR_ONE,
            1,
            &[HewNativeChildSpec {
                backoff_initial_ns: HOUR_NS,
                backoff_maximum_ns: HOUR_NS,
                ..role(ROLE_KIND_ACTOR, RESTART_PERMANENT, 0, spawn_plain)
            }],
        );
        let wait = role::restart_wait(
            (*sup).local_pid_id,
            role_book::Slot::actor(0),
            waker.descriptor(),
        );
        // The crash's restart waits out its delay.
        let child = (*sup).roster.lock_or_recover().children[0];
        actor::hew_actor_trap(child, 1);
        assert_eq!(hew_supervisor_native_restart_wait_poll(wait), 0);
        assert!(
            !crate::lifetime::local_handles::current_supervisor_control_for_raw(
                (*sup).local_pid_id,
                sup
            )
            .is_some_and(|control| control.has_pins()),
            "a suspended observer cannot retain an allocation pin"
        );
        hew_supervisor_stop(sup);
        assert!(ready.take_ready(), "shutdown wakes the restart observer");
        assert_eq!(hew_supervisor_native_restart_wait_poll(wait), 1);
        hew_supervisor_native_restart_wait_free(wait);
    }
    crate::exit_status::reset_process_exit_status();
}

/// A role whose nested owner has left its parent's slot answers for the
/// actor that last held it: from that owner's live roster while its route
/// is open, then from the ends it recorded as the route closed, which
/// outlive both allocations while the role is named.
#[test]
fn a_role_past_a_vacant_nested_owner_answers_for_its_last_occupant() {
    use crate::lifetime::local_handles::{
        current_supervisor_role_owner, hew_actor_handle_release, hew_actor_handle_retain,
        SupervisorRoleKind,
    };
    let _rt = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::RealSchedulerForTest::install();
    // SAFETY: the test owns the tree, and the nested owner lives until its
    // stop below.
    unsafe {
        let root = spawn_tree(
            STRATEGY_ONE_FOR_ONE,
            1,
            &[role(
                ROLE_KIND_SUPERVISOR,
                RESTART_TEMPORARY,
                0,
                spawn_over_plain,
            )],
        );
        let inner = nested_supervisor(root);
        let child = (*inner).roster.lock_or_recover().children[0];
        hew_actor_handle_retain((*root).local_pid_id);
        let owner =
            current_supervisor_role_owner((*root).local_pid_id, 0, SupervisorRoleKind::Supervisor);
        let leaf = current_supervisor_role_owner(owner, 0, SupervisorRoleKind::Actor);
        let answer = || current_actor_role(leaf);

        actor::hew_actor_trap(child, 1);
        // The lookup answers Dead from the ruling as soon as the crash
        // begins; the role is read once the slot has emptied.
        wait_until(|| matches!(answer(), RoleOccupant::Vacant(_)));
        let crashed = answer();
        assert!(
            matches!(crashed, RoleOccupant::Vacant(end) if end.code == 1 && end.link_crash().is_some()),
            "the temporary leaf crashed out of its slot: {crashed:?}"
        );

        let inner_end =
            crate::lifetime::local_handles::current_supervisor_completion((*inner).local_pid_id)
                .expect("the nested owner has a completion");
        hew_supervisor_stop(inner);
        wait_until(|| inner_end.is_finished());
        assert_eq!(answer(), crashed, "read from the ends it recorded");
        hew_supervisor_stop(root);
        assert_eq!(answer(), crashed, "the named role keeps both owners' ends");
        hew_actor_handle_release(leaf);
    }
}

/// A non-null child supervisor returns Live with the bit-cast pointer.
#[test]
fn nested_get_live_returns_handle() {
    let _rt = crate::runtime_test_guard();
    // SAFETY: test owns both supervisor trees; cleans up after assertions.
    unsafe {
        let sup = spawn_tree(
            STRATEGY_ONE_FOR_ONE,
            1,
            &[role(
                ROLE_KIND_SUPERVISOR,
                RESTART_TEMPORARY,
                0,
                spawn_over_plain,
            )],
        );
        let child_sup = nested_supervisor(sup);
        let result = hew_supervisor_nested_get(sup, 0);
        assert_eq!(result.tag, 0, "expected Live (tag=0)");
        assert_eq!(result.reason, ChildSlotReason::Ok as u8);
        // The handle carries the *mut HewSupervisor bit-pattern.
        assert_eq!(result.handle, child_sup.cast::<HewActor>());

        hew_supervisor_stop(sup);
    }
}

/// A key beyond the nested roles returns `Dead(UnknownSlot)`.
#[test]
fn nested_get_unknown_key_returns_dead_unknown_slot() {
    let _rt = crate::runtime_test_guard();
    // SAFETY: test owns the supervisor tree.
    unsafe {
        let (sup, _child, _self_actor) = make_supervisor_with_child();
        // No nested supervisors added; key 0 is out of range.
        let result = hew_supervisor_nested_get(sup, 0);
        assert_eq!(result.tag, 2, "expected Dead (tag=2)");
        assert_eq!(result.reason, ChildSlotReason::UnknownSlot as u8);
        assert!(result.handle.is_null());

        hew_supervisor_stop(sup);
    }
}

/// Park a token stop that has claimed teardown and taken the root, just
/// before it frees the supervisor. Returns the join handle and the sender
/// that releases it.
fn park_claimed_token_stop(
    token: crate::lifetime::local_handles::HewLocalPidId,
) -> (
    std::thread::JoinHandle<c_int>,
    std::sync::mpsc::Sender<()>,
    SupervisorTestHookGuard,
) {
    const HANDSHAKE: Duration = Duration::from_secs(10);
    let (entered_tx, entered_rx) = std::sync::mpsc::channel();
    let (release_tx, release_rx) = std::sync::mpsc::channel::<()>();
    let release_rx = Mutex::new(release_rx);
    let hook = install_supervisor_teardown_hook_for_test(Arc::new(move || {
        entered_tx.send(()).expect("test waits for the parked stop");
        release_rx
            .lock_or_recover()
            .recv_timeout(HANDSHAKE)
            .expect("test releases the parked stop");
    }));
    let stop = std::thread::spawn(move || hew_local_pid_supervisor_stop(token));
    entered_rx
        .recv_timeout(HANDSHAKE)
        .expect("token stop reaches its teardown");
    (stop, release_tx, hook)
}

/// A raw stop that loses the claim to a live token stop (as a budget
/// escalation starts) must not touch the supervisor: restoring its root
/// would leave cleanup a pointer the winner frees.
#[test]
fn raw_stop_losing_to_a_live_token_stop_leaves_its_root_alone() {
    let _rt = crate::runtime_test_guard();
    // SAFETY: this test owns the fresh tree until the token stop frees it;
    // the raw stop runs while the parked winner keeps it allocated.
    unsafe {
        let (sup, _child, _self_actor) = make_supervisor_with_child();
        assert!(crate::shutdown::is_supervisor_registered_for_test(sup));
        let token = (*sup).local_pid_id;
        // Shutdown's root sweep took the root before the token stop claimed.
        roots::hew_shutdown_unregister_supervisor(sup);
        let (stop, release, hook) = park_claimed_token_stop(token);
        hew_supervisor_stop(sup);
        let restored_while_owned = crate::shutdown::is_supervisor_registered_for_test(sup);
        release.send(()).unwrap();
        let rc = stop.join().unwrap();
        drop(hook);
        let dangling = crate::shutdown::is_supervisor_registered_for_test(sup);
        if dangling {
            // Keep cleanup off the freed allocation before failing.
            roots::hew_shutdown_unregister_supervisor(sup);
        }
        assert_eq!(rc, 0, "the token stop owns and completes teardown");
        assert!(
            !restored_while_owned && !dangling,
            "the losing raw stop restored a root its winner freed"
        );
    }
}

/// The shutdown sweep takes a root that a token stop then claims and
/// frees before the sweep reaches it. Stopping the taken root must not
/// read the freed allocation or restore it.
#[test]
fn swept_root_freed_by_a_token_stop_is_not_touched() {
    let _rt = crate::runtime_test_guard();
    // SAFETY: this test owns the fresh tree until the token stop frees it.
    unsafe {
        let (sup, _child, _self_actor) = make_supervisor_with_child();
        let token = (*sup).local_pid_id;
        let swept = roots::take_supervisor_roots();
        assert_eq!(swept.len(), 1);
        assert_eq!(hew_local_pid_supervisor_stop(token), 0);
        for root in swept {
            root.stop();
        }
        let dangling = crate::shutdown::is_supervisor_registered_for_test(sup);
        if dangling {
            // Keep cleanup off the freed allocation before failing.
            roots::hew_shutdown_unregister_supervisor(sup);
        }
        assert!(!dangling, "the sweep restored a root a token stop freed");
    }
}

/// A sweep that takes a root while its token stop is still tearing it
/// down leaves the allocation to that stop.
#[test]
fn swept_root_with_a_live_token_stop_is_left_to_its_owner() {
    let _rt = crate::runtime_test_guard();
    // SAFETY: the parked token stop keeps the allocation live until it is
    // released; the sweep only touches it through its claim outcome.
    unsafe {
        let (sup, _child, _self_actor) = make_supervisor_with_child();
        let token = (*sup).local_pid_id;
        let swept = roots::take_supervisor_roots();
        let (stop, release, hook) = park_claimed_token_stop(token);
        for root in swept {
            root.stop();
        }
        let restored_while_owned = crate::shutdown::is_supervisor_registered_for_test(sup);
        release.send(()).unwrap();
        let rc = stop.join().unwrap();
        drop(hook);
        let dangling = crate::shutdown::is_supervisor_registered_for_test(sup);
        if dangling {
            roots::hew_shutdown_unregister_supervisor(sup);
        }
        assert_eq!(rc, 0);
        assert!(
            !restored_while_owned && !dangling,
            "the sweep restored a root its live owner freed"
        );
    }
}

/// A shutdown sweep that takes a root the moment its owner hands it back
/// must restore it, or nothing reclaims the allocation.
#[test]
fn sweep_taking_a_root_as_it_is_handed_back_restores_it() {
    let _rt = crate::runtime_test_guard();
    let sup = new_supervisor(STRATEGY_ONE_FOR_ONE, 1, 1_000_000_000, None);
    assert!(!sup.is_null());
    // SAFETY: as above.
    unsafe { roots::hew_shutdown_register_supervisor(sup) };
    // SAFETY: as above.
    let teardown = unsafe { begin_teardown(sup) }.expect("lease");
    assert_eq!(
        claim_supervisor_teardown(sup),
        crate::lifetime::local_handles::TeardownClaim::Won
    );
    // SAFETY: as above.
    unsafe { roots::hew_shutdown_unregister_supervisor(sup) };
    let observed = Arc::new(std::sync::atomic::AtomicUsize::new(0));
    let seen = Arc::clone(&observed);
    crate::supervisor::teardown::HANDBACK_ROOT_RESTORED_HOOK.with(|h| {
        h.set(Some(Box::new(move || {
            // The shutdown sweep (another thread in production).
            let taken = roots::take_supervisor_roots();
            seen.store(taken.len(), Ordering::SeqCst);
            for root in taken {
                root.stop();
            }
        })));
    });
    FAIL_NEXT_SUPERVISOR_ACCESS_CLOSE.with(|slot| slot.set(true));
    // SAFETY: the exact teardown owner hands over the live allocation; a
    // worker-less runtime runs the teardown here.
    unsafe { teardown::publish_teardown(sup, teardown.clone()) };
    let registered = crate::shutdown::is_supervisor_registered_for_test(sup);
    if !registered {
        // Restore the root so cleanup reclaims it before the test fails.
        // SAFETY: still live; claimed by the handed-back owner.
        unsafe { roots::hew_shutdown_register_supervisor(sup) };
    }
    drop(teardown);
    crate::scheduler::hew_runtime_cleanup();
    assert_eq!(observed.load(Ordering::SeqCst), 1, "sweep saw the root");
    assert!(
        registered,
        "sweep inside the handback window dropped the root"
    );
}

#[test]
fn nested_supervisor_teardown_retains_unvisited_siblings_when_its_scheduler_stops() {
    let _rt = crate::runtime_test_guard();
    // SAFETY: test owns parent and both attached nested supervisors until handback cleanup.
    unsafe {
        let nested = |rank| {
            role(
                ROLE_KIND_SUPERVISOR,
                RESTART_TEMPORARY,
                rank,
                spawn_over_plain,
            )
        };
        let parent = spawn_tree(STRATEGY_ONE_FOR_ONE, 1, &[nested(0), nested(1)]);
        (*parent)
            .roster
            .lock_or_recover()
            .retiring_children
            .push(Arc::new(
                crate::actor_native::NativeActorCompletion::default(),
            ));

        roots::hew_shutdown_register_supervisor(parent);
        let teardown = begin_teardown(parent).expect("lease");
        assert_eq!(
            claim_supervisor_teardown(parent),
            crate::lifetime::local_handles::TeardownClaim::Won
        );
        roots::hew_shutdown_unregister_supervisor(parent);

        crate::runtime::rt_current()
            .scheduler
            .set_shutdown_for_test();
        teardown::publish_teardown(parent, teardown.clone());
        assert!(
            crate::shutdown::is_supervisor_registered_for_test(parent),
            "a retiring child its stopped scheduler cannot finish hands the tree back after the first child"
        );
        drop(teardown);

        let remaining_nested = (*parent)
            .roster
            .lock_or_recover()
            .nested
            .iter()
            .filter(|nested| nested.token != crate::lifetime::local_handles::HewLocalPidId::INVALID)
            .count();
        assert_eq!(
            remaining_nested, 1,
            "unvisited nested child supervisor must remain rooted in parent roster"
        );

        (*parent).roster.lock_or_recover().retiring_children.clear();
        crate::scheduler::hew_runtime_cleanup();
    }
}
