//! End-to-end bounded execution coverage for the actor message budget
//! on one scheduler worker.
//!
//! # Test-binary isolation
//!
//! This file contains exactly **one** `#[test]` function and is compiled into
//! its own integration-test binary by Cargo (`tests/runtime_bounded_coverage_e2e`).
//! The scheduler and deterministic subsystems are process-global singletons.
//! Correctness of the metric assertions below (e.g. worker count starts at 0,
//! `hew_sched_metrics_active_workers` reflects only activity in this test)
//! depends on this binary being the sole user of those globals.  Do not add
//! further tests here; create a new file if additional coverage is needed.

#![expect(
    clippy::undocumented_unsafe_blocks,
    reason = "FFI integration test; unsafe invariants are documented locally"
)]

use std::ffi::c_void;
use std::sync::{Condvar, Mutex, Once};
use std::time::{Duration, Instant};

use hew_runtime::actor::{
    hew_actor_free, hew_actor_send, hew_actor_set_budget, hew_actor_spawn, HewActor,
};
use hew_runtime::deterministic::{hew_deterministic_reset, hew_deterministic_set_seed};
use hew_runtime::internal::types::HewActorState;
use hew_runtime::mailbox::hew_mailbox_len;
use hew_runtime::scheduler::{
    hew_sched_init, hew_sched_metrics_active_workers, hew_sched_metrics_worker_count,
};

static SCHED_INIT: Once = Once::new();

fn ensure_single_worker_scheduler() {
    // This Once runs exactly once per process.  Because this binary contains
    // only this test, `hew_deterministic_reset()` starts from a clean slate
    // and there are no scheduler metrics from prior tests to account for.
    SCHED_INIT.call_once(|| {
        hew_deterministic_reset();
        // SAFETY: this integration test is the only test in this binary and
        // sets HEW_WORKERS before scheduler initialization.
        unsafe { std::env::set_var("HEW_WORKERS", "1") };
        hew_deterministic_set_seed(1);
        hew_sched_init();
    });

    assert_eq!(
        hew_sched_metrics_worker_count(),
        1,
        "bounded execution test requires a single scheduler worker"
    );
}

struct DispatchGateState {
    started: i32,
    released: i32,
}

struct DispatchGate {
    state: Mutex<DispatchGateState>,
    cond: Condvar,
}

impl DispatchGate {
    const fn new() -> Self {
        Self {
            state: Mutex::new(DispatchGateState {
                started: 0,
                released: 0,
            }),
            cond: Condvar::new(),
        }
    }

    fn reset(&self) {
        let mut state = self.state.lock().unwrap();
        state.started = 0;
        state.released = 0;
    }

    fn wait_for_started(&self, expected: i32, timeout: Duration) -> bool {
        let deadline = Instant::now() + timeout;
        let mut state = self.state.lock().unwrap();
        while state.started < expected {
            let remaining = deadline.saturating_duration_since(Instant::now());
            if remaining.is_zero() {
                return false;
            }
            let (guard, result) = self.cond.wait_timeout(state, remaining).unwrap();
            state = guard;
            if result.timed_out() && state.started < expected {
                return false;
            }
        }
        true
    }

    fn release_through(&self, expected: i32) {
        let mut state = self.state.lock().unwrap();
        assert!(
            state.started >= expected,
            "cannot release dispatch {expected} before it starts (started={})",
            state.started
        );
        if state.released < expected {
            state.released = expected;
            self.cond.notify_all();
        }
    }
}

static DISPATCH_GATE: DispatchGate = DispatchGate::new();

unsafe extern "C-unwind" fn gated_dispatch(
    _ctx: *mut hew_runtime::execution_context::HewExecutionContext,
    _state: *mut c_void,
    _msg_type: i32,
    _data: *mut c_void,
    _data_size: usize,
    _borrow_mode: i32,
) -> *mut c_void {
    let mut state = DISPATCH_GATE.state.lock().unwrap();
    state.started += 1;
    let target = state.started;
    DISPATCH_GATE.cond.notify_all();

    while state.released < target {
        state = DISPATCH_GATE.cond.wait(state).unwrap();
    }
    std::ptr::null_mut()
}

unsafe fn wait_for_actor_state(
    actor: *mut HewActor,
    expected: HewActorState,
    timeout: Duration,
) -> bool {
    let deadline = Instant::now() + timeout;
    loop {
        let state = unsafe {
            (*actor)
                .actor_state
                .load(std::sync::atomic::Ordering::Acquire)
        };
        if state == expected as i32 {
            return true;
        }
        if Instant::now() >= deadline {
            return false;
        }
        std::thread::sleep(Duration::from_millis(10));
    }
}

unsafe fn actor_mailbox_len(actor: *mut HewActor) -> usize {
    unsafe { hew_mailbox_len((*actor).mailbox.cast()) }
}

#[test]
fn single_worker_message_budget_bounds_each_activation() {
    ensure_single_worker_scheduler();
    DISPATCH_GATE.reset();

    unsafe {
        let child = hew_actor_spawn(std::ptr::null_mut(), 0, Some(gated_dispatch));
        assert!(!child.is_null());
        hew_actor_set_budget(child, 1);

        for _ in 0..3 {
            hew_actor_send(child, 1, std::ptr::null_mut(), 0);
        }

        assert!(
            DISPATCH_GATE.wait_for_started(1, Duration::from_secs(5)),
            "first dispatch should start under the single worker scheduler"
        );
        assert_eq!(
            hew_sched_metrics_active_workers(),
            1,
            "single-worker scheduler should report one active worker while the dispatch is blocked"
        );
        assert_eq!(
            actor_mailbox_len(child),
            2,
            "message budget of 1 should leave two queued messages after the first dispatch starts"
        );
        DISPATCH_GATE.release_through(1);

        assert!(
            DISPATCH_GATE.wait_for_started(2, Duration::from_secs(5)),
            "second activation should start after re-enqueue"
        );
        assert_eq!(
            actor_mailbox_len(child),
            1,
            "second activation should consume exactly one additional message"
        );
        DISPATCH_GATE.release_through(2);

        assert!(
            DISPATCH_GATE.wait_for_started(3, Duration::from_secs(5)),
            "third activation should drain the final queued message"
        );
        assert_eq!(
            actor_mailbox_len(child),
            0,
            "third activation should leave the mailbox empty"
        );
        DISPATCH_GATE.release_through(3);
        assert!(
            wait_for_actor_state(child, HewActorState::Idle, Duration::from_secs(5)),
            "child should return to Idle after draining the queued work"
        );

        assert_eq!(hew_actor_free(child), 0);
    }
}
