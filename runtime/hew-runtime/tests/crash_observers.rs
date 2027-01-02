//! What a crash tells the rest of the runtime: links, monitors, the crash log
//! and deterministic fault injection.

#![allow(
    clippy::undocumented_unsafe_blocks,
    reason = "Integration test — actor FFI is inherently raw; SAFETY notes on unsafe blocks where load-bearing"
)]

#[path = "common/testkit.rs"]
mod testkit;

use std::ffi::c_void;
use std::sync::atomic::{AtomicI32, Ordering};
use std::sync::{Condvar, Mutex};
use std::time::{Duration, Instant};

use hew_runtime::actor::hew_actor_send;
use hew_runtime::crash::{hew_crash_log_count, last_crash};
use hew_runtime::deterministic::{hew_deterministic_reset, hew_fault_inject_crash};
use hew_runtime::link::hew_actor_link;
use hew_runtime::mailbox_header::HewSysMsg;
use hew_runtime::monitor::{hew_actor_demonitor, register_actor_monitor, HewDownMessage};
use testkit::{ensure_scheduler, HewActorState, TestActor};

/// Global lock to serialize all tests in this file.
///
/// Tests share mutable global state: the fault injection table (cleared by
/// `hew_deterministic_reset`), dispatch counters, and the crash log.  Running
/// them in parallel causes one test's `hew_deterministic_reset` to clear
/// faults injected by another, leading to flaky failures.
static TEST_LOCK: std::sync::Mutex<()> = std::sync::Mutex::new(());

// ── Dispatch counters ────────────────────────────────────────────────────

struct DispatchSignal {
    count: Mutex<i32>,
    cond: Condvar,
}

impl DispatchSignal {
    const fn new() -> Self {
        Self {
            count: Mutex::new(0),
            cond: Condvar::new(),
        }
    }

    fn reset(&self) {
        *self.count.lock().unwrap() = 0;
    }

    fn record_dispatch(&self) {
        let mut count = self.count.lock().unwrap();
        *count += 1;
        self.cond.notify_all();
    }

    fn wait_for(&self, expected: i32, timeout: Duration) -> bool {
        let deadline = Instant::now() + timeout;
        let mut count = self.count.lock().unwrap();
        while *count < expected {
            let remaining = deadline.saturating_duration_since(Instant::now());
            if remaining.is_zero() {
                return false;
            }
            let (guard, result) = self.cond.wait_timeout(count, remaining).unwrap();
            count = guard;
            if result.timed_out() && *count < expected {
                return false;
            }
        }
        true
    }
}

/// Counts how many times the child dispatch function has been called.
static DISPATCH_COUNT: AtomicI32 = AtomicI32::new(0);
static DISPATCH_SIGNAL: DispatchSignal = DispatchSignal::new();

/// Simple dispatch: increments counter.
unsafe extern "C-unwind" fn counting_dispatch(
    _ctx: *mut hew_runtime::execution_context::HewExecutionContext,
    _state: *mut c_void,
    _msg_type: i32,
    _data: *mut c_void,
    _data_size: usize,
    _borrow_mode: i32,
) -> *mut c_void {
    DISPATCH_COUNT.fetch_add(1, Ordering::SeqCst);
    DISPATCH_SIGNAL.record_dispatch();
    std::ptr::null_mut()
}

#[derive(Clone, Debug, Default)]
struct MonitorDispatchState {
    total_dispatches: usize,
    down_messages: Vec<HewDownMessage>,
}

struct MonitorDispatchSignal {
    state: Mutex<MonitorDispatchState>,
    cond: Condvar,
}

impl MonitorDispatchSignal {
    const fn new() -> Self {
        Self {
            state: Mutex::new(MonitorDispatchState {
                total_dispatches: 0,
                down_messages: Vec::new(),
            }),
            cond: Condvar::new(),
        }
    }

    fn reset(&self) {
        *self.state.lock().unwrap() = MonitorDispatchState::default();
    }

    /// Count an APPLICATION message. The watcher's two channels are separate
    /// entry points now, so both feed this one counter to keep
    /// `total_dispatches` meaning "messages this actor processed".
    fn record_user_dispatch(&self) {
        let mut state = self.state.lock().unwrap();
        state.total_dispatches += 1;
        self.cond.notify_all();
    }

    fn record_dispatch(&self, sys_msg: i32, data: *mut c_void, data_size: usize) {
        let mut state = self.state.lock().unwrap();
        state.total_dispatches += 1;
        if sys_msg == HewSysMsg::Down.as_i32()
            && !data.is_null()
            && data_size == std::mem::size_of::<HewDownMessage>()
        {
            // SAFETY: Down payload size matches HewDownMessage.
            let down = unsafe { (data.cast::<HewDownMessage>().cast_const()).read_unaligned() };
            state.down_messages.push(down);
        }
        self.cond.notify_all();
    }

    fn snapshot(&self) -> MonitorDispatchState {
        self.state.lock().unwrap().clone()
    }

    fn wait_for_total_dispatches(&self, expected: usize, timeout: Duration) -> bool {
        let mut state = self.state.lock().unwrap();
        let deadline = Instant::now() + timeout;
        while state.total_dispatches < expected {
            let remaining = deadline.saturating_duration_since(Instant::now());
            if remaining.is_zero() {
                return false;
            }
            let (guard, result) = self.cond.wait_timeout(state, remaining).unwrap();
            state = guard;
            if result.timed_out() && state.total_dispatches < expected {
                return false;
            }
        }
        true
    }

    fn wait_for_down_count(
        &self,
        expected: usize,
        timeout: Duration,
    ) -> Option<Vec<HewDownMessage>> {
        let mut state = self.state.lock().unwrap();
        let deadline = Instant::now() + timeout;
        while state.down_messages.len() < expected {
            let remaining = deadline.saturating_duration_since(Instant::now());
            if remaining.is_zero() {
                return None;
            }
            let (guard, result) = self.cond.wait_timeout(state, remaining).unwrap();
            state = guard;
            if result.timed_out() && state.down_messages.len() < expected {
                return None;
            }
        }
        Some(state.down_messages.clone())
    }
}

static MONITOR_DISPATCH_SIGNAL: MonitorDispatchSignal = MonitorDispatchSignal::new();

unsafe extern "C-unwind" fn monitor_user_dispatch(
    _ctx: *mut hew_runtime::execution_context::HewExecutionContext,
    _state: *mut c_void,
    _msg_type: i32,
    _data: *mut c_void,
    _data_size: usize,
    _borrow_mode: i32,
) -> *mut c_void {
    MONITOR_DISPATCH_SIGNAL.record_user_dispatch();
    std::ptr::null_mut()
}

unsafe extern "C-unwind" fn monitor_sys_dispatch(
    _ctx: *mut hew_runtime::execution_context::HewExecutionContext,
    _state: *mut c_void,
    sys_msg: i32,
    data: *mut c_void,
    data_size: usize,
) -> *mut c_void {
    MONITOR_DISPATCH_SIGNAL.record_dispatch(sys_msg, data, data_size);
    std::ptr::null_mut()
}

unsafe extern "C-unwind" fn noop_dispatch(
    _ctx: *mut hew_runtime::execution_context::HewExecutionContext,
    _state: *mut c_void,
    _msg_type: i32,
    _data: *mut c_void,
    _data_size: usize,
    _borrow_mode: i32,
) -> *mut c_void {
    std::ptr::null_mut()
}

// ── Tests ────────────────────────────────────────────────────────────────

/// Actor links: when a linked actor crashes, EXIT signal is delivered
/// to the linked partner's mailbox. The partner's dispatch receives the
/// EXIT system message (`msg_type` = 103).
#[test]
fn link_delivers_exit_on_crash() {
    static LINK_EXIT_RECEIVED: AtomicI32 = AtomicI32::new(0);
    static LINK_EXIT_SIGNAL: DispatchSignal = DispatchSignal::new();

    unsafe extern "C-unwind" fn exit_detecting_sys_dispatch(
        _ctx: *mut hew_runtime::execution_context::HewExecutionContext,
        _state: *mut c_void,
        sys_msg: i32,
        _data: *mut c_void,
        _data_size: usize,
    ) -> *mut c_void {
        if sys_msg == HewSysMsg::Exit.as_i32() {
            LINK_EXIT_RECEIVED.fetch_add(1, Ordering::SeqCst);
            LINK_EXIT_SIGNAL.record_dispatch();
        }
        std::ptr::null_mut()
    }

    let _guard = TEST_LOCK
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    ensure_scheduler();
    hew_deterministic_reset();
    LINK_EXIT_RECEIVED.store(0, Ordering::SeqCst);
    LINK_EXIT_SIGNAL.reset();

    let actor_a = TestActor::spawn(counting_dispatch);
    let actor_b = TestActor::spawn_with_sys(noop_dispatch, exit_detecting_sys_dispatch);

    // SAFETY: actors are live; reading id and FFI ops use the runtime's contract.
    unsafe {
        hew_actor_link(actor_a.as_ptr(), actor_b.as_ptr());

        let id_a = (*actor_a.as_ptr()).id;
        hew_fault_inject_crash(id_a, 1);
        hew_actor_send(actor_a.as_ptr(), 1, std::ptr::null_mut(), 0);
    }

    assert!(
        actor_a.wait_for_state(HewActorState::Crashed, Duration::from_secs(5)),
        "actor_a should be in Crashed state"
    );

    assert!(
        LINK_EXIT_SIGNAL.wait_for(1, Duration::from_secs(5)),
        "linked actor_b should have received EXIT message (got {})",
        LINK_EXIT_RECEIVED.load(Ordering::SeqCst)
    );

    hew_deterministic_reset();
}

/// Monitor: when monitored actor crashes, watcher receives a DOWN notification.
#[test]
fn monitor_detects_crash() {
    let _guard = TEST_LOCK
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    ensure_scheduler();
    hew_deterministic_reset();
    MONITOR_DISPATCH_SIGNAL.reset();

    let watcher = TestActor::spawn_with_sys(monitor_user_dispatch, monitor_sys_dispatch);
    let target = TestActor::spawn(noop_dispatch);

    // SAFETY: actors are live; monitor/fault-inject/send use runtime contract.
    let (target_id, ref_id) = unsafe {
        let ref_id = register_actor_monitor(watcher.as_ptr(), target.as_ptr())
            .expect("monitor registration");
        assert_ne!(ref_id, 0, "monitor ref_id should be non-zero");

        let target_id = (*target.as_ptr()).id;
        hew_fault_inject_crash(target_id, 1);
        hew_actor_send(target.as_ptr(), 1, std::ptr::null_mut(), 0);
        (target_id, ref_id)
    };

    assert!(
        target.wait_for_state(HewActorState::Crashed, Duration::from_secs(5)),
        "target should enter Crashed state"
    );

    let down_messages = MONITOR_DISPATCH_SIGNAL
        .wait_for_down_count(1, Duration::from_secs(5))
        .expect("watcher should receive a DOWN notification");
    let down = down_messages
        .last()
        .copied()
        .expect("DOWN notification should be recorded");
    assert_eq!(down.monitor_id, ref_id);
    assert_eq!(down.target.kind, 0);
    assert_eq!(down.reason_kind, 2);
    assert_eq!(
        down.target.slot,
        hew_runtime::pid::hew_pid_serial(target_id)
    );

    hew_deterministic_reset();
}

#[test]
fn demonitor_before_crash_suppresses_down() {
    let _guard = TEST_LOCK
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    ensure_scheduler();
    hew_deterministic_reset();
    MONITOR_DISPATCH_SIGNAL.reset();

    let watcher = TestActor::spawn_with_sys(monitor_user_dispatch, monitor_sys_dispatch);
    let target = TestActor::spawn(noop_dispatch);

    // SAFETY: actors are live; monitor/demonitor/fault-inject use runtime contract.
    let target_id = unsafe {
        let ref_id = register_actor_monitor(watcher.as_ptr(), target.as_ptr())
            .expect("monitor registration");
        assert_ne!(ref_id, 0, "monitor ref_id should be non-zero");
        hew_actor_demonitor(ref_id);

        let target_id = (*target.as_ptr()).id;
        hew_fault_inject_crash(target_id, 1);
        hew_actor_send(target.as_ptr(), 1, std::ptr::null_mut(), 0);
        target_id
    };

    assert!(
        target.wait_for_state(HewActorState::Crashed, Duration::from_secs(5)),
        "target should enter Crashed state after injected fault"
    );

    watcher.send_empty(77);
    assert!(
        MONITOR_DISPATCH_SIGNAL.wait_for_total_dispatches(1, Duration::from_secs(5)),
        "watcher should process the probe message"
    );
    let dispatch_state = MONITOR_DISPATCH_SIGNAL.snapshot();
    assert!(
        dispatch_state.down_messages.is_empty(),
        "demonitored watcher must not receive DOWN for actor {target_id}"
    );

    hew_deterministic_reset();
}

/// Monitoring an already-crashed actor resolves immediately with the usual DOWN payload.
#[test]
fn late_monitor_after_crash_delivers_immediate_down() {
    let _guard = TEST_LOCK
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    ensure_scheduler();
    hew_deterministic_reset();
    MONITOR_DISPATCH_SIGNAL.reset();

    let watcher = TestActor::spawn_with_sys(monitor_user_dispatch, monitor_sys_dispatch);
    let target = TestActor::spawn(noop_dispatch);

    // SAFETY: actors are live; reading target id + fault-injecting use runtime contract.
    let target_id = unsafe {
        let id = (*target.as_ptr()).id;
        hew_fault_inject_crash(id, 1);
        hew_actor_send(target.as_ptr(), 1, std::ptr::null_mut(), 0);
        id
    };

    assert!(
        target.wait_for_state(HewActorState::Crashed, Duration::from_secs(5)),
        "target should enter Crashed state before late monitor registration"
    );

    // SAFETY: late monitor on a live watcher+target.
    let ref_id = unsafe {
        register_actor_monitor(watcher.as_ptr(), target.as_ptr()).expect("monitor registration")
    };
    assert_ne!(ref_id, 0, "late monitor should still return a ref_id");

    let down_messages = MONITOR_DISPATCH_SIGNAL
        .wait_for_down_count(1, Duration::from_secs(5))
        .expect("late monitor should receive an immediate DOWN notification");
    let down = down_messages
        .last()
        .copied()
        .expect("DOWN notification should be recorded");
    assert_eq!(down.monitor_id, ref_id);
    assert_eq!(down.target.kind, 0);
    assert_eq!(down.reason_kind, 2);
    assert_eq!(
        down.target.slot,
        hew_runtime::pid::hew_pid_serial(target_id)
    );

    hew_actor_demonitor(ref_id);
    watcher.send_empty(77);
    assert!(
        MONITOR_DISPATCH_SIGNAL.wait_for_total_dispatches(2, Duration::from_secs(5)),
        "watcher should process the immediate DOWN and probe message"
    );
    let dispatch_state = MONITOR_DISPATCH_SIGNAL.snapshot();
    assert_eq!(
        dispatch_state.down_messages.len(),
        1,
        "late monitor should not leave behind a second pending DOWN"
    );

    hew_deterministic_reset();
}

/// Crash forensics: crash reports contain meaningful metadata.
#[test]
fn crash_report_has_metadata() {
    let _guard = TEST_LOCK
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    ensure_scheduler();
    hew_deterministic_reset();

    // Record the crash log count before our test.
    // SAFETY: hew_crash_log_count is total over runtime initialization.
    let log_before = unsafe { hew_crash_log_count() };

    let actor = TestActor::spawn(counting_dispatch);

    // SAFETY: the actor is live while this test holds it.
    let actor_id = unsafe { (*actor.as_ptr()).id };
    // SAFETY: actor is live; fault-injecting uses the runtime contract.
    unsafe {
        hew_fault_inject_crash(actor_id, 1);
        hew_actor_send(actor.as_ptr(), 1, std::ptr::null_mut(), 0);
    }

    // Poll until the crash is recorded.
    // SAFETY: hew_crash_log_count is total over runtime init.
    let report = unsafe {
        let deadline = std::time::Instant::now() + std::time::Duration::from_secs(5);
        loop {
            if hew_crash_log_count() > log_before {
                break;
            }
            assert!(
                std::time::Instant::now() < deadline,
                "timed out waiting for crash log entry (before={log_before})"
            );
            std::thread::sleep(std::time::Duration::from_millis(50));
        }
        last_crash().expect("the ring holds the injected crash")
    };
    assert_eq!(
        report.actor.id, actor_id,
        "the injected crash names its actor"
    );
    assert!(
        report.wall_time_ns > 0,
        "crash record should have a timestamp"
    );

    hew_deterministic_reset();
}

/// Deterministic testing: seed control and fault injection work correctly.
#[test]
fn deterministic_seed_and_fault_injection() {
    let _guard = TEST_LOCK
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    hew_deterministic_reset();

    hew_runtime::deterministic::hew_deterministic_set_seed(12345);
    assert_eq!(
        hew_runtime::deterministic::hew_deterministic_get_seed(),
        12345,
        "seed should be set"
    );

    hew_fault_inject_crash(999, 3);
    assert_eq!(
        hew_runtime::deterministic::hew_fault_count(),
        1,
        "should have 1 fault registered"
    );

    hew_runtime::deterministic::hew_fault_clear_all();
    assert_eq!(
        hew_runtime::deterministic::hew_fault_count(),
        0,
        "faults should be cleared"
    );

    hew_deterministic_reset();
}

// ── State-drop regression for supervisor-spawn paths ────────────────────────
