//! Coverage tests for `io_time` and `timer_wheel`.
//!
//! Duration helpers are pure functions — no global state needed.
//! Timer-wheel tests use the simulated-time API so behaviour is deterministic
//! regardless of CI load.  Because simulated time uses global atomics, tests
//! that toggle it are serialised via `SIMTIME_LOCK`.

// Many tests deliberately exercise raw FFI functions that are inherently unsafe.
#![expect(
    clippy::undocumented_unsafe_blocks,
    reason = "FFI test harness — safety invariants are documented per-test"
)]

use std::ffi::c_void;
use std::ptr;
use std::sync::atomic::{AtomicI32, Ordering};
use std::sync::Mutex;

use hew_runtime::clock::{
    hew_instant_now, hew_milliseconds, hew_now_ms, hew_seconds, hew_sleep_ns, hew_sleep_until_ns,
};
use hew_runtime::deterministic::{hew_simtime_advance_ms, hew_simtime_disable, hew_simtime_enable};
use hew_runtime::timer_wheel::{
    hew_timer_wheel_cancel, hew_timer_wheel_free, hew_timer_wheel_new,
    hew_timer_wheel_next_deadline_ms, hew_timer_wheel_schedule, hew_timer_wheel_schedule_handle,
    hew_timer_wheel_tick,
};

// ── Shared helpers ──────────────────────────────────────────────────────

/// Global lock for tests that mutate simulated-time state.
static SIMTIME_LOCK: Mutex<()> = Mutex::new(());

/// Per-test fire counter (reset before each test that uses it).
static FIRE_COUNT: AtomicI32 = AtomicI32::new(0);

unsafe extern "C" fn counting_cb(_data: *mut c_void) {
    FIRE_COUNT.fetch_add(1, Ordering::SeqCst);
}

/// RAII guard that enables simulated time on construction and disables it
/// on drop, holding the global lock for the duration.
struct SimtimeGuard<'a> {
    _lock: std::sync::MutexGuard<'a, ()>,
}

impl SimtimeGuard<'_> {
    fn new(start_ms: i64) -> Self {
        let lock = SIMTIME_LOCK
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        hew_simtime_enable(start_ms);
        Self { _lock: lock }
    }
}

impl Drop for SimtimeGuard<'_> {
    fn drop(&mut self) {
        hew_simtime_disable();
    }
}

// ═══════════════════════════════════════════════════════════════════════
//  io_time — HewDuration and clock functions
// ═══════════════════════════════════════════════════════════════════════

#[test]
fn duration_seconds_converts_correctly() {
    unsafe {
        let d = hew_seconds(3);
        assert_eq!(d.ms, 3000);
    }
}

#[test]
fn duration_seconds_zero() {
    unsafe {
        let d = hew_seconds(0);
        assert_eq!(d.ms, 0);
    }
}

#[test]
fn duration_milliseconds_converts_correctly() {
    unsafe {
        let d = hew_milliseconds(42);
        assert_eq!(d.ms, 42);
    }
}

#[test]
fn duration_milliseconds_zero() {
    unsafe {
        let d = hew_milliseconds(0);
        assert_eq!(d.ms, 0);
    }
}

#[test]
fn duration_seconds_large_value() {
    unsafe {
        // 86400 seconds = 1 day
        let d = hew_seconds(86400);
        assert_eq!(d.ms, 86_400_000);
    }
}

#[test]
fn now_ms_is_monotonic() {
    let _lock = SIMTIME_LOCK
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    // Two consecutive calls should be non-decreasing.
    unsafe {
        let a = hew_now_ms();
        let b = hew_now_ms();
        assert!(b >= a, "hew_now_ms must be monotonically non-decreasing");
    }
}

#[test]
fn now_ms_respects_simulated_time() {
    let _guard = SimtimeGuard::new(1000);
    unsafe {
        assert_eq!(hew_now_ms(), 1000);
        hew_simtime_advance_ms(500);
        assert_eq!(hew_now_ms(), 1500);
    }
}

#[test]
fn sleep_ns_zero_returns_immediately() {
    unsafe { hew_sleep_ns(0) };
}

#[test]
fn sleep_ns_negative_returns_immediately() {
    unsafe { hew_sleep_ns(-1) };
}

#[test]
fn sleep_ns_short_duration_waits() {
    let before = std::time::Instant::now();
    unsafe { hew_sleep_ns(10_000_000) }; // 10ms in nanoseconds
    let elapsed = before.elapsed();
    assert!(
        elapsed.as_millis() >= 5,
        "hew_sleep_ns(10_000_000) should sleep for at least a few milliseconds"
    );
}

#[test]
fn sleep_until_ns_past_returns_immediately() {
    let _lock = SIMTIME_LOCK
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    let past_ns = unsafe { hew_instant_now() } - 1_000_000; // 1ms in the past
    let before = std::time::Instant::now();
    unsafe { hew_sleep_until_ns(past_ns) };
    let elapsed = before.elapsed();
    assert!(
        elapsed.as_millis() < 50,
        "hew_sleep_until_ns with past instant should return immediately, took {}ms",
        elapsed.as_millis()
    );
}

#[test]
fn sleep_until_ns_near_future_waits() {
    let _lock = SIMTIME_LOCK
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    let target_ns = unsafe { hew_instant_now() } + 10_000_000; // 10ms ahead
    unsafe { hew_sleep_until_ns(target_ns) };
    // The contract is the deadline itself; a wall-clock interval measured
    // after sampling it can be shortened by any preemption in between.
    let woke_ns = unsafe { hew_instant_now() };
    assert!(
        woke_ns >= target_ns,
        "hew_sleep_until_ns returned {}ns before its deadline",
        target_ns - woke_ns
    );
}

// ═══════════════════════════════════════════════════════════════════════
//  timer_wheel.rs — hierarchical timer wheel
// ═══════════════════════════════════════════════════════════════════════

#[test]
fn wheel_null_safety() {
    unsafe {
        assert!(
            hew_timer_wheel_schedule(ptr::null_mut(), 100, counting_cb, ptr::null_mut()).is_null()
        );
        hew_timer_wheel_cancel(ptr::null_mut(), ptr::null_mut(), 0);
        assert_eq!(hew_timer_wheel_tick(ptr::null_mut()), 0);
        assert_eq!(hew_timer_wheel_next_deadline_ms(ptr::null_mut()), -1);
        hew_timer_wheel_free(ptr::null_mut());
    }
}

// ── Regression: CAP-07 — cancelled overflow head must not hide live entry ──

/// Arm two overflow timers; cancel the earlier one (which becomes the sorted
/// head).  `next_deadline_ms` must return the later live deadline, not -1.
/// The later timer must fire when time advances past it.
#[test]
fn overflow_cancelled_head_does_not_hide_live_entry_next_deadline() {
    let _guard = SimtimeGuard::new(0);
    FIRE_COUNT.store(0, Ordering::SeqCst);

    unsafe {
        let tw = hew_timer_wheel_new();

        // Both delays > MAX_MS (16384) → overflow list, sorted ascending.
        // earlier_h is the head (smaller deadline).
        let earlier_h = hew_timer_wheel_schedule_handle(tw, 17_000, counting_cb, ptr::null_mut());
        hew_timer_wheel_schedule(tw, 18_000, counting_cb, ptr::null_mut());

        // Cancel the head entry.
        hew_timer_wheel_cancel(tw, earlier_h.entry, earlier_h.generation);

        // next_deadline_ms must return ~18_000, not -1.
        let next = hew_timer_wheel_next_deadline_ms(tw);
        assert!(
            next > 0,
            "cancelled overflow head must not make next_deadline_ms return -1; got {next}"
        );
        assert!(
            next > 17_000 && next <= 18_000,
            "expected ~18_000ms for the live overflow timer, got {next}"
        );

        // Advance past the live timer and verify it fires.
        hew_simtime_advance_ms(19_000);
        let fired = hew_timer_wheel_tick(tw);
        assert_eq!(
            fired, 1,
            "the live overflow timer (18s) must fire; got {fired}"
        );
        assert_eq!(FIRE_COUNT.load(Ordering::SeqCst), 1);

        hew_timer_wheel_free(tw);
    }
}
