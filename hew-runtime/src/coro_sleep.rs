//! Owned sleep operations on the runtime's shared timer wheel.

use crate::coro_state::CoroStatus;
use crate::runtime_sync::AtomicI32;
use crate::timer_wheel::{
    hew_timer_wheel_remove, timer_wheel_schedule_precise_handle, HewTimerHandle, HewTimerWheel,
};
use crate::wake::{HewWaker, OwnedWaker};
use std::ffi::c_void;
use std::sync::atomic::Ordering;
use std::sync::Arc;

#[derive(Debug)]
struct SleepReady {
    status: AtomicI32,
    waker: OwnedWaker,
}

/// The creator owns this timer handle. The callback owns a separate reference
/// to readiness, so cancellation can reclaim the creator before a late callback.
#[derive(Debug)]
pub struct HewCoroSleep {
    ready: Arc<SleepReady>,
    wheel: *mut HewTimerWheel,
    timer: HewTimerHandle,
    /// When the sleep ends on the runtime clock, for the program-end reports.
    pub(crate) wakes_at_ns: u64,
}

unsafe extern "C" fn timer_ready(context: *mut c_void) {
    // SAFETY: timer registration transfers one Arc reference to this callback;
    // removal returns it to the cancelling owner only if it cannot fire.
    let ready = unsafe { Arc::from_raw(context.cast::<SleepReady>()) };
    if ready
        .status
        .compare_exchange(
            CoroStatus::Pending as i32,
            CoroStatus::Complete as i32,
            Ordering::AcqRel,
            Ordering::Acquire,
        )
        .is_ok()
    {
        ready.waker.wake();
    }
}

impl Drop for HewCoroSleep {
    fn drop(&mut self) {
        let _ = self.ready.status.compare_exchange(
            CoroStatus::Pending as i32,
            CoroStatus::Cancelled as i32,
            Ordering::AcqRel,
            Ordering::Acquire,
        );
        if !self.timer.entry.is_null() {
            // SAFETY: the runtime-owned wheel outlives operations. Removal
            // validates both pointer and generation without dereferencing a
            // stale entry, and transfers the payload only if firing cannot.
            let payload = unsafe {
                hew_timer_wheel_remove(self.wheel, self.timer.entry, self.timer.generation)
            };
            if !payload.is_null() {
                // SAFETY: removal transferred the callback's Arc reference.
                drop(unsafe { Arc::from_raw(payload.cast::<SleepReady>()) });
            }
        }
    }
}

unsafe fn start_at_wheel(
    deadline_ms: Option<crate::timer_deadline::Deadline>,
    wakes_at_ns: u64,
    waker: &HewWaker,
    wheel: *mut HewTimerWheel,
) -> *mut HewCoroSleep {
    let ready = Arc::new(SleepReady {
        status: AtomicI32::new(if deadline_ms.is_none() {
            CoroStatus::Complete as i32
        } else {
            CoroStatus::Pending as i32
        }),
        // SAFETY: the caller keeps the borrowed descriptor live for retain.
        waker: unsafe { OwnedWaker::retain(waker) },
    });
    let mut timer = HewTimerHandle::null();
    if let Some(deadline_ms) = deadline_ms {
        if wheel.is_null() {
            ready
                .status
                .store(CoroStatus::Fault as i32, Ordering::Release);
        } else {
            let callback = Arc::into_raw(ready.clone()).cast_mut().cast();
            // SAFETY: the caller supplies a live wheel. The callback owns the
            // transferred Arc even if the timer fires before this call returns.
            timer = unsafe {
                timer_wheel_schedule_precise_handle(wheel, deadline_ms, timer_ready, callback)
            };
            if timer.entry.is_null() {
                // SAFETY: failed registration did not accept the payload.
                drop(unsafe { Arc::from_raw(callback.cast::<SleepReady>()) });
                ready
                    .status
                    .store(CoroStatus::Fault as i32, Ordering::Release);
            }
        }
    }
    Box::into_raw(Box::new(HewCoroSleep {
        ready,
        wheel,
        timer,
        wakes_at_ns,
    }))
}

unsafe fn start_on_wheel(
    duration_ns: i64,
    now_ns: u64,
    waker: &HewWaker,
    wheel: *mut HewTimerWheel,
) -> *mut HewCoroSleep {
    // Anchor the delay to the sampled clock, since the wheel cursor can lag.
    let deadline = (duration_ns > 0).then(|| {
        crate::timer_deadline::after(
            now_ns,
            std::time::Duration::from_nanos(duration_ns.cast_unsigned()),
        )
        .expect("u64 nanosecond clocks and i64 delays fit the millisecond wheel")
    });
    let wakes_at_ns = now_ns.saturating_add(duration_ns.max(0).cast_unsigned());
    // SAFETY: the caller supplies a live wheel and descriptor.
    unsafe { start_at_wheel(deadline, wakes_at_ns, waker, wheel) }
}

unsafe fn start_until_on_wheel(
    deadline_ns: i64,
    now_ns: i64,
    waker: &HewWaker,
    wheel: *mut HewTimerWheel,
) -> *mut HewCoroSleep {
    // Preserve the absolute deadline, including its fractional millisecond.
    let deadline = (deadline_ns > now_ns)
        .then(|| crate::timer_deadline::Deadline::from_nanos(deadline_ns.cast_unsigned()));
    // SAFETY: the caller supplies a live wheel and descriptor. An elapsed
    // deadline completes without registering a timer.
    unsafe { start_at_wheel(deadline, deadline_ns.max(0).cast_unsigned(), waker, wheel) }
}

/// Start a nonblocking sleep using the existing process-wide timer wheel.
///
/// # Safety
/// `waker` must point to a live descriptor obeying [`HewWaker`]'s contract.
/// The caller owns the returned operation until [`hew_coro_sleep_free`].
#[no_mangle]
pub unsafe extern "C" fn hew_coro_sleep_new(
    duration_ns: i64,
    waker: *const HewWaker,
) -> *mut HewCoroSleep {
    if waker.is_null() {
        return std::ptr::null_mut();
    }
    let wheel = if duration_ns > 0 {
        crate::timer_periodic::global_wheel()
    } else {
        std::ptr::null_mut()
    };
    // SAFETY: the clock has no preconditions, the wheel is runtime-owned and
    // the caller provides a valid descriptor.
    unsafe {
        start_on_wheel(
            duration_ns,
            u64::try_from(crate::clock::hew_instant_now()).unwrap_or(0),
            &*waker,
            wheel,
        )
    }
}

/// Start a nonblocking sleep that ends at a monotonic `instant`.
///
/// The remaining wait is measured here, against the same clock
/// `hew_instant_now` reads, so a deadline that has already passed completes
/// immediately rather than waiting a stale span.
///
/// # Safety
/// `waker` must point to a live descriptor obeying [`HewWaker`]'s contract.
/// The caller owns the returned operation until [`hew_coro_sleep_free`].
#[no_mangle]
pub unsafe extern "C" fn hew_coro_sleep_until_new(
    deadline_ns: i64,
    waker: *const HewWaker,
) -> *mut HewCoroSleep {
    if waker.is_null() {
        return std::ptr::null_mut();
    }
    // SAFETY: hew_instant_now has no preconditions.
    let now_ns = unsafe { crate::clock::hew_instant_now() };
    let remaining_ns = deadline_ns.saturating_sub(now_ns);
    let wheel = if remaining_ns > 0 {
        crate::timer_periodic::global_wheel()
    } else {
        std::ptr::null_mut()
    };
    // SAFETY: the wheel is runtime-owned and the caller keeps its descriptor
    // live. Use the original clock sample so registration cannot extend a wait.
    unsafe { start_until_on_wheel(deadline_ns, now_ns, &*waker, wheel) }
}

/// Poll sleep completion without blocking an actor worker.
///
/// # Safety
/// `sleep` must be a live operation owned by this caller.
#[no_mangle]
pub unsafe extern "C" fn hew_coro_sleep_status(sleep: *const HewCoroSleep) -> i32 {
    // SAFETY: forwarded from the caller.
    let status = unsafe { timer_status(sleep) };
    crate::program_end::wait_status(status, CoroStatus::Pending as i32)
}

/// The status of a timer that bounds another operation.
///
/// # Safety
/// As [`hew_coro_sleep_status`].
pub(crate) unsafe fn timer_status(sleep: *const HewCoroSleep) -> i32 {
    if sleep.is_null() {
        return CoroStatus::Fault as i32;
    }
    // SAFETY: caller keeps the operation live while polling.
    unsafe { &*sleep }.ready.status.load(Ordering::Acquire)
}

/// Release a completed sleep or cancel and detach a pending timer.
///
/// # Safety
/// `sleep` must be null or a uniquely owned sleep operation, released once.
#[no_mangle]
pub unsafe extern "C" fn hew_coro_sleep_free(sleep: *mut HewCoroSleep) {
    if !sleep.is_null() {
        // SAFETY: caller transfers its sole operation handle.
        drop(unsafe { Box::from_raw(sleep) });
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::timer_wheel::{
        hew_timer_wheel_free, hew_timer_wheel_new, timer_wheel_advance_cursor_for_test,
        timer_wheel_cursor_ms, timer_wheel_tick_to,
    };
    use crate::wake::blocking::Readiness;

    #[test]
    fn cancellation_removes_timer_and_releases_callback_without_waking() {
        let (ready, waker) = Readiness::new();
        // SAFETY: the test owns its wheel and drops all operations before it.
        unsafe {
            let wheel = hew_timer_wheel_new();
            let sleep = start_on_wheel(
                10_000_000,
                timer_wheel_cursor_ms(wheel) * 1_000_000,
                waker.descriptor(),
                wheel,
            );
            let status = (*sleep).ready.clone();
            hew_coro_sleep_free(sleep);
            timer_wheel_tick_to(wheel, timer_wheel_cursor_ms(wheel) + 20);
            assert_eq!(
                status.status.load(Ordering::Acquire),
                CoroStatus::Cancelled as i32
            );
            assert_eq!(Arc::strong_count(&status), 1);
            assert!(!ready.take_ready());
            hew_timer_wheel_free(wheel);
        }
    }

    #[test]
    fn timer_ready_before_wait_is_preserved_and_teardown_reclaims_references() {
        let (ready, waker) = Readiness::new();
        // SAFETY: the test owns its wheel and operation until explicit teardown.
        unsafe {
            let wheel = hew_timer_wheel_new();
            let sleep = start_on_wheel(
                1,
                timer_wheel_cursor_ms(wheel) * 1_000_000,
                waker.descriptor(),
                wheel,
            );
            assert_eq!(hew_coro_sleep_status(sleep), CoroStatus::Pending as i32);
            timer_wheel_tick_to(wheel, timer_wheel_cursor_ms(wheel) + 2);
            assert!(ready.take_ready());
            assert_eq!(hew_coro_sleep_status(sleep), CoroStatus::Complete as i32);
            hew_coro_sleep_free(sleep);
            hew_timer_wheel_free(wheel);
        }
        assert_eq!(Arc::strong_count(&ready), 2);
    }

    #[test]
    fn sleep_waits_from_the_callers_clock_when_the_wheel_lags() {
        let (ready, waker) = Readiness::new();
        // SAFETY: the test exclusively owns the wheel and operation. Explicit
        // clock samples and ticks exercise a stale cursor without wall time.
        unsafe {
            let wheel = hew_timer_wheel_new();
            let now = timer_wheel_cursor_ms(wheel) + 100;
            let sleep = start_on_wheel(50_000_001, now * 1_000_000, waker.descriptor(), wheel);
            timer_wheel_tick_to(wheel, now + 50);
            assert_eq!(hew_coro_sleep_status(sleep), CoroStatus::Pending as i32);
            assert!(!ready.take_ready());
            timer_wheel_tick_to(wheel, now + 51);
            assert_eq!(hew_coro_sleep_status(sleep), CoroStatus::Complete as i32);
            assert!(ready.take_ready());
            hew_coro_sleep_free(sleep);
            hew_timer_wheel_free(wheel);
        }
    }

    #[test]
    fn absolute_sleep_never_rounds_a_fractional_deadline_down() {
        let (ready, waker) = Readiness::new();
        // SAFETY: the test owns the wheel and operation. Explicit nanosecond
        // samples exercise the sub-millisecond boundary without wall time.
        unsafe {
            let wheel = hew_timer_wheel_new();
            let base = timer_wheel_cursor_ms(wheel);
            let now = i64::try_from(base).unwrap() * 1_000_000 + 900_000;
            let sleep = start_until_on_wheel(now + 200_000, now, waker.descriptor(), wheel);
            timer_wheel_tick_to(wheel, base + 1);
            assert_eq!(hew_coro_sleep_status(sleep), CoroStatus::Pending as i32);
            assert!(!ready.take_ready());
            timer_wheel_tick_to(wheel, base + 2);
            assert_eq!(hew_coro_sleep_status(sleep), CoroStatus::Complete as i32);
            assert!(ready.take_ready());
            hew_coro_sleep_free(sleep);
            hew_timer_wheel_free(wheel);
        }
    }

    #[test]
    fn relative_sleep_never_rounds_a_fractional_start_down() {
        let (ready, waker) = Readiness::new();
        // SAFETY: the fixture exclusively owns its wheel and sleep, and uses
        // explicit clock samples to avoid wall-clock timing assertions.
        for (offset, duration, _early, _final_tick) in [
            (900_000, 1_000_000, 1, 2),
            (0, 1_500_000, 1, 2),
            (999_999, 2, 1, 2),
            (0, 1, 0, 1),
        ] {
            // SAFETY: this iteration owns the wheel, sleep and retained waker.
            unsafe {
                let wheel = hew_timer_wheel_new();
                let base = timer_wheel_cursor_ms(wheel);
                let sleep = start_on_wheel(
                    duration,
                    base * 1_000_000 + offset,
                    waker.descriptor(),
                    wheel,
                );
                let expiry = base * 1_000_000 + offset + u64::try_from(duration).unwrap();
                crate::timer_wheel::timer_wheel_tick_at(
                    wheel,
                    crate::timer_deadline::Deadline::from_nanos(expiry - 1),
                );
                let early_status = hew_coro_sleep_status(sleep);
                let early_wake = ready.take_ready();
                crate::timer_wheel::timer_wheel_tick_at(
                    wheel,
                    crate::timer_deadline::Deadline::from_nanos(expiry),
                );
                let final_status = hew_coro_sleep_status(sleep);
                hew_coro_sleep_free(sleep);
                hew_timer_wheel_free(wheel);
                assert_eq!(early_status, CoroStatus::Pending as i32);
                assert_eq!(final_status, CoroStatus::Complete as i32);
                assert!(!early_wake);
                assert!(ready.take_ready());
            }
        }
    }

    #[test]
    fn delayed_registration_does_not_extend_the_sampled_deadline() {
        let (ready, waker) = Readiness::new();
        // SAFETY: the test exclusively owns the wheel and operation. Advance
        // the wheel to model preemption after the caller sampled its clock.
        unsafe {
            let wheel = hew_timer_wheel_new();
            let sampled_now = timer_wheel_cursor_ms(wheel);
            timer_wheel_advance_cursor_for_test(wheel, 100);
            let sleep = start_on_wheel(
                50_000_000,
                sampled_now * 1_000_000,
                waker.descriptor(),
                wheel,
            );
            timer_wheel_tick_to(wheel, sampled_now + 100);
            assert_eq!(hew_coro_sleep_status(sleep), CoroStatus::Complete as i32);
            assert!(ready.take_ready());
            hew_coro_sleep_free(sleep);
            hew_timer_wheel_free(wheel);
        }
    }

    #[test]
    fn sleep_arm_and_cancel_visit_constant_entries_on_private_wheel() {
        use crate::timer_wheel::{BUCKET_VISITS, ENTRY_VISITS};

        fn measure(n: usize, delay_ms: i64, absolute: bool) -> ([usize; 3], [usize; 3]) {
            let (ready, waker) = Readiness::new();
            let duration_ns = delay_ms * 1_000_000;
            // SAFETY: this test exclusively owns the wheel and every sleep
            // handle, and frees every sleep before the wheel and waker drop.
            unsafe {
                let wheel = hew_timer_wheel_new();
                let base_ns = timer_wheel_cursor_ms(wheel) * 1_000_000;
                let base_ns_i64 = i64::try_from(base_ns).expect("cursor fits i64");
                let arm_sleep = || {
                    if absolute {
                        start_until_on_wheel(
                            base_ns_i64 + duration_ns,
                            base_ns_i64,
                            waker.descriptor(),
                            wheel,
                        )
                    } else {
                        start_on_wheel(duration_ns, base_ns, waker.descriptor(), wheel)
                    }
                };

                let tail_target = arm_sleep();
                let mut background = Vec::with_capacity(n - 1);
                for _ in 1..n {
                    background.push(start_on_wheel(
                        duration_ns,
                        base_ns,
                        waker.descriptor(),
                        wheel,
                    ));
                }

                ENTRY_VISITS.set(0);
                BUCKET_VISITS.set(0);
                let head_target = arm_sleep();
                let arm_idx = ENTRY_VISITS.replace(0);
                let arm_bucket = BUCKET_VISITS.replace(0);

                assert_eq!(
                    hew_coro_sleep_status(tail_target),
                    CoroStatus::Pending as i32
                );
                assert_eq!(
                    hew_coro_sleep_status(head_target),
                    CoroStatus::Pending as i32
                );
                for &sleep in &background {
                    assert_eq!(hew_coro_sleep_status(sleep), CoroStatus::Pending as i32);
                }

                ENTRY_VISITS.set(0);
                BUCKET_VISITS.set(0);
                hew_coro_sleep_free(tail_target);
                let cancel_tail_idx = ENTRY_VISITS.replace(0);
                let cancel_tail_bucket = BUCKET_VISITS.replace(0);

                ENTRY_VISITS.set(0);
                BUCKET_VISITS.set(0);
                hew_coro_sleep_free(head_target);
                let cancel_head_idx = ENTRY_VISITS.replace(0);
                let cancel_head_bucket = BUCKET_VISITS.replace(0);

                for sleep in background {
                    hew_coro_sleep_free(sleep);
                }
                assert!(!ready.take_ready());
                hew_timer_wheel_free(wheel);
                (
                    [arm_idx, cancel_tail_idx, cancel_head_idx],
                    [arm_bucket, cancel_tail_bucket, cancel_head_bucket],
                )
            }
        }

        for absolute in [false, true] {
            for delay_ms in [5, 500, 50_000] {
                let small = measure(256, delay_ms, absolute);
                let large = measure(1024, delay_ms, absolute);
                assert_eq!(
                    small, large,
                    "private-wheel sleep (absolute={absolute}, delay_ms={delay_ms}) must be O(1)"
                );
                assert_eq!(small, ([1, 2, 2], [1, 2, 2]));
            }
        }
    }

    #[cfg(not(hew_protocol_host))]
    #[test]
    fn sleep_arm_and_cancel_visit_constant_entries_independent_of_pending_timers() {
        use crate::timer_periodic::ProcessWheelGuard;
        use crate::timer_wheel::{BUCKET_VISITS, ENTRY_VISITS};

        fn measure(n: usize, delay_ms: i64, absolute: bool) -> ([usize; 3], [usize; 3]) {
            let (ready, waker) = Readiness::new();
            let duration_ns = delay_ms * 1_000_000;
            // SAFETY: this test owns every sleep handle and frees them before
            // the waker and process-wheel guard drop.
            unsafe {
                let deadline_ns = crate::clock::hew_instant_now().saturating_add(duration_ns);
                let arm_sleep = || {
                    if absolute {
                        hew_coro_sleep_until_new(deadline_ns, waker.descriptor())
                    } else {
                        hew_coro_sleep_new(duration_ns, waker.descriptor())
                    }
                };

                // Place the tail target first so `n - 1` same-bucket prepends
                // bury it at the tail of its wheel bucket list.
                let tail_target = arm_sleep();
                let mut background = Vec::with_capacity(n - 1);
                for _ in 1..n {
                    background.push(hew_coro_sleep_new(duration_ns, waker.descriptor()));
                }

                ENTRY_VISITS.set(0);
                BUCKET_VISITS.set(0);
                let head_target = arm_sleep();
                let arm_idx = ENTRY_VISITS.replace(0);
                let arm_bucket = BUCKET_VISITS.replace(0);

                assert_eq!(
                    hew_coro_sleep_status(tail_target),
                    CoroStatus::Pending as i32
                );
                assert_eq!(
                    hew_coro_sleep_status(head_target),
                    CoroStatus::Pending as i32
                );
                for &sleep in &background {
                    assert_eq!(hew_coro_sleep_status(sleep), CoroStatus::Pending as i32);
                }

                ENTRY_VISITS.set(0);
                BUCKET_VISITS.set(0);
                hew_coro_sleep_free(tail_target);
                let cancel_tail_idx = ENTRY_VISITS.replace(0);
                let cancel_tail_bucket = BUCKET_VISITS.replace(0);

                ENTRY_VISITS.set(0);
                BUCKET_VISITS.set(0);
                hew_coro_sleep_free(head_target);
                let cancel_head_idx = ENTRY_VISITS.replace(0);
                let cancel_head_bucket = BUCKET_VISITS.replace(0);

                for sleep in background {
                    hew_coro_sleep_free(sleep);
                }
                assert!(!ready.take_ready());
                (
                    [arm_idx, cancel_tail_idx, cancel_head_idx],
                    [arm_bucket, cancel_tail_bucket, cancel_head_bucket],
                )
            }
        }

        let _guard = ProcessWheelGuard::new();
        for absolute in [false, true] {
            for delay_ms in [
                ProcessWheelGuard::far_delay_ms(),
                ProcessWheelGuard::OVERFLOW_DELAY_MS,
            ] {
                let small = measure(256, delay_ms, absolute);
                let large = measure(1024, delay_ms, absolute);
                assert_eq!(
                    small, large,
                    "sleep (absolute={absolute}, delay_ms={delay_ms}) must be O(1) in pending timers"
                );
                assert_eq!(small, ([1, 2, 2], [1, 2, 2]));
            }
        }
    }
}
