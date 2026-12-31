//! An operation deadline is one timer-wheel entry, independent of whatever the
//! operation waits on: a blocked name resolver, a silent peer or a full send
//! buffer.

use std::ffi::c_void;
use std::sync::{Arc, Weak};
use std::time::Duration;

use super::{HewAsyncIo, IoFailure};
use crate::timer_wheel::{
    hew_timer_wheel_remove, timer_wheel_schedule_precise_handle, HewTimerHandle, HewTimerWheel,
};
use crate::util::MutexExt;

pub(super) struct Deadline {
    wheel: *mut HewTimerWheel,
    timer: HewTimerHandle,
    absolute_ns: u64,
    from_reader: bool,
}

// SAFETY: access is serialized by the operation's deadline mutex; the runtime
// keeps its wheel live until caller-owned operations have been released.
unsafe impl Send for Deadline {}

/// The expiring operation and the failure it completes with.
struct Expiry {
    operation: Weak<HewAsyncIo>,
    generation: u64,
    failure: fn() -> IoFailure,
    from_reader: bool,
}

unsafe extern "C" fn expired(context: *mut c_void) {
    // SAFETY: firing or successful removal owns this Box, never both.
    let expiry = unsafe { Box::from_raw(context.cast::<Expiry>()) };
    if let Some(operation) = expiry.operation.upgrade() {
        operation.complete_deadline_expiry(
            expiry.failure,
            expiry.from_reader,
            Some(expiry.generation),
        );
    }
}

pub(super) fn timed_out(operation: &str) -> IoFailure {
    IoFailure::from_io(
        operation,
        &std::io::Error::from_raw_os_error(crate::transport::etimedout_errno()),
    )
}

impl Drop for Deadline {
    fn drop(&mut self) {
        // SAFETY: the runtime wheel outlives the caller's operation. Removal
        // checks generation and returns the payload only when firing cannot.
        let payload =
            unsafe { hew_timer_wheel_remove(self.wheel, self.timer.entry, self.timer.generation) };
        if !payload.is_null() {
            // SAFETY: successful removal transfers the callback's Box.
            drop(unsafe { Box::from_raw(payload.cast::<Expiry>()) });
        }
    }
}

impl HewAsyncIo {
    pub(super) fn complete_deadline_expiry(
        &self,
        failure: fn() -> IoFailure,
        from_reader: bool,
        generation: Option<u64>,
    ) {
        let action_guard = self.native.net.as_ref().map(super::net::NetOp::lock_action);
        // A callback can already be off the wheel when progress replaces it.
        // Serialize with both the syscall and timer replacement through publication.
        let mut deadline = self.native.deadline.lock_or_recover();
        if generation.is_some_and(|id| {
            self.native
                .deadline_generation
                .load(std::sync::atomic::Ordering::Acquire)
                != id
        }) {
            return;
        }
        // The timer may run late, or its operation's owner may: a socket that
        // became ready ends the wait first. Wake the owner to try it, whatever
        // the reactor reports: another handle may use the socket up first. The
        // owner times out then if it would still wait.
        if let (Some(_), Some(net), Some(action)) = (generation, &self.native.net, &action_guard) {
            let at_cap = self.cap.expired()
                || deadline
                    .as_ref()
                    .zip(u64::try_from(self.cap.raw()).ok())
                    .is_some_and(|(fired, cap)| fired.absolute_ns >= cap);
            if super::net::wait_is_over(at_cap, net, action) {
                let fired = deadline.take();
                drop(deadline);
                drop(action_guard);
                drop(fired);
                self.signal_ready();
                return;
            }
        }
        if !from_reader {
            self.native
                .socket_timeout_fired
                .store(true, std::sync::atomic::Ordering::SeqCst);
        }
        self.complete_with_guard(Err(failure()), Some((action_guard, deadline)));
    }

    /// What is left of a socket timeout that an earlier wait of this
    /// operation started, or all of `timeout` when none did.
    fn timeout_left(&self, timeout: Duration) -> Duration {
        self.native
            .socket_deadline_ns
            .lock_or_recover()
            .map_or(timeout, |expiry| {
                Duration::from_nanos(expiry.saturating_sub(crate::clock::runtime_now_ns()))
            })
    }

    /// Limit a blocked write's wait for progress. The timeout counts from the
    /// start of the wait: a wake that made no progress does not restart it.
    pub(super) fn arm_write_timeout(self: &Arc<Self>, timeout: Option<Duration>) -> bool {
        let Some(timeout) = timeout else {
            return self.has_deadline() || self.admit();
        };
        let waiting = self.native.socket_deadline_ns.lock_or_recover().is_some();
        if !waiting || !self.has_deadline() {
            self.set_deadline(self.timeout_left(timeout), || timed_out("TCP I/O timeout"));
        }
        self.is_pending()
    }

    /// The socket took bytes: the next wait gets its whole timeout.
    pub(super) fn end_socket_wait(&self) {
        *self.native.socket_deadline_ns.lock_or_recover() = None;
        self.clear_deadline();
    }

    /// A blocked read observes the earlier of its captured cap and the
    /// socket timeout. A socket timeout still applies without a reader cap.
    pub(super) fn arm_reader_deadline(self: &Arc<Self>, socket_timeout: Option<Duration>) -> bool {
        let socket_timeout = socket_timeout.map(|timeout| self.timeout_left(timeout));
        let Ok(expiry) = u64::try_from(self.cap.raw()) else {
            if let Some(timeout) = socket_timeout {
                self.set_deadline(timeout, || timed_out("TCP read"));
            }
            return self.is_pending();
        };
        let now = crate::clock::runtime_now_ns();
        let duration = Duration::from_nanos(expiry.saturating_sub(now));
        let wheel = crate::timer_periodic::global_wheel();
        if let Some(timeout) = socket_timeout {
            if let Some(socket_abs) = crate::timer_deadline::after(now, timeout) {
                let mut saved = self.native.socket_deadline_ns.lock_or_recover();
                if saved.is_none() {
                    *saved = Some(socket_abs.saturated_nanos());
                }
            }
        }
        if let Some(timeout) = socket_timeout.filter(|timeout| *timeout < duration) {
            self.set_deadline_on_wheel(timeout, || timed_out("TCP read"), now, wheel, false);
        } else {
            self.set_deadline_on_wheel(duration, IoFailure::read_timeout, now, wheel, true);
        }
        self.is_pending()
    }

    /// Synchronize an already-pending transport read's timer with the current
    /// reader's request deadline (for example when a primed generator adapter is
    /// polled from a turn with a tighter or cleared deadline).
    pub(super) fn sync_reader_deadline(self: &Arc<Self>) {
        // Regular-file pool reads and watched file reads already dispatched to
        // the blocking pool must deliver their ready chunk or EOF even when the
        // reader's deadline already expired.
        if !self.is_pending()
            || (self.native.net.is_none() && !self.has_deadline())
            || self
                .native
                .pool_dispatched
                .load(std::sync::atomic::Ordering::SeqCst)
        {
            return;
        }
        let req_raw = crate::request_deadline::RequestDeadline::io_cap().raw();
        let now = crate::clock::runtime_now_ns();
        let wheel = crate::timer_periodic::global_wheel();
        let socket_abs = *self.native.socket_deadline_ns.lock_or_recover();
        let current = {
            let guard = self.native.deadline.lock_or_recover();
            guard.as_ref().map(|d| (d.absolute_ns, d.from_reader))
        };
        if let Ok(expiry) = u64::try_from(req_raw) {
            let effective = socket_abs.map_or((expiry, true), |sock| {
                if sock < expiry {
                    (sock, false)
                } else {
                    (expiry, true)
                }
            });
            if current == Some(effective) {
                return;
            }
            if effective.1 {
                let duration = Duration::from_nanos(effective.0.saturating_sub(now));
                // Before expiring an immediately elapsed reader deadline, let a
                // ready socket or descriptor win over expiry.
                if duration.is_zero() {
                    if let Some(net) = &self.native.net {
                        if net.slot.watch_ready() {
                            super::net::advance(self);
                            if !self.is_pending() {
                                return;
                            }
                        }
                    }
                }
                self.set_deadline_on_wheel(duration, IoFailure::read_timeout, now, wheel, true);
            } else {
                let duration = Duration::from_nanos(effective.0.saturating_sub(now));
                self.set_deadline_on_wheel(duration, || timed_out("TCP read"), now, wheel, false);
            }
        } else if let Some((_, true)) = current {
            if let Some(sock) = socket_abs {
                let duration = Duration::from_nanos(sock.saturating_sub(now));
                self.set_deadline_on_wheel(duration, || timed_out("TCP read"), now, wheel, false);
            } else {
                self.clear_deadline();
            }
        }
    }

    /// Complete with `failure` after `duration` unless the operation finishes
    /// first. An inactivity timer may restart only beneath the captured cap.
    pub(super) fn set_deadline(self: &Arc<Self>, duration: Duration, failure: fn() -> IoFailure) {
        let wheel = crate::timer_periodic::global_wheel();
        // SAFETY: the process monotonic clock has no preconditions.
        let now_ns = u64::try_from(unsafe { crate::clock::hew_instant_now() }).unwrap_or(0);
        if let Some(abs) = crate::timer_deadline::after(now_ns, duration) {
            *self.native.socket_deadline_ns.lock_or_recover() = Some(abs.saturated_nanos());
        }
        self.set_deadline_on_wheel(duration, failure, now_ns, wheel, false);
    }

    fn set_deadline_on_wheel(
        self: &Arc<Self>,
        duration: Duration,
        failure: fn() -> IoFailure,
        now_ns: u64,
        wheel: *mut HewTimerWheel,
        from_reader: bool,
    ) {
        let duration = u64::try_from(self.cap.raw()).map_or(duration, |expiry| {
            duration.min(Duration::from_nanos(expiry.saturating_sub(now_ns)))
        });
        if duration.is_zero() {
            self.complete_deadline_expiry(failure, from_reader, None);
            return;
        }
        if wheel.is_null() {
            self.complete(Err(IoFailure::invalid("I/O timer is unavailable")));
            return;
        }
        // Hold registration through publication: an immediate callback may
        // complete the operation but cannot remove an unpublished handle.
        let mut deadline = self.native.deadline.lock_or_recover();
        let generation = {
            let state = self.state.lock_or_recover();
            if !matches!(*state, super::State::Pending(_)) {
                return;
            }
            self.native
                .deadline_generation
                .fetch_add(1, std::sync::atomic::Ordering::AcqRel)
                + 1
        };
        let payload = Box::into_raw(Box::new(Expiry {
            operation: Arc::downgrade(self),
            generation,
            failure,
            from_reader,
        }));
        // Preserve both the start clock and the duration exactly.
        let Some(absolute) = crate::timer_deadline::after(now_ns, duration) else {
            // SAFETY: registration has not accepted this callback payload.
            drop(unsafe { Box::from_raw(payload) });
            drop(deadline);
            self.complete(Err(IoFailure::invalid("I/O deadline exceeds timer range")));
            return;
        };
        // SAFETY: wheel is live and the callback receives one owned payload.
        let timer = unsafe {
            timer_wheel_schedule_precise_handle(wheel, absolute, expired, payload.cast())
        };
        if timer.entry.is_null() {
            // SAFETY: failed registration did not accept the payload.
            drop(unsafe { Box::from_raw(payload) });
            drop(deadline);
            self.complete(Err(IoFailure::invalid("I/O timer registration failed")));
        } else {
            let previous = deadline.replace(Deadline {
                wheel,
                timer,
                absolute_ns: absolute.saturated_nanos(),
                from_reader,
            });
            drop(deadline);
            drop(previous);
        }
    }

    #[cfg(test)]
    pub(super) fn fire_cap_for_test(self: &Arc<Self>) {
        let cap = u64::try_from(self.cap.raw()).expect("operation has an inherited deadline");
        // SAFETY: the private wheel lives through the terminal callback, which
        // removes this operation's registration before the wheel is freed.
        unsafe {
            let wheel = crate::timer_wheel::hew_timer_wheel_new();
            let now = crate::timer_wheel::timer_wheel_cursor_ms(wheel) * 1_000_000;
            self.set_deadline_on_wheel(Duration::MAX, IoFailure::timed_out, now, wheel, false);
            crate::timer_wheel::timer_wheel_tick_at(
                wheel,
                crate::timer_deadline::Deadline::from_nanos(cap),
            );
            self.clear_deadline();
            crate::timer_wheel::hew_timer_wheel_free(wheel);
        }
    }

    /// Run the armed timer's callback now, as if its time had come.
    #[cfg(test)]
    pub(super) fn fire_deadline_for_test(&self, failure: fn() -> IoFailure) {
        let from_reader = self
            .native
            .deadline
            .lock_or_recover()
            .as_ref()
            .expect("an armed timer")
            .from_reader;
        let generation = self
            .native
            .deadline_generation
            .load(std::sync::atomic::Ordering::Acquire);
        self.complete_deadline_expiry(failure, from_reader, Some(generation));
    }

    pub(super) fn has_deadline(&self) -> bool {
        self.native.deadline.lock_or_recover().is_some()
    }

    pub(super) fn clear_deadline(&self) {
        let mut guard = self.native.deadline.lock_or_recover();
        self.native
            .deadline_generation
            .fetch_add(1, std::sync::atomic::Ordering::AcqRel);
        let deadline = guard.take();
        drop(guard);
        drop(deadline);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::async_io::AsyncIoStatus;
    use crate::timer_wheel::{
        hew_timer_wheel_free, hew_timer_wheel_new, timer_wheel_cursor_ms, timer_wheel_tick_to,
    };
    use crate::wake::blocking::Readiness;

    fn timeout() -> IoFailure {
        timed_out("deadline probe")
    }

    #[test]
    fn ambient_cap_stops_a_write_despite_recent_progress() {
        use crate::execution_context::{HewExecutionContext, TestExecutionContext};
        let _runtime = crate::runtime_test_guard();
        let (ready, waker) = Readiness::new();
        // SAFETY: the test retains the private wheel through operation release.
        unsafe {
            let wheel = hew_timer_wheel_new();
            let now = timer_wheel_cursor_ms(wheel) * 1_000_000;
            let cap = now + 50_000_000;
            let _context = TestExecutionContext::install(HewExecutionContext {
                request_deadline: crate::request_deadline::RequestDeadline::from_raw(
                    i64::try_from(cap).unwrap(),
                ),
                ..HewExecutionContext::default()
            });
            let operation = HewAsyncIo::new(waker.descriptor());
            let inactivity = Duration::from_millis(40);
            operation.set_deadline_on_wheel(inactivity, timeout, now, wheel, false);
            operation.set_deadline_on_wheel(inactivity, timeout, now + 30_000_000, wheel, false);
            crate::timer_wheel::timer_wheel_tick_at(
                wheel,
                crate::timer_deadline::Deadline::from_nanos(cap - 1),
            );
            assert!(operation.is_pending());
            crate::timer_wheel::timer_wheel_tick_at(
                wheel,
                crate::timer_deadline::Deadline::from_nanos(cap),
            );
            let status = operation.state.lock_or_recover().status();
            drop(operation);
            hew_timer_wheel_free(wheel);
            assert_eq!(status, AsyncIoStatus::Error);
            assert!(ready.take_ready());
        }
    }

    #[test]
    fn io_deadline_never_rounds_a_fractional_start_down() {
        let _runtime = crate::runtime_test_guard();
        let (ready, waker) = Readiness::new();
        // SAFETY: this fixture owns its operation and wheel until cleanup.
        for (offset, duration, _early, _final_tick) in [
            (900_000, 1_000_000, 1, 2),
            (0, 1_500_000, 1, 2),
            (999_999, 2, 1, 2),
            (0, 1, 0, 1),
        ] {
            // SAFETY: this iteration owns the operation, wheel and retained waker.
            unsafe {
                let wheel = hew_timer_wheel_new();
                let base = timer_wheel_cursor_ms(wheel);
                let operation = HewAsyncIo::new(waker.descriptor());
                operation.set_deadline_on_wheel(
                    Duration::from_nanos(duration),
                    timeout,
                    base * 1_000_000 + offset,
                    wheel,
                    false,
                );
                let expiry = base * 1_000_000 + offset + duration;
                crate::timer_wheel::timer_wheel_tick_at(
                    wheel,
                    crate::timer_deadline::Deadline::from_nanos(expiry - 1),
                );
                let early_status = operation.state.lock_or_recover().status();
                let early_wake = ready.take_ready();
                crate::timer_wheel::timer_wheel_tick_at(
                    wheel,
                    crate::timer_deadline::Deadline::from_nanos(expiry),
                );
                let final_status = operation.state.lock_or_recover().status();
                drop(operation);
                hew_timer_wheel_free(wheel);
                assert_eq!(early_status, AsyncIoStatus::Pending);
                assert_eq!(final_status, AsyncIoStatus::Error);
                assert!(!early_wake);
                assert!(ready.take_ready());
            }
        }
    }

    #[test]
    fn replacement_removes_old_deadline_and_preserves_fractional_start() {
        let _runtime = crate::runtime_test_guard();
        let (ready, waker) = Readiness::new();
        // SAFETY: the fixture owns its operation and wheel through removal.
        unsafe {
            let wheel = hew_timer_wheel_new();
            let base = timer_wheel_cursor_ms(wheel);
            let now = base * 1_000_000 + 900_000;
            let operation = HewAsyncIo::new(waker.descriptor());
            operation.set_deadline_on_wheel(Duration::from_millis(1), timeout, now, wheel, false);
            operation.set_deadline_on_wheel(Duration::from_millis(3), timeout, now, wheel, false);
            for tick in [base + 2, base + 3] {
                timer_wheel_tick_to(wheel, tick);
                assert_eq!(
                    operation.state.lock_or_recover().status(),
                    AsyncIoStatus::Pending
                );
                assert!(!ready.take_ready());
            }
            timer_wheel_tick_to(wheel, base + 4);
            assert_eq!(
                operation.state.lock_or_recover().status(),
                AsyncIoStatus::Error
            );
            assert!(ready.take_ready());
            assert!(!operation.has_deadline());
            drop(operation);
            hew_timer_wheel_free(wheel);
        }
    }

    #[test]
    fn zero_duration_completes_and_retires_existing_deadline() {
        let _runtime = crate::runtime_test_guard();
        let (ready, waker) = Readiness::new();
        // SAFETY: the fixture owns its operation and wheel through removal.
        unsafe {
            let wheel = hew_timer_wheel_new();
            let base = timer_wheel_cursor_ms(wheel);
            let operation = HewAsyncIo::new(waker.descriptor());
            operation.set_deadline_on_wheel(
                Duration::from_millis(1),
                timeout,
                base * 1_000_000,
                wheel,
                false,
            );
            operation.set_deadline_on_wheel(
                Duration::ZERO,
                timeout,
                base * 1_000_000,
                wheel,
                false,
            );
            assert_eq!(
                operation.state.lock_or_recover().status(),
                AsyncIoStatus::Error
            );
            assert!(ready.take_ready());
            assert!(!operation.has_deadline());
            timer_wheel_tick_to(wheel, base + 2);
            assert!(!ready.take_ready());
            drop(operation);
            hew_timer_wheel_free(wheel);
        }
    }

    #[test]
    fn unrepresentable_deadline_is_rejected_without_registering_a_timer() {
        let _runtime = crate::runtime_test_guard();
        let (ready, waker) = Readiness::new();
        // SAFETY: the fixture owns its operation and wheel through removal.
        unsafe {
            let wheel = hew_timer_wheel_new();
            let operation = HewAsyncIo::new(waker.descriptor());
            operation.set_deadline_on_wheel(Duration::MAX, timeout, 0, wheel, false);
            assert!(
                matches!(&*operation.state.lock_or_recover(), super::super::State::Ready(Err(error)) if error.message.contains("exceeds timer range"))
            );
            assert!(ready.take_ready());
            assert!(!operation.has_deadline());
            drop(operation);
            hew_timer_wheel_free(wheel);
        }
    }
}
