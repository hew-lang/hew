//! Standard primitives; the verification host instruments the same source.
pub(crate) use std::hint::spin_loop;
pub(crate) use std::sync::atomic::{AtomicBool, AtomicI32, AtomicPtr, AtomicU64, AtomicUsize};
// Only the native worker wake handshake fences.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) use std::sync::atomic::fence;
pub(crate) use std::sync::{Condvar, Mutex, MutexGuard};
// Records rebuilt for every request take this lock. A std mutex on Apple
// targets boxes its pthread mutex on first lock, one allocation per record,
// and a std condvar does the same; these keep their state inline. The mutex
// does not poison. The verification host supplies its own over the mutex it
// instruments.
//
// Free a record that holds one only once every thread that locked it has
// returned, not after taking the lock yourself: parking_lot 0.13's unlock
// writes to the lock again after another thread can take it.
#[cfg(all(not(hew_protocol_host), any(miri, feature = "std-locks")))]
pub(crate) use interpreted::{InlineCondvar, InlineMutex};
#[cfg(not(any(hew_protocol_host, miri, feature = "std-locks")))]
pub(crate) use parking_lot::{Condvar as InlineCondvar, Mutex as InlineMutex};

/// The inline locks over std's, which Miri models itself. It rejects the futex
/// call `parking_lot` parks with, which passes a reference where the kernel takes
/// a pointer, so any test that blocked would stop there. The race run uses
/// them too: its std pauses before each lock and records their order.
#[cfg(all(not(hew_protocol_host), any(miri, feature = "std-locks")))]
mod interpreted {
    use std::ops::{Deref, DerefMut};
    use std::sync::{Condvar, Mutex, MutexGuard, PoisonError, WaitTimeoutResult};
    use std::time::Duration;

    #[derive(Debug, Default)]
    pub(crate) struct InlineMutex<T>(Mutex<T>);

    /// Empty only while a condvar wait holds the std guard.
    pub(crate) struct InlineMutexGuard<'a, T>(Option<MutexGuard<'a, T>>);

    impl<T> InlineMutex<T> {
        pub(crate) const fn new(value: T) -> Self {
            Self(Mutex::new(value))
        }

        #[cfg_attr(feature = "std-locks", track_caller)]
        pub(crate) fn lock(&self) -> InlineMutexGuard<'_, T> {
            InlineMutexGuard(Some(self.0.lock().unwrap_or_else(PoisonError::into_inner)))
        }

        #[cfg(test)]
        #[cfg_attr(feature = "std-locks", track_caller)]
        pub(crate) fn try_lock(&self) -> Option<InlineMutexGuard<'_, T>> {
            match self.0.try_lock() {
                Ok(guard) => Some(InlineMutexGuard(Some(guard))),
                Err(std::sync::TryLockError::Poisoned(held)) => {
                    Some(InlineMutexGuard(Some(held.into_inner())))
                }
                Err(std::sync::TryLockError::WouldBlock) => None,
            }
        }
    }

    impl<T> Deref for InlineMutexGuard<'_, T> {
        type Target = T;

        fn deref(&self) -> &T {
            self.0.as_ref().expect("a held lock")
        }
    }

    impl<T> DerefMut for InlineMutexGuard<'_, T> {
        fn deref_mut(&mut self) -> &mut T {
            self.0.as_mut().expect("a held lock")
        }
    }

    #[derive(Debug, Default)]
    pub(crate) struct InlineCondvar(Condvar);

    impl InlineCondvar {
        pub(crate) const fn new() -> Self {
            Self(Condvar::new())
        }

        pub(crate) fn notify_one(&self) {
            self.0.notify_one();
        }

        pub(crate) fn notify_all(&self) {
            self.0.notify_all();
        }

        #[cfg_attr(feature = "std-locks", track_caller)]
        pub(crate) fn wait<T>(&self, guard: &mut InlineMutexGuard<'_, T>) {
            let held = guard.0.take().expect("a held lock");
            guard.0 = Some(self.0.wait(held).unwrap_or_else(PoisonError::into_inner));
        }

        #[cfg_attr(feature = "std-locks", track_caller)]
        pub(crate) fn wait_for<T>(
            &self,
            guard: &mut InlineMutexGuard<'_, T>,
            timeout: Duration,
        ) -> WaitTimeoutResult {
            let held = guard.0.take().expect("a held lock");
            let (held, result) = self
                .0
                .wait_timeout(held, timeout)
                .unwrap_or_else(PoisonError::into_inner);
            guard.0 = Some(held);
            result
        }
    }
}

// Periodic cancellation relies on a total order across its two flags.
pub(crate) use std::sync::atomic::AtomicBool as SeqCstFlag;

/// Non-blocking publication to fixed storage that a debugger can locate
/// without borrowing its contents while another thread writes them.
pub(crate) mod publication {
    use crate::runtime_sync::AtomicBool;
    use std::sync::atomic::Ordering;

    #[derive(Default)]
    pub(crate) struct SnapshotPublication {
        writer: AtomicBool,
        present: AtomicBool,
    }

    impl SnapshotPublication {
        #[cfg(not(hew_protocol_host))]
        pub(crate) const fn new() -> Self {
            Self {
                writer: AtomicBool::new(false),
                present: AtomicBool::new(false),
            }
        }

        /// Skip a contended write, including re-entry from a signal handler.
        /// The callback reports whether it installed a non-empty snapshot.
        pub(crate) fn try_publish(&self, update: impl FnOnce() -> bool) {
            if self
                .writer
                .compare_exchange(false, true, Ordering::Acquire, Ordering::Relaxed)
                .is_ok()
            {
                self.present.store(update(), Ordering::Release);
                self.writer.store(false, Ordering::Release);
            }
        }

        pub(crate) fn snapshot<T>(&self, copy: impl FnOnce() -> T) -> T {
            while self
                .writer
                .compare_exchange_weak(false, true, Ordering::Acquire, Ordering::Relaxed)
                .is_err()
            {
                crate::runtime_sync::spin_loop();
            }
            let value = copy();
            self.writer.store(false, Ordering::Release);
            value
        }

        /// The caller may dereference the result only after stopping writers.
        pub(crate) fn published_ptr<T>(&self, storage: *const T) -> *const T {
            if self.present.load(Ordering::Acquire) && !self.writer.load(Ordering::Acquire) {
                storage
            } else {
                std::ptr::null()
            }
        }
    }
}
