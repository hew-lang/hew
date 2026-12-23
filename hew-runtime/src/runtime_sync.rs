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
#[cfg(not(hew_protocol_host))]
pub(crate) use parking_lot::{Condvar as InlineCondvar, Mutex as InlineMutex};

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
