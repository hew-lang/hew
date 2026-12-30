//! Primitive boundary: normal library types for Kani; Loom instruments the
//! mutex and publication atomics for the concurrent compositions.
#[cfg(any(
    feature = "loom",
    feature = "executor_loom",
    feature = "channel_loom",
    feature = "fault_loom",
    feature = "reactor_loom",
    feature = "periodic_loom",
    feature = "worker_wake_loom",
    feature = "turn_wake_loom"
))]
pub use loom::sync::atomic::{fence, AtomicBool, AtomicI32, AtomicPtr, AtomicU64, AtomicUsize};
#[cfg(any(
    feature = "loom",
    feature = "executor_loom",
    feature = "channel_loom",
    feature = "fault_loom",
    feature = "reactor_loom",
    feature = "periodic_loom",
    feature = "worker_wake_loom",
    feature = "turn_wake_loom"
))]
pub use loom::sync::{Condvar, Mutex, MutexGuard};
#[cfg(not(any(
    feature = "loom",
    feature = "executor_loom",
    feature = "channel_loom",
    feature = "fault_loom",
    feature = "reactor_loom",
    feature = "periodic_loom",
    feature = "worker_wake_loom",
    feature = "turn_wake_loom"
)))]
pub use std::sync::atomic::{fence, AtomicBool, AtomicI32, AtomicPtr, AtomicU64, AtomicUsize};
#[cfg(not(any(
    feature = "loom",
    feature = "executor_loom",
    feature = "channel_loom",
    feature = "fault_loom",
    feature = "reactor_loom",
    feature = "periodic_loom",
    feature = "worker_wake_loom",
    feature = "turn_wake_loom"
)))]
pub use std::sync::{Condvar, Mutex, MutexGuard};

#[cfg(feature = "periodic_loom")]
pub use loom::thread::yield_now as spin_loop;
#[cfg(not(feature = "periodic_loom"))]
pub use std::hint::spin_loop;

#[cfg(feature = "periodic_loom")]
pub use crate::periodic::ScBool as SeqCstFlag;
#[cfg(not(feature = "periodic_loom"))]
pub use std::sync::atomic::AtomicBool as SeqCstFlag;

/// The runtime's inline, non-poisoning record lock, built on the mutex this
/// host instruments.
#[derive(Debug)]
pub struct InlineMutex<T>(Mutex<T>);

impl<T> InlineMutex<T> {
    pub fn new(value: T) -> Self {
        Self(Mutex::new(value))
    }

    pub fn lock(&self) -> MutexGuard<'_, T> {
        self.0
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
    }
}
