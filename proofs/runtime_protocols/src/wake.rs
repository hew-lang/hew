//! Production callback ownership and admission gates without hosting APIs.
#[path = "../../../hew-runtime/src/waker_target.rs"]
mod target;
#[cfg(feature = "channel")]
pub(crate) use target::WakeTarget;
pub use target::{HewWaker, OwnedWaker};

#[path = "../../../hew-runtime/src/ready_state.rs"]
mod state;
pub(crate) mod scheduled {
    pub(crate) use super::state::ReadyState;
}

#[cfg(feature = "loom")]
mod modeled {
    use super::state::AtomicByte;
    use loom::sync::atomic::AtomicU8;
    use std::sync::atomic::Ordering;
    impl AtomicByte for AtomicU8 {
        fn load(&self, order: Ordering) -> u8 {
            self.load(order)
        }
        fn fetch_or(&self, value: u8, order: Ordering) -> u8 {
            self.fetch_or(value, order)
        }
        fn fetch_and(&self, value: u8, order: Ordering) -> u8 {
            self.fetch_and(value, order)
        }
        fn compare_exchange(
            &self,
            old: u8,
            new: u8,
            success: Ordering,
            failure: Ordering,
        ) -> Result<u8, u8> {
            self.compare_exchange(old, new, success, failure)
        }
        fn compare_exchange_weak(
            &self,
            old: u8,
            new: u8,
            success: Ordering,
            failure: Ordering,
        ) -> Result<u8, u8> {
            self.compare_exchange_weak(old, new, success, failure)
        }
    }
}

#[cfg(feature = "loom")]
pub(crate) fn gate(queued: bool) -> state::ReadyState<loom::sync::atomic::AtomicU8> {
    state::ReadyState::from_atomic(loom::sync::atomic::AtomicU8::new(u8::from(queued)))
}

#[cfg(any(feature = "loom", feature = "runtime_loom"))]
pub mod blocking {
    use super::{HewWaker, OwnedWaker};
    use std::ffi::c_void;
    use std::sync::Arc;

    /// Model the host latch as a retained single-waiter notification. The
    /// production semaphore still owns registration, status checks and take.
    pub struct Readiness(loom::sync::Notify);

    impl Readiness {
        pub fn new() -> (Arc<Self>, OwnedWaker) {
            let ready = Arc::new(Self(loom::sync::Notify::new()));
            let descriptor = HewWaker {
                context: Arc::as_ptr(&ready).cast_mut().cast(),
                retain,
                release,
                wake,
            };
            // SAFETY: the latch stays live while its descriptor is retained.
            let waker = unsafe { OwnedWaker::retain(&descriptor) };
            (ready, waker)
        }

        pub fn wait(&self) {
            self.0.wait();
        }
    }

    unsafe extern "C" fn retain(context: *mut c_void) {
        Arc::increment_strong_count(context.cast::<Readiness>());
    }
    unsafe extern "C" fn release(context: *mut c_void) {
        Arc::decrement_strong_count(context.cast::<Readiness>());
    }
    unsafe extern "C" fn wake(context: *mut c_void) {
        (&*context.cast::<Readiness>()).0.notify();
    }
}

#[cfg(all(
    any(feature = "semaphore", feature = "vector"),
    not(any(feature = "loom", feature = "runtime_loom"))
))]
pub mod blocking {
    pub struct Readiness;
    impl Readiness {
        pub fn new() -> (Self, super::OwnedWaker) {
            panic!("blocking adapter outside model")
        }
        pub fn wait(&self) {
            panic!("blocking adapter outside model")
        }
        #[cfg(feature = "vector")]
        pub fn take_ready(&self) -> bool {
            panic!("blocking adapter outside model")
        }
    }
}

/// A blocked sender's wait. It never times out here, so a sender that only the
/// shutdown poll would wake deadlocks.
#[cfg(feature = "channel")]
pub(crate) fn wait_for_peer<'a, T>(
    _: &'a crate::runtime_sync::Mutex<T>,
    changed: &crate::runtime_sync::Condvar,
    guard: crate::runtime_sync::MutexGuard<'a, T>,
    _: std::time::Duration,
) -> crate::runtime_sync::MutexGuard<'a, T> {
    changed
        .wait(guard)
        .unwrap_or_else(std::sync::PoisonError::into_inner)
}
