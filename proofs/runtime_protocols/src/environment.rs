//! Explicit host boundaries. Unmodeled execution paths fail closed.
use std::sync::atomic::{AtomicI64, AtomicPtr, AtomicUsize, Ordering};

pub mod util {
    use crate::runtime_sync::{Condvar, Mutex, MutexGuard};
    pub trait MutexExt<T> {
        fn lock_or_recover(&self) -> MutexGuard<'_, T>;
    }
    impl<T> MutexExt<T> for Mutex<T> {
        fn lock_or_recover(&self) -> MutexGuard<'_, T> {
            self.lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
        }
    }
    pub trait CondvarExt {
        fn wait_or_recover<'a, T>(&self, guard: MutexGuard<'a, T>) -> MutexGuard<'a, T>;
    }
    impl CondvarExt for Condvar {
        fn wait_or_recover<'a, T>(&self, _: MutexGuard<'a, T>) -> MutexGuard<'a, T> {
            panic!("blocking waits are outside the verification host")
        }
    }
}

pub mod clock {
    use super::*;
    pub static NOW: AtomicI64 = AtomicI64::new(0);
    pub unsafe fn hew_instant_now() -> i64 {
        NOW.load(Ordering::Relaxed)
    }
    pub unsafe extern "C" fn hew_now_ms() -> u64 {
        (NOW.load(Ordering::Relaxed) as u64) / 1_000_000
    }
}

pub mod platform {
    pub mod clock {
        pub fn now_ms() -> u64 {
            // SAFETY: reading the host's model clock has no preconditions.
            unsafe { crate::clock::hew_now_ms() }
        }
        // The native host admits every due tick.
        #[cfg(feature = "periodic_loom")]
        pub fn admit_periodic_tick() -> bool {
            true
        }
    }
    #[cfg(feature = "channel")]
    pub mod executor {
        // No model shuts the runtime down.
        pub fn send_abandoned_by_shutdown() -> bool {
            false
        }
    }
}

pub mod actor {
    #[derive(Debug)]
    pub struct HewPanic {
        pub code: i32,
    }
    pub fn hew_actor_current_id_silent() -> i64 {
        -1
    }
    pub struct HewActor {
        pub id: usize,
        #[cfg(feature = "vector")]
        pub native: Option<crate::vector_host::NativeActor>,
    }
    #[cfg(feature = "channel")]
    impl HewActor {
        pub fn new() -> Self {
            Self {
                id: 1,
                #[cfg(feature = "vector")]
                native: None,
            }
        }
    }
    // No proof installs an actor dispatch context.
    #[cfg(feature = "vector")]
    pub fn hew_actor_self() -> *mut HewActor {
        std::ptr::null_mut()
    }
}

pub mod lifetime {
    pub mod live_actors {
        use super::local_handles::HewLocalPidId;

        /// An actor's id and the token that locates it; equal only when both
        /// are, as in the runtime.
        #[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
        pub struct ActorIncarnation {
            actor_id: u64,
            token: HewLocalPidId,
        }
        impl ActorIncarnation {
            pub const NONE: Self = Self::from_parts(0, HewLocalPidId::INVALID);
            /// A model actor's token is derived from its id.
            pub unsafe fn of(actor: *mut crate::actor::HewActor) -> Self {
                if actor.is_null() {
                    return Self::NONE;
                }
                let id = (*actor).id as u64;
                Self::from_parts(id, HewLocalPidId::for_actor_address(id))
            }
            pub const fn from_parts(actor_id: u64, token: HewLocalPidId) -> Self {
                Self { actor_id, token }
            }
            pub const fn is_none(self) -> bool {
                self.actor_id == 0
            }
            pub const fn actor_id(self) -> u64 {
                self.actor_id
            }
            pub const fn token(self) -> HewLocalPidId {
                self.token
            }
        }
    }

    pub mod local_handles {
        /// The word an actor handle carries; a direct actor token is the
        /// address of its identity slot under the high bit.
        #[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Hash)]
        pub struct HewLocalPidId(usize);
        impl HewLocalPidId {
            pub const INVALID: Self = Self(0);
            const ACTOR_TAG: usize = 1 << (usize::BITS - 1);
            pub fn for_actor_address(address: u64) -> Self {
                Self(Self::ACTOR_TAG | address as usize)
            }
            pub const fn as_usize(self) -> usize {
                self.0
            }
            pub const fn from_usize(word: usize) -> Self {
                Self(word)
            }
        }
    }
}

// A model actor has no route slot, so its serial is its id.
#[cfg(feature = "channel")]
pub mod pid {
    pub extern "C" fn hew_pid_serial(pid: u64) -> u64 {
        pid
    }
}

#[cfg(not(any(
    feature = "cancellation_delivery",
    feature = "await_race",
    feature = "read_slot"
)))]
type Token = ();
#[cfg(any(
    feature = "cancellation_delivery",
    feature = "await_race",
    feature = "read_slot"
))]
type Token = crate::cancel_token::HewCancellationToken;

pub mod execution_context {
    use super::*;
    pub struct Context {
        pub cancel_token: *mut Token,
        pub request_deadline: crate::request_deadline::RequestDeadline,
    }
    // Model the installed thread-local pointer directly. Fixtures install it
    // before spawning workers and clear it before those workers execute.
    pub struct ContextSlot(std::cell::UnsafeCell<*mut Context>);
    // SAFETY: this fixture's writes are serialized; worker phases never mutate it.
    unsafe impl Sync for ContextSlot {}
    impl ContextSlot {
        pub fn load(&self, _: Ordering) -> *mut Context {
            unsafe { *self.0.get() }
        }
        pub fn store(&self, value: *mut Context, _: Ordering) {
            unsafe {
                *self.0.get() = value;
            }
        }
    }
    pub static CURRENT: ContextSlot = ContextSlot(std::cell::UnsafeCell::new(std::ptr::null_mut()));
    pub fn require_current_context() -> *mut Context {
        current_context()
    }
    pub fn current_context_can_unwind() -> bool {
        false
    }
    pub fn current_context() -> *mut Context {
        CURRENT.load(Ordering::Relaxed)
    }
}

pub mod resume {
    use super::*;
    pub static WAKES: AtomicUsize = AtomicUsize::new(0);
    pub fn enqueue_resume_by_incarnation(actor: crate::lifetime::live_actors::ActorIncarnation) {
        if !actor.is_none() {
            WAKES.fetch_add(1, Ordering::Relaxed);
        }
    }
}

pub mod fault {
    pub struct HewFault;
    impl HewFault {
        pub fn with_message(_: i32, _: String) -> Self {
            panic!("blocking fault path outside host")
        }
        #[cfg(feature = "vector")]
        pub fn code(&self) -> i32 {
            panic!("vector: asynchronous finalizer outside proof")
        }
    }
    pub unsafe fn hew_fault_trap(_: i32, _: *mut HewFault) {
        panic!("blocking trap outside host")
    }
    #[cfg(feature = "vector")]
    pub unsafe fn hew_fault_drop(_: *mut HewFault) {
        panic!("vector: asynchronous finalizer outside proof")
    }

    pub use crate::fault_codes::*;
}

pub mod coro_state {
    #[cfg(feature = "channel")]
    pub use crate::channel_host::ActorStreamCancellation;
    #[cfg(feature = "vector")]
    pub struct HewCoroState;
    #[cfg(feature = "vector")]
    pub unsafe fn hew_coro_state_new(
        _: *const crate::wake::HewWaker,
        _: *mut std::ffi::c_void,
    ) -> *mut HewCoroState {
        panic!("vector: asynchronous finalizer outside proof")
    }
    #[cfg(feature = "vector")]
    pub unsafe fn hew_coro_state_free(_: *mut HewCoroState) {
        panic!("vector: asynchronous finalizer outside proof")
    }
    pub use crate::coro_status::CoroStatus;
    #[cfg(feature = "root_driver")]
    pub use crate::root_driver::{
        hew_coro_state_private_status, hew_coro_state_status, HewCoroState,
    };
}

#[cfg(any(
    feature = "timer",
    feature = "await_race",
    feature = "sleep_teardown",
    feature = "read_slot",
    feature = "semaphore",
    feature = "reactor_loom"
))]
pub mod timer_periodic {
    use super::*;
    pub static WHEEL: AtomicPtr<crate::timer_wheel::HewTimerWheel> =
        AtomicPtr::new(std::ptr::null_mut());
    pub fn global_wheel() -> *mut crate::timer_wheel::HewTimerWheel {
        WHEEL.load(Ordering::Relaxed)
    }
}

#[cfg(any(feature = "semaphore", feature = "vector"))]
pub mod internal {
    pub mod types {
        pub use crate::failure_kinds::*;
    }
}
#[cfg(feature = "vector")]
pub mod trap_code {
    pub unsafe fn write_stderr(_: &[u8]) {}
    pub fn fmt_decimal_usize(_: usize, _: &mut [u8; 20]) -> &[u8] {
        panic!("unmodeled diagnostic")
    }
    pub unsafe fn runtime_bounds_trap(_: i32) -> ! {
        panic!("vector: unexpected bounds trap")
    }
    pub fn stamp_current_actor_error_code(_: i32) -> bool {
        true
    }
}

#[cfg(feature = "read_slot")]
pub mod bytes {
    pub use crate::bytes_value::BytesTriple;
    pub unsafe fn hew_bytes_drop(_: *mut u8) {
        panic!("payload buffers are outside the readiness-slot contract");
    }
}

// Tracing observes protocol transitions without changing the host model.
pub mod tracing {
    pub const SPAN_CANCELLATION_FIRED: i32 = 25;
    pub const SPAN_CANCELLATION_COOPERATE_CHECKED: i32 = 27;
    pub const SPAN_MAX_HEAP_EXCEEDED: i32 = 32;

    pub fn current_actor_id_or_zero() -> u64 {
        0
    }

    pub fn record_substrate_event(_: u64, _: i32, _: i32) {}
}

// Reading the observe tier is outside the runtime-handle ownership contract.
#[cfg(any(feature = "runtime_loom", feature = "vector"))]
pub mod observe {
    #[cfg(feature = "runtime_loom")]
    pub fn configure_from_env() {}
    #[cfg(feature = "vector")]
    pub fn record_collection_retain() {}
    #[cfg(feature = "vector")]
    pub fn record_collection_detach(_: usize, _: usize, _: usize) {}
}

// Counting messages is outside the wait-slot contract.
pub mod edges {
    #[derive(Debug, Default)]
    pub struct OpenEdge;
}
