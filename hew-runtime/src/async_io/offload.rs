//! `#[offload]` extern calls on the blocking pool.
//!
//! The compiler stores the call's arguments in a heap environment and
//! generates two thunks for each offloaded extern: `run` calls the C function
//! with those arguments and stores its result in the environment, and
//! `release` destroys the arguments or, when asked, the result. The job owns
//! the environment until the caller takes the result. A resource loan also
//! keeps the caller parked through both the C call and any interrupt.

use std::alloc::Layout;
use std::sync::Arc;

use super::{HewAsyncIo, IoValue};
use crate::wake::HewWaker;

/// Calls the extern with the environment's arguments and stores its result.
pub type OffloadRun = unsafe extern "C" fn(env: *mut u8);
/// Destroys the environment's arguments, or its result when `result`.
pub type OffloadRelease = unsafe extern "C" fn(env: *mut u8, result: i32);

/// The runtime I/O error slot set by the extern on the pool thread. It travels
/// with the result and is restored on the caller's thread before it resumes.
#[derive(Default)]
pub(crate) struct CarriedError {
    message: Option<String>,
    errno: i32,
    kind: i32,
    slots: crate::parse_error_slot::SlotChanges,
}

impl CarriedError {
    fn capture(slots: crate::parse_error_slot::SlotChanges) -> Self {
        let (kind, errno) = crate::stream_error::take_last_error_kind_and_errno();
        Self {
            slots,
            message: crate::stream_error::take_last_error(),
            errno,
            kind,
        }
    }

    pub(crate) fn restore(&self) {
        crate::parse_error_slot::restore_offload(&self.slots);
        match &self.message {
            Some(message) => crate::stream_error::set_last_error_with_errno_and_kind(
                message.clone(),
                self.errno,
                self.kind,
            ),
            // A named result only clears its own slot on success.
            None if !self.slots.is_empty() => {}
            None => {
                let _ = crate::stream_error::take_last_error();
            }
        }
    }
}

/// Transferred exactly once from the job to the operation at C entry.
/// The affine owner remains in the parked frame until cleanup drains.
pub(crate) struct ResourceLoan {
    handle: *mut u8,
    interrupt: Option<OffloadRun>,
    #[cfg(not(target_arch = "wasm32"))]
    dispatch: Option<(crate::blocking_pool::InterruptPermit, Arc<HewAsyncIo>)>,
}

// SAFETY: only the checked interrupt may touch the handle concurrently.
unsafe impl Send for ResourceLoan {}

#[cfg(not(target_arch = "wasm32"))]
impl ResourceLoan {
    pub(crate) fn prepare_interrupt(
        &mut self,
        rt: &crate::runtime::RuntimeInner,
        operation: &Arc<HewAsyncIo>,
    ) -> bool {
        if self.interrupt.is_some() {
            let Some(permit) = crate::blocking_pool::InterruptPermit::reserve(rt) else {
                return false;
            };
            self.dispatch = Some((permit, Arc::clone(operation)));
        }
        true
    }

    fn interrupt(mut self) {
        if let Some((permit, operation)) = self.dispatch.take() {
            // Acquire before the terminal lease is released. A racing C
            // return cannot make cleanup ready during the hand-off.
            let job = Box::new((self, super::IoProducer::new(operation)));
            // SAFETY: run_interrupt takes ownership of the box once.
            unsafe { permit.dispatch(run_interrupt, job) };
        }
    }
}

#[cfg(not(target_arch = "wasm32"))]
unsafe extern "C" fn run_interrupt(context: *mut std::ffi::c_void) {
    // SAFETY: only ResourceLoan::interrupt submits this callback.
    let (loan, _lease) =
        *unsafe { Box::from_raw(context.cast::<(ResourceLoan, super::IoProducer)>()) };
    if let Some(interrupt) = loan.interrupt {
        // SAFETY: the producer keeps the owner parked until the hook returns.
        unsafe { interrupt(loan.handle) };
    }
}

/// One call's argument and result storage. Dropping it releases what it still
/// owns and frees the allocation.
pub(crate) struct OffloadEnv {
    pub(crate) loan: Option<ResourceLoan>,
    env: *mut u8,
    layout: Layout,
    run: OffloadRun,
    release: OffloadRelease,
    result_live: bool,
    /// The account that holds the arguments. A cancelled call leaves them to
    /// the pool, whose thread runs for no actor.
    value_owner: Option<crate::owned_value_budget::ValueOwner>,
    pub(crate) error: CarriedError,
}

// SAFETY: one thread at a time touches the environment. The job owns each
// value except the exclusive loan pinned in the caller. The interrupt gets
// the handle alone and never reads the environment.
unsafe impl Send for OffloadEnv {}

impl OffloadEnv {
    pub(crate) fn run(&mut self) {
        let previous = crate::stream_error::take_for_park();
        let slots = crate::parse_error_slot::capture_offload(|| {
            // SAFETY: the compiler generated this thunk for the environment.
            unsafe { (self.run)(self.env) };
        });
        self.result_live = true;
        self.error = CarriedError::capture(slots);
        crate::stream_error::restore_after_park(previous);
    }

    /// Move the result into `out` and keep only the arguments to release.
    ///
    /// # Safety
    /// `out` is writable for `size` bytes and `offset + size` lies within the
    /// environment, as the compiler laid it out.
    pub(crate) unsafe fn take_result(&mut self, out: *mut u8, offset: usize, size: usize) {
        if self.result_live && size != 0 {
            // SAFETY: the caller's contract bounds both regions.
            unsafe { std::ptr::copy_nonoverlapping(self.env.add(offset), out, size) };
        }
        self.result_live = false;
    }
}

impl Drop for OffloadEnv {
    fn drop(&mut self) {
        use crate::owned_value_budget::with_value_owner;
        // SAFETY: `release` matches this layout; the allocation is ours.
        unsafe {
            if self.result_live {
                // Nobody took the result, so no account holds it.
                with_value_owner(&None, || (self.release)(self.env, 1));
            }
            with_value_owner(&self.value_owner, || (self.release)(self.env, 0));
            std::alloc::dealloc(self.env, self.layout);
        }
    }
}

impl HewAsyncIo {
    /// Serialize entry to foreign code with the terminal transition. A timeout
    /// that wins before this point guarantees the job will never run.
    pub(crate) fn begin_offload(&self, loan: Option<ResourceLoan>) -> bool {
        use crate::util::MutexExt as _;
        let state = self.state.lock_or_recover();
        if !matches!(*state, super::State::Pending(_)) {
            return false;
        }
        if self.cap.expired() {
            drop(state);
            self.complete(Err(super::IoFailure::timed_out()));
            return false;
        }
        let mut cleanup = self.cleanup.lock_or_recover();
        cleanup.offload_started = true;
        if let Some(loan) = loan {
            // A second producer covers the terminal transition. Cancellation
            // may still be inside the hook when the pool worker returns.
            cleanup.producers += 1;
            cleanup.busy = Some(loan);
        }
        true
    }

    /// Only the winner of the terminal transition releases this lease.
    pub(super) fn finish_loan(&self, cancelled: bool) {
        use crate::util::MutexExt as _;
        let loan = self.cleanup.lock_or_recover().busy.take();
        if let Some(loan) = loan {
            if cancelled {
                #[cfg(not(target_arch = "wasm32"))]
                loan.interrupt();
                #[cfg(target_arch = "wasm32")]
                let _ = (loan.handle, loan.interrupt);
            }
            self.release_producer();
        }
    }
}

/// Run an `#[offload]` extern call without blocking the calling worker.
///
/// `env` came from `hew_alloc(size, align)` and holds the call's owned
/// arguments; ownership passes to the operation. Without an installed pool
/// (wasm32, or before runtime initialization) the call runs before this returns. Take the
/// result with `hew_async_io_take_offload`; free the operation on every edge.
///
/// # Safety
/// `run` and `release` are the compiler's thunks for `env`'s layout, `env` is
/// an initialized environment allocated with `size` and `align`, and `waker`
/// is null or a live borrowed descriptor.
///
/// # Panics
/// Panics if `size` and `align` do not form a layout, which the compiler's
/// environment always does.
#[no_mangle]
pub unsafe extern "C" fn hew_async_offload(
    run: OffloadRun,
    release: OffloadRelease,
    env: *mut u8,
    size: usize,
    align: usize,
    waker: *const HewWaker,
    deadline_aware: i32,
) -> *const HewAsyncIo {
    // SAFETY: the compiler supplies a matching environment and descriptor.
    unsafe {
        submit(
            run,
            release,
            env,
            size,
            align,
            waker,
            deadline_aware != 0,
            None,
        )
    }
}

/// Run a C call with exclusive access to a parked resource.
///
/// # Safety
/// As for [`hew_async_offload`]. The caller must drain this operation before
/// touching the handle again. The optional interrupt must be safe to run
/// concurrently with the call, must return promptly and must not close it.
///
/// # Panics
/// Panics for an invalid compiler-supplied layout.
#[no_mangle]
pub unsafe extern "C" fn hew_async_blocking_on(
    run: OffloadRun,
    release: OffloadRelease,
    env: *mut u8,
    size: usize,
    align: usize,
    waker: *const HewWaker,
    handle: *mut u8,
    interrupt: Option<OffloadRun>,
) -> *const HewAsyncIo {
    let loan = ResourceLoan {
        handle,
        interrupt,
        #[cfg(not(target_arch = "wasm32"))]
        dispatch: None,
    };
    // SAFETY: the compiler retains the exclusive loan through cleanup.
    unsafe { submit(run, release, env, size, align, waker, true, Some(loan)) }
}

#[allow(
    clippy::too_many_arguments,
    reason = "shared implementation of the two compiler entry points"
)]
unsafe fn submit(
    run: OffloadRun,
    release: OffloadRelease,
    env: *mut u8,
    size: usize,
    align: usize,
    waker: *const HewWaker,
    deadline_aware: bool,
    loan: Option<ResourceLoan>,
) -> *const HewAsyncIo {
    let layout =
        Layout::from_size_align(size.max(1), align).expect("compiler-laid offload environment");
    let env = OffloadEnv {
        loan,
        env,
        layout,
        run,
        release,
        result_live: false,
        value_owner: crate::owned_value_budget::current_owner(),
        error: CarriedError::default(),
    };
    // Only the standard library's infallible predicates have no error carrier.
    let operation = if deadline_aware {
        // SAFETY: the start entrypoint lends the waker for this call.
        let operation = unsafe { HewAsyncIo::new(waker) };
        if !operation.admit() {
            return Arc::into_raw(operation);
        }
        operation
    } else {
        // SAFETY: the same borrowed descriptor is live through construction.
        unsafe { HewAsyncIo::unbounded(waker) }
    };
    if let Some(mut env) = crate::platform::host_io::try_submit_offload_job(&operation, env) {
        // Inline calls hold the same loan through completion. On WASI no
        // other thread can interrupt the synchronous call.
        if operation.begin_offload(env.loan.take()) {
            env.run();
            operation.complete(Ok(IoValue::Offload(env)));
        }
    }
    Arc::into_raw(operation)
}
