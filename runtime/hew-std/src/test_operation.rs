//! Waits for suspending operations on the test's own thread.

use std::ffi::c_void;
use std::sync::{Arc, Condvar, Mutex};

use hew_runtime::async_io::{
    hew_async_io_cancel, hew_async_io_cleanup_status, hew_async_io_free, hew_async_io_status,
    HewAsyncIo,
};
use hew_runtime::wake::HewWaker;

#[derive(Default)]
struct Signal {
    woken: Mutex<bool>,
    changed: Condvar,
}

unsafe extern "C" fn wake(context: *mut c_void) {
    // SAFETY: the operation's reference keeps the signal live.
    let signal = unsafe { &*context.cast::<Signal>() };
    *signal.woken.lock().unwrap() = true;
    signal.changed.notify_all();
}

unsafe extern "C" fn retain(context: *mut c_void) {
    // SAFETY: the caller holds a reference to the signal.
    unsafe { Arc::increment_strong_count(context.cast::<Signal>()) };
}

unsafe extern "C" fn release(context: *mut c_void) {
    // SAFETY: the caller gives up its reference to the signal.
    unsafe { Arc::decrement_strong_count(context.cast::<Signal>()) };
}

/// An operation this thread waits for.
pub(crate) struct Pending {
    operation: *const HewAsyncIo,
    signal: Arc<Signal>,
}

impl Pending {
    pub(crate) fn start(submit: impl FnOnce(*const HewWaker) -> *const HewAsyncIo) -> Self {
        let signal = Arc::new(Signal::default());
        let waker = HewWaker {
            context: Arc::as_ptr(&signal).cast_mut().cast(),
            wake,
            retain,
            release,
        };
        Self {
            operation: submit(&raw const waker),
            signal,
        }
    }

    /// Submit with no budget left. The operation must refuse admission
    /// synchronously, before a library validates inputs or contacts a peer.
    pub(crate) fn expired(submit: impl FnOnce(*const HewWaker) -> *const HewAsyncIo) -> Self {
        use hew_runtime::execution_context::{set_current_context, HewExecutionContext};
        use hew_runtime::io_deadline::{hew_io_deadline_enter, hew_io_deadline_leave};

        let mut context = HewExecutionContext::default();
        let previous = set_current_context(&raw mut context);
        let deadline = hew_io_deadline_enter(0);
        let operation = Self::start(submit);
        hew_io_deadline_leave(deadline);
        let _ = set_current_context(previous);
        assert!(!operation.is_pending());
        operation
    }

    pub(crate) fn is_pending(&self) -> bool {
        // SAFETY: this owner keeps the operation live.
        unsafe { hew_async_io_status(self.operation) == 0 }
    }

    pub(crate) fn wait(&self) {
        while self.is_pending() {
            let mut woken = self.signal.woken.lock().unwrap();
            while !*woken {
                woken = self.signal.changed.wait(woken).unwrap();
            }
            *woken = false;
        }
    }

    /// Wait for the operation and take its result with its resume adapter.
    ///
    /// # Safety
    /// `adapter` is the operation's own.
    pub(crate) unsafe fn take<T>(
        &self,
        unset: T,
        adapter: unsafe extern "C" fn(*const HewAsyncIo, *mut T) -> i32,
    ) -> T {
        self.wait();
        let mut result = unset;
        // SAFETY: the operation is complete and the result is writable.
        assert_eq!(unsafe { adapter(self.operation, &raw mut result) }, 1);
        result
    }

    pub(crate) fn cancel(&self) {
        // SAFETY: this owner keeps the operation live.
        assert_eq!(unsafe { hew_async_io_cancel(self.operation) }, 1);
    }

    /// Wait until nothing uses what a given up operation borrowed.
    pub(crate) fn drain(&self) {
        // SAFETY: this owner keeps the operation live.
        while unsafe { hew_async_io_cleanup_status(self.operation, std::ptr::null()) } == 0 {
            std::thread::yield_now();
        }
    }
}

impl Drop for Pending {
    fn drop(&mut self) {
        // SAFETY: this owner releases its creator reference once.
        unsafe { hew_async_io_free(self.operation) };
    }
}
