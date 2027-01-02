//! Read and narrow the current invocation's budget for one I/O operation.

use crate::request_deadline::RequestDeadline;

impl RequestDeadline {
    /// The published invocation is authoritative, including a shielded cleanup
    /// child that intentionally discharged the request deadline.
    pub(crate) fn ambient() -> Self {
        let state = crate::turn_poll::published_invocation();
        if !state.is_null() {
            // SAFETY: generated code publishes the live invocation for this segment.
            return crate::coro_state::body_deadline(unsafe { &*state });
        }
        // SAFETY: the installed context retains its lexical token while it runs.
        unsafe { crate::execution_context::current_context().as_ref() }.map_or_else(
            Self::default,
            |context| {
                // SAFETY: an installed context owns the token ancestry or has no token.
                let lexical = unsafe { crate::cancel_token::token_deadline(context.cancel_token) };
                context.request_deadline.earlier(lexical)
            },
        )
    }

    pub(crate) fn io_cap() -> Self {
        let ambient = Self::ambient();
        // SAFETY: the active segment retains the published invocation.
        unsafe { crate::turn_poll::published_invocation().as_ref() }.map_or(ambient, |state| {
            ambient.earlier(state.execution().io_deadline.get())
        })
    }
}

/// Remaining ambient budget in nanoseconds. The private ABI uses -1 for None.
#[no_mangle]
pub extern "C" fn hew_deadline_remaining() -> i64 {
    RequestDeadline::ambient().remaining().unwrap_or(-1)
}

/// Captured effective I/O deadline in raw monotonic nanoseconds, or -1 for none.
#[must_use]
pub fn current_deadline_ns() -> i64 {
    RequestDeadline::io_cap().raw()
}

/// Whether a raw monotonic deadline returned by [`current_deadline_ns`] has expired.
#[must_use]
pub fn deadline_expired(deadline_ns: i64) -> bool {
    RequestDeadline::from_raw(deadline_ns).expired()
}

fn replace_io_cap(next: impl FnOnce(RequestDeadline) -> RequestDeadline) -> i64 {
    // SAFETY: ordinary calls borrow the active segment's live context; a
    // direct actor handler lazily opens its invocation so enter and leave
    // always pair on the same `io_deadline` slot.
    if let Some(state) = unsafe { crate::actor_native::ensure_direct_actor_invocation().as_ref() } {
        let cap = &state.execution().io_deadline;
        return cap.replace(next(cap.get())).raw();
    }
    // An ordinary host entry may run with a dispatch context alone.
    // SAFETY: the dispatch exclusively lends its installed context for this call.
    if let Some(context) = unsafe { crate::execution_context::current_context().as_mut() } {
        let previous = context.request_deadline;
        context.request_deadline = next(previous);
        return previous.raw();
    }
    -1
}

/// Prepare a timed socket arm without narrowing any other arm's budget.
#[cfg(not(target_arch = "wasm32"))]
#[no_mangle]
pub extern "C" fn hew_io_deadline_capture(duration_ns: i64) -> i64 {
    RequestDeadline::io_cap()
        .earlier(RequestDeadline::after(duration_ns))
        .raw()
}

/// Install the winning arm's original expiry, including time spent selecting.
#[cfg(not(target_arch = "wasm32"))]
#[no_mangle]
pub extern "C" fn hew_io_deadline_enter_at(expiry_ns: i64) -> i64 {
    replace_io_cap(|previous| previous.earlier(RequestDeadline::from_raw(expiry_ns)))
}

/// Capture one absolute expiry before setup and save its enclosing cap.
#[no_mangle]
pub extern "C" fn hew_io_deadline_enter(duration_ns: i64) -> i64 {
    let expiry = RequestDeadline::after(duration_ns);
    replace_io_cap(|previous| previous.earlier(expiry))
}

/// Restore the cap saved on entry to the completed operation.
#[no_mangle]
pub extern "C" fn hew_io_deadline_leave(previous: i64) {
    replace_io_cap(|_| RequestDeadline::from_raw(previous));
}

#[test]
fn ambient_remaining_clamps_after_the_earliest_expiry() {
    use crate::coro_state::{
        hew_coro_state_cleanup_child, hew_coro_state_free, hew_coro_state_new, hew_coro_state_token,
    };
    use crate::deterministic::{hew_simtime_disable, hew_simtime_enable, hew_simtime_set_ms};
    use crate::turn_poll::publish_invocation;
    use crate::wake::blocking::Readiness;
    let _runtime = crate::runtime_test_guard();
    let (_, waker) = Readiness::new();
    hew_simtime_enable(100);
    // SAFETY: this fixture owns the published states and token ancestry and
    // restores the enclosing invocation before release.
    unsafe {
        let state = hew_coro_state_new(waker.descriptor(), std::ptr::null_mut());
        let previous = publish_invocation(state);
        assert_eq!(hew_deadline_remaining(), -1);
        (*hew_coro_state_token(state)).set_deadline(RequestDeadline::from_raw(180_000_000));
        assert_eq!(hew_deadline_remaining(), 80_000_000);
        (*state).execution_mut().request_deadline = RequestDeadline::from_raw(150_000_000);
        let outer = hew_io_deadline_enter(90_000_000);
        assert_eq!(hew_deadline_remaining(), 50_000_000);
        assert_eq!(RequestDeadline::io_cap().remaining(), Some(50_000_000));
        let inner = hew_io_deadline_enter(5_000_000);
        assert_eq!(RequestDeadline::io_cap().remaining(), Some(5_000_000));
        assert_eq!(hew_deadline_remaining(), 50_000_000);
        hew_io_deadline_leave(inner);
        assert_eq!(RequestDeadline::io_cap().remaining(), Some(50_000_000));
        hew_simtime_set_ms(150);
        assert_eq!(hew_deadline_remaining(), 0);
        hew_simtime_set_ms(151);
        assert_eq!(hew_deadline_remaining(), 0);
        assert_eq!(crate::coro_state::hew_coro_state_is_cancelled(state), 0);
        let cleanup = hew_coro_state_cleanup_child(state);
        publish_invocation(cleanup);
        assert_eq!(hew_deadline_remaining(), -1);
        assert_eq!(RequestDeadline::io_cap().remaining(), None);
        publish_invocation(state);
        hew_coro_state_free(cleanup);
        hew_io_deadline_leave(outer);
        publish_invocation(previous);
        hew_coro_state_free(state);
    }
    hew_simtime_disable();
}
