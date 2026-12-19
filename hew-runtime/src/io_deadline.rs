//! Read the remaining budget of a checked invocation.

use crate::request_deadline::RequestDeadline;

impl RequestDeadline {
    /// The published invocation is authoritative, including a shielded cleanup
    /// child that intentionally discharged the request deadline.
    pub(crate) fn ambient() -> Self {
        let state = crate::turn_poll::published_invocation();
        if !state.is_null() {
            // SAFETY: generated code publishes the live invocation for this segment.
            return Self::from_raw(unsafe {
                crate::coro_state::hew_coro_state_request_deadline(state)
            });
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
}

/// Remaining ambient budget in nanoseconds. The private ABI uses -1 for None.
#[no_mangle]
pub extern "C" fn hew_deadline_remaining() -> i64 {
    RequestDeadline::ambient().remaining().unwrap_or(-1)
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
        (*hew_coro_state_token(state))
            .deadline_ns
            .store(180_000_000, std::sync::atomic::Ordering::Release);
        assert_eq!(hew_deadline_remaining(), 80_000_000);
        (*state).execution_mut().request_deadline = RequestDeadline::from_raw(150_000_000);
        assert_eq!(hew_deadline_remaining(), 50_000_000);
        hew_simtime_set_ms(150);
        assert_eq!(hew_deadline_remaining(), 0);
        hew_simtime_set_ms(151);
        assert_eq!(hew_deadline_remaining(), 0);
        assert_eq!(crate::coro_state::hew_coro_state_is_cancelled(state), 0);
        let cleanup = hew_coro_state_cleanup_child(state);
        publish_invocation(cleanup);
        assert_eq!(hew_deadline_remaining(), -1);
        publish_invocation(state);
        hew_coro_state_free(cleanup);
        publish_invocation(previous);
        hew_coro_state_free(state);
    }
    hew_simtime_disable();
}
