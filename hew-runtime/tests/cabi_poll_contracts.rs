//! Contract tests tying `hew-cabi::poll` status enums to runtime C ABI returns.

use std::ffi::c_void;
use std::ptr;

use hew_cabi::poll::{HewActorCallPollStatus, HewCoroSafepointStatus, HewReleasePollStatus};
use hew_runtime::cancel_token::{
    hew_cancel_token_cancel, hew_cancel_token_new_child, hew_cancel_token_release,
};
use hew_runtime::coro_state::{hew_coro_safepoint, hew_coro_state_free, hew_coro_state_new};
use hew_runtime::fault::HEW_FAULT_CANCELLED;
use hew_runtime::release_walker::{hew_release_finish, hew_release_poll, hew_vec_release_begin};
use hew_runtime::wake::HewWaker;

unsafe extern "C" fn noop_waker(_context: *mut c_void) {}

fn noop_waker_descriptor() -> HewWaker {
    HewWaker {
        context: ptr::null_mut(),
        wake: noop_waker,
        retain: noop_waker,
        release: noop_waker,
    }
}

#[test]
fn coro_safepoint_returns_shared_cabi_poll_statuses() {
    let waker = noop_waker_descriptor();
    // SAFETY: creates a standalone cancellation token for this test.
    let token = unsafe { hew_cancel_token_new_child(ptr::null_mut()) };
    // SAFETY: `waker` and `token` remain live through construction.
    let state = unsafe { hew_coro_state_new(&raw const waker, token) };

    // SAFETY: `state` is exclusively owned by this test.
    let continuing = unsafe { hew_coro_safepoint(state, 4000) };
    assert_eq!(continuing, HewCoroSafepointStatus::Continue as i32);

    // SAFETY: cancels the test-owned token before re-polling the safepoint.
    unsafe { hew_cancel_token_cancel(token, HEW_FAULT_CANCELLED) };
    // SAFETY: `state` observes the cancelled token.
    let cancelled = unsafe { hew_coro_safepoint(state, 4000) };
    assert_eq!(cancelled, HewCoroSafepointStatus::Cancelled as i32);

    // SAFETY: releases the test-owned invocation and token once.
    unsafe {
        hew_coro_state_free(state);
        hew_cancel_token_release(token);
    }
}

#[test]
fn release_poll_returns_shared_cabi_complete_status_on_empty_cursor() {
    let waker = noop_waker_descriptor();
    // SAFETY: creates an uncancelled invocation for polling an empty cursor.
    let state = unsafe { hew_coro_state_new(&raw const waker, ptr::null_mut()) };
    // SAFETY: null vector yields an empty cursor.
    let cursor = unsafe { hew_vec_release_begin(ptr::null_mut()) };
    if !cursor.is_null() {
        let mut slot = ptr::null_mut();
        // SAFETY: `cursor`, `state`, and `slot` are valid for this poll.
        let status = unsafe { hew_release_poll(cursor, state, &raw mut slot) };
        assert_eq!(status, HewReleasePollStatus::Complete as i32);
        assert!(slot.is_null());
        // SAFETY: releases the drained cursor once.
        unsafe { hew_release_finish(cursor) };
    }
    // SAFETY: releases the test-owned invocation once.
    unsafe { hew_coro_state_free(state) };
}

#[test]
fn poll_status_discriminants_match_documented_abi_values() {
    assert_eq!(HewActorCallPollStatus::Pending as i32, -1);
    assert_eq!(HewActorCallPollStatus::Invalid as i32, -2);
    assert_eq!(HewCoroSafepointStatus::Continue as i32, 0);
    assert_eq!(HewCoroSafepointStatus::Yield as i32, 1);
    assert_eq!(HewCoroSafepointStatus::Cancelled as i32, 2);
    assert_eq!(HewReleasePollStatus::Pending as i32, 0);
    assert_eq!(HewReleasePollStatus::Payload as i32, 1);
    assert_eq!(HewReleasePollStatus::Complete as i32, 2);
}
