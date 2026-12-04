//! FFI boundary integration tests for hew-runtime.
//!
//! Tests the `extern "C"` functions that compiled Hew programs call across
//! the C ABI. This is the highest-risk surface for memory safety bugs.

// Many tests deliberately exercise raw FFI functions that are inherently unsafe.
#![expect(
    clippy::undocumented_unsafe_blocks,
    reason = "FFI test harness — safety invariants are documented per-test"
)]
#![expect(
    clippy::approx_constant,
    reason = "test data uses hardcoded floats, not mathematical constants"
)]
#![expect(
    clippy::cast_possible_truncation,
    clippy::cast_possible_wrap,
    clippy::cast_ptr_alignment,
    reason = "FFI tests use deliberate casts between pointer and integer types"
)]

use std::ffi::{c_char, c_void, CStr, CString};
use std::ptr;
use std::sync::{Condvar, Mutex};
use std::time::{Duration, Instant};

// Re-export the C ABI functions under test.
use hew_cabi::string::{string_as_str, string_from_str, string_release, HewString};
use hew_runtime::actor::{hew_actor_free, hew_actor_send, hew_actor_spawn};
use hew_runtime::iter::{
    hew_iter_free, hew_iter_next, hew_iter_reset, hew_iter_value_i32, hew_iter_vec,
};
use hew_runtime::mailbox::{
    hew_mailbox_free, hew_mailbox_new, hew_mailbox_send, hew_mailbox_try_recv, hew_msg_node_free,
};
use hew_runtime::string::{
    hew_bool_to_string, hew_char_to_string, hew_float_to_string, hew_int_to_string,
    hew_string_byte_length, hew_string_clone, hew_string_concat, hew_string_contains,
    hew_string_drop, hew_string_ends_with, hew_string_equals, hew_string_find, hew_string_get,
    hew_string_get_range, hew_string_is_ascii, hew_string_length, hew_string_repeat,
    hew_string_replace, hew_string_slice_codepoints, hew_string_split, hew_string_starts_with,
    hew_string_to_bytes, hew_string_to_int, hew_string_to_lowercase, hew_string_to_uppercase,
    hew_string_trim,
};
use hew_runtime::vec::{
    hew_vec_clone, hew_vec_contains_i32, hew_vec_contains_str, hew_vec_contains_thunk,
    hew_vec_free, hew_vec_get_generic, hew_vec_get_ptr, hew_vec_get_str, hew_vec_len, hew_vec_new,
    hew_vec_new_generic, hew_vec_new_str, hew_vec_new_with_layout, hew_vec_push_generic,
    hew_vec_push_i32, hew_vec_push_layout, hew_vec_reverse_i32, hew_vec_sort_i32, hew_vec_swap,
    hew_vec_truncate, ElemKind, HewTypeLayout, HewTypeOwnershipKind,
};
use hew_runtime::{hew_clear_error, hew_last_error};

// ── Helpers ─────────────────────────────────────────────────────────────

struct ManagedString(*mut HewString);

impl ManagedString {
    fn as_ptr(&self) -> *const HewString {
        self.0
    }
}

impl Drop for ManagedString {
    fn drop(&mut self) {
        // SAFETY: this wrapper owns exactly one managed string share.
        unsafe { string_release(self.0) };
    }
}

/// Create one managed Hew string owner for an FFI call.
fn cstr(s: &str) -> ManagedString {
    ManagedString(string_from_str(s))
}

/// Read a managed string pointer into a Rust `&str`.
unsafe fn read_cstr<'a>(p: *const HewString) -> &'a str {
    // SAFETY: callers retain a live owner for the returned borrow.
    unsafe { string_as_str(p) }
}

unsafe fn read_foreign_cstr<'a>(p: *const c_char) -> &'a str {
    assert!(!p.is_null(), "unexpected null C string");
    // SAFETY: callers identify an explicitly NUL-terminated foreign result.
    unsafe { CStr::from_ptr(p) }
        .to_str()
        .expect("invalid UTF-8")
}

/// Free a header-aware Hew `String` producer result.
///
/// Every `-> string` C-ABI producer (`concat`, `slice`, case, `trim`,
/// `replace`, `repeat`, `clone`, numeric-to-string, `substring_utf8`,
/// `reverse_utf8`, `from_char`, ...) now returns a header-aware allocation
/// (`[CStringHeader][data]`, data pointer = `base+16`). Such results MUST be
/// released through the public `hew_string_drop` consumer (which recovers the
/// base via `data-16`, validates the magic sentinel, and skips static strings)
/// — never via `buf_free`, which would treat `base+16` as the sized-block
/// header and corrupt the heap. Sized-block allocator payloads (e.g.
/// `hew_reply_wait` results) are freed with `buf_free` instead.
unsafe fn free_hew_string(p: *mut HewString) {
    unsafe { hew_string_drop(p) };
}

/// Read a *retained* string-vec element owner (`hew_vec_get_str` /
/// `hew_vec_pop_str` result) into an owned `String`, then release it via
/// `hew_string_drop`. The typed string-vec getters hand back a retained owner
/// (refcount bump) the caller MUST release; reading inline through `read_cstr`
/// and discarding the pointer leaks that owner (`ASan` flags the leak). The value
/// is copied out first so it outlives the release.
unsafe fn read_str_and_drop(p: *const HewString) -> String {
    // SAFETY: `p` is a live retained managed element owner.
    let owned = unsafe { string_as_str(p) }.to_owned();
    // SAFETY: `p` is a retained header-aware owner; release exactly once.
    unsafe { free_hew_string(p.cast_mut()) };
    owned
}

#[test]
fn vec_free_null_is_noop() {
    // Passing null to hew_vec_free must not crash.
    unsafe {
        hew_vec_free(ptr::null_mut());
    }
}

// ═══════════════════════════════════════════════════════════════════════
// String operations via C ABI
// ═══════════════════════════════════════════════════════════════════════

#[test]
fn string_concat() {
    unsafe {
        let a = cstr("hello ");
        let b = cstr("world");
        let result = hew_string_concat(a.as_ptr(), b.as_ptr());
        assert_eq!(read_cstr(result), "hello world");
        free_hew_string(result);
    }
}

#[test]
fn string_concat_with_null() {
    unsafe {
        let a = cstr("hello");
        // null + string → just the string
        let r1 = hew_string_concat(ptr::null(), a.as_ptr());
        assert_eq!(read_cstr(r1), "hello");
        free_hew_string(r1);

        // string + null → just the string
        let r2 = hew_string_concat(a.as_ptr(), ptr::null());
        assert_eq!(read_cstr(r2), "hello");
        free_hew_string(r2);

        // null + null → empty string
        let r3 = hew_string_concat(ptr::null(), ptr::null());
        assert_eq!(read_cstr(r3), "");
        free_hew_string(r3);
    }
}

#[test]
fn string_clone_shares_buffer_via_retain() {
    unsafe {
        let original = hew_string_concat(cstr("hello").as_ptr(), cstr(" world").as_ptr());
        // `String` is immutable-shareable: clone is a refcount retain, so the
        // returned pointer ALIASES the same buffer (the copy-on-write win),
        // rather than a distinct deep copy.
        let cloned = hew_string_clone(original);
        assert_eq!(
            original as usize, cloned as usize,
            "hew_string_clone now retains (shares one buffer), not deep-copies"
        );
        assert_eq!(read_cstr(original), "hello world");
        // Releasing one owner must NOT free the shared buffer; the other owner
        // still reads it intact (rc went 2 -> 1).
        free_hew_string(cloned);
        assert_eq!(read_cstr(original), "hello world");
        // Final owner releases -> freed (verified clean under ASan).
        free_hew_string(original);
    }
}

#[test]
fn string_clone_null_returns_null() {
    unsafe {
        let result = hew_string_clone(std::ptr::null());
        assert!(result.is_null());
    }
}

#[test]
fn string_length() {
    unsafe {
        let s = cstr("hello");
        assert_eq!(hew_string_length(s.as_ptr()), 5);
        assert_eq!(hew_string_length(ptr::null()), 0);
    }
}

#[test]
fn string_equals() {
    unsafe {
        let a = cstr("abc");
        let b = cstr("abc");
        let c = cstr("xyz");
        assert_eq!(hew_string_equals(a.as_ptr(), b.as_ptr()), 1);
        assert_eq!(hew_string_equals(a.as_ptr(), c.as_ptr()), 0);
        // Both null → equal.
        assert_eq!(hew_string_equals(ptr::null(), ptr::null()), 1);
        // One null → not equal.
        assert_eq!(hew_string_equals(a.as_ptr(), ptr::null()), 0);
    }
}

#[test]
fn string_slice() {
    unsafe {
        let s = cstr("hello world");
        let sliced = hew_string_slice_codepoints(s.as_ptr(), 6, 11);
        assert_eq!(read_cstr(sliced), "world");
        free_hew_string(sliced);

        // Invalid ranges are absent, never clamped.
        assert!(hew_string_get_range(s.as_ptr(), -5, 999, false, false).is_null());
        assert!(hew_string_get_range(ptr::null(), 0, 5, false, false).is_null());

        // A valid empty range remains distinguishable from absence at the ABI.
        let empty = hew_string_get_range(ptr::null(), 0, 0, false, false);
        assert!(!empty.is_null());
        assert_eq!(read_cstr(empty), "");
        free_hew_string(empty);
    }
}

#[test]
fn string_find() {
    unsafe {
        let sub = cstr("world");
        assert_eq!(hew_string_find(ptr::null(), sub.as_ptr()), -1);
    }
}

#[test]
fn string_starts_and_ends_with() {
    unsafe {
        let s = cstr("hello world");
        let prefix = cstr("hello");
        let suffix = cstr("world");
        let no = cstr("xyz");

        assert!(hew_string_starts_with(s.as_ptr(), prefix.as_ptr()));
        assert!(!hew_string_starts_with(s.as_ptr(), no.as_ptr()));
        assert!(hew_string_ends_with(s.as_ptr(), suffix.as_ptr()));
        assert!(!hew_string_ends_with(s.as_ptr(), no.as_ptr()));

        // Null args.
        assert!(!hew_string_starts_with(ptr::null(), prefix.as_ptr()));
        assert!(!hew_string_ends_with(ptr::null(), suffix.as_ptr()));
    }
}

#[test]
fn string_contains() {
    unsafe {
        let s = cstr("hello world");
        let sub = cstr("lo wo");
        assert!(hew_string_contains(s.as_ptr(), sub.as_ptr()));
        assert!(!hew_string_contains(ptr::null(), sub.as_ptr()));
    }
}

#[test]
fn string_conversions() {
    unsafe {
        // int → string
        let s = hew_int_to_string(42);
        assert_eq!(read_cstr(s), "42");
        free_hew_string(s);

        let neg = hew_int_to_string(-7);
        assert_eq!(read_cstr(neg), "-7");
        free_hew_string(neg);

        // string → int
        let n = cstr("123");
        assert_eq!(hew_string_to_int(n.as_ptr()), 123);
        assert_eq!(hew_string_to_int(ptr::null()), 0);

        // float → string
        let fs = hew_float_to_string(3.14);
        let fs_str = read_cstr(fs);
        assert!(fs_str.starts_with("3.14"), "got: {fs_str}");
        free_hew_string(fs);

        // bool → string
        let t = hew_bool_to_string(true);
        assert_eq!(read_cstr(t), "true");
        free_hew_string(t);

        let f = hew_bool_to_string(false);
        assert_eq!(read_cstr(f), "false");
        free_hew_string(f);
    }
}

#[test]
fn string_to_int_strict_semantics() {
    unsafe {
        let negative = cstr("-7");
        assert_eq!(hew_string_to_int(negative.as_ptr()), -7);

        let positive = cstr("+7");
        assert_eq!(hew_string_to_int(positive.as_ptr()), 7);

        let leading_space = cstr(" 42");
        assert_eq!(hew_string_to_int(leading_space.as_ptr()), 0);

        let trailing_space = cstr("42 ");
        assert_eq!(hew_string_to_int(trailing_space.as_ptr()), 0);

        let partial = cstr("42abc");
        assert_eq!(hew_string_to_int(partial.as_ptr()), 0);

        let empty = cstr("");
        assert_eq!(hew_string_to_int(empty.as_ptr()), 0);

        let sign_only = cstr("-");
        assert_eq!(hew_string_to_int(sign_only.as_ptr()), 0);

        let max = cstr("9223372036854775807");
        assert_eq!(hew_string_to_int(max.as_ptr()), i64::MAX);

        let min = cstr("-9223372036854775808");
        assert_eq!(hew_string_to_int(min.as_ptr()), i64::MIN);

        let overflow = cstr("9223372036854775808");
        assert_eq!(hew_string_to_int(overflow.as_ptr()), 0);

        let underflow = cstr("-9223372036854775809");
        assert_eq!(hew_string_to_int(underflow.as_ptr()), 0);
    }
}

#[test]
fn string_trim() {
    unsafe {
        let s = cstr("  hello  ");
        let trimmed = hew_string_trim(s.as_ptr());
        assert_eq!(read_cstr(trimmed), "hello");
        free_hew_string(trimmed);

        // Null → empty.
        let empty = hew_string_trim(ptr::null());
        assert_eq!(read_cstr(empty), "");
        free_hew_string(empty);
    }
}

#[test]
fn string_replace() {
    unsafe {
        let s = cstr("aabbcc");
        let old = cstr("bb");
        let new = cstr("XX");
        let result = hew_string_replace(s.as_ptr(), old.as_ptr(), new.as_ptr());
        assert_eq!(read_cstr(result), "aaXXcc");
        free_hew_string(result);

        // Replace with empty.
        let empty = cstr("");
        let r2 = hew_string_replace(s.as_ptr(), old.as_ptr(), empty.as_ptr());
        assert_eq!(read_cstr(r2), "aacc");
        free_hew_string(r2);

        // Null source → empty.
        let r3 = hew_string_replace(ptr::null(), old.as_ptr(), new.as_ptr());
        assert_eq!(read_cstr(r3), "");
        free_hew_string(r3);
    }
}

// ═══════════════════════════════════════════════════════════════════════
// Mailbox via C ABI
// ═══════════════════════════════════════════════════════════════════════

#[test]
fn mailbox_free_null_is_noop() {
    unsafe {
        hew_mailbox_free(ptr::null_mut());
    }
}

// ═══════════════════════════════════════════════════════════════════════
// Actor spawn/send/free via C ABI (without scheduler)
// ═══════════════════════════════════════════════════════════════════════

/// Dispatch notification: tests wait on the condvar instead of polling
/// with sleep, eliminating timing-dependent flakiness under load.
static DISPATCH_SIGNAL: (Mutex<i32>, Condvar) = (Mutex::new(0), Condvar::new());

/// Serialization lock for tests that share `DISPATCH_SIGNAL`.
static DISPATCH_LOCK: Mutex<()> = Mutex::new(());

fn reset_dispatch_signal() {
    *DISPATCH_SIGNAL.0.lock().unwrap() = 0;
}

fn wait_for_dispatches(expected: i32, timeout: Duration) -> bool {
    let mut count = DISPATCH_SIGNAL.0.lock().unwrap();
    let deadline = Instant::now() + timeout;
    while *count < expected {
        let remaining = deadline.saturating_duration_since(Instant::now());
        if remaining.is_zero() {
            return false;
        }
        let (guard, result) = DISPATCH_SIGNAL.1.wait_timeout(count, remaining).unwrap();
        count = guard;
        if result.timed_out() && *count < expected {
            return false;
        }
    }
    true
}

/// Test dispatch function matching the Hew context-leading canonical signature.
unsafe extern "C-unwind" fn test_dispatch(
    _ctx: *mut hew_runtime::execution_context::HewExecutionContext,
    _state: *mut c_void,
    _msg_type: i32,
    _data: *mut c_void,
    _data_size: usize,
    _borrow_mode: i32,
) -> *mut c_void {
    let mut count = DISPATCH_SIGNAL.0.lock().unwrap();
    *count += 1;
    DISPATCH_SIGNAL.1.notify_all();
    std::ptr::null_mut()
}

#[test]
fn actor_spawn_and_free_no_scheduler() {
    let _guard = DISPATCH_LOCK.lock().unwrap();
    // Spawning records the actor in the runtime-owned live-actor registry
    // (`rt_current().live_actors`), so a default runtime must be installed even
    // though this test never dispatches a message. `ensure_scheduler` installs
    // the idempotent process-wide default runtime; the test still exercises the
    // spawn-allocates / free-deallocates path in isolation from dispatch.
    ensure_scheduler();
    unsafe {
        // Spawn an actor and free it without driving any dispatch — exercises
        // the allocation/deallocation path in isolation.
        let mut state: i32 = 42;
        let actor = hew_actor_spawn(
            (&raw mut state).cast(),
            size_of::<i32>(),
            Some(test_dispatch),
        );
        assert!(!actor.is_null());

        // Actor should have a unique ID > 0.
        assert!((*actor).id > 0);

        // State should be a deep copy, not the original pointer.
        assert_ne!((*actor).state, (&raw mut state).cast());

        // Mailbox should be allocated.
        assert!(!(*actor).mailbox.is_null());

        hew_actor_free(actor);
    }
}

#[test]
fn actor_spawn_null_state() {
    // Spawn/free record + clear the actor in the runtime-owned live-actor
    // registry, so a default runtime must be installed; `ensure_scheduler` does
    // so idempotently.
    ensure_scheduler();
    unsafe {
        let actor = hew_actor_spawn(ptr::null_mut(), 0, Some(test_dispatch));
        assert!(!actor.is_null());
        assert!((*actor).state.is_null());
        hew_actor_free(actor);
    }
}

#[test]
fn actor_free_null_reports_error() {
    unsafe {
        hew_clear_error();
        assert_eq!(hew_actor_free(ptr::null_mut()), -1);
        assert_eq!(
            read_foreign_cstr(hew_last_error()),
            "hew_actor_free: null actor pointer"
        );
    }
}

// ═══════════════════════════════════════════════════════════════════════
// Actor + scheduler integration (send triggers dispatch)
// ═══════════════════════════════════════════════════════════════════════

/// Global init guard — the scheduler is global state and can only be
/// initialized once per process.
static SCHED_INIT: std::sync::Once = std::sync::Once::new();

fn ensure_scheduler() {
    SCHED_INIT.call_once(|| {
        // SAFETY: hew_sched_init has no preconditions.
        hew_runtime::scheduler::hew_sched_init();
    });
}

#[test]
fn actor_send_dispatches_via_scheduler() {
    let _guard = DISPATCH_LOCK.lock().unwrap();
    ensure_scheduler();
    reset_dispatch_signal();

    unsafe {
        let mut state: i32 = 0;
        let actor = hew_actor_spawn(
            (&raw mut state).cast(),
            size_of::<i32>(),
            Some(test_dispatch),
        );

        // Send a message — the scheduler should pick it up.
        let val: i32 = 7;
        hew_actor_send(
            actor,
            1,
            (&raw const val).cast_mut().cast(),
            size_of::<i32>(),
        );

        assert!(
            wait_for_dispatches(1, Duration::from_secs(10)),
            "dispatch was never called"
        );

        hew_actor_free(actor);
    }
}

#[test]
fn actor_send_multiple_messages() {
    static MULTI_SIGNAL: (Mutex<i32>, Condvar) = (Mutex::new(0), Condvar::new());

    unsafe extern "C-unwind" fn multi_dispatch(
        _ctx: *mut hew_runtime::execution_context::HewExecutionContext,
        _state: *mut c_void,
        _msg_type: i32,
        _data: *mut c_void,
        _data_size: usize,
        _borrow_mode: i32,
    ) -> *mut c_void {
        let mut count = MULTI_SIGNAL.0.lock().unwrap();
        *count += 1;
        MULTI_SIGNAL.1.notify_all();

        std::ptr::null_mut()
    }

    ensure_scheduler();
    *MULTI_SIGNAL.0.lock().unwrap() = 0;

    unsafe {
        let mut state: i32 = 0;
        let actor = hew_actor_spawn(
            (&raw mut state).cast(),
            size_of::<i32>(),
            Some(multi_dispatch),
        );

        // Send 10 messages.
        for i in 0..10 {
            let val: i32 = i;
            hew_actor_send(
                actor,
                0,
                (&raw const val).cast_mut().cast(),
                size_of::<i32>(),
            );
        }

        // Wait for all to be dispatched.
        let done = {
            let mut count = MULTI_SIGNAL.0.lock().unwrap();
            let deadline = Instant::now() + Duration::from_secs(10);
            while *count < 10 {
                let remaining = deadline.saturating_duration_since(Instant::now());
                if remaining.is_zero() {
                    break;
                }
                let (guard, _) = MULTI_SIGNAL.1.wait_timeout(count, remaining).unwrap();
                count = guard;
            }
            *count
        };

        assert_eq!(done, 10);

        hew_actor_free(actor);
    }
}

#[test]
fn actor_dispatch_receives_correct_data() {
    static DATA_SIGNAL: (Mutex<i32>, Condvar) = (Mutex::new(-1), Condvar::new());

    unsafe extern "C-unwind" fn data_dispatch(
        _ctx: *mut hew_runtime::execution_context::HewExecutionContext,
        _state: *mut c_void,
        _msg_type: i32,
        data: *mut c_void,
        data_size: usize,
        _borrow_mode: i32,
    ) -> *mut c_void {
        if !data.is_null() && data_size >= size_of::<i32>() {
            let val = unsafe { *(data.cast::<i32>()) };
            let mut received = DATA_SIGNAL.0.lock().unwrap();
            *received = val;
            DATA_SIGNAL.1.notify_all();
        }

        std::ptr::null_mut()
    }

    ensure_scheduler();
    *DATA_SIGNAL.0.lock().unwrap() = -1;

    unsafe {
        let mut state: i32 = 0;
        let actor = hew_actor_spawn(
            (&raw mut state).cast(),
            size_of::<i32>(),
            Some(data_dispatch),
        );

        let payload: i32 = 12345;
        hew_actor_send(
            actor,
            0,
            (&raw const payload).cast_mut().cast(),
            size_of::<i32>(),
        );

        let received = {
            let mut val = DATA_SIGNAL.0.lock().unwrap();
            let deadline = Instant::now() + Duration::from_secs(10);
            while *val == -1 {
                let remaining = deadline.saturating_duration_since(Instant::now());
                if remaining.is_zero() {
                    break;
                }
                let (guard, _) = DATA_SIGNAL.1.wait_timeout(val, remaining).unwrap();
                val = guard;
            }
            *val
        };

        assert_eq!(received, 12345);

        hew_actor_free(actor);
    }
}

// ═══════════════════════════════════════════════════════════════════════
// Mailbox overflow policies via C ABI
// ═══════════════════════════════════════════════════════════════════════

mod mailbox_policies {
    use super::*;
    use hew_runtime::mailbox::{
        hew_mailbox_capacity, hew_mailbox_len, hew_mailbox_new_with_policy, OverflowPolicy,
    };

    #[test]
    fn new_with_policy_creates_bounded_mailbox() {
        unsafe {
            let mb = hew_mailbox_new_with_policy(5, OverflowPolicy::DropNew);
            assert_eq!(hew_mailbox_capacity(mb), 5);
            assert_eq!(hew_mailbox_len(mb), 0);
            hew_mailbox_free(mb);
        }
    }

    #[test]
    fn unbounded_capacity_is_zero() {
        unsafe {
            let mb = hew_mailbox_new();
            assert_eq!(hew_mailbox_capacity(mb), 0);
            hew_mailbox_free(mb);
        }
    }

    #[test]
    fn len_tracks_send_and_recv() {
        unsafe {
            let mb = hew_mailbox_new();
            assert_eq!(hew_mailbox_len(mb), 0);

            let val: i32 = 1;
            let p = (&raw const val).cast_mut().cast();
            hew_mailbox_send(mb, 0, p, size_of::<i32>());
            assert_eq!(hew_mailbox_len(mb), 1);

            hew_mailbox_send(mb, 0, p, size_of::<i32>());
            assert_eq!(hew_mailbox_len(mb), 2);

            let node = hew_mailbox_try_recv(mb);
            hew_msg_node_free(node);
            assert_eq!(hew_mailbox_len(mb), 1);

            hew_mailbox_free(mb);
        }
    }
}

// ═══════════════════════════════════════════════════════════════════════
// Extended Vec operations
// ═══════════════════════════════════════════════════════════════════════

mod vec_extended {
    use super::*;

    #[test]
    fn vec_sort_contracts() {
        unsafe { hew_vec_sort_i32(ptr::null_mut()) };
    }

    #[test]
    fn vec_clone_contracts() {
        unsafe { assert!(hew_vec_clone(ptr::null()).is_null()) };
    }

    #[test]
    fn vec_contains_contracts() {
        unsafe {
            assert_eq!(hew_vec_contains_i32(ptr::null(), 0), 0);
            let v = hew_vec_new_str();
            assert_eq!(hew_vec_contains_str(v, ptr::null()), 0);
            hew_vec_free(v);
        }
    }

    #[test]
    fn vec_swap_contracts() {
        unsafe { hew_vec_swap(ptr::null_mut(), 0, 1) };
    }

    #[test]
    fn vec_truncate_contracts() {
        unsafe { hew_vec_truncate(ptr::null_mut(), 0) };
    }

    #[test]
    fn vec_reverse_contracts() {
        unsafe { hew_vec_reverse_i32(ptr::null_mut()) };
    }
}

#[cfg(not(target_arch = "wasm32"))]
mod vec_properties {
    use super::{cstr, read_str_and_drop};
    use hew_runtime::vec::*;
    use proptest::prelude::*;
    use std::{convert::identity, ffi::c_void, fmt::Debug};

    #[derive(Clone, Copy, Debug)]
    enum Op {
        Push,
        Set,
        Pop,
        Clone,
        Slice,
        Swap,
        Truncate,
        Clear,
        Remove,
        Sort,
        Reverse,
        Contains,
    }

    fn operations() -> impl Strategy<Value = Vec<(bool, Op, u8, u8)>> {
        use Op::*;
        let op = prop_oneof![
            3 => Just(Push), 2 => Just(Set), 1 => Just(Pop), 2 => Just(Clone),
            1 => Just(Slice), 1 => Just(Swap), 1 => Just(Truncate), 1 => Just(Clear),
            1 => Just(Remove), 1 => Just(Sort), 1 => Just(Reverse), 1 => Just(Contains),
        ];
        prop::collection::vec((any::<bool>(), op, any::<u8>(), any::<u8>()), 1..40)
    }

    struct Owner(*mut HewVec);

    impl Owner {
        fn new(raw: *mut HewVec) -> Self {
            assert!(!raw.is_null());
            Self(raw)
        }
    }

    impl Drop for Owner {
        fn drop(&mut self) {
            // SAFETY: each owner holds one independently releasable vector header.
            unsafe { hew_vec_free(self.0) }
        }
    }

    // Each family binds the model value to the entry points generated Hew calls.
    struct Access<'a, T> {
        width: fn(&T) -> usize,
        new: &'a dyn Fn() -> *mut HewVec,
        clone: &'a dyn Fn(*mut HewVec) -> *mut HewVec,
        slice: &'a dyn Fn(*mut HewVec, i64, i64) -> *mut HewVec,
        push: &'a dyn Fn(*mut HewVec, &T),
        set: &'a dyn Fn(*mut HewVec, i64, &T),
        get: &'a dyn Fn(*mut HewVec, i64) -> T,
        pop: &'a dyn Fn(*mut HewVec, bool) -> Option<T>,
    }

    impl<T: Clone + Debug + Eq> Access<'_, T> {
        fn check(&self, v: *mut HewVec, model: &[T]) {
            unsafe {
                assert_eq!(hew_vec_len(v), model.len() as i64);
                assert_eq!(hew_vec_is_empty(v), model.is_empty());
            }
            for (i, value) in model.iter().enumerate() {
                assert_eq!(&(self.get)(v, i as i64), value, "element {i}");
            }
        }

        fn exercise(
            &self,
            values: &[T],
            initial_len: usize,
            steps: &[(bool, Op, u8, u8)],
            special: impl Fn(Op, *mut HewVec, &mut Vec<T>, &T),
        ) {
            unsafe {
                let original = Owner::new((self.new)());
                assert_eq!((*original.0).elem_size, (self.width)(&values[0]));
                self.check(original.0, &[]);
                let empty_slice = Owner::new((self.slice)(original.0, 0, 0));
                assert_eq!((*empty_slice.0).elem_size, (*original.0).elem_size);
                self.check(empty_slice.0, &[]);
                let initial: Vec<_> = values.iter().cycle().take(initial_len).cloned().collect();
                for value in &initial {
                    (self.push)(original.0, value);
                }
                let full_slice = Owner::new((self.slice)(original.0, 0, initial_len as i64));
                assert_ne!(full_slice.0, original.0);
                self.check(full_slice.0, &initial);
                let copy = Owner::new((self.clone)(original.0));
                let mut owners = [original, copy];
                let mut models = [initial.clone(), initial];
                // Always mutate the clone while the original is live, even in a one-step history.
                (self.set)(owners[1].0, 0, &values[1]);
                models[1][0] = values[1].clone();
                self.check(owners[0].0, &models[0]);
                self.check(owners[1].0, &models[1]);

                for &(side, op, a, b) in steps {
                    let side = usize::from(side);
                    let other = 1 - side;
                    let v = owners[side].0;
                    let [first, second] = &mut models;
                    let (model, peer) = if side == 0 {
                        (first, second)
                    } else {
                        (second, first)
                    };
                    let len = model.len();
                    let i = usize::from(a) % len.max(1);
                    let value = &values[usize::from(b) % values.len()];
                    match op {
                        Op::Push => {
                            (self.push)(v, value);
                            model.push(value.clone());
                        }
                        Op::Set if len > 0 => {
                            (self.set)(v, i as i64, value);
                            model[i] = value.clone();
                        }
                        Op::Pop => assert_eq!((self.pop)(v, len > 0), model.pop()),
                        Op::Clone => {
                            owners[other] = Owner::new((self.clone)(v));
                            peer.clone_from(model);
                        }
                        Op::Slice => {
                            let x = usize::from(a) % (len + 1);
                            let y = usize::from(b) % (len + 1);
                            let range = x.min(y)..x.max(y);
                            let slice =
                                Owner::new((self.slice)(v, range.start as i64, range.end as i64));
                            assert_ne!(slice.0, v);
                            assert_eq!((*slice.0).elem_size, (*v).elem_size);
                            owners[other] = slice;
                            *peer = model[range].to_vec();
                        }
                        Op::Swap if len > 0 => {
                            let j = usize::from(b) % len;
                            hew_vec_swap(v, i as i64, j as i64);
                            model.swap(i, j);
                        }
                        Op::Truncate => {
                            let n = usize::from(a) % (len + 2);
                            hew_vec_truncate(v, n as i64);
                            model.truncate(n);
                        }
                        Op::Clear => {
                            hew_vec_clear(v);
                            model.clear();
                        }
                        _ => special(op, v, model, value),
                    }
                    for (owner, expected) in owners.iter().zip(&models) {
                        self.check(owner.0, expected);
                    }
                }
                let [source, survivor] = owners;
                drop(source);
                self.check(survivor.0, &models[1]);
            }
        }
    }

    macro_rules! scalar {
        ($new:ident, $push:ident, $set:ident, $get:ident, $pop:ident, $slice:ident, $encode:expr, $decode:expr) => {
            Access {
                width: std::mem::size_of_val,
                new: &|| unsafe { $new() },
                clone: &|v| unsafe { hew_vec_clone(v) },
                slice: &|v, a, b| unsafe { $slice(v, a, b) },
                push: &|v, x| unsafe { $push(v, ($encode)(*x)) },
                set: &|v, i, x| unsafe { $set(v, i, ($encode)(*x)) },
                get: &|v, i| unsafe { ($decode)($get(v, i)) },
                pop: &|v, nonempty| nonempty.then(|| unsafe { ($decode)($pop(v)) }),
            }
        };
    }

    proptest! {
        #![proptest_config(ProptestConfig::with_cases(48))]
        #[test]
        fn typed_vec_histories_match_rust(
            words in prop::collection::vec(any::<u64>(), 2..10),
            initial_len in 1usize..110,
            steps in operations(),
        ) {
            let mut words = words;
            words.extend([0, u64::MAX, i64::MAX.cast_unsigned(), i64::MIN.cast_unsigned()]);
            check_ordered(&words, initial_len, &steps);
            check_narrow(&words, initial_len, &steps);
            check_handles(&words, initial_len, &steps);
        }
    }

    fn check_ordered(words: &[u64], initial_len: usize, steps: &[(bool, Op, u8, u8)]) {
        let ints: Vec<i32> = words.iter().map(|&v| v as i32).collect();
        scalar!(
            hew_vec_new,
            hew_vec_push_i32,
            hew_vec_set_i32,
            hew_vec_get_i32,
            hew_vec_pop_i32,
            hew_vec_slice_range_i32,
            identity,
            identity
        )
        .exercise(&ints, 100, steps, |op, v, model, x| unsafe {
            match op {
                Op::Sort => {
                    hew_vec_sort_i32(v);
                    model.sort_unstable();
                }
                Op::Reverse => {
                    hew_vec_reverse_i32(v);
                    model.reverse();
                }
                Op::Contains => {
                    assert_eq!(hew_vec_contains_i32(v, *x), i32::from(model.contains(x)));
                }
                Op::Remove => {
                    hew_vec_remove_i32(v, *x);
                    if let Some(index) = model.iter().position(|n| n == x) {
                        model.remove(index);
                    }
                }
                _ => {}
            }
        });
        let longs: Vec<_> = words.iter().map(|v| v.cast_signed()).collect();
        scalar!(
            hew_vec_new_i64,
            hew_vec_push_i64,
            hew_vec_set_i64,
            hew_vec_get_i64,
            hew_vec_pop_i64,
            hew_vec_slice_range_i64,
            identity,
            identity
        )
        .exercise(&longs, initial_len, steps, |op, v, model, x| unsafe {
            match op {
                Op::Sort => {
                    hew_vec_sort_i64(v);
                    model.sort_unstable();
                }
                Op::Contains => {
                    assert_eq!(hew_vec_contains_i64(v, *x), i32::from(model.contains(x)));
                }
                _ => {}
            }
        });
        // Compare float representations, including signed zero and NaN payloads.
        scalar!(
            hew_vec_new_f64,
            hew_vec_push_f64,
            hew_vec_set_f64,
            hew_vec_get_f64,
            hew_vec_pop_f64,
            hew_vec_slice_range_f64,
            f64::from_bits,
            f64::to_bits
        )
        .exercise(words, initial_len, steps, |op, v, model, x| unsafe {
            match op {
                Op::Sort => {
                    hew_vec_sort_f64(v);
                    model
                        .sort_unstable_by(|a, b| f64::from_bits(*a).total_cmp(&f64::from_bits(*b)));
                }
                Op::Contains => {
                    let x = f64::from_bits(*x);
                    let found = model.iter().copied().map(f64::from_bits).any(|y| y.eq(&x));
                    assert_eq!(hew_vec_contains_f64(v, x), i32::from(found));
                }
                _ => {}
            }
        });
    }

    fn check_narrow(words: &[u64], initial_len: usize, steps: &[(bool, Op, u8, u8)]) {
        macro_rules! narrow {
            ($ty:ty, $new:ident, $push:ident, $set:ident, $get:ident, $pop:ident) => {{
                let values: Vec<_> = words.iter().map(|&v| v as $ty).collect();
                scalar!(
                    $new,
                    $push,
                    $set,
                    $get,
                    $pop,
                    hew_vec_slice_range_bytesize,
                    identity,
                    identity
                )
                .exercise(&values, initial_len, steps, |_, _, _, _| {});
            }};
        }
        narrow!(
            i8,
            hew_vec_new_i8,
            hew_vec_push_i8,
            hew_vec_set_i8,
            hew_vec_get_i8,
            hew_vec_pop_i8
        );
        narrow!(
            u8,
            hew_vec_new_u8,
            hew_vec_push_u8,
            hew_vec_set_u8,
            hew_vec_get_u8,
            hew_vec_pop_u8
        );
        narrow!(
            i16,
            hew_vec_new_i16,
            hew_vec_push_i16,
            hew_vec_set_i16,
            hew_vec_get_i16,
            hew_vec_pop_i16
        );
        narrow!(
            u16,
            hew_vec_new_u16,
            hew_vec_push_u16,
            hew_vec_set_u16,
            hew_vec_get_u16,
            hew_vec_pop_u16
        );
        let singles: Vec<_> = words.iter().map(|&v| v as u32).collect();
        scalar!(
            hew_vec_new_f32,
            hew_vec_push_f32,
            hew_vec_set_f32,
            hew_vec_get_f32,
            hew_vec_pop_f32,
            hew_vec_slice_range_bytesize,
            f32::from_bits,
            f32::to_bits
        )
        .exercise(&singles, initial_len, steps, |_, _, _, _| {});
        scalar!(
            hew_vec_new_bool,
            hew_vec_push_bool,
            hew_vec_set_bool,
            hew_vec_get_bool,
            hew_vec_pop_bool,
            hew_vec_slice_range_bytesize,
            identity,
            identity
        )
        .exercise(&[true, false], initial_len, steps, |_, _, _, _| {});
    }

    fn check_handles(words: &[u64], initial_len: usize, steps: &[(bool, Op, u8, u8)]) {
        let pointers: Vec<_> = words
            .iter()
            .map(|&v| std::ptr::without_provenance_mut::<c_void>(v as usize))
            .collect();
        scalar!(
            hew_vec_new_ptr,
            hew_vec_push_ptr,
            hew_vec_set_ptr,
            hew_vec_get_ptr,
            hew_vec_pop_ptr,
            hew_vec_slice_range_ptr,
            identity,
            identity
        )
        .exercise(&pointers, initial_len, steps, |_, _, _, _| {});
        let strings: Vec<_> = words.iter().map(|v| format!("é{v}")).collect();
        Access {
            width: |_| std::mem::size_of::<*mut c_void>(),
            new: &|| unsafe { hew_vec_new_str() },
            clone: &|v| unsafe { hew_vec_clone(v) },
            slice: &|v, a, b| unsafe { hew_vec_slice_range_str(v, a, b) },
            push: &|v, s: &String| unsafe { hew_vec_push_str(v, cstr(s).as_ptr()) },
            set: &|v, i, s| unsafe { hew_vec_set_str(v, i, cstr(s).as_ptr()) },
            get: &|v, i| unsafe { read_str_and_drop(hew_vec_get_str(v, i)) },
            pop: &|v, nonempty| nonempty.then(|| unsafe { read_str_and_drop(hew_vec_pop_str(v)) }),
        }
        .exercise(&strings, initial_len.min(12), steps, |op, v, model, s| {
            if let Op::Contains = op {
                assert_eq!(
                    unsafe { hew_vec_contains_str(v, cstr(s).as_ptr()) },
                    i32::from(model.contains(s))
                );
            }
        });
    }

    fn records() -> impl Strategy<Value = (usize, Vec<Vec<u8>>)> {
        (0..=5u8, 1..=5usize).prop_flat_map(|(shift, fields)| {
            let align = 1usize << shift;
            let size = fields * align;
            (
                Just(align),
                prop::collection::vec(prop::collection::vec(any::<u8>(), size), 2..8),
            )
        })
    }

    proptest! {
        #![proptest_config(ProptestConfig::with_cases(64))]
        #[test]
        fn bitcopy_vec_histories_match_byte_records((align, values) in records(), steps in operations()) {
            for described in [false, true] {
                exercise_records(align, &values, described, &steps);
            }
        }
    }

    // The maximum generated record is five 32-byte fields. Keep ABI input and
    // output scratch aligned even when the Rust Vec<u8> oracle has alignment one.
    #[repr(align(32))]
    struct Record([u8; 160]);

    impl Record {
        fn from_bytes(bytes: &[u8]) -> Self {
            let mut out = Self([0; 160]);
            out.0[..bytes.len()].copy_from_slice(bytes);
            out
        }
    }

    fn exercise_records(
        align: usize,
        values: &[Vec<u8>],
        described: bool,
        steps: &[(bool, Op, u8, u8)],
    ) {
        let size = values[0].len();
        let layout = HewTypeLayout {
            size,
            align,
            ownership_kind: HewTypeOwnershipKind::Plain,
        };
        unsafe {
            Access {
                width: Vec::len,
                new: &|| {
                    let v = if described {
                        hew_vec_new_with_layout(&raw const layout)
                    } else {
                        hew_vec_new_generic(size as i64, 0)
                    };
                    assert!(!v.is_null());
                    assert_eq!((*v).layout.is_null(), !described);
                    v
                },
                clone: &|v| {
                    if described {
                        hew_vec_clone_layout(v, &raw const layout)
                    } else {
                        hew_vec_clone(v)
                    }
                },
                slice: &|v, a, b| {
                    if described {
                        hew_vec_slice_range_layout(v, a, b, &raw const layout)
                    } else {
                        hew_vec_slice_range_bytesize(v, a, b)
                    }
                },
                push: &|v, value: &Vec<u8>| {
                    let input = Record::from_bytes(value);
                    let p = input.0.as_ptr().cast();
                    if described {
                        hew_vec_push_layout(v, p, &raw const layout);
                    } else {
                        hew_vec_push_generic(v, p);
                    }
                },
                set: &|v, i, value| {
                    let input = Record::from_bytes(value);
                    let p = input.0.as_ptr().cast();
                    if described {
                        hew_vec_set_layout(v, i, p, &raw const layout);
                    } else {
                        hew_vec_set_generic(v, i, p);
                    }
                },
                get: &|v, i| {
                    let p = if described {
                        hew_vec_get_layout(v, i, &raw const layout)
                    } else {
                        hew_vec_get_generic(v, i)
                    };
                    assert!(!p.is_null());
                    if described {
                        assert_eq!(p.addr() % align, 0);
                    }
                    std::slice::from_raw_parts(p.cast::<u8>(), size).to_vec()
                },
                pop: &|v, nonempty| {
                    let mut out = Record([0; 160]);
                    let p = out.0.as_mut_ptr().cast();
                    let status = if described {
                        hew_vec_pop_layout(v, p, &raw const layout)
                    } else {
                        hew_vec_pop_generic(v, p)
                    };
                    assert_eq!(status, i32::from(nonempty));
                    nonempty.then(|| out.0[..size].to_vec())
                },
            }
            .exercise(values, values.len(), steps, |op, v, model, needle| {
                if matches!(op, Op::Remove) && described && !model.is_empty() {
                    // A selected value may be absent after earlier removals.
                    let i = model
                        .iter()
                        .position(|item| item == needle)
                        .unwrap_or(model.len() - 1);
                    let mut out = Record([0; 160]);
                    assert_eq!(
                        hew_vec_remove_at_layout(
                            v,
                            i as i64,
                            out.0.as_mut_ptr().cast(),
                            &raw const layout
                        ),
                        1
                    );
                    assert_eq!(&out.0[..size], model.remove(i));
                }
            });
        }
    }
}

// ═══════════════════════════════════════════════════════════════════════
// Extended String operations
// ═══════════════════════════════════════════════════════════════════════

mod string_extended {
    use super::*;

    #[test]
    fn string_split_cases() {
        let cases: &[(&str, &str, &[&str])] = &[
            ("a,b,c", ",", &["a", "b", "c"]),
            ("hello", ",", &["hello"]),
            ("a::b::c", "::", &["a", "b", "c"]),
            ("a,b,", ",", &["a", "b", ""]),
            ("hello", "", &["h", "e", "l", "l", "o"]),
        ];
        unsafe {
            for &(input, delim, expected) in cases {
                let s = cstr(input);
                let d = cstr(delim);
                let v = hew_string_split(s.as_ptr(), d.as_ptr());
                assert_eq!(
                    hew_vec_len(v),
                    expected.len() as i64,
                    "{input:?} / {delim:?}"
                );
                for (idx, exp) in expected.iter().enumerate() {
                    assert_eq!(read_str_and_drop(hew_vec_get_str(v, idx as i64)), *exp);
                }
                hew_vec_free(v);
            }

            let d = cstr(",");
            let v_null_in = hew_string_split(ptr::null(), d.as_ptr());
            assert_eq!(hew_vec_len(v_null_in), 1);
            assert_eq!(read_str_and_drop(hew_vec_get_str(v_null_in, 0)), "");
            hew_vec_free(v_null_in);

            let s = cstr("hello");
            let v_null_delim = hew_string_split(s.as_ptr(), ptr::null());
            assert_eq!(hew_vec_len(v_null_delim), 5);
            for (idx, exp) in ["h", "e", "l", "l", "o"].iter().enumerate() {
                assert_eq!(
                    read_str_and_drop(hew_vec_get_str(v_null_delim, idx as i64)),
                    *exp
                );
            }
            hew_vec_free(v_null_delim);
        }
    }

    #[test]
    fn string_case_conversion_cases() {
        unsafe {
            let s_lower = cstr("Hello WORLD 123");
            let lower = hew_string_to_lowercase(s_lower.as_ptr());
            assert_eq!(read_cstr(lower), "hello world 123");
            free_hew_string(lower);

            let lower_null = hew_string_to_lowercase(ptr::null());
            assert_eq!(read_cstr(lower_null), "");
            free_hew_string(lower_null);

            let s_upper = cstr("Hello world 123");
            let upper = hew_string_to_uppercase(s_upper.as_ptr());
            assert_eq!(read_cstr(upper), "HELLO WORLD 123");
            free_hew_string(upper);

            let upper_null = hew_string_to_uppercase(ptr::null());
            assert_eq!(read_cstr(upper_null), "");
            free_hew_string(upper_null);
        }
    }

    #[test]
    fn string_char_lookup_and_conversion() {
        unsafe {
            let s = cstr("abc");
            assert_eq!(hew_string_get(s.as_ptr(), 0), i32::from(b'a'));
            assert_eq!(hew_string_get(s.as_ptr(), 1), i32::from(b'b'));
            assert_eq!(hew_string_get(s.as_ptr(), 2), i32::from(b'c'));

            let ab = cstr("ab");
            assert_eq!(hew_string_get(ab.as_ptr(), 2), -1);
            assert_eq!(hew_string_get(ab.as_ptr(), -1), -1);
            assert_eq!(hew_string_get(ptr::null(), 0), -1);

            let ch = hew_char_to_string(i32::from(b'Z'));
            assert_eq!(read_cstr(ch), "Z");
            free_hew_string(ch);
        }
    }

    #[test]
    fn string_repeat_cases() {
        unsafe {
            for (input, count, expected) in [
                (Some("ab"), 3, "ababab"),
                (Some("x"), 0, ""),
                (Some("x"), -1, ""),
                (None, 5, ""),
                (Some("hello"), 1, "hello"),
            ] {
                let s = input.map(cstr);
                let ptr = s.as_ref().map_or(ptr::null(), ManagedString::as_ptr);
                let r = hew_string_repeat(ptr, count);
                assert_eq!(read_cstr(r), expected, "{input:?} * {count}");
                free_hew_string(r);
            }
        }
    }
}

// ── Generic Vec tests ──────────────────────────────────────────────────

mod generic_vec_tests {
    use super::*;

    #[repr(C)]
    #[derive(Debug, Clone, Copy, PartialEq, Eq)]
    struct Point {
        x: i32,
        y: i32,
        z: i32,
    }

    unsafe extern "C" fn point_eq(a: *const c_void, b: *const c_void) -> i32 {
        let lhs = unsafe { &*a.cast::<Point>() };
        let rhs = unsafe { &*b.cast::<Point>() };
        i32::from(lhs == rhs)
    }

    unsafe extern "C" fn point_eq_must_not_be_called(_a: *const c_void, _b: *const c_void) -> i32 {
        panic!("empty layout Vec contains must not invoke equality thunk");
    }

    #[test]
    fn push_get_struct() {
        unsafe {
            let v = hew_vec_new_generic(core::mem::size_of::<Point>() as i64, 0);
            assert!((*v).layout.is_null());
            let pts = [
                Point { x: 1, y: 2, z: 3 },
                Point { x: 4, y: 5, z: 6 },
                Point { x: 7, y: 8, z: 9 },
            ];
            for p in &pts {
                hew_vec_push_generic(v, std::ptr::from_ref::<Point>(p).cast());
            }
            assert_eq!(hew_vec_len(v), 3);
            for (i, expected) in pts.iter().enumerate() {
                let ptr = hew_vec_get_generic(v, i as i64).cast::<Point>();
                assert_eq!(*ptr, *expected);
            }
            hew_vec_free(v);
        }
    }

    #[test]
    fn layout_descriptor_constructor_widens_plain_descriptor() {
        let layout = HewTypeLayout {
            size: core::mem::size_of::<Point>(),
            align: core::mem::align_of::<Point>(),
            ownership_kind: HewTypeOwnershipKind::Plain,
        };

        unsafe {
            let v = hew_vec_new_with_layout(&raw const layout);
            assert!(!v.is_null());
            // layout is copied into the vec's inline storage; the pointer
            // no longer equals the caller's address but the values are identical.
            assert!(!(*v).layout.is_null());
            assert_eq!((*(*v).layout).size, layout.size);
            assert_eq!((*(*v).layout).align, layout.align);
            assert_eq!((*(*v).layout).ownership_kind, layout.ownership_kind);
            assert_eq!((*v).elem_size, core::mem::size_of::<Point>());
            assert_eq!(hew_vec_len(v), 0);
            hew_vec_free(v);
        }
    }

    #[test]
    fn contains_thunk_layout_bitcopy_record_found_and_missing() {
        let layout = HewTypeLayout {
            size: core::mem::size_of::<Point>(),
            align: core::mem::align_of::<Point>(),
            ownership_kind: HewTypeOwnershipKind::Plain,
        };

        unsafe {
            let v = hew_vec_new_with_layout(&raw const layout);
            let first = Point { x: 1, y: 2, z: 3 };
            let second = Point { x: 4, y: 5, z: 6 };
            let missing = Point { x: 1, y: 99, z: 3 };
            hew_vec_push_layout(v, (&raw const first).cast(), &raw const layout);
            hew_vec_push_layout(v, (&raw const second).cast(), &raw const layout);

            assert_eq!(
                hew_vec_contains_thunk(v, (&raw const second).cast(), Some(point_eq)),
                1
            );
            assert_eq!(
                hew_vec_contains_thunk(v, (&raw const missing).cast(), Some(point_eq)),
                0
            );
            hew_vec_free(v);
        }
    }

    #[test]
    fn contains_thunk_empty_vec_does_not_call_thunk() {
        let layout = HewTypeLayout {
            size: core::mem::size_of::<Point>(),
            align: core::mem::align_of::<Point>(),
            ownership_kind: HewTypeOwnershipKind::Plain,
        };

        unsafe {
            let v = hew_vec_new_with_layout(&raw const layout);
            let needle = Point { x: 1, y: 2, z: 3 };
            assert_eq!(
                hew_vec_contains_thunk(
                    v,
                    (&raw const needle).cast(),
                    Some(point_eq_must_not_be_called),
                ),
                0
            );
            hew_vec_free(v);
        }
    }

    #[test]
    fn contains_thunk_null_vec_or_value_returns_zero() {
        let layout = HewTypeLayout {
            size: core::mem::size_of::<Point>(),
            align: core::mem::align_of::<Point>(),
            ownership_kind: HewTypeOwnershipKind::Plain,
        };

        unsafe {
            let needle = Point { x: 1, y: 2, z: 3 };
            assert_eq!(
                hew_vec_contains_thunk(ptr::null(), (&raw const needle).cast(), Some(point_eq)),
                0
            );
            let v = hew_vec_new_with_layout(&raw const layout);
            assert_eq!(hew_vec_contains_thunk(v, ptr::null(), Some(point_eq)), 0);
            hew_vec_free(v);
        }
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    fn vec_fail_closed_aborts_on_invalid_contracts() {
        let cases = [
            (
                "contains_thunk_null_eq_fn",
                "PANIC: Vec layout contains equality thunk is null",
            ),
            (
                "contains_thunk_layout_managed",
                "HewTypeLayout LayoutManaged requires HewValueLayout thunks",
            ),
            (
                "contains_thunk_elem_kind_mismatch",
                "PANIC: Vec layout-aware operation is not implemented",
            ),
            (
                "layout_managed_push",
                "HewTypeLayout LayoutManaged requires HewValueLayout thunks",
            ),
            (
                "get_ptr_stride_mismatch",
                "hew_vec_get_ptr called on a vec with elem_size != sizeof(pointer)",
            ),
        ];
        for (case, expected_stderr) in cases {
            let status = std::process::Command::new(std::env::current_exe().unwrap())
                .args(["--exact", "generic_vec_tests::helper_vec_fail_closed_death"])
                .env("RUST_TEST_THREADS", "1")
                .env("HEW_DEATH_TEST", case)
                .output()
                .unwrap();
            assert!(!status.status.success(), "{case} must terminate abnormally");
            let stderr = String::from_utf8_lossy(&status.stderr);
            assert!(
                stderr.contains(expected_stderr),
                "{case} must report `{expected_stderr}`; stderr was: {stderr}"
            );
        }
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    fn helper_vec_fail_closed_death() {
        let Ok(case) = std::env::var("HEW_DEATH_TEST") else {
            return;
        };
        let plain_layout = HewTypeLayout {
            size: core::mem::size_of::<Point>(),
            align: core::mem::align_of::<Point>(),
            ownership_kind: HewTypeOwnershipKind::Plain,
        };
        let managed_layout = HewTypeLayout {
            size: core::mem::size_of::<Point>(),
            align: core::mem::align_of::<Point>(),
            ownership_kind: HewTypeOwnershipKind::LayoutManaged,
        };
        let needle = Point { x: 1, y: 2, z: 3 };
        unsafe {
            match case.as_str() {
                "contains_thunk_null_eq_fn" => {
                    let v = hew_vec_new_with_layout(&raw const plain_layout);
                    let _ = hew_vec_contains_thunk(v, (&raw const needle).cast(), None);
                }
                "contains_thunk_layout_managed" => {
                    let v = hew_vec_new_with_layout(&raw const managed_layout);
                    let _ = hew_vec_contains_thunk(v, (&raw const needle).cast(), Some(point_eq));
                }
                "contains_thunk_elem_kind_mismatch" => {
                    let v = hew_vec_new_with_layout(&raw const plain_layout);
                    (*v).elem_kind = ElemKind::String;
                    let _ = hew_vec_contains_thunk(v, (&raw const needle).cast(), Some(point_eq));
                }
                "layout_managed_push" => {
                    let v = hew_vec_new_with_layout(&raw const managed_layout);
                    hew_vec_push_layout(v, (&raw const needle).cast(), &raw const managed_layout);
                }
                "get_ptr_stride_mismatch" => {
                    let v = hew_vec_new_with_layout(&raw const plain_layout);
                    hew_vec_push_layout(v, (&raw const needle).cast(), &raw const plain_layout);
                    let _ = hew_vec_get_ptr(v, 0);
                }
                _ => {}
            }
        }
    }
}

// ── Iterator tests ─────────────────────────────────────────────────────

mod iter_tests {
    use super::*;

    #[test]
    fn iterate_i32_vec() {
        unsafe {
            let v = hew_vec_new();
            hew_vec_push_i32(v, 10);
            hew_vec_push_i32(v, 20);
            hew_vec_push_i32(v, 30);

            let iter = hew_iter_vec(v);
            let mut collected = Vec::new();
            while hew_iter_next(iter) == 1 {
                collected.push(hew_iter_value_i32(iter));
            }
            assert_eq!(collected, vec![10, 20, 30]);
            // next after done returns 0
            assert_eq!(hew_iter_next(iter), 0);

            hew_iter_free(iter);
            hew_vec_free(v);
        }
    }

    #[test]
    fn iter_reset() {
        unsafe {
            let v = hew_vec_new();
            hew_vec_push_i32(v, 1);
            hew_vec_push_i32(v, 2);

            let iter = hew_iter_vec(v);
            // consume all
            while hew_iter_next(iter) == 1 {}
            // reset and re-iterate
            hew_iter_reset(iter);
            let mut collected = Vec::new();
            while hew_iter_next(iter) == 1 {
                collected.push(hew_iter_value_i32(iter));
            }
            assert_eq!(collected, vec![1, 2]);

            hew_iter_free(iter);
            hew_vec_free(v);
        }
    }

    #[test]
    fn iter_empty_vec() {
        unsafe {
            let v = hew_vec_new();
            let iter = hew_iter_vec(v);
            assert_eq!(hew_iter_next(iter), 0);
            hew_iter_free(iter);
            hew_vec_free(v);
        }
    }
}

// ═══════════════════════════════════════════════════════════════════════
// UTF-8 string operations
// ═══════════════════════════════════════════════════════════════════════

mod utf8_string_tests {
    use super::*;

    #[cfg(not(target_arch = "wasm32"))]
    use hew_runtime::string::hew_string_index;
    #[cfg(not(target_arch = "wasm32"))]
    use proptest::prelude::*;

    #[cfg(not(target_arch = "wasm32"))]
    fn find_in_chars(text: &[char], needle: &[char]) -> i64 {
        if needle.is_empty() {
            return 0;
        }
        text.windows(needle.len())
            .position(|window| window == needle)
            .map_or(-1, |index| index as i64)
    }

    #[cfg(not(target_arch = "wasm32"))]
    proptest! {
        #![proptest_config(ProptestConfig::with_cases(64))]

        #[test]
        fn utf8_scalar_operations_match_chars(
            text in prop_oneof![
                1 => Just(String::new()),
                1 => "[ -~]{1,96}",
                1 => Just("aé\0🦀".repeat(24)),
                6 => "(?s:.{1,128})",
            ],
            query in "(?s:.{1,4})",
            first: prop::sample::Index,
            second: prop::sample::Index,
        ) {
            let chars: Vec<_> = text.chars().collect();
            let len = chars.len();
            let a = first.index(len + 1);
            let b = second.index(len + 1);
            let input = cstr(&text);
            let s = input.as_ptr();

            // SAFETY: input lives through all reads. Slice bounds come from the
            // scalar model. Each split element and each slice returns one owner.
            unsafe {
                assert_eq!(hew_string_length(s), len as i64);
                assert_eq!(hew_string_byte_length(s), text.len() as i64);
                let parts = hew_string_split(s, ptr::null());
                assert!(!parts.is_null());
                assert_eq!(hew_vec_len(parts), len as i64);
                for (i, &ch) in chars.iter().enumerate() {
                    let idx = i as i64;
                    assert_eq!(hew_string_index(s, idx), ch as i32, "index {i}");
                    assert_eq!(hew_string_get(s, idx), ch as i32, "get {i}");
                    let part = ManagedString(hew_vec_get_str(parts, idx).cast_mut());
                    let encoded = ManagedString(hew_char_to_string(ch as i32));
                    let mut buf = [0; 4];
                    let bytes = ch.encode_utf8(&mut buf).as_bytes();
                    assert_eq!(hew_cabi::string::string_as_bytes(part.as_ptr()), bytes);
                    assert_eq!(hew_cabi::string::string_as_bytes(encoded.as_ptr()), bytes);
                }
                hew_vec_free(parts);

                for (start, end) in [(a.min(b), a.max(b)), (0, len), (a, a)] {
                    let needle = &chars[start..end];
                    let expected: String = needle.iter().collect();
                    let slice = ManagedString(hew_string_slice_codepoints(
                        s, start as i64, end as i64,
                    ));
                    assert_eq!(read_cstr(slice.as_ptr()), expected);

                    assert_eq!(
                        hew_string_find(s, cstr(&expected).as_ptr()),
                        find_in_chars(&chars, needle),
                    );
                }
                let expected = find_in_chars(&chars, &query.chars().collect::<Vec<_>>());
                let query = cstr(&query);
                assert_eq!(hew_string_find(s, query.as_ptr()), expected);
                assert_eq!(hew_string_contains(s, query.as_ptr()), expected >= 0);
            }
        }
    }

    #[test]
    fn utf8_null_lengths_are_zero() {
        unsafe {
            assert_eq!(hew_string_length(ptr::null()), 0);
            assert_eq!(hew_string_byte_length(ptr::null()), 0);
        }
    }

    #[test]
    fn utf8_is_ascii_cases() {
        unsafe {
            for (text, expected) in [
                ("hello world 123!", 1),
                ("héllo", 0),
                ("日本語", 0),
                ("hello 🦀", 0),
                ("", 1),
            ] {
                let s = cstr(text);
                assert_eq!(hew_string_is_ascii(s.as_ptr()), expected, "{text:?}");
            }
            assert_eq!(hew_string_is_ascii(ptr::null()), 1);
        }
    }

    #[test]
    fn utf8_char_at_refuses_invalid_indices() {
        unsafe {
            let hi = cstr("hi");
            assert_eq!(hew_string_get(hi.as_ptr(), 2), -1);
            assert_eq!(hew_string_get(hi.as_ptr(), -1), -1);
            assert_eq!(hew_string_get(ptr::null(), 0), -1);
        }
    }

    /// Read the active region of a `BytesTriple` as a byte slice for assertions.
    ///
    /// # Safety
    /// `t.ptr + t.offset` must be valid for `t.len` bytes (or `t.ptr` null with
    /// `t.len == 0`).
    unsafe fn triple_slice(t: &hew_runtime::bytes::BytesTriple) -> &[u8] {
        if t.len == 0 || t.ptr.is_null() {
            &[]
        } else {
            unsafe { std::slice::from_raw_parts(t.ptr.add(t.offset as usize), t.len as usize) }
        }
    }

    #[test]
    fn utf8_to_bytes_cases() {
        unsafe {
            for (text, expected) in [("hi", b"hi".as_slice()), ("é", &[0xC3, 0xA9])] {
                let s = cstr(text);
                let t = hew_string_to_bytes(s.as_ptr());
                assert!(!t.ptr.is_null());
                assert_eq!(t.len, u32::try_from(expected.len()).unwrap());
                assert_eq!(triple_slice(&t), expected);
                hew_runtime::bytes::hew_bytes_drop(t.ptr);
            }

            let t_null = hew_string_to_bytes(ptr::null());
            assert!(t_null.ptr.is_null());
            assert_eq!(t_null.len, 0);
            hew_runtime::bytes::hew_bytes_drop(t_null.ptr);
        }
    }
}

// ═══════════════════════════════════════════════════════════════════════
// Supervisor nesting
// ═══════════════════════════════════════════════════════════════════════

mod supervisor_nesting_tests {
    use hew_runtime::supervisor::{
        hew_supervisor_add_child_supervisor, hew_supervisor_child_count, hew_supervisor_new,
        hew_supervisor_start, hew_supervisor_stop,
    };

    /// Restart strategy constants (mirror supervisor.rs).
    const STRATEGY_ONE_FOR_ONE: i32 = 0;
    const STRATEGY_ONE_FOR_ALL: i32 = 1;

    /// Supervisor allocation/start/stop records the supervisor's self-actor in
    /// the runtime-owned live-actor registry, which resolves through
    /// `rt_current()` and fails closed when no runtime is installed.
    /// `hew_sched_init` installs the idempotent process-wide default runtime.
    fn ensure_runtime() {
        hew_runtime::scheduler::hew_sched_init();
    }

    #[test]
    fn supervisor_nesting_add_and_count() {
        ensure_runtime();
        unsafe {
            let parent = hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 5, 60);
            let child = hew_supervisor_new(STRATEGY_ONE_FOR_ALL, 3, 30);
            assert!(!parent.is_null());
            assert!(!child.is_null());

            // Initially no children.
            assert_eq!(hew_supervisor_child_count(parent), 0);

            // Add child supervisor.
            let rc = hew_supervisor_add_child_supervisor(parent, child);
            assert_eq!(rc, 0);
            assert_eq!(hew_supervisor_child_count(parent), 1);

            // Stop parent — should recursively stop child.
            hew_supervisor_stop(parent);
            // parent and child are freed; no use-after-free if we get here.
        }
    }

    #[test]
    fn supervisor_nesting_null_checks() {
        ensure_runtime();
        unsafe {
            let sup = hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 5, 60);

            // Null parent or child returns -1.
            assert_eq!(
                hew_supervisor_add_child_supervisor(std::ptr::null_mut(), sup),
                -1
            );
            assert_eq!(
                hew_supervisor_add_child_supervisor(sup, std::ptr::null_mut()),
                -1
            );

            // Self-referencing returns -1.
            assert_eq!(hew_supervisor_add_child_supervisor(sup, sup), -1);

            // Null supervisor child_count returns -1.
            assert_eq!(hew_supervisor_child_count(std::ptr::null_mut()), -1);

            hew_supervisor_stop(sup);
        }
    }

    #[test]
    fn supervisor_nesting_started_parent_stops_child() {
        ensure_runtime();
        unsafe {
            let parent = hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 5, 60);
            let child = hew_supervisor_new(STRATEGY_ONE_FOR_ALL, 3, 30);

            // Start both supervisors (creates their self-actors).
            assert_eq!(hew_supervisor_start(child), 0);
            assert_eq!(hew_supervisor_start(parent), 0);

            assert_eq!(hew_supervisor_add_child_supervisor(parent, child), 0);
            assert_eq!(hew_supervisor_child_count(parent), 1);

            // Stop parent — child supervisor should also be stopped and freed.
            hew_supervisor_stop(parent);
        }
    }
}

// ═══════════════════════════════════════════════════════════════════════
// File I/O via C ABI
// ═══════════════════════════════════════════════════════════════════════

mod file_io_tests {
    use super::{cstr, string_as_str, string_release, HewString};

    use hew_runtime::file_io::{
        hew_file_append, hew_file_delete, hew_file_exists, hew_file_read, hew_file_size,
        hew_file_write, hew_path_exists,
    };

    fn tmp_path(name: &str) -> std::path::PathBuf {
        let pid = std::process::id();
        let tid = format!("{:?}", std::thread::current().id());
        std::env::temp_dir().join(format!("{name}_{pid}_{tid}"))
    }

    unsafe fn read_cstr_and_free(p: *mut HewString) -> String {
        let text = unsafe { string_as_str(p) }.to_owned();
        unsafe { string_release(p) };
        text
    }

    #[test]
    fn file_io_write_read_roundtrip() {
        let path = tmp_path("hew_test_write_read.txt");
        let c_path = cstr(path.to_str().unwrap());
        let content = cstr("hello hew\n");

        unsafe {
            assert_eq!(hew_file_write(c_path.as_ptr(), content.as_ptr()), 0);
            let got = hew_file_read(c_path.as_ptr());
            let s = read_cstr_and_free(got);
            assert_eq!(s, "hello hew\n");

            // Cleanup.
            hew_file_delete(c_path.as_ptr());
        }
    }

    #[test]
    fn file_io_exists_and_delete() {
        let path = tmp_path("hew_test_exists.txt");
        let c_path = cstr(path.to_str().unwrap());
        let content = cstr("data");

        unsafe {
            // File doesn't exist yet.
            assert_eq!(hew_file_exists(c_path.as_ptr()), 0);

            // Create it.
            hew_file_write(c_path.as_ptr(), content.as_ptr());
            assert_eq!(hew_file_exists(c_path.as_ptr()), 1);

            // Delete it.
            assert_eq!(hew_file_delete(c_path.as_ptr()), 0);
            assert_eq!(hew_file_exists(c_path.as_ptr()), 0);
        }
    }

    #[test]
    fn path_exists_accepts_directories() {
        let dir = tmp_path("hew_test_path_exists_dir");
        let c_dir = cstr(dir.to_str().unwrap());

        std::fs::create_dir_all(&dir).unwrap();

        unsafe {
            assert_eq!(hew_path_exists(c_dir.as_ptr()), 1);
        }

        std::fs::remove_dir_all(&dir).unwrap();
    }

    #[test]
    fn file_io_append() {
        let path = tmp_path("hew_test_append.txt");
        let c_path = cstr(path.to_str().unwrap());
        let a = cstr("aaa");
        let b = cstr("bbb");

        unsafe {
            // Start fresh.
            let _ = hew_file_delete(c_path.as_ptr());
            assert_eq!(hew_file_write(c_path.as_ptr(), a.as_ptr()), 0);
            assert_eq!(hew_file_append(c_path.as_ptr(), b.as_ptr()), 0);

            let got = hew_file_read(c_path.as_ptr());
            let s = read_cstr_and_free(got);
            assert_eq!(s, "aaabbb");

            hew_file_delete(c_path.as_ptr());
        }
    }

    #[test]
    fn file_io_size() {
        let path = tmp_path("hew_test_size.txt");
        let c_path = cstr(path.to_str().unwrap());
        let content = cstr("12345");

        unsafe {
            hew_file_write(c_path.as_ptr(), content.as_ptr());
            assert_eq!(hew_file_size(c_path.as_ptr()), 5);

            hew_file_delete(c_path.as_ptr());
        }
    }

    #[test]
    fn file_io_nonexistent_returns_error() {
        let c_path = cstr("/tmp/hew_definitely_does_not_exist_xyz.txt");

        unsafe {
            let p = hew_file_read(c_path.as_ptr());
            assert!(p.is_null());
            assert_eq!(hew_file_size(c_path.as_ptr()), -1);
            assert_eq!(hew_file_delete(c_path.as_ptr()), -1);
        }
    }

    #[test]
    fn file_io_null_inputs() {
        unsafe {
            assert!(hew_file_read(std::ptr::null()).is_null());
            assert_eq!(hew_file_write(std::ptr::null(), std::ptr::null()), -1);
            assert_eq!(hew_file_append(std::ptr::null(), std::ptr::null()), -1);
            assert_eq!(hew_file_exists(std::ptr::null()), 0);
            assert_eq!(hew_path_exists(std::ptr::null()), 0);
            assert_eq!(hew_file_delete(std::ptr::null()), -1);
            assert_eq!(hew_file_size(std::ptr::null()), -1);
        }
    }
}

// ── Scheduler metrics ──

mod sched_metrics_tests {
    use hew_runtime::mailbox::{
        hew_mailbox_free, hew_mailbox_new, hew_mailbox_send, hew_mailbox_try_recv,
        hew_msg_node_free,
    };
    use hew_runtime::scheduler::{
        hew_sched_metrics_messages_received, hew_sched_metrics_messages_sent,
        hew_sched_metrics_reset, hew_sched_metrics_steals, hew_sched_metrics_tasks_completed,
        hew_sched_metrics_tasks_spawned,
    };
    use std::ffi::c_void;
    use std::ptr;
    use std::sync::Mutex;

    // Scheduler interval counters are process-global, so reset-dependent
    // assertions must not overlap with other tests in this module.  Other FFI
    // tests intentionally keep the scheduler live, so these integration tests
    // must not assume a reset can zero live gauges or concurrent counters.
    static METRICS_LOCK: Mutex<()> = Mutex::new(());

    #[test]
    fn reset_zeroes_scheduler_interval_counters() {
        let _guard = METRICS_LOCK
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);

        // `METRICS_LOCK` serializes this module, but the counters are
        // PROCESS-global: a test in another module of this binary can spawn a
        // task or send a message between the reset and the read, and did once
        // under a loaded machine (`tasks_spawned` read 1). That is interference,
        // not a reset that failed to zero — so retry a bounded number of times
        // and only fail when EVERY attempt was disturbed. Retrying keeps the
        // contract intact: one clean attempt still has to observe all five
        // counters at zero.
        let mut disturbed = Vec::new();
        for _ in 0..16 {
            hew_sched_metrics_reset();
            let sample = [
                ("tasks_spawned", hew_sched_metrics_tasks_spawned()),
                ("tasks_completed", hew_sched_metrics_tasks_completed()),
                ("steals", hew_sched_metrics_steals()),
                ("messages_sent", hew_sched_metrics_messages_sent()),
                ("messages_received", hew_sched_metrics_messages_received()),
            ];
            if sample.iter().all(|(_, value)| *value == 0) {
                return;
            }
            disturbed = sample
                .iter()
                .filter(|(_, value)| *value != 0)
                .map(|(name, value)| format!("{name}={value}"))
                .collect();
        }
        panic!(
            "reset never zeroed the scheduler interval counters in 16 attempts; \
             last non-zero: {}",
            disturbed.join(", ")
        );
    }

    #[test]
    fn mailbox_send_increments_messages_sent() {
        let _guard = METRICS_LOCK
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        hew_sched_metrics_reset();

        // SAFETY: no preconditions for creating a new mailbox.
        let mb = unsafe { hew_mailbox_new() };
        let val: i32 = 42;
        // SAFETY: mb is valid, val is a readable i32 pointer.
        unsafe {
            hew_mailbox_send(
                mb,
                1,
                ptr::addr_of!(val).cast::<c_void>().cast_mut(),
                size_of::<i32>(),
            );
        }

        assert!(hew_sched_metrics_messages_sent() > 0);
        // SAFETY: mb was allocated by hew_mailbox_new.
        unsafe { hew_mailbox_free(mb) };
    }

    #[test]
    fn mailbox_recv_increments_messages_received() {
        let _guard = METRICS_LOCK
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        hew_sched_metrics_reset();

        // SAFETY: no preconditions for creating a new mailbox.
        let mb = unsafe { hew_mailbox_new() };
        let val: i32 = 7;
        // SAFETY: mb is valid, val is readable, msg is non-null before free.
        unsafe {
            hew_mailbox_send(
                mb,
                1,
                ptr::addr_of!(val).cast::<c_void>().cast_mut(),
                size_of::<i32>(),
            );
            let msg = hew_mailbox_try_recv(mb);
            assert!(!msg.is_null());
            hew_msg_node_free(msg);
        }

        assert!(hew_sched_metrics_messages_received() > 0);
        // SAFETY: mb was allocated by hew_mailbox_new.
        unsafe { hew_mailbox_free(mb) };
    }
}

// ── Rc / Arc ───────────────────────────────────────────────────────────

mod rc_arc_tests {
    use hew_runtime::arc::{
        hew_arc_clone, hew_arc_count, hew_arc_drop, hew_arc_get, hew_arc_new, hew_arc_strong_count,
    };
    use hew_runtime::rc::{
        hew_rc_clone, hew_rc_downgrade, hew_rc_drop, hew_rc_get, hew_rc_is_unique, hew_rc_new,
        hew_rc_set, hew_rc_strong_count, hew_rc_weak_count, hew_weak_clone_rc, hew_weak_drop_rc,
        hew_weak_upgrade_rc,
    };

    #[test]
    fn rc_create_clone_drop() {
        unsafe {
            let val: i32 = 42;
            let rc = hew_rc_new(
                (&raw const val).cast(),
                &hew_cabi::value::HewValueLayout {
                    code_owner: core::ptr::null(),
                    managed: core::ptr::null(),
                    size: size_of::<i32>(),
                    align: align_of::<i32>(),
                    ownership_kind: hew_cabi::value::HewTypeOwnershipKind::Plain,
                    clone_fn: None,
                    drop_fn: None,
                    release_start: None,
                },
                c"test".as_ptr(),
                std::ptr::null(),
            );
            assert!(!rc.is_null());
            assert_eq!(hew_rc_strong_count(rc), 1);

            // Clone twice → count = 3
            let rc2 = hew_rc_clone(rc);
            let rc3 = hew_rc_clone(rc);
            assert_eq!(hew_rc_strong_count(rc), 3);
            assert_eq!(hew_rc_strong_count(rc), 3);

            // Read data through hew_rc_get
            let data = hew_rc_get(rc);
            assert_eq!(data.cast::<i32>().read(), 42);

            // Drop all
            hew_rc_drop(rc3);
            assert_eq!(hew_rc_strong_count(rc), 2);
            hew_rc_drop(rc2);
            assert_eq!(hew_rc_strong_count(rc), 1);
            hew_rc_drop(rc);
            // rc is now freed — no further access
        }
    }

    #[test]
    fn rc_weak_public_abi_count_ladder_and_set() {
        unsafe {
            let value = 11_i64;
            let rc = hew_rc_new(
                (&raw const value).cast(),
                &hew_cabi::value::HewValueLayout {
                    code_owner: core::ptr::null(),
                    managed: core::ptr::null(),
                    size: size_of::<i64>(),
                    align: align_of::<i64>(),
                    ownership_kind: hew_cabi::value::HewTypeOwnershipKind::Plain,
                    clone_fn: None,
                    drop_fn: None,
                    release_start: None,
                },
                c"test".as_ptr(),
                std::ptr::null(),
            );
            assert_eq!((hew_rc_strong_count(rc), hew_rc_weak_count(rc)), (1, 0));

            let rc2 = hew_rc_clone(rc);
            assert_eq!((hew_rc_strong_count(rc), hew_rc_weak_count(rc)), (2, 0));
            let weak = hew_rc_downgrade(rc);
            assert_ne!(weak, rc);
            assert_eq!((hew_rc_strong_count(rc), hew_rc_weak_count(rc)), (2, 1));
            let weak2 = hew_weak_clone_rc(weak);
            assert_eq!(weak2, weak);
            assert_eq!((hew_rc_strong_count(rc), hew_rc_weak_count(rc)), (2, 2));

            let upgraded = hew_weak_upgrade_rc(weak);
            assert_eq!(upgraded, rc);
            assert_eq!((hew_rc_strong_count(rc), hew_rc_weak_count(rc)), (3, 2));
            hew_rc_drop(upgraded);
            assert_eq!((hew_rc_strong_count(rc), hew_rc_weak_count(rc)), (2, 2));

            let mut replacement = 29_i64;
            hew_rc_set(rc, (&raw mut replacement).cast());
            assert_eq!(rc.cast::<i64>().read(), 29);
            assert_eq!(replacement, 11);

            hew_rc_drop(rc2);
            assert_eq!((hew_rc_strong_count(rc), hew_rc_weak_count(rc)), (1, 2));
            hew_rc_drop(rc);
            assert!(hew_weak_upgrade_rc(weak).is_null());
            hew_weak_drop_rc(weak2);
            hew_weak_drop_rc(weak);
        }
    }

    #[test]
    fn rc_is_unique() {
        unsafe {
            let val: i32 = 7;
            let rc = hew_rc_new(
                (&raw const val).cast(),
                &hew_cabi::value::HewValueLayout {
                    code_owner: core::ptr::null(),
                    managed: core::ptr::null(),
                    size: size_of::<i32>(),
                    align: align_of::<i32>(),
                    ownership_kind: hew_cabi::value::HewTypeOwnershipKind::Plain,
                    clone_fn: None,
                    drop_fn: None,
                    release_start: None,
                },
                c"test".as_ptr(),
                std::ptr::null(),
            );
            assert_eq!(hew_rc_is_unique(rc), 1);

            let rc2 = hew_rc_clone(rc);
            assert_eq!(hew_rc_is_unique(rc), 0);

            hew_rc_drop(rc2);
            assert_eq!(hew_rc_is_unique(rc), 1);

            hew_rc_drop(rc);
        }
    }

    #[test]
    fn arc_create_clone_drop_threaded() {
        unsafe {
            let val: i32 = 100;
            let arc = hew_arc_new(
                (&raw const val).cast(),
                size_of::<i32>(),
                align_of::<i32>(),
                None,
            );
            assert!(!arc.is_null());
            assert_eq!(hew_arc_count(arc), 1);

            // Read via hew_arc_get
            let data = hew_arc_get(arc);
            assert_eq!(data.cast::<i32>().read(), 100);

            // Clone from multiple threads
            let mut handles = Vec::new();
            for _ in 0..4 {
                let arc_addr = arc as usize;
                handles.push(std::thread::spawn(move || {
                    let arc_ptr = arc_addr as *mut u8;
                    // SAFETY: arc_ptr is a valid Arc data pointer; the
                    // original strong ref keeps the allocation alive.
                    let cloned = hew_arc_clone(arc_ptr);
                    assert_eq!(hew_arc_get(cloned).cast::<i32>().read(), 100);
                    hew_arc_drop(cloned);
                }));
            }
            for h in handles {
                h.join().unwrap();
            }

            // After threads join, only original ref remains
            assert_eq!(hew_arc_count(arc), 1);
            assert_eq!(hew_arc_strong_count(arc), 1);

            hew_arc_drop(arc);
        }
    }
}

// ═══════════════════════════════════════════════════════════════════════
// Condvar-based Block overflow policy
// ═══════════════════════════════════════════════════════════════════════

mod condvar_block_tests {
    use std::ffi::c_void;
    use std::sync::atomic::{AtomicBool, Ordering};
    use std::sync::Arc;
    use std::thread;
    use std::time::Duration;

    use hew_runtime::mailbox::{
        hew_mailbox_free, hew_mailbox_new_with_policy, hew_mailbox_send, hew_mailbox_try_recv,
        hew_msg_node_free, HewMailbox, OverflowPolicy,
    };

    #[test]
    fn condvar_block_sender_blocks_then_unblocks() {
        unsafe {
            let mb = hew_mailbox_new_with_policy(1, OverflowPolicy::Block);
            let val: i32 = 1;
            let p: *mut c_void = (&raw const val).cast_mut().cast();

            // Fill the mailbox.
            assert_eq!(hew_mailbox_send(mb, 0, p, size_of::<i32>()), 0);

            // Spawn a sender that should block because the mailbox is full.
            let sender_done = Arc::new(AtomicBool::new(false));
            let done_clone = sender_done.clone();
            let mb_addr = mb as usize;
            let handle = thread::spawn(move || {
                let mb = mb_addr as *mut HewMailbox;
                let val: i32 = 2;
                let rc =
                    hew_mailbox_send(mb, 1, (&raw const val).cast_mut().cast(), size_of::<i32>());
                done_clone.store(true, Ordering::Release);
                rc
            });

            // Give the sender time to block.
            thread::sleep(Duration::from_millis(100));
            assert!(
                !sender_done.load(Ordering::Acquire),
                "sender should still be blocked"
            );

            // Consume a message to free space.
            let node = hew_mailbox_try_recv(mb);
            assert!(!node.is_null());
            hew_msg_node_free(node);

            // Sender should unblock and succeed.
            let rc = handle.join().expect("sender thread panicked");
            assert_eq!(rc, 0);
            assert!(sender_done.load(Ordering::Acquire));

            // Verify the blocked sender's message arrived.
            let node = hew_mailbox_try_recv(mb);
            assert!(!node.is_null());
            assert_eq!((*node).msg_type, 1);
            assert_eq!(*((*node).data.cast::<i32>()), 2);
            hew_msg_node_free(node);

            hew_mailbox_free(mb);
        }
    }
}

mod registry_tests {
    use std::ffi::{c_void, CString};
    use std::sync::Mutex;

    use hew_runtime::registry::{
        hew_registry_clear, hew_registry_count, hew_registry_lookup, hew_registry_register,
        hew_registry_unregister,
    };
    use hew_runtime::scheduler::hew_sched_init;

    /// The name registry lives on the default `RuntimeInner`; every registry FFI
    /// call resolves it through `rt_current()`, which fails closed when no
    /// runtime is installed. `hew_sched_init` installs the process-wide default
    /// runtime and is idempotent (a second call is a no-op), so each test calls
    /// it before touching the registry. The runtime is intentionally never torn
    /// down — it persists for the whole test binary, shared across tests, which
    /// is why `LOCK` serializes them.
    static LOCK: Mutex<()> = Mutex::new(());

    #[test]
    fn register_and_lookup() {
        let _guard = LOCK.lock().unwrap();
        hew_sched_init();
        unsafe {
            hew_registry_clear();
            let name = CString::new("reg_lookup_actor").unwrap();
            let mut dummy: i32 = 42;
            let ptr: *mut c_void = (&raw mut dummy).cast();

            assert_eq!(hew_registry_register(name.as_ptr(), ptr), 0);
            let found = hew_registry_lookup(name.as_ptr());
            assert_eq!(found, ptr);
            hew_registry_clear();
        }
    }

    #[test]
    fn register_duplicate_returns_error() {
        let _guard = LOCK.lock().unwrap();
        hew_sched_init();
        unsafe {
            hew_registry_clear();
            let name = CString::new("reg_dup_actor").unwrap();
            let mut d1: i32 = 1;
            let mut d2: i32 = 2;
            let p1: *mut c_void = (&raw mut d1).cast();
            let p2: *mut c_void = (&raw mut d2).cast();

            assert_eq!(hew_registry_register(name.as_ptr(), p1), 0);
            assert_eq!(hew_registry_register(name.as_ptr(), p2), -1);
            assert_eq!(hew_registry_lookup(name.as_ptr()), p1);
            hew_registry_clear();
        }
    }

    #[test]
    fn unregister_then_lookup_returns_null() {
        let _guard = LOCK.lock().unwrap();
        hew_sched_init();
        unsafe {
            hew_registry_clear();
            let name = CString::new("reg_unreg_actor").unwrap();
            let mut dummy: i32 = 7;
            let ptr: *mut c_void = (&raw mut dummy).cast();

            assert_eq!(hew_registry_register(name.as_ptr(), ptr), 0);
            assert_eq!(hew_registry_unregister(name.as_ptr()), 0);
            assert!(hew_registry_lookup(name.as_ptr()).is_null());
            assert_eq!(hew_registry_unregister(name.as_ptr()), -1);
            hew_registry_clear();
        }
    }

    #[test]
    fn clear_resets_count_to_zero() {
        let _guard = LOCK.lock().unwrap();
        hew_sched_init();
        unsafe {
            hew_registry_clear();
            let a = CString::new("reg_clear_a").unwrap();
            let b = CString::new("reg_clear_b").unwrap();
            let mut d: i32 = 0;
            let p: *mut c_void = (&raw mut d).cast();

            assert_eq!(hew_registry_register(a.as_ptr(), p), 0);
            assert_eq!(hew_registry_register(b.as_ptr(), p), 0);
            assert!(hew_registry_count() >= 2);

            hew_registry_clear();
            assert_eq!(hew_registry_count(), 0);
        }
    }
}

// ═══════════════════════════════════════════════════════════════════════
// Supervisor RestForOne strategy tests
// ═══════════════════════════════════════════════════════════════════════

mod rest_for_one_tests {
    use std::ffi::{c_char, c_void};
    use std::ptr;

    use hew_runtime::actor::hew_actor_trap;
    use hew_runtime::supervisor::{
        hew_supervisor_add_child_spec, hew_supervisor_get_child, hew_supervisor_new,
        hew_supervisor_start, hew_supervisor_stop, test_wait_for_restart, HewChildSpec,
    };

    const STRATEGY_REST_FOR_ONE: i32 = 2;
    const RESTART_PERMANENT: i32 = 0;
    const OVERFLOW_DROP_NEW: i32 = 1;

    unsafe extern "C-unwind" fn noop_dispatch(
        _ctx: *mut hew_runtime::execution_context::HewExecutionContext,
        _state: *mut c_void,
        _msg_type: i32,
        _data: *mut c_void,
        _data_size: usize,
        _borrow_mode: i32,
    ) -> *mut c_void {
        std::ptr::null_mut()
    }

    static SCHED_INIT: std::sync::Once = std::sync::Once::new();

    fn ensure_scheduler() {
        SCHED_INIT.call_once(|| {
            hew_runtime::scheduler::hew_sched_init();
        });
    }

    #[test]
    fn rest_for_one_restarts_subsequent_children() {
        ensure_scheduler();

        unsafe {
            let sup = hew_supervisor_new(STRATEGY_REST_FOR_ONE, 10, 60);
            assert!(!sup.is_null());

            let mut states: [i32; 3] = [0, 0, 0];

            for state in &mut states {
                let spec = HewChildSpec {
                    name: ptr::null::<c_char>(),
                    init_state: std::ptr::from_mut::<i32>(state).cast(),
                    init_state_size: size_of::<i32>(),
                    dispatch: Some(noop_dispatch),
                    restart_policy: RESTART_PERMANENT,
                    mailbox_capacity: -1,
                    overflow: OVERFLOW_DROP_NEW,
                    coalesce_match_fn: None,
                    coalesce_fallback: OVERFLOW_DROP_NEW,
                    message_drop_fn: None,
                    sys_dispatch: None,
                    cycle_capable: 0,
                    lifecycle_fn: None,
                    init_fn: None,
                    config: std::ptr::null_mut(),
                    config_size: 0,
                };
                assert_eq!(hew_supervisor_add_child_spec(sup, &raw const spec), 0);
            }

            assert_eq!(hew_supervisor_start(sup), 0);

            let child0 = hew_supervisor_get_child(sup, 0);
            let child1 = hew_supervisor_get_child(sup, 1);
            let child2 = hew_supervisor_get_child(sup, 2);
            assert!(!child0.is_null());
            assert!(!child1.is_null());
            assert!(!child2.is_null());

            let id0_before = (*child0).id;
            let id1_before = (*child1).id;
            let id2_before = (*child2).id;

            // Crash child 1 (middle child).
            hew_actor_trap(child1, 1);

            // Wait for the restart cycle to complete (condvar, no polling).
            let count = test_wait_for_restart(sup, 1, 10_000);
            assert!(count >= 1, "restart cycle never completed");

            // Child 0 should NOT be restarted.
            let new_child0 = hew_supervisor_get_child(sup, 0);
            assert!(!new_child0.is_null());
            assert_eq!(
                (*new_child0).id,
                id0_before,
                "child 0 should NOT be restarted"
            );

            // Child 1 should be restarted (new ID).
            let new_child1 = hew_supervisor_get_child(sup, 1);
            assert!(!new_child1.is_null());
            assert_ne!((*new_child1).id, id1_before, "child 1 should be restarted");

            // Child 2 should be restarted (new ID).
            let new_child2 = hew_supervisor_get_child(sup, 2);
            assert!(!new_child2.is_null());
            assert_ne!((*new_child2).id, id2_before, "child 2 should be restarted");

            hew_supervisor_stop(sup);
        }
    }
}

// ═══════════════════════════════════════════════════════════════════════
// Supervisor failure escalation tests
// ═══════════════════════════════════════════════════════════════════════

mod supervisor_escalation_tests {
    use std::ffi::{c_char, c_void};
    use std::ptr;
    use std::sync::atomic::{AtomicUsize, Ordering};
    use std::sync::{Condvar, Mutex};
    use std::time::{Duration, Instant};

    use hew_runtime::actor::{hew_actor_send, hew_actor_trap};
    use hew_runtime::supervisor::{
        hew_supervisor_add_child_spec, hew_supervisor_add_child_supervisor,
        hew_supervisor_add_child_supervisor_with_init, hew_supervisor_direct_id,
        hew_supervisor_get_child, hew_supervisor_get_child_supervisor,
        hew_supervisor_get_child_wait, hew_supervisor_is_running, hew_supervisor_new,
        hew_supervisor_start, hew_supervisor_stop, test_wait_for_restart, HewChildSpec,
        HewSupervisor,
    };

    const STRATEGY_ONE_FOR_ONE: i32 = 0;
    const RESTART_PERMANENT: i32 = 0;
    const OVERFLOW_DROP_NEW: i32 = 1;

    /// Generous timeout for dispatch-wait synchronization. If the runtime
    /// does not dispatch within this window, something is genuinely broken —
    /// the previous `for _ in 0..20 { sleep 10ms }` pattern (200ms total)
    /// raced on slow CI runners and caused spurious failures.
    const DISPATCH_WAIT_TIMEOUT: Duration = Duration::from_secs(30);

    static TEST_LOCK: Mutex<()> = Mutex::new(());
    static NESTED_INIT_CALLS: AtomicUsize = AtomicUsize::new(0);
    /// (count, condvar) — dispatch callback increments the count under the
    /// mutex and notifies; tests wait with a bounded `wait_timeout` for the
    /// count to advance past a captured baseline. Replaces the racing
    /// `AtomicI32` + sleep-poll pattern.
    static NESTED_DISPATCH_COUNT: (Mutex<i32>, Condvar) = (Mutex::new(0), Condvar::new());
    static SIBLING_DISPATCH_COUNT: (Mutex<i32>, Condvar) = (Mutex::new(0), Condvar::new());

    /// Block until `signal.0` reaches at least `target`, or `DISPATCH_WAIT_TIMEOUT`
    /// elapses. Returns the observed count on success, or the last-seen count
    /// on timeout (so callers can assert and report the actual value).
    fn wait_for_count(signal: &(Mutex<i32>, Condvar), target: i32) -> i32 {
        let deadline = Instant::now() + DISPATCH_WAIT_TIMEOUT;
        let mut count = signal.0.lock().unwrap();
        while *count < target {
            let remaining = deadline.saturating_duration_since(Instant::now());
            if remaining.is_zero() {
                break;
            }
            let (guard, _) = signal.1.wait_timeout(count, remaining).unwrap();
            count = guard;
        }
        *count
    }

    unsafe extern "C-unwind" fn noop_dispatch(
        _ctx: *mut hew_runtime::execution_context::HewExecutionContext,
        _state: *mut c_void,
        _msg_type: i32,
        _data: *mut c_void,
        _data_size: usize,
        _borrow_mode: i32,
    ) -> *mut c_void {
        std::ptr::null_mut()
    }

    unsafe extern "C-unwind" fn counting_dispatch(
        _ctx: *mut hew_runtime::execution_context::HewExecutionContext,
        _state: *mut c_void,
        _msg_type: i32,
        _data: *mut c_void,
        _data_size: usize,
        _borrow_mode: i32,
    ) -> *mut c_void {
        let mut count = NESTED_DISPATCH_COUNT.0.lock().unwrap();
        *count += 1;
        NESTED_DISPATCH_COUNT.1.notify_all();

        std::ptr::null_mut()
    }

    unsafe extern "C-unwind" fn sibling_dispatch(
        _ctx: *mut hew_runtime::execution_context::HewExecutionContext,
        _state: *mut c_void,
        _msg_type: i32,
        _data: *mut c_void,
        _data_size: usize,
        _borrow_mode: i32,
    ) -> *mut c_void {
        let mut count = SIBLING_DISPATCH_COUNT.0.lock().unwrap();
        *count += 1;
        SIBLING_DISPATCH_COUNT.1.notify_all();

        std::ptr::null_mut()
    }

    unsafe extern "C" fn nested_child_supervisor_init() -> *mut HewSupervisor {
        NESTED_INIT_CALLS.fetch_add(1, Ordering::SeqCst);

        let child = unsafe { hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 1, 60) };
        if child.is_null() {
            return ptr::null_mut();
        }

        let mut state: i32 = 0;
        let spec = HewChildSpec {
            name: ptr::null::<c_char>(),
            init_state: (&raw mut state).cast(),
            init_state_size: std::mem::size_of::<i32>(),
            dispatch: Some(counting_dispatch),
            restart_policy: RESTART_PERMANENT,
            mailbox_capacity: -1,
            overflow: OVERFLOW_DROP_NEW,
            coalesce_match_fn: None,
            coalesce_fallback: OVERFLOW_DROP_NEW,
            message_drop_fn: None,
            sys_dispatch: None,
            cycle_capable: 0,
            lifecycle_fn: None,
            init_fn: None,
            config: std::ptr::null_mut(),
            config_size: 0,
        };

        if unsafe { hew_supervisor_add_child_spec(child, &raw const spec) } != 0 {
            unsafe { hew_supervisor_stop(child) };
            return ptr::null_mut();
        }
        if unsafe { hew_supervisor_start(child) } != 0 {
            unsafe { hew_supervisor_stop(child) };
            return ptr::null_mut();
        }

        child
    }

    static SCHED_INIT: std::sync::Once = std::sync::Once::new();

    fn ensure_scheduler() {
        SCHED_INIT.call_once(|| {
            hew_runtime::scheduler::hew_sched_init();
        });
    }

    #[test]
    fn exhausted_child_supervisor_escalates_to_parent() {
        let _guard = TEST_LOCK
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        ensure_scheduler();

        unsafe {
            // Parent: generous budget.
            let parent = hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 100, 60);
            // Child: budget of 1 restart in 60s — will exhaust on 2nd crash.
            let child = hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 1, 60);
            assert!(!parent.is_null());
            assert!(!child.is_null());

            // Add an actor to the child supervisor via spec.
            let mut state: i32 = 0;
            let spec = HewChildSpec {
                name: ptr::null::<c_char>(),
                init_state: (&raw mut state).cast(),
                init_state_size: size_of::<i32>(),
                dispatch: Some(noop_dispatch),
                restart_policy: RESTART_PERMANENT,
                mailbox_capacity: -1,
                overflow: OVERFLOW_DROP_NEW,
                coalesce_match_fn: None,
                coalesce_fallback: OVERFLOW_DROP_NEW,
                message_drop_fn: None,
                sys_dispatch: None,
                cycle_capable: 0,
                lifecycle_fn: None,
                init_fn: None,
                config: std::ptr::null_mut(),
                config_size: 0,
            };
            assert_eq!(hew_supervisor_add_child_spec(child, &raw const spec), 0);

            // Start both and register child under parent.
            assert_eq!(hew_supervisor_start(child), 0);
            assert_eq!(hew_supervisor_start(parent), 0);
            assert_eq!(hew_supervisor_add_child_supervisor(parent, child), 0);

            assert_eq!(hew_supervisor_is_running(child), 1);
            assert_eq!(hew_supervisor_is_running(parent), 1);

            // First crash — child supervisor restarts actor (within budget).
            let actor = hew_supervisor_get_child(child, 0);
            assert!(!actor.is_null());
            hew_actor_trap(actor, 1);

            // Wait for first restart via condvar (no polling).
            let count = test_wait_for_restart(child, 1, 10_000);
            assert!(count >= 1, "first restart should have completed");
            assert_eq!(
                hew_supervisor_is_running(child),
                1,
                "child should still be running after 1st crash",
            );

            // Second crash — child supervisor exhausts budget, should escalate.
            let child_actor = hew_supervisor_get_child(child, 0);
            assert!(!child_actor.is_null());
            hew_actor_trap(child_actor, 1);

            // Wait for escalation: child supervisor notifies on budget exhaustion,
            // then parent notifies when it processes the escalation.
            let count = test_wait_for_restart(child, 2, 10_000);
            assert!(count >= 2, "child should notify on budget exhaustion");

            let count = test_wait_for_restart(parent, 1, 10_000);
            assert!(count >= 1, "parent should process escalation");

            // Both supervisors should have stopped.
            assert_eq!(
                hew_supervisor_is_running(child),
                0,
                "child supervisor should stop after exhausting restart budget",
            );
            assert_eq!(
                hew_supervisor_is_running(parent),
                0,
                "parent supervisor should stop after child escalation",
            );

            hew_supervisor_stop(parent);
        }
    }

    #[test]
    fn get_child_wait_returns_restarted_child_without_explicit_notifier_setup() {
        let _guard = TEST_LOCK
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        ensure_scheduler();

        unsafe {
            let sup = hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 10, 60);
            assert!(!sup.is_null());

            let mut state: i32 = 0;
            let spec = HewChildSpec {
                name: ptr::null::<c_char>(),
                init_state: (&raw mut state).cast(),
                init_state_size: size_of::<i32>(),
                dispatch: Some(noop_dispatch),
                restart_policy: RESTART_PERMANENT,
                mailbox_capacity: -1,
                overflow: OVERFLOW_DROP_NEW,
                coalesce_match_fn: None,
                coalesce_fallback: OVERFLOW_DROP_NEW,
                message_drop_fn: None,
                sys_dispatch: None,
                cycle_capable: 0,
                lifecycle_fn: None,
                init_fn: None,
                config: std::ptr::null_mut(),
                config_size: 0,
            };
            assert_eq!(hew_supervisor_add_child_spec(sup, &raw const spec), 0);
            assert_eq!(hew_supervisor_start(sup), 0);

            let child = hew_supervisor_get_child(sup, 0);
            assert!(!child.is_null());
            let first_id = (*child).id;

            hew_actor_trap(child, 1);

            let first_deadline = Instant::now() + Duration::from_secs(5);
            let restarted_once = loop {
                let current = hew_supervisor_get_child(sup, 0);
                if !current.is_null() && (*current).id != first_id {
                    break current;
                }
                assert!(
                    Instant::now() < first_deadline,
                    "first restart never completed"
                );
                std::thread::sleep(Duration::from_millis(1));
            };
            let second_id = (*restarted_once).id;

            hew_actor_trap(restarted_once, 1);

            // Without a declared backoff the second restart is immediate, so
            // the wait may observe the crashed incarnation or the replacement.
            let second_deadline = Instant::now() + Duration::from_secs(5);
            loop {
                let current = hew_supervisor_get_child_wait(sup, 0, 10_000);
                assert!(!current.is_null(), "get_child_wait lost the restarted role");
                if (*current).id != second_id {
                    break;
                }
                assert!(
                    Instant::now() < second_deadline,
                    "get_child_wait never published the second replacement"
                );
                std::thread::sleep(Duration::from_millis(1));
            }

            hew_supervisor_stop(sup);
        }
    }

    #[test]
    #[expect(
        clippy::too_many_lines,
        reason = "FFI recovery scenario exercises the full nested subtree restart flow"
    )]
    fn child_supervisor_recovery_recreates_nested_subtree() {
        let _guard = TEST_LOCK
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        ensure_scheduler();
        NESTED_INIT_CALLS.store(0, Ordering::SeqCst);
        *NESTED_DISPATCH_COUNT.0.lock().unwrap() = 0;
        *SIBLING_DISPATCH_COUNT.0.lock().unwrap() = 0;

        unsafe {
            let parent = hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 10, 60);
            assert!(!parent.is_null());

            let child = nested_child_supervisor_init();
            assert!(!child.is_null(), "child supervisor init should succeed");
            // Capture the original incarnation's identity now, while `child`
            // is still live: once the parent recovers the exhausted
            // supervisor, this pointer is freed and dereferencing it again
            // (even just to read a field) is a use-after-free that can
            // alias the replacement's freshly reused address.
            let child_id = hew_supervisor_direct_id(child);
            assert_eq!(
                NESTED_INIT_CALLS.load(Ordering::SeqCst),
                1,
                "initial child supervisor should be created through init_fn",
            );

            assert_eq!(
                hew_supervisor_add_child_supervisor_with_init(
                    parent,
                    child,
                    nested_child_supervisor_init
                ),
                0,
            );

            let mut sibling_state: i32 = 42;
            let sibling_spec = HewChildSpec {
                name: ptr::null::<c_char>(),
                init_state: (&raw mut sibling_state).cast(),
                init_state_size: std::mem::size_of::<i32>(),
                dispatch: Some(sibling_dispatch),
                restart_policy: RESTART_PERMANENT,
                mailbox_capacity: -1,
                overflow: OVERFLOW_DROP_NEW,
                coalesce_match_fn: None,
                coalesce_fallback: OVERFLOW_DROP_NEW,
                message_drop_fn: None,
                sys_dispatch: None,
                cycle_capable: 0,
                lifecycle_fn: None,
                init_fn: None,
                config: std::ptr::null_mut(),
                config_size: 0,
            };
            assert_eq!(
                hew_supervisor_add_child_spec(parent, &raw const sibling_spec),
                0,
                "parent should add a healthy sibling actor",
            );
            assert_eq!(hew_supervisor_start(parent), 0);

            let first_actor = hew_supervisor_get_child(child, 0);
            assert!(
                !first_actor.is_null(),
                "nested child actor should be spawned"
            );

            let before = *NESTED_DISPATCH_COUNT.0.lock().unwrap();
            hew_actor_send(first_actor, 1, ptr::null_mut(), 0);
            let observed = wait_for_count(&NESTED_DISPATCH_COUNT, before + 1);
            assert!(
                observed > before,
                "nested actor should process messages before crashing \
                 (before={before}, observed={observed} after {DISPATCH_WAIT_TIMEOUT:?})",
            );

            let first_actor_id = (*first_actor).id;
            hew_actor_trap(first_actor, 1);

            // 30s: this wait twice missed a 10s budget on loaded hosted
            // Windows runners (0.21s isolated — the bound is contention
            // headroom, not expected duration).
            let count = test_wait_for_restart(child, 1, 30_000);
            assert!(
                count >= 1,
                "child supervisor should restart nested actor once"
            );
            assert_eq!(hew_supervisor_is_running(child), 1);

            let restarted_actor = hew_supervisor_get_child(child, 0);
            assert!(
                !restarted_actor.is_null(),
                "child supervisor should replace crashed actor"
            );
            assert_ne!(
                (*restarted_actor).id,
                first_actor_id,
                "first crash should restart the nested actor in-place",
            );

            hew_actor_trap(restarted_actor, 1);

            // 30s: same contention headroom as the child wait above.
            let count = test_wait_for_restart(parent, 1, 30_000);
            assert!(
                count >= 1,
                "parent should observe child supervisor escalation"
            );
            assert_eq!(
                hew_supervisor_is_running(parent),
                1,
                "parent should remain running and recover the nested subtree",
            );
            assert_eq!(
                NESTED_INIT_CALLS.load(Ordering::SeqCst),
                2,
                "parent should call init_fn to replace the exhausted child supervisor",
            );

            let restarted_child = hew_supervisor_get_child_supervisor(parent, 0);
            assert!(
                !restarted_child.is_null(),
                "parent should expose a replacement child supervisor",
            );
            // A pointer comparison is not a valid identity oracle here: the
            // exhausted child supervisor's allocation is freed off-thread
            // before the replacement is created, and an allocator (observed
            // on Windows and macOS) can hand the freed block straight back
            // out, giving the replacement the same address as the original.
            // Compare against `child_id`, captured while the original `child`
            // pointer was still live — re-dereferencing `child` here would be
            // a use-after-free that can alias the replacement's reused
            // address and silently read the new incarnation's own identity.
            assert_ne!(
                hew_supervisor_direct_id(restarted_child),
                child_id,
                "parent should replace the exhausted child supervisor instance",
            );
            assert_eq!(hew_supervisor_is_running(restarted_child), 1);

            let recovered_actor = hew_supervisor_get_child(restarted_child, 0);
            assert!(
                !recovered_actor.is_null(),
                "replacement child supervisor should recreate its actor subtree",
            );

            let before = *NESTED_DISPATCH_COUNT.0.lock().unwrap();
            hew_actor_send(recovered_actor, 1, ptr::null_mut(), 0);
            let observed = wait_for_count(&NESTED_DISPATCH_COUNT, before + 1);
            assert!(
                observed > before,
                "replacement nested actor should continue processing messages \
                 (before={before}, observed={observed} after {DISPATCH_WAIT_TIMEOUT:?})",
            );

            let sibling = hew_supervisor_get_child(parent, 0);
            assert!(
                !sibling.is_null(),
                "healthy sibling actor should remain available after child supervisor recovery",
            );
            let before = *SIBLING_DISPATCH_COUNT.0.lock().unwrap();
            hew_actor_send(sibling, 1, ptr::null_mut(), 0);
            let observed = wait_for_count(&SIBLING_DISPATCH_COUNT, before + 1);
            assert!(
                observed > before,
                "healthy sibling actor should still process messages after nested recovery \
                 (before={before}, observed={observed} after {DISPATCH_WAIT_TIMEOUT:?})",
            );

            hew_supervisor_stop(parent);
        }
    }
}

// ═══════════════════════════════════════════════════════════════════════
// Circuit breaker tests
// ═══════════════════════════════════════════════════════════════════════

mod circuit_breaker_tests {
    use super::*;
    use hew_runtime::supervisor::{
        hew_supervisor_add_child_spec, hew_supervisor_get_child_circuit_state, hew_supervisor_new,
        hew_supervisor_set_circuit_breaker, hew_supervisor_start, hew_supervisor_stop,
        HewChildSpec, HEW_CIRCUIT_BREAKER_CLOSED, HEW_CIRCUIT_BREAKER_HALF_OPEN,
        HEW_CIRCUIT_BREAKER_OPEN,
    };

    const STRATEGY_ONE_FOR_ONE: i32 = 0;
    const RESTART_PERMANENT: i32 = 0;
    const OVERFLOW_DROP_NEW: i32 = 1;

    unsafe extern "C-unwind" fn noop_dispatch(
        _ctx: *mut hew_runtime::execution_context::HewExecutionContext,
        _state: *mut c_void,
        _msg_type: i32,
        _data: *mut c_void,
        _data_size: usize,
        _borrow_mode: i32,
    ) -> *mut c_void {
        std::ptr::null_mut()
    }

    #[test]
    fn circuit_breaker_configuration_and_state() {
        assert_eq!(
            (
                HEW_CIRCUIT_BREAKER_CLOSED,
                HEW_CIRCUIT_BREAKER_OPEN,
                HEW_CIRCUIT_BREAKER_HALF_OPEN,
            ),
            (0, 1, 2),
            "circuit breaker C ABI constants must stay stable"
        );
        ensure_scheduler();

        unsafe {
            let sup = hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 5, 60);
            assert!(!sup.is_null());

            // Add a child
            let mut state: i32 = 0;
            let name = CString::new("test-child").unwrap();
            let child_spec = HewChildSpec {
                name: name.as_ptr(),
                init_state: (&raw mut state).cast(),
                init_state_size: size_of::<i32>(),
                dispatch: Some(noop_dispatch),
                restart_policy: RESTART_PERMANENT,
                mailbox_capacity: -1,
                overflow: OVERFLOW_DROP_NEW,
                coalesce_match_fn: None,
                coalesce_fallback: OVERFLOW_DROP_NEW,
                message_drop_fn: None,
                sys_dispatch: None,
                cycle_capable: 0,
                lifecycle_fn: None,
                init_fn: None,
                config: std::ptr::null_mut(),
                config_size: 0,
            };
            assert_eq!(hew_supervisor_add_child_spec(sup, &raw const child_spec), 0);
            assert_eq!(hew_supervisor_start(sup), 0);

            // Initially, circuit should be closed
            assert_eq!(
                hew_supervisor_get_child_circuit_state(sup, 0),
                HEW_CIRCUIT_BREAKER_CLOSED
            );

            // Configure circuit breaker: max 2 crashes in 10 seconds, 5 second cooldown
            assert_eq!(hew_supervisor_set_circuit_breaker(sup, 0, 2, 10, 5), 0);

            // State should still be closed
            assert_eq!(
                hew_supervisor_get_child_circuit_state(sup, 0),
                HEW_CIRCUIT_BREAKER_CLOSED
            );

            // Test invalid child index
            assert_eq!(hew_supervisor_set_circuit_breaker(sup, 99, 2, 10, 5), -1);
            assert_eq!(hew_supervisor_get_child_circuit_state(sup, 99), -1);

            hew_supervisor_stop(sup);
        }
    }
}

mod dynamic_supervision_tests {
    use hew_runtime::supervisor::{
        hew_supervisor_add_child_dynamic, hew_supervisor_child_count, hew_supervisor_get_child,
        hew_supervisor_new, hew_supervisor_remove_child, hew_supervisor_stop, HewChildSpec,
    };
    use std::ffi::c_void;

    const STRATEGY_ONE_FOR_ONE: i32 = 0;
    const RESTART_PERMANENT: i32 = 0;
    const OVERFLOW_DROP_NEW: i32 = 1;

    unsafe extern "C-unwind" fn noop_dispatch(
        _ctx: *mut hew_runtime::execution_context::HewExecutionContext,
        _state: *mut c_void,
        _msg_type: i32,
        _data: *mut c_void,
        _data_size: usize,
        _borrow_mode: i32,
    ) -> *mut c_void {
        std::ptr::null_mut()
    }

    /// Supervisor allocation/stop records its self-actor in the runtime-owned
    /// live-actor registry, which resolves through `rt_current()` and fails
    /// closed when no runtime is installed. `hew_sched_init` installs the
    /// idempotent process-wide default runtime.
    fn ensure_runtime() {
        hew_runtime::scheduler::hew_sched_init();
    }

    #[test]
    fn add_child_dynamic_returns_index() {
        ensure_runtime();
        unsafe {
            let sup = hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 5, 60);
            assert!(!sup.is_null());

            let spec = HewChildSpec {
                name: std::ptr::null_mut(),
                init_state: std::ptr::null_mut(),
                init_state_size: 0,
                dispatch: Some(noop_dispatch),
                restart_policy: RESTART_PERMANENT,
                mailbox_capacity: 16,
                overflow: OVERFLOW_DROP_NEW,
                coalesce_match_fn: None,
                coalesce_fallback: OVERFLOW_DROP_NEW,
                message_drop_fn: None,
                sys_dispatch: None,
                cycle_capable: 0,
                lifecycle_fn: None,
                init_fn: None,
                config: std::ptr::null_mut(),
                config_size: 0,
            };

            // Not started yet, so child won't be spawned but slot is allocated.
            let idx = hew_supervisor_add_child_dynamic(sup, &raw const spec);
            assert_eq!(idx, 0);

            let idx2 = hew_supervisor_add_child_dynamic(sup, &raw const spec);
            assert_eq!(idx2, 1);

            assert_eq!(hew_supervisor_child_count(sup), 2);
            hew_supervisor_stop(sup);
        }
    }

    #[test]
    fn remove_child_shrinks_count() {
        ensure_runtime();
        unsafe {
            let sup = hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 5, 60);
            assert!(!sup.is_null());

            let spec = HewChildSpec {
                name: std::ptr::null_mut(),
                init_state: std::ptr::null_mut(),
                init_state_size: 0,
                dispatch: Some(noop_dispatch),
                restart_policy: RESTART_PERMANENT,
                mailbox_capacity: 16,
                overflow: OVERFLOW_DROP_NEW,
                coalesce_match_fn: None,
                coalesce_fallback: OVERFLOW_DROP_NEW,
                message_drop_fn: None,
                sys_dispatch: None,
                cycle_capable: 0,
                lifecycle_fn: None,
                init_fn: None,
                config: std::ptr::null_mut(),
                config_size: 0,
            };

            hew_supervisor_add_child_dynamic(sup, &raw const spec);
            hew_supervisor_add_child_dynamic(sup, &raw const spec);
            assert_eq!(hew_supervisor_child_count(sup), 2);

            let rc = hew_supervisor_remove_child(sup, 0);
            assert_eq!(rc, 0);
            assert_eq!(hew_supervisor_child_count(sup), 1);

            hew_supervisor_stop(sup);
        }
    }

    #[test]
    fn remove_child_invalid_index_returns_error() {
        ensure_runtime();
        unsafe {
            let sup = hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 5, 60);
            assert!(!sup.is_null());

            assert_eq!(hew_supervisor_remove_child(sup, 0), -1); // no children
            assert_eq!(hew_supervisor_remove_child(sup, -1), -1); // negative
            assert_eq!(hew_supervisor_remove_child(std::ptr::null_mut(), 0), -1);

            hew_supervisor_stop(sup);
        }
    }

    #[test]
    fn no_fixed_child_limit() {
        ensure_runtime();
        unsafe {
            let sup = hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 5, 60);
            assert!(!sup.is_null());

            let spec = HewChildSpec {
                name: std::ptr::null_mut(),
                init_state: std::ptr::null_mut(),
                init_state_size: 0,
                dispatch: Some(noop_dispatch),
                restart_policy: RESTART_PERMANENT,
                mailbox_capacity: 16,
                overflow: OVERFLOW_DROP_NEW,
                coalesce_match_fn: None,
                coalesce_fallback: OVERFLOW_DROP_NEW,
                message_drop_fn: None,
                sys_dispatch: None,
                cycle_capable: 0,
                lifecycle_fn: None,
                init_fn: None,
                config: std::ptr::null_mut(),
                config_size: 0,
            };

            // Add more than the old SUP_MAX_CHILDREN (64) limit.
            for i in 0..100 {
                let idx = hew_supervisor_add_child_dynamic(sup, &raw const spec);
                assert_eq!(idx, i);
            }
            assert_eq!(hew_supervisor_child_count(sup), 100);

            hew_supervisor_stop(sup);
        }
    }

    #[test]
    fn get_child_after_remove() {
        ensure_runtime();
        unsafe {
            let sup = hew_supervisor_new(STRATEGY_ONE_FOR_ONE, 5, 60);
            assert!(!sup.is_null());

            let spec = HewChildSpec {
                name: std::ptr::null_mut(),
                init_state: std::ptr::null_mut(),
                init_state_size: 0,
                dispatch: Some(noop_dispatch),
                restart_policy: RESTART_PERMANENT,
                mailbox_capacity: 16,
                overflow: OVERFLOW_DROP_NEW,
                coalesce_match_fn: None,
                coalesce_fallback: OVERFLOW_DROP_NEW,
                message_drop_fn: None,
                sys_dispatch: None,
                cycle_capable: 0,
                lifecycle_fn: None,
                init_fn: None,
                config: std::ptr::null_mut(),
                config_size: 0,
            };

            hew_supervisor_add_child_dynamic(sup, &raw const spec);
            hew_supervisor_add_child_dynamic(sup, &raw const spec);

            // Remove first child (swap-removes with last).
            hew_supervisor_remove_child(sup, 0);

            // After swap-remove, index 0 now has what was index 1.
            // Index 1 is out of range.
            assert!(hew_supervisor_get_child(sup, 1).is_null());

            hew_supervisor_stop(sup);
        }
    }
}
