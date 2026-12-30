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
    clippy::cast_possible_wrap,
    clippy::cast_ptr_alignment,
    reason = "FFI tests use deliberate casts between pointer and integer types"
)]

use std::ffi::{c_char, c_void, CStr};
use std::ptr;
use std::sync::{Condvar, Mutex};
use std::time::{Duration, Instant};

// Re-export the C ABI functions under test.
use hew_cabi::string::{string_as_str, string_from_str, string_release, HewString};
use hew_runtime::actor::{hew_actor_free, hew_actor_send, hew_actor_spawn};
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
    hew_vec_clone, hew_vec_contains_str, hew_vec_free, hew_vec_get_str, hew_vec_len,
    hew_vec_new_str, hew_vec_new_with_layout, hew_vec_push_layout, hew_vec_swap, HewTypeLayout,
    HewTypeOwnershipKind,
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
/// `-> string` C-ABI producers return a header-aware allocation (data pointer
/// = `base+16`), which must go through `hew_string_drop`; `buf_free` would
/// misread the header and corrupt the heap. Sized-block payloads (e.g.
/// `hew_reply_wait` results) use `buf_free` instead.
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
    // Spawning records the actor in the live-actor registry, so a runtime
    // must be installed even though nothing is dispatched.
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

        assert_eq!(hew_actor_free(actor), 0);
    }
}

#[test]
fn actor_spawn_null_state() {
    // Spawn/free touch the live-actor registry, so a runtime must be installed.
    ensure_scheduler();
    unsafe {
        let actor = hew_actor_spawn(ptr::null_mut(), 0, Some(test_dispatch));
        assert!(!actor.is_null());
        assert!((*actor).state.is_null());
        assert_eq!(hew_actor_free(actor), 0);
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

        assert_eq!(hew_actor_free(actor), 0);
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

        for i in 0..10 {
            let val: i32 = i;
            hew_actor_send(
                actor,
                0,
                (&raw const val).cast_mut().cast(),
                size_of::<i32>(),
            );
        }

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

        assert_eq!(hew_actor_free(actor), 0);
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

        assert_eq!(hew_actor_free(actor), 0);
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
    fn vec_clone_contracts() {
        unsafe { assert!(hew_vec_clone(ptr::null()).is_null()) };
    }

    #[test]
    fn vec_contains_contracts() {
        unsafe {
            let v = hew_vec_new_str();
            assert_eq!(hew_vec_contains_str(v, ptr::null()), 0);
            hew_vec_free(v);
        }
    }

    #[test]
    fn vec_swap_contracts() {
        unsafe { hew_vec_swap(ptr::null_mut(), 0, 1) };
    }
}

#[cfg(not(target_arch = "wasm32"))]
mod vec_properties {
    use super::{cstr, read_str_and_drop};
    use hew_runtime::release_walker::hew_release_sync;
    use hew_runtime::vec::*;
    use proptest::prelude::*;

    #[derive(Clone, Copy, Debug)]
    enum Op {
        Push,
        Set,
        Pop,
        Clone,
        Swap,
        Truncate,
        Clear,
        Contains,
    }

    fn operations() -> impl Strategy<Value = Vec<(bool, Op, u8, u8)>> {
        use Op::*;
        let op = prop_oneof![
            3 => Just(Push), 2 => Just(Set), 1 => Just(Pop), 2 => Just(Clone),
            1 => Just(Swap), 1 => Just(Truncate), 1 => Just(Clear), 1 => Just(Contains),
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
            // SAFETY: each owner holds one independent backing interest.
            unsafe { hew_vec_free(self.0) }
        }
    }

    unsafe fn push(v: &mut *mut HewVec, s: &str) {
        unsafe { hew_vec_push_str(v, cstr(s).as_ptr()) }
    }

    fn check(v: *mut HewVec, model: &[String]) {
        unsafe {
            assert_eq!(hew_vec_len(v), model.len() as i64);
            for (i, value) in model.iter().enumerate() {
                assert_eq!(
                    &read_str_and_drop(hew_vec_get_str(v, i as i64)),
                    value,
                    "element {i}"
                );
            }
        }
    }

    // The string entry points the standard library calls, against a Rust model.
    fn exercise(values: &[String], initial_len: usize, steps: &[(bool, Op, u8, u8)]) {
        unsafe {
            let mut original = Owner::new(hew_vec_new_str());
            check(original.0, &[]);
            let initial: Vec<_> = values.iter().cycle().take(initial_len).cloned().collect();
            for value in &initial {
                push(&mut original.0, value);
            }
            let copy = Owner::new(hew_vec_clone(original.0));
            let mut owners = [original, copy];
            let mut models = [initial.clone(), initial];
            // Always mutate the clone while the original is live, even in a one-step history.
            hew_vec_set_str(&raw mut owners[1].0, 0, cstr(&values[1]).as_ptr());
            models[1][0].clone_from(&values[1]);
            check(owners[0].0, &models[0]);
            check(owners[1].0, &models[1]);

            for &(side, op, a, b) in steps {
                let side = usize::from(side);
                let other = 1 - side;
                let mut v = owners[side].0;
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
                        push(&mut v, value);
                        model.push(value.clone());
                    }
                    Op::Set if len > 0 => {
                        hew_vec_set_str(&raw mut v, i as i64, cstr(value).as_ptr());
                        model[i].clone_from(value);
                    }
                    Op::Pop => {
                        let popped =
                            (len > 0).then(|| read_str_and_drop(hew_vec_pop_str(&raw mut v)));
                        assert_eq!(popped, model.pop());
                    }
                    Op::Clone => {
                        owners[other] = Owner::new(hew_vec_clone(v));
                        peer.clone_from(model);
                    }
                    Op::Swap if len > 0 => {
                        let j = usize::from(b) % len;
                        hew_vec_swap(&raw mut v, i as i64, j as i64);
                        model.swap(i, j);
                    }
                    Op::Truncate => {
                        let n = usize::from(a) % (len + 2);
                        hew_release_sync(hew_vec_truncate_release(&raw mut v, n as i64));
                        model.truncate(n);
                    }
                    Op::Clear => {
                        hew_vec_clear(&raw mut v);
                        model.clear();
                    }
                    Op::Contains => {
                        assert_eq!(
                            hew_vec_contains_str(v, cstr(value).as_ptr()),
                            i32::from(model.contains(value))
                        );
                    }
                    Op::Set | Op::Swap => {}
                }
                owners[side].0 = v;
                for (owner, expected) in owners.iter().zip(&models) {
                    check(owner.0, expected);
                }
            }
            let [source, survivor] = owners;
            drop(source);
            check(survivor.0, &models[1]);
        }
    }

    proptest! {
        #![proptest_config(ProptestConfig::with_cases(48))]
        #[test]
        fn string_vec_histories_match_rust(
            words in prop::collection::vec(any::<u64>(), 2..10),
            initial_len in 1usize..12,
            steps in operations(),
        ) {
            let strings: Vec<_> = words.iter().map(|v| format!("é{v}")).collect();
            exercise(&strings, initial_len, &steps);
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
            // The layout is copied into the vec's inline storage, so compare
            // values rather than addresses.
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
    #[cfg(not(target_arch = "wasm32"))]
    fn vec_fail_closed_aborts_on_invalid_contracts() {
        let cases = [(
            "layout_managed_push",
            "HewTypeLayout LayoutManaged requires HewValueLayout thunks",
        )];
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
        let managed_layout = HewTypeLayout {
            size: core::mem::size_of::<Point>(),
            align: core::mem::align_of::<Point>(),
            ownership_kind: HewTypeOwnershipKind::LayoutManaged,
        };
        let needle = Point { x: 1, y: 2, z: 3 };
        unsafe {
            if case == "layout_managed_push" {
                let mut v = hew_vec_new_with_layout(&raw const managed_layout);
                hew_vec_push_layout(
                    &raw mut v,
                    (&raw const needle).cast(),
                    &raw const managed_layout,
                );
            }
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

            assert_eq!(hew_file_write(c_path.as_ptr(), content.as_ptr()), 0);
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
            assert_eq!(hew_file_write(c_path.as_ptr(), content.as_ptr()), 0);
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

// ── Rc ───────────────────────────────────────────────────────────

mod rc_tests {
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
                    release_flags: 0,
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
                    release_flags: 0,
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
                    release_flags: 0,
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
