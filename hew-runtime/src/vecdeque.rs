//! Hew runtime: double-ended queue (deque) for user programmes.
//!
//! Provides a `VecDeque<i64>` behind an opaque pointer, exposed via
//! `#[no_mangle] extern "C"` functions so compiled Hew code can create
//! and manipulate deques through the `std::deque` module.

use crate::internal::types::HEW_TRAP_INDEX_OUT_OF_BOUNDS;
use crate::trap_code::{runtime_bounds_trap, write_stderr};
use std::collections::VecDeque;

/// Opaque handle to a `VecDeque<i64>`.
#[derive(Debug)]
pub struct HewDeque {
    inner: VecDeque<i64>,
    /// The ring's retained capacity, charged to the actor that grew it.
    charge: crate::owned_value_budget::ForeignCharge,
}

/// The ring capacity after a push: doubling from four slots, as `Vec` grows.
const fn grown_capacity(len: usize, capacity: usize) -> usize {
    if len < capacity {
        capacity
    } else if capacity < 4 {
        4
    } else {
        capacity * 2
    }
}

impl HewDeque {
    /// Charge the ring's growth, then push. A refusal leaves it unchanged.
    fn push(&mut self, value: i64, front: bool) -> i32 {
        let capacity = grown_capacity(self.inner.len(), self.inner.capacity());
        if capacity != self.inner.capacity() {
            let bytes = (capacity as u64).saturating_mul(8);
            let identity = core::ptr::from_ref(self) as usize;
            if self.charge.resize(identity, bytes).is_err() {
                return hew_cabi::managed::HEAP_EXCEEDED;
            }
            self.inner.reserve_exact(capacity - self.inner.len());
        }
        if front {
            self.inner.push_front(value);
        } else {
            self.inner.push_back(value);
        }
        0
    }
}

/// Emit a deque empty-pop diagnostic and route through the trap seam.
///
/// # Safety
///
/// Call only from a fail-closed deque empty-pop path.
unsafe fn deque_bounds_trap(message: &str) -> ! {
    // SAFETY: writing the diagnostic and trapping is the terminal failure path.
    unsafe {
        write_stderr(message.as_bytes());
        runtime_bounds_trap(HEW_TRAP_INDEX_OUT_OF_BOUNDS);
    }
}

// ── Constructor ─────────────────────────────────────────────────────────

/// Create a new, empty deque.
///
/// # Safety
///
/// The returned pointer must be freed with [`hew_deque_free`].
#[no_mangle]
pub extern "C" fn hew_deque_new() -> *mut HewDeque {
    Box::into_raw(Box::new(HewDeque {
        inner: VecDeque::new(),
        charge: crate::owned_value_budget::ForeignCharge::default(),
    }))
}

// ── Push ────────────────────────────────────────────────────────────────

/// Push a value onto the front of the deque, charging any growth of its ring
/// to the running actor's budget first. Returns `HEAP_EXCEEDED`, leaving the
/// deque unchanged, when the actor cannot hold the larger ring.
///
/// # Safety
///
/// `dq` must be a valid pointer returned by [`hew_deque_new`].
#[no_mangle]
pub unsafe extern "C" fn hew_deque_push_front_checked(dq: *mut HewDeque, value: i64) -> i32 {
    cabi_guard!(dq.is_null(), 0);
    // SAFETY: Caller guarantees `dq` is valid.
    unsafe { &mut *dq }.push(value, true)
}

/// Push a value onto the back of the deque; see
/// [`hew_deque_push_front_checked`].
///
/// # Safety
///
/// `dq` must be a valid pointer returned by [`hew_deque_new`].
#[no_mangle]
pub unsafe extern "C" fn hew_deque_push_back_checked(dq: *mut HewDeque, value: i64) -> i32 {
    cabi_guard!(dq.is_null(), 0);
    // SAFETY: Caller guarantees `dq` is valid.
    unsafe { &mut *dq }.push(value, false)
}

// ── Pop ─────────────────────────────────────────────────────────────────

/// Remove and return the front element.
///
/// Traps via [`deque_bounds_trap`] when the deque is empty (spec
/// `pop_front() -> i64`: no `Option`, so the empty case fails closed like
/// `Vec.pop()`/`bytes.pop()`).
///
/// # Safety
///
/// `dq` must be a valid pointer returned by [`hew_deque_new`].
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_deque_pop_front(dq: *mut HewDeque) -> i64 {
    if dq.is_null() {
        return 0;
    }
    // SAFETY: Caller guarantees `dq` is valid.
    match unsafe { &mut *dq }.inner.pop_front() {
        Some(value) => value,
        // SAFETY: this is the terminal empty-pop path.
        None => unsafe { deque_bounds_trap("PANIC: Deque.pop_front() on an empty deque\n") },
    }
}

/// Remove and return the back element.
///
/// Traps via [`deque_bounds_trap`] when the deque is empty (spec
/// `pop_back() -> i64`: no `Option`, so the empty case fails closed like
/// `Vec.pop()`/`bytes.pop()`).
///
/// # Safety
///
/// `dq` must be a valid pointer returned by [`hew_deque_new`].
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_deque_pop_back(dq: *mut HewDeque) -> i64 {
    if dq.is_null() {
        return 0;
    }
    // SAFETY: Caller guarantees `dq` is valid.
    match unsafe { &mut *dq }.inner.pop_back() {
        Some(value) => value,
        // SAFETY: this is the terminal empty-pop path.
        None => unsafe { deque_bounds_trap("PANIC: Deque.pop_back() on an empty deque\n") },
    }
}

// ── Query ───────────────────────────────────────────────────────────────

/// Return the number of elements in the deque.
///
/// # Safety
///
/// `dq` must be a valid pointer returned by [`hew_deque_new`].
#[no_mangle]
#[expect(
    clippy::cast_possible_wrap,
    reason = "VecDeque length is bounded in practice"
)]
pub unsafe extern "C" fn hew_deque_len(dq: *const HewDeque) -> i64 {
    if dq.is_null() {
        return 0;
    }
    // SAFETY: Caller guarantees `dq` is valid.
    unsafe { &*dq }.inner.len() as i64
}

/// Return `true` if the deque is empty.
///
/// # Safety
///
/// `dq` must be a valid pointer returned by [`hew_deque_new`].
#[no_mangle]
pub unsafe extern "C" fn hew_deque_is_empty(dq: *const HewDeque) -> bool {
    if dq.is_null() {
        return true;
    }
    // SAFETY: Caller guarantees `dq` is valid.
    unsafe { &*dq }.inner.is_empty()
}

// ── Cleanup ─────────────────────────────────────────────────────────────

/// Free a deque.
///
/// # Safety
///
/// `dq` must have been returned by [`hew_deque_new`] and must not be
/// used after this call.
#[no_mangle]
pub unsafe extern "C" fn hew_deque_free(dq: *mut HewDeque) {
    if dq.is_null() {
        return;
    }
    // SAFETY: Caller guarantees `dq` was Box-allocated and is exclusively owned.
    let mut deque = unsafe { Box::from_raw(dq) };
    deque.charge.release(dq as usize);
}

// ── Tests ───────────────────────────────────────────────────────────────

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn create_and_free() {
        let dq = hew_deque_new();
        assert!(!dq.is_null());
        // SAFETY: `dq` was just created above.
        unsafe {
            assert!(hew_deque_is_empty(dq));
            assert_eq!(hew_deque_len(dq), 0);
            hew_deque_free(dq);
        }
    }

    #[test]
    fn push_back_pop_front_fifo() {
        let dq = hew_deque_new();
        // SAFETY: `dq` was just created above.
        unsafe {
            hew_deque_push_back_checked(dq, 10);
            hew_deque_push_back_checked(dq, 20);
            hew_deque_push_back_checked(dq, 30);
            assert_eq!(hew_deque_len(dq), 3);
            assert_eq!(hew_deque_pop_front(dq), 10);
            assert_eq!(hew_deque_pop_front(dq), 20);
            assert_eq!(hew_deque_pop_front(dq), 30);
            assert!(hew_deque_is_empty(dq));
            hew_deque_free(dq);
        }
    }

    #[test]
    fn push_front_pop_back_fifo() {
        let dq = hew_deque_new();
        // SAFETY: `dq` was just created above.
        unsafe {
            hew_deque_push_front_checked(dq, 1);
            hew_deque_push_front_checked(dq, 2);
            hew_deque_push_front_checked(dq, 3);
            assert_eq!(hew_deque_pop_back(dq), 1);
            assert_eq!(hew_deque_pop_back(dq), 2);
            assert_eq!(hew_deque_pop_back(dq), 3);
            hew_deque_free(dq);
        }
    }

    #[test]
    fn push_front_pop_front_lifo() {
        let dq = hew_deque_new();
        // SAFETY: `dq` was just created above.
        unsafe {
            hew_deque_push_front_checked(dq, 100);
            hew_deque_push_front_checked(dq, 200);
            assert_eq!(hew_deque_pop_front(dq), 200);
            assert_eq!(hew_deque_pop_front(dq), 100);
            hew_deque_free(dq);
        }
    }

    #[cfg(not(target_arch = "wasm32"))]
    fn run_deque_death_helper(helper: &str) -> std::process::Output {
        std::process::Command::new(std::env::current_exe().unwrap())
            .args(["--exact", "--nocapture", helper])
            .env("RUST_TEST_THREADS", "1")
            .env("HEW_DEATH_TEST", helper)
            .output()
            .unwrap()
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    #[cfg_attr(
        miri,
        ignore = "spawns a subprocess to observe the trap exit; Miri cannot posix_spawn"
    )]
    fn test_deque_pop_front_empty_traps_main_context() {
        let output = run_deque_death_helper("vecdeque::tests::_helper_deque_pop_front_empty");
        assert_eq!(
            output.status.code(),
            Some(1),
            "empty Deque.pop_front() must exit 1 without actor context"
        );
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            stderr.contains("PANIC: Deque.pop_front() on an empty deque"),
            "empty Deque.pop_front() must report the operation; got: {stderr}"
        );
        assert!(
            stderr.contains("hew: failure: IndexOutOfBounds (205)"),
            "empty Deque.pop_front() must route through the trap code; got: {stderr}"
        );
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    fn _helper_deque_pop_front_empty() {
        if std::env::var("HEW_DEATH_TEST").map_or(true, |value| {
            value != "vecdeque::tests::_helper_deque_pop_front_empty"
        }) {
            return;
        }
        // SAFETY: FFI calls use a valid deque; the pop is intentionally empty.
        unsafe {
            let dq = hew_deque_new();
            let _ = hew_deque_pop_front(dq);
        }
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    #[cfg_attr(
        miri,
        ignore = "spawns a subprocess to observe the trap exit; Miri cannot posix_spawn"
    )]
    fn test_deque_pop_back_empty_traps_main_context() {
        let output = run_deque_death_helper("vecdeque::tests::_helper_deque_pop_back_empty");
        assert_eq!(
            output.status.code(),
            Some(1),
            "empty Deque.pop_back() must exit 1 without actor context"
        );
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            stderr.contains("PANIC: Deque.pop_back() on an empty deque"),
            "empty Deque.pop_back() must report the operation; got: {stderr}"
        );
        assert!(
            stderr.contains("hew: failure: IndexOutOfBounds (205)"),
            "empty Deque.pop_back() must route through the trap code; got: {stderr}"
        );
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    fn _helper_deque_pop_back_empty() {
        if std::env::var("HEW_DEATH_TEST").map_or(true, |value| {
            value != "vecdeque::tests::_helper_deque_pop_back_empty"
        }) {
            return;
        }
        // SAFETY: FFI calls use a valid deque; the pop is intentionally empty.
        unsafe {
            let dq = hew_deque_new();
            let _ = hew_deque_pop_back(dq);
        }
    }

    #[test]
    fn mixed_operations() {
        let dq = hew_deque_new();
        // SAFETY: `dq` was just created above.
        unsafe {
            hew_deque_push_back_checked(dq, 1);
            hew_deque_push_front_checked(dq, 2);
            hew_deque_push_back_checked(dq, 3);
            // deque: [2, 1, 3]
            assert_eq!(hew_deque_len(dq), 3);
            assert_eq!(hew_deque_pop_front(dq), 2);
            assert_eq!(hew_deque_pop_back(dq), 3);
            assert_eq!(hew_deque_pop_front(dq), 1);
            let empty = hew_deque_is_empty(dq);
            assert!(empty);
            hew_deque_free(dq);
        }
    }

    #[test]
    fn null_pointer_safety() {
        // SAFETY: testing null-safety of all deque functions.
        unsafe {
            assert_eq!(hew_deque_push_front_checked(std::ptr::null_mut(), 1), 0);
            assert_eq!(hew_deque_push_back_checked(std::ptr::null_mut(), 1), 0);
            assert_eq!(hew_deque_pop_front(std::ptr::null_mut()), 0);
            assert_eq!(hew_deque_pop_back(std::ptr::null_mut()), 0);
            assert_eq!(hew_deque_len(std::ptr::null()), 0);
            assert!(hew_deque_is_empty(std::ptr::null()));
            hew_deque_free(std::ptr::null_mut());
        }
    }

    #[test]
    fn len_tracks_operations() {
        let dq = hew_deque_new();
        // SAFETY: `dq` was just created above.
        unsafe {
            assert_eq!(hew_deque_len(dq), 0);
            hew_deque_push_back_checked(dq, 10);
            assert_eq!(hew_deque_len(dq), 1);
            hew_deque_push_front_checked(dq, 20);
            assert_eq!(hew_deque_len(dq), 2);
            hew_deque_pop_front(dq);
            assert_eq!(hew_deque_len(dq), 1);
            hew_deque_pop_back(dq);
            assert_eq!(hew_deque_len(dq), 0);
            hew_deque_free(dq);
        }
    }

    #[test]
    fn a_bounded_actor_pays_for_the_ring_it_grows() {
        use crate::owned_value_budget::{with_value_owner, ValueOwner};
        let owner = ValueOwner::new(Some(64));
        let dq = hew_deque_new();
        with_value_owner(&Some(owner.clone()), || {
            // SAFETY: `dq` was just created above.
            unsafe {
                for value in 0..8 {
                    assert_eq!(hew_deque_push_back_checked(dq, value), 0);
                }
                assert_eq!(owner.live_bytes(), 64, "eight slots fill the budget");
                assert_eq!(
                    hew_deque_push_front_checked(dq, 8),
                    hew_cabi::managed::HEAP_EXCEEDED
                );
                assert_eq!(hew_deque_len(dq), 8, "a refused push changes nothing");
            }
        });
        // SAFETY: `dq` is live and freed once.
        unsafe { hew_deque_free(dq) };
        assert_eq!(owner.live_bytes(), 0);
    }
}
