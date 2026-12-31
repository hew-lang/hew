//! Hew runtime: auto-injected mutex substrate.
//!
//! The compiler emits the four `hew_auto_mutex_*` FFI symbols defined
//! in this module when it auto-injects a lock around a `BorrowMut`
//! capture that crosses a suspend point in a non-`Sync` context. There
//! is **no user-visible** Hew `Mutex<T>` type or `lock { ... }` block —
//! the compiler emits these symbols.
//!
//! ## ABI
//!
//! All four symbols are stable-ABI C entries:
//!
//! ```text
//!   hew_auto_mutex_alloc()                    -> *mut HewAutoMutex
//!   hew_auto_mutex_lock  (mtx: *mut HewAutoMutex) -> ()
//!   hew_auto_mutex_unlock(mtx: *mut HewAutoMutex) -> ()
//!   hew_auto_mutex_free  (mtx: *mut HewAutoMutex) -> ()
//! ```
//!
//! `HewAutoMutex` is **opaque** to the compiler: codegen treats every
//! handle as a single pointer-sized slot in the closure-env tail (see
//! `hew-mir::closure_env::ClosureEnvLayout::lock_slot_for`).
//!
//! ## Bracket semantics (per-access bracketing)
//!
//! The compiler emits `lock` immediately BEFORE each cross-suspend
//! access of the shared capture and `unlock` immediately AFTER the
//! access completes. The suspend itself happens **outside** the lock
//! window — releasing the classic async-mutex deadlock. The runtime
//! does not enforce this discipline; it is the compiler's contract.
//!
//! ## Lifetime symmetry
//!
//! Every `_alloc` must be paired with exactly one `_free`. The closure-
//! env (or generator-state) constructor calls `_alloc` once per
//! populated lock slot at env materialization; the env destructor
//! calls `_free` once per slot at scope exit. RAII drop fires
//! `_unlock` on cancel mid-bracket via the standard `DropKind::Resource`
//! LIFO chain (auto-lock release runs in the same drop stream as
//! resource close, ordered AFTER the close per the release-before-free invariant).
//!
//! ## WASM parity
//!
//! Both the native and WASM schedulers land here. On native, the backing
//! primitive is a non-poisoning lock (`InlineMutex<bool>` + `InlineCondvar`):
//! when an actor unwinds inside a lock bracket, its LIFO drop chain calls
//! `hew_auto_mutex_unlock` to release the lock cleanly without poisoning
//! subsequent acquisitions across the process.
//!
//! On `wasm32` targets, the scheduler is cooperative and single-threaded:
//! acquiring a lock that is already held cannot block on another OS thread
//! and would otherwise deadlock, so `held` enforces an immediate fail-closed
//! re-entry check.

use std::ffi::c_void;
use std::sync::atomic::{AtomicBool, Ordering};

#[cfg(not(target_arch = "wasm32"))]
use crate::runtime_sync::{InlineCondvar, InlineMutex};

/// Opaque mutex handle. The compiler treats this as a pointer-sized
/// slot; never dereferences it directly.
///
/// On native targets, `state` and `available` provide a non-poisoning
/// mutual-exclusion bracket without per-lock heap allocations. On `wasm32`,
/// `held` enforces single-threaded fail-closed re-entry detection.
pub struct HewAutoMutex {
    #[cfg(not(target_arch = "wasm32"))]
    state: InlineMutex<bool>,
    #[cfg(not(target_arch = "wasm32"))]
    available: InlineCondvar,
    /// Tracks whether a bracket currently holds this lock. Enforces
    /// fail-closed re-entry detection on single-threaded `wasm32` and
    /// release-before-free diagnostics in `hew_auto_mutex_free`.
    held: AtomicBool,
}

impl std::fmt::Debug for HewAutoMutex {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("HewAutoMutex")
            .field("held", &self.held.load(Ordering::Relaxed))
            .finish_non_exhaustive()
    }
}

impl HewAutoMutex {
    fn new() -> Self {
        Self {
            #[cfg(not(target_arch = "wasm32"))]
            state: InlineMutex::new(false),
            #[cfg(not(target_arch = "wasm32"))]
            available: InlineCondvar::new(),
            held: AtomicBool::new(false),
        }
    }

    /// Single-threaded acquire path used on `wasm32` (and unit-tested on
    /// native): fails closed on re-entry instead of deadlocking.
    #[cfg(any(target_arch = "wasm32", test))]
    fn try_lock_single_threaded(&self) -> Result<(), &'static str> {
        if self
            .held
            .compare_exchange(false, true, Ordering::Acquire, Ordering::Relaxed)
            .is_err()
        {
            return Err("hew_auto_mutex_lock: re-entrant lock on single-threaded target");
        }
        Ok(())
    }

    /// Single-threaded release path paired with [`Self::try_lock_single_threaded`].
    #[cfg(any(target_arch = "wasm32", test))]
    fn unlock_single_threaded(&self) -> Result<(), &'static str> {
        if self
            .held
            .compare_exchange(true, false, Ordering::Release, Ordering::Relaxed)
            .is_err()
        {
            return Err("hew_auto_mutex_unlock: no held guard — unmatched unlock (compiler bug)");
        }
        Ok(())
    }
}

/// Allocate a fresh auto-mutex. Compiler emits one call per populated
/// `ClosureEnvLayout::lock_slot_for` slot at env construction time.
///
/// The returned pointer is **not null** on success; this runtime aborts
/// the host process if heap allocation fails (`Box::new` is infallible
/// in the stable Rust ABI we target — OOM is delivered through the
/// global allocator's abort path).
#[no_mangle]
pub extern "C" fn hew_auto_mutex_alloc() -> *mut HewAutoMutex {
    Box::into_raw(Box::new(HewAutoMutex::new()))
}

/// Acquire the auto-mutex. Compiler emits this immediately BEFORE the
/// suspend-crossing access of the shared capture.
///
/// # Safety
///
/// `mtx` must be a pointer returned by [`hew_auto_mutex_alloc`] and not
/// yet passed to [`hew_auto_mutex_free`]. The compiler enforces this
/// by sourcing `mtx` from the closure-env lock-slot tail; user code
/// cannot construct an `HewAutoMutex` pointer.
///
/// A re-entrant lock from the same task on the same worker — only
/// possible if the compiler erroneously emits `lock` on a path that
/// already holds the lock — blocks on native and fails closed immediately
/// on single-threaded `wasm32`.
///
/// # Panics
///
/// Panics on a null `mtx` pointer (compiler emitter contract violation) or on
/// a re-entrant lock on single-threaded `wasm32`.
#[no_mangle]
pub unsafe extern "C" fn hew_auto_mutex_lock(mtx: *mut HewAutoMutex) {
    assert!(
        !mtx.is_null(),
        "hew_auto_mutex_lock: null mutex pointer — compiler emitter contract violation \
         (LESSONS P0 boundary-fail-closed)",
    );
    // SAFETY: caller's contract — `mtx` is a live `_alloc` handle.
    let m = unsafe { &*mtx };
    #[cfg(target_arch = "wasm32")]
    {
        if let Err(msg) = m.try_lock_single_threaded() {
            panic!("{msg}");
        }
    }
    #[cfg(not(target_arch = "wasm32"))]
    {
        let mut locked = m.state.lock();
        while *locked {
            m.available.wait(&mut locked);
        }
        *locked = true;
        m.held.store(true, Ordering::Release);
    }
}

/// Release the auto-mutex. Compiler emits this immediately AFTER the
/// suspend-crossing access completes (and BEFORE the next suspend
/// point).
///
/// # Safety
///
/// `mtx` must be a pointer returned by [`hew_auto_mutex_alloc`] that
/// the current task holds via a prior matched [`hew_auto_mutex_lock`].
///
/// # Panics
///
/// Panics on a null `mtx` pointer or on an unmatched unlock (no held lock) —
/// both are compiler emitter contract violations and surface fail-closed.
#[no_mangle]
pub unsafe extern "C" fn hew_auto_mutex_unlock(mtx: *mut HewAutoMutex) {
    assert!(
        !mtx.is_null(),
        "hew_auto_mutex_unlock: null mutex pointer — compiler emitter contract violation",
    );
    // SAFETY: caller's contract.
    let m = unsafe { &*mtx };
    #[cfg(target_arch = "wasm32")]
    {
        if let Err(msg) = m.unlock_single_threaded() {
            panic!("{msg}");
        }
    }
    #[cfg(not(target_arch = "wasm32"))]
    {
        let mut locked = m.state.lock();
        assert!(
            *locked,
            "hew_auto_mutex_unlock: no held guard — unmatched unlock (compiler bug)"
        );
        *locked = false;
        m.held.store(false, Ordering::Release);
        drop(locked);
        m.available.notify_one();
    }
}

/// Free the auto-mutex. Compiler emits this once per `_alloc` at
/// closure-env / generator-state destructor time (LIFO drop
/// stream — auto-lock free runs AFTER any resource-close on the same
/// scope; the `held` debug-assert below catches the misorder).
///
/// # Safety
///
/// `mtx` must be a pointer returned by [`hew_auto_mutex_alloc`] that
/// has been released by a matching [`hew_auto_mutex_unlock`] (or never
/// locked). After this call the pointer is invalid. `null` is allowed
/// and idempotent (see body).
#[no_mangle]
pub unsafe extern "C" fn hew_auto_mutex_free(mtx: *mut HewAutoMutex) {
    if mtx.is_null() {
        // Idempotent on null — the env destructor walks the lock-slot
        // tail unconditionally and skips slots that were never
        // populated (zero-cost path).
        return;
    }
    // SAFETY: caller's contract.
    let held = unsafe { (*mtx).held.load(std::sync::atomic::Ordering::Acquire) };
    debug_assert!(
        !held,
        "hew_auto_mutex_free: mutex was still held at free time — \
         LIFO drop ordering violation (release must precede free, \
         release-before-free invariant)"
    );
    // SAFETY: caller's contract.
    let _ = unsafe { Box::from_raw(mtx) };
}

/// Test-only helper: dummy `c_void` reference to keep the import alive
/// even when `cfg(test)` is off (silences an unused-import warning on
/// platforms where the `c_void` re-export is not transitively required).
#[doc(hidden)]
#[must_use]
pub fn _abi_void_marker() -> *const c_void {
    std::ptr::null()
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Newtype around `*mut HewAutoMutex` that asserts `Send` for the
    /// cross-thread exclusion test — the auto-mutex is designed to be
    /// shared across threads (that is the whole point), but the raw
    /// `*mut` itself is `!Send` by default.
    struct SendPtr(*mut HewAutoMutex);
    // SAFETY: the auto-mutex contract is shared-across-threads.
    unsafe impl Send for SendPtr {}

    /// Round-trip: alloc → lock → unlock → free. The most basic
    /// liveness contract: the four FFI symbols compose without
    /// asserting.
    #[test]
    fn auto_mutex_round_trip() {
        let m = hew_auto_mutex_alloc();
        assert!(!m.is_null());
        // SAFETY: `m` is a freshly-allocated handle owned by this test.
        unsafe {
            hew_auto_mutex_lock(m);
            hew_auto_mutex_unlock(m);
            hew_auto_mutex_free(m);
        }
    }

    /// Repeated lock/unlock cycles on the same mutex must compose —
    /// per-access bracketing pattern emits one cycle per
    /// cross-suspend access.
    #[test]
    fn auto_mutex_repeated_bracket() {
        let m = hew_auto_mutex_alloc();
        // SAFETY: `m` is a freshly-allocated handle owned by this test.
        unsafe {
            for _ in 0..16 {
                hew_auto_mutex_lock(m);
                hew_auto_mutex_unlock(m);
            }
            hew_auto_mutex_free(m);
        }
    }

    /// Cross-thread mutual exclusion: two threads each take the lock
    /// 100 times around an increment of a shared counter. Final value
    /// must equal 200 (no races).
    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn auto_mutex_excludes_across_threads() {
        use std::sync::atomic::{AtomicI32, Ordering};
        let m = hew_auto_mutex_alloc();
        let counter = std::sync::Arc::new(AtomicI32::new(0));
        let m_send = SendPtr(m);
        let h1 = {
            let counter = counter.clone();
            std::thread::spawn(move || {
                // Hold the SendPtr wrapper inside the closure
                // environment to keep the closure `Send`-checked
                // (disjoint-capture would otherwise reach inside the
                // wrapper and grab the raw pointer directly).
                let send_ptr = m_send;
                for _ in 0..100 {
                    // SAFETY: `send_ptr.0` is the live handle shared with
                    // the main thread; the test owns the allocation.
                    unsafe { hew_auto_mutex_lock(send_ptr.0) };
                    let v = counter.load(Ordering::Acquire);
                    counter.store(v + 1, Ordering::Release);
                    // SAFETY: matched with the lock immediately above.
                    unsafe { hew_auto_mutex_unlock(send_ptr.0) };
                }
            })
        };
        for _ in 0..100 {
            // SAFETY: `m` is the live handle owned by this test.
            unsafe { hew_auto_mutex_lock(m) };
            let v = counter.load(Ordering::Acquire);
            counter.store(v + 1, Ordering::Release);
            // SAFETY: matched with the lock immediately above.
            unsafe { hew_auto_mutex_unlock(m) };
        }
        h1.join().expect("worker thread joined");
        assert_eq!(counter.load(Ordering::Acquire), 200);
        // SAFETY: worker has joined; this is the sole remaining owner.
        unsafe { hew_auto_mutex_free(m) };
    }

    /// `free` is idempotent on null — the env destructor walks the
    /// lock-slot tail unconditionally and may encounter never-
    /// populated slots in the zero-cost path.
    #[test]
    fn auto_mutex_free_null_is_noop() {
        // SAFETY: null is explicitly contracted as idempotent.
        unsafe { hew_auto_mutex_free(std::ptr::null_mut()) };
    }

    /// An actor unwinding inside a locked bracket releases the lock via its
    /// RAII drop chain without poisoning the mutex for subsequent holders.
    #[test]
    fn auto_mutex_recovers_after_unwind_inside_bracket() {
        struct UnlockOnDrop(*mut HewAutoMutex);
        impl Drop for UnlockOnDrop {
            fn drop(&mut self) {
                // SAFETY: `self.0` was locked immediately before constructing the guard.
                unsafe { hew_auto_mutex_unlock(self.0) };
            }
        }

        let m = hew_auto_mutex_alloc();
        let caught = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            // SAFETY: `m` is owned by this test.
            unsafe { hew_auto_mutex_lock(m) };
            let _guard = UnlockOnDrop(m);
            panic!("simulated actor unwind inside auto-mutex bracket");
        }));
        assert!(caught.is_err());

        // Subsequent acquisition on the same thread and on another thread must
        // succeed cleanly without aborting on mutex poison.
        // SAFETY: `m` is live and unlocked after the unwind drop ran.
        unsafe {
            hew_auto_mutex_lock(m);
            hew_auto_mutex_unlock(m);
        }
        #[cfg(not(target_arch = "wasm32"))]
        {
            let m_send = SendPtr(m);
            std::thread::spawn(move || {
                let send_ptr = m_send;
                // SAFETY: `m` remains live until `join` completes.
                unsafe {
                    hew_auto_mutex_lock(send_ptr.0);
                    hew_auto_mutex_unlock(send_ptr.0);
                }
            })
            .join()
            .expect("peer thread must acquire auto-mutex after prior unwind");
        }
        // SAFETY: `m` is unlocked and no longer referenced.
        unsafe { hew_auto_mutex_free(m) };
    }

    /// On single-threaded `wasm32`, re-entering a held auto-mutex must fail
    /// closed immediately rather than deadlocking.
    #[test]
    fn auto_mutex_single_threaded_reentry_fails_closed() {
        let m = hew_auto_mutex_alloc();
        // SAFETY: `m` is freshly allocated and exclusively owned by this test.
        unsafe {
            let inner = &*m;
            assert!(inner.try_lock_single_threaded().is_ok());
            assert!(
                inner.try_lock_single_threaded().is_err(),
                "re-entrant single-threaded lock must fail closed"
            );
            assert!(inner.unlock_single_threaded().is_ok());
            assert!(
                inner.unlock_single_threaded().is_err(),
                "unmatched single-threaded unlock must fail closed"
            );
            assert!(inner.try_lock_single_threaded().is_ok());
            assert!(inner.unlock_single_threaded().is_ok());
            hew_auto_mutex_free(m);
        }
    }
}
