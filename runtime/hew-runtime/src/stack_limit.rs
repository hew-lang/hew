//! Stack-exhaustion limit behind the entry check generated for every Hew
//! function (HEW-SPEC-2026 §2.2).
//!
//! The runtime defines one thread-local limit slot (`hew_stack_limit`, in
//! `stack_limit.c`), initialized to `usize::MAX`, which every native image a
//! thread runs reads. Each function entry compares its frame address with the
//! slot and calls [`hew_stack_check`] only when the address is below it. The
//! first call on a thread therefore always lands here, and this module
//! replaces the sentinel with the thread's real limit; every thread that runs
//! Hew code is covered without the runtime enumerating them. A wasm module
//! keeps a slot of its own.
//!
//! The limit sits [`SOFT_RESERVE`] bytes above the lowest usable stack
//! address. A frame below it fails with `StackOverflow` and starts an unwind,
//! during which cleanup may use frames down to [`HARD_RESERVE`]. The unwind
//! state belongs to the thread, and the slot keeps the soft limit. The soft
//! limit applies again once no Hew frame is live ([`rearm`]). A frame below
//! the hard limit still fails, preserving room to return that fault.

use std::cell::Cell;

/// Reserve below the soft limit that cleanup during a stack-overflow unwind
/// may use, including runtime calls such as formatting and allocation.
const SOFT_RESERVE: usize = crate::platform::executor::STACK_SOFT_RESERVE;

/// Reserve that the hard limit always keeps for creating and returning the
/// fault itself.
const HARD_RESERVE: usize = crate::platform::executor::STACK_HARD_RESERVE;

/// Stack Hew code runs on, sized so 10,000 nested calls of an ordinary
/// function fit at O0 (HEW-SPEC-2026 §2.2): each pooled stack (`fiber`) has
/// it, scheduler workers are spawned with it, and the main thread grows to it. `AddressSanitizer` redzones
/// roughly double an O0 frame, so instrumented builds get twice the stack to
/// keep the same floor.
#[cfg(all(not(target_arch = "wasm32"), not(hew_sanitized)))]
pub(crate) const HEW_STACK_BYTES: usize = 16 * 1024 * 1024;
#[cfg(all(not(target_arch = "wasm32"), hew_sanitized))]
pub(crate) const HEW_STACK_BYTES: usize = 32 * 1024 * 1024;

/// Let the process entry thread's stack grow to [`HEW_STACK_BYTES`]. Linux and
/// FreeBSD grow the main stack on demand up to the soft `RLIMIT_STACK`, so
/// raising it before the thread records its bounds is enough; macOS and
/// Windows fix the size at link time instead. A hard limit below the target
/// caps the raise.
#[cfg(any(target_os = "linux", target_os = "freebsd"))]
pub(crate) fn reserve_main_stack() {
    let mut limit = libc::rlimit {
        rlim_cur: 0,
        rlim_max: 0,
    };
    // SAFETY: `limit` is valid writable storage for one rlimit.
    if unsafe { libc::getrlimit(libc::RLIMIT_STACK, &raw mut limit) } != 0
        || limit.rlim_cur == libc::RLIM_INFINITY
    {
        return;
    }
    // `rlim_t` is unsigned on Linux and macOS but signed on FreeBSD; the
    // constant fits either, and saturating keeps a fault-free fallback.
    let wanted = libc::rlim_t::try_from(HEW_STACK_BYTES).unwrap_or(libc::RLIM_INFINITY);
    let target = if limit.rlim_max == libc::RLIM_INFINITY {
        wanted
    } else {
        wanted.min(limit.rlim_max)
    };
    if limit.rlim_cur < target {
        limit.rlim_cur = target;
        // SAFETY: raising the soft limit within the hard limit is always valid.
        unsafe { libc::setrlimit(libc::RLIMIT_STACK, &raw const limit) };
    }
}

/// macOS links the main thread's stack size into the executable.
#[cfg(all(unix, not(any(target_os = "linux", target_os = "freebsd"))))]
pub(crate) fn reserve_main_stack() {}

#[derive(Clone, Copy)]
struct Limits {
    soft: usize,
    hard: usize,
    /// Shallow-stack watermark for the active pooled stack, or `0` when the
    /// stack is already marked deep or is not a pooled stack.
    #[cfg(hew_stack_switch)]
    shallow: usize,
}

thread_local! {
    static LIMITS: Cell<Option<Limits>> = const { Cell::new(None) };
    static UNWINDING: Cell<bool> = const { Cell::new(false) };
    #[cfg(hew_stack_switch)]
    static CROSSED_SHALLOW: Cell<bool> = const { Cell::new(false) };
}

/// Lowest usable address of the current thread's stack, if known. The
/// thread's recorded bounds are the one source; a thread that never set up
/// fault reporting records them here on its first check.
#[inline]
fn stack_floor() -> Option<usize> {
    crate::platform::executor::current_thread_stack_floor()
}

fn limits() -> Option<Limits> {
    LIMITS.with(|cell| {
        if let Some(limits) = cell.get() {
            return Some(limits);
        }
        let floor = stack_floor()?;
        let limits = Limits {
            soft: floor.saturating_add(SOFT_RESERVE),
            hard: floor.saturating_add(HARD_RESERVE),
            #[cfg(hew_stack_switch)]
            shallow: 0,
        };
        cell.set(Some(limits));
        Some(limits)
    })
}

/// Settle a frame whose address `sp` is below the value in `slot`.
///
/// Returns nonzero when the frame must fail with `StackOverflow`. The slot
/// keeps the soft limit; thread-owned unwind state allows cleanup to use the
/// reserve. An unknown stack clears the slot.
///
/// # Safety
/// `slot` is the calling thread's limit slot.
#[cold]
#[no_mangle]
pub unsafe extern "C" fn hew_stack_check(slot: *mut usize, sp: usize) -> i32 {
    let Some(limits) = limits() else {
        // SAFETY: the caller passes its own thread's slot.
        unsafe { slot.write(0) };
        return 0;
    };
    // SAFETY: the caller keeps its own slot live throughout this call.
    unsafe { slot.write(limits.soft) };
    #[cfg(hew_stack_switch)]
    if sp < limits.shallow {
        CROSSED_SHALLOW.with(|crossed| crossed.set(true));
    }
    if sp >= limits.soft {
        return 0;
    }
    if !UNWINDING.with(|unwinding| unwinding.replace(true)) {
        return 1;
    }
    i32::from(sp < limits.hard)
}

#[cfg(any(hew_stack_switch, all(test, not(target_arch = "wasm32"))))]
extern "C" {
    /// The calling thread's limit slot, defined in `stack_limit.c`.
    fn hew_stack_limit_slot() -> *mut usize;
}

/// The thread's limit state while it runs Hew code on another stack.
#[cfg(hew_stack_switch)]
#[derive(Clone, Copy)]
pub(crate) struct SavedLimits {
    limits: Option<Limits>,
    unwinding: bool,
    crossed_shallow: bool,
    slot: usize,
}

/// Point the thread's limits and the shared slot at a stack whose lowest
/// usable address is `low`, returning what to restore on the way back.
///
/// When `shallow` is `Some(limit)`, the thread's slot starts at `limit`
/// (clamped above the real soft limit) so the first Hew frame that crosses
/// below it trips [`hew_stack_check`] once, marks the crossing and installs
/// the real soft limit.
#[cfg(hew_stack_switch)]
pub(crate) fn enter_stack(low: usize, shallow: Option<usize>) -> SavedLimits {
    let soft = low.saturating_add(SOFT_RESERVE);
    let shallow = shallow.map_or(0, |limit| limit.max(soft));
    let initial_slot = if shallow != 0 { shallow } else { soft };
    let limits = Limits {
        soft,
        hard: low.saturating_add(HARD_RESERVE),
        shallow,
    };
    // SAFETY: the accessor returns the calling thread's live slot.
    let slot = unsafe { hew_stack_limit_slot() };
    SavedLimits {
        limits: LIMITS.with(|cell| cell.replace(Some(limits))),
        unwinding: UNWINDING.with(|cell| cell.replace(false)),
        crossed_shallow: CROSSED_SHALLOW.with(|cell| cell.replace(false)),
        // SAFETY: the slot is live for the thread's lifetime.
        slot: unsafe { slot.replace(initial_slot) },
    }
}

/// Restore the limits saved by [`enter_stack`] once the thread is back on
/// the stack it left, returning whether Hew code crossed below `shallow`.
#[cfg(hew_stack_switch)]
pub(crate) fn leave_stack(saved: SavedLimits) -> bool {
    LIMITS.with(|cell| cell.set(saved.limits));
    UNWINDING.with(|cell| cell.set(saved.unwinding));
    let crossed = CROSSED_SHALLOW.with(|cell| cell.replace(saved.crossed_shallow));
    // SAFETY: the accessor returns the calling thread's live slot.
    unsafe { hew_stack_limit_slot().write(saved.slot) };
    crossed
}

/// The value in the calling thread's shared slot.
#[cfg(all(test, hew_stack_switch))]
pub(crate) fn thread_slot_value() -> usize {
    // SAFETY: the accessor returns the calling thread's live slot.
    unsafe { hew_stack_limit_slot().read() }
}

/// Exercise `hew_stack_check` against the calling thread's real shared slot.
#[cfg(all(test, hew_stack_switch))]
pub(crate) fn trip_thread_slot(sp: usize) -> i32 {
    // SAFETY: the accessor returns the calling thread's live slot.
    unsafe { hew_stack_check(hew_stack_limit_slot(), sp) }
}

/// Restore the soft limit once a `StackOverflow` unwind has finished on this
/// thread. Called where no Hew frame is live on the calling thread (between
/// scheduler jobs and process-root polls), so every frame that ran on the
/// reserve has returned. No generated slot needs to remain loaded here.
pub(crate) fn rearm() {
    UNWINDING.with(|unwinding| unwinding.set(false));
}

#[cfg(all(test, not(target_arch = "wasm32")))]
mod tests {
    use super::*;

    #[test]
    fn overflow_cleanup_shares_the_reserve_across_images() {
        std::thread::spawn(|| {
            let (mut first, mut second) = (usize::MAX, usize::MAX);
            // SAFETY: these live slots represent two images on the same thread.
            unsafe {
                assert_eq!(hew_stack_check(&raw mut first, usize::MAX), 0);
                assert_eq!(hew_stack_check(&raw mut second, usize::MAX), 0);
            }
            let soft = first;
            assert_eq!(second, soft);
            let hard = soft - (SOFT_RESERVE - HARD_RESERVE);
            // SAFETY: the addresses model overflow followed by cleanup in the
            // other image; both generated slots remain live throughout.
            unsafe {
                assert_eq!(hew_stack_check(&raw mut first, soft - 1), 1);
                assert_eq!(hew_stack_check(&raw mut second, hard), 0);
                assert_eq!(hew_stack_check(&raw mut first, hard - 1), 1);
            }
            rearm();
            // SAFETY: the next independent invocation must use the soft limit.
            assert_eq!(unsafe { hew_stack_check(&raw mut second, soft - 1) }, 1);
            rearm();
        })
        .join()
        .unwrap();
    }

    #[test]
    fn each_thread_has_its_own_shared_slot() {
        // SAFETY: the accessor returns the calling thread's slot address.
        let here = unsafe { hew_stack_limit_slot() } as usize;
        let there = std::thread::spawn(|| {
            // SAFETY: as above, on the spawned thread.
            let slot = unsafe { hew_stack_limit_slot() };
            // SAFETY: the slot is live for the thread's lifetime.
            let fresh = unsafe { slot.read() };
            assert_eq!(fresh, usize::MAX, "a fresh slot holds the sentinel");
            slot as usize
        })
        .join()
        .unwrap();
        assert_ne!(here, there);
    }

    #[test]
    fn an_image_slot_can_expire_before_rearm() {
        std::thread::spawn(|| {
            let mut slot = Box::new(usize::MAX);
            // SAFETY: the image's slot remains live throughout this call.
            assert_eq!(unsafe { hew_stack_check(&raw mut *slot, usize::MAX) }, 0);
            // Unloading an image ends its slot's lifetime before the next root
            // poll. ASan observes any later write through a retained pointer.
            drop(slot);
            rearm();
        })
        .join()
        .unwrap();
    }

    #[test]
    fn first_check_installs_the_thread_limit() {
        std::thread::spawn(|| {
            let mut slot = usize::MAX;
            let here = crate::signal::stack::live_stack_address();
            // SAFETY: `slot` stands in for this thread's generated slot.
            assert_eq!(unsafe { hew_stack_check(&raw mut slot, here) }, 0);
            assert!(slot < here, "the soft limit lies below the live frame");
            let soft = slot;
            // SAFETY: as above.
            assert_eq!(unsafe { hew_stack_check(&raw mut slot, soft - 1) }, 1);
            assert_eq!(slot, soft, "the image keeps the shared soft limit");
            let hard = soft - (SOFT_RESERVE - HARD_RESERVE);
            // SAFETY: cleanup on the reserve remains inside the hard limit.
            assert_eq!(unsafe { hew_stack_check(&raw mut slot, hard) }, 0);
            // SAFETY: as above.
            assert_eq!(unsafe { hew_stack_check(&raw mut slot, hard - 1) }, 1);
            rearm();
            // SAFETY: a new invocation must fail at the soft limit again.
            assert_eq!(unsafe { hew_stack_check(&raw mut slot, soft - 1) }, 1);
            rearm();
        })
        .join()
        .unwrap();
    }
}

/// Whether a `StackOverflow` unwind is in progress on this thread.
pub(crate) fn unwinding() -> bool {
    UNWINDING.with(Cell::get)
}
