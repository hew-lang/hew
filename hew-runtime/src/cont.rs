//! LLVM switched-resume continuation handles.
//!
//! LLVM owns coroutine layout and may elide a frame into its caller. Handle
//! operations read only the shared resume/destroy prefix. Heap allocation and
//! deallocation alone access the private allocation header.
//!
//! Drivers serialize resume and destruction. Checked invocations cooperatively
//! cancel and drain typed cleanup before destroying their completed frames.

use std::alloc::{alloc, dealloc, handle_alloc_error, Layout};
use std::ffi::c_void;
use std::ptr;

/// Alignment supplied to LLVM's coroutine identity and preserved by the heap
/// allocation header.
const FRAME_ALIGN: usize = 16;

/// Retain the validated allocation layout for the matching global deallocation.
#[repr(C, align(16))]
struct FrameHeader {
    layout: Layout,
}

const FRAME_HEADER: usize = size_of::<FrameHeader>();
const _: () = assert!(align_of::<FrameHeader>() == FRAME_ALIGN);

/// Frame blocks (header included) are cached per worker in classes of this
/// many bytes. Ordinary calls to resumable bodies allocate and release one
/// frame each, so recursion and loops calling such bodies reuse a block
/// instead of round-tripping the global allocator on every call.
const FRAME_CLASS_BYTES: usize = 64;
/// Blocks larger than `FRAME_CLASSES * FRAME_CLASS_BYTES` bypass the cache.
const FRAME_CLASSES: usize = 16;
/// Cached blocks retained per class; a release beyond this frees the block.
const FRAME_CLASS_DEPTH: u32 = 32;

/// Size class for a block of `total` bytes, or `None` beyond the cached range.
/// Sanitizer builds allocate every frame at its exact size, so an access past
/// the request still faults rather than landing in a class's slack.
fn frame_class(total: usize) -> Option<usize> {
    let class = total.div_ceil(FRAME_CLASS_BYTES).checked_sub(1)?;
    (class < FRAME_CLASSES && !cfg!(hew_sanitized)).then_some(class)
}

const fn frame_class_layout(class: usize) -> Layout {
    // SAFETY: class sizes are small non-zero multiples of the frame alignment.
    unsafe { Layout::from_size_align_unchecked((class + 1) * FRAME_CLASS_BYTES, FRAME_ALIGN) }
}

const fn frame_class_layouts() -> [Layout; FRAME_CLASSES] {
    let mut layouts = [frame_class_layout(0); FRAME_CLASSES];
    let mut class = 1;
    while class < FRAME_CLASSES {
        layouts[class] = frame_class_layout(class);
        class += 1;
    }
    layouts
}

thread_local! {
    /// Released frame blocks, header included, by size class. Each block's
    /// header is rewritten on reuse.
    static FRAME_POOL: [crate::util::TlsPool; FRAME_CLASSES] =
        const { crate::util::TlsPool::for_layouts(frame_class_layouts(), FRAME_CLASS_DEPTH) };
}

/// The outcome of polling a continuation, as a C-ABI tagged value.
///
/// `repr(C)` + `repr(i32)` pin a stable two-state discriminant the codegen /
/// executor read directly. `Pending` means the coroutine suspended with a
/// freshly published value available at the poll's out-pointer; `Ready` means
/// the coroutine reached its final suspend (`coro.done == true`) and the
/// out-pointer carries its last/return value (if any). The executor reclaims a
/// `Ready` continuation via [`hew_cont_destroy`] exactly once.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(i32)]
pub enum ResumePoll {
    /// Suspended at a non-final suspend point; a yielded/awaited value is
    /// published at the poll out-pointer. Resume again to advance.
    Pending = 0,
    /// Reached the terminal state; the continuation is
    /// complete and must be destroyed by its owner.
    Ready = 1,
}

/// Allocate a continuation frame of `size` bytes through the Hew heap.
///
/// Codegen supplies the concrete layout size. A private allocation header
/// records the validated layout for the matching [`hew_cont_frame_free`].
/// Small blocks come from, and return to, the current worker's frame cache.
/// The returned frame starts after that header with [`FRAME_ALIGN`] alignment.
/// Returns null for zero or unrepresentable sizes. A valid request that exhausts
/// memory uses the global allocator's allocation-error handler.
///
/// # Safety
///
/// Safe to call with any `size`. A non-null block must be released exactly once
/// via [`hew_cont_frame_free`].
#[no_mangle]
#[expect(
    clippy::cast_ptr_alignment,
    reason = "the global allocation has the frame header's exact alignment"
)]
pub unsafe extern "C" fn hew_cont_frame_alloc(size: u64) -> *mut c_void {
    if size == 0 {
        return ptr::null_mut();
    }
    // A frame larger than the host `usize` cannot name a real allocation; on a
    // 32-bit target (wasm32) this fails closed rather than truncating.
    let Ok(size) = usize::try_from(size) else {
        return ptr::null_mut();
    };
    let Some(total) = size.checked_add(FRAME_HEADER) else {
        // A size so large the header push overflows cannot name a real
        // allocation; fail closed rather than wrap.
        return ptr::null_mut();
    };
    let (layout, base) = if let Some(class) = frame_class(total) {
        let layout = frame_class_layout(class);
        let base = crate::util::alloc_block(&FRAME_POOL, |pools| &pools[class], layout);
        (layout, base)
    } else {
        let Ok(layout) = Layout::from_size_align(total, FRAME_ALIGN) else {
            return ptr::null_mut();
        };
        // SAFETY: the validated layout includes a nonempty aligned frame header.
        (layout, unsafe { alloc(layout) }) // ALLOCATOR-PAIRING: GlobalAlloc
    };
    if base.is_null() {
        handle_alloc_error(layout);
    }
    // SAFETY: the fresh allocation is aligned for and contains this header.
    unsafe { base.cast::<FrameHeader>().write(FrameHeader { layout }) };
    // A cached block may exceed the request; account its usable bytes so the
    // matching release subtracts the same amount.
    crate::observe::record_coroutine_frame_alloc((layout.size() - FRAME_HEADER) as u64);
    // SAFETY: the block holds at least FRAME_HEADER + size bytes, so advancing
    // by FRAME_HEADER lands within it with `size` usable bytes ahead.
    unsafe { base.add(FRAME_HEADER).cast::<c_void>() }
}

/// Release a frame previously returned by [`hew_cont_frame_alloc`].
///
/// Recovers the allocation header and frees its exact validated layout.
/// A null frame is a no-op.
///
/// # Safety
///
/// `frame`, if non-null, MUST be a pointer returned by
/// [`hew_cont_frame_alloc`] and not yet freed. After this call it is dangling.
/// The private allocation header must be intact (it is, unless the frame was
/// written out of bounds — a compiler bug, not a recoverable condition).
#[no_mangle]
#[expect(
    clippy::cast_ptr_alignment,
    reason = "subtracting the aligned header recovers the global allocation base"
)]
pub unsafe extern "C" fn hew_cont_frame_free(frame: *mut c_void) {
    if frame.is_null() {
        return;
    }
    // SAFETY: frame came from hew_cont_frame_alloc as base + FRAME_HEADER, so
    // subtracting FRAME_HEADER recovers the original block base.
    let base = unsafe { frame.cast::<u8>().sub(FRAME_HEADER) };
    // SAFETY: the live aligned header owns the layout recorded at allocation.
    let layout = unsafe { base.cast::<FrameHeader>().read().layout };
    crate::observe::record_coroutine_frame_free((layout.size() - FRAME_HEADER) as u64);
    if let Some(class) = frame_class(layout.size()) {
        // SAFETY: a class-sized block came from `alloc_block` with this layout.
        unsafe { crate::util::free_block(&FRAME_POOL, |pools| &pools[class], base, layout) };
    } else {
        // SAFETY: this is the exact allocation base and its original layout.
        unsafe { dealloc(base, layout) }; // ALLOCATOR-PAIRING: GlobalAlloc
    }
}

#[cfg(test)]
pub(crate) const fn frame_alignment_for_test() -> usize {
    FRAME_ALIGN
}

/// Resume a suspended continuation from a known base or nested caller.
///
/// Callers directly on a fresh fiber stack (`task_scope_executor`,
/// `coro_root`, `activation`/`coro_exec`) pass `Some(base)`; every nested
/// caller (`hew_cont_resume` FFI, `generator_checked`, `callable`,
/// `release_walker`, `supervisor`) passes `None` so it keeps the full stack
/// walk.
///
/// Kept out of line so that every base caller shares one return address, the
/// one its [`crate::turn_poll::TurnBaseSite`] remembers.
///
/// # Safety
/// Same as [`hew_cont_resume`].
#[inline(never)]
pub(crate) unsafe fn resume_with_base(handle: *mut c_void, base: Option<&crate::fiber::TurnBase>) {
    if handle.is_null() {
        return;
    }
    let _turn_code = crate::turn_poll::open_turn_code!(base);
    // SAFETY: handle is a live, suspended coroutine frame per the fn contract.
    unsafe { coro_resume(handle) };
}

/// Resume a suspended continuation through its frame entry.
///
/// Runs the coroutine body from its current suspend point to the next suspend
/// (or to completion). After this returns, the executor should [`hew_cont_poll`]
/// (or [`hew_cont_done`]) to observe whether a new value was published or the
/// coroutine finished.
///
/// # Safety
///
/// `handle` must be a live LLVM switched-resume frame with an initialized
/// [`CoroFramePrefix`], currently suspended and not completed. Its storage may
/// be supplied by the caller when LLVM elides the heap allocation.
/// Resuming a completed or destroyed continuation is undefined behaviour the
/// compiler's emission and the executor's [`ResumePoll`] discipline prevent.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_cont_resume(handle: *mut c_void) {
    // Public C-unwind entry may be nested under generated or foreign frames
    // (generators, erased callables, release walker, supervisor, FFI), so it
    // never claims a TurnBase.
    // SAFETY: forwarded from this function's contract.
    unsafe { resume_with_base(handle, None) };
}

/// Report whether a continuation has reached its terminal state.
///
/// The body clears its resume entry on completion. Its owner then reclaims
/// the frame via [`hew_cont_destroy`].
///
/// # Safety
///
/// `handle` must be a live suspended or completed continuation frame.
#[no_mangle]
pub unsafe extern "C" fn hew_cont_done(handle: *mut c_void) -> bool {
    if handle.is_null() {
        // A null handle has no coroutine to be pending; treat as done so a
        // mis-driven executor reclaims rather than spins.
        return true;
    }
    // SAFETY: handle is a live coroutine frame per the fn contract.
    unsafe { coro_done(handle) }
}

/// Poll a continuation after a resume: read the published value + done state.
///
/// The coroutine publishes its yielded/awaited value to an out-pointer slot the
/// compiler threads through the frame before each suspend. This reads
/// the current done state and reports it as a [`ResumePoll`]:
///   - [`ResumePoll::Pending`] — suspended at a non-final point; the value at
///     the body's out-pointer is the freshly yielded value. Resume to advance.
///   - [`ResumePoll::Ready`] — the continuation is complete.
///
/// `out_value` is accepted and ignored: the body writes its payload directly
/// to its own threaded out-pointer. The parameter keeps the ABI stable.
///
/// # Safety
///
/// `handle` must be a live continuation frame. `out_value`,
/// if non-null, must point to writable storage of the continuation's value type
/// (reserved; not written today).
pub unsafe extern "C" fn hew_cont_poll(handle: *mut c_void, out_value: *mut c_void) -> ResumePoll {
    let _ = out_value;
    // SAFETY: handle is a live coroutine frame per the fn contract.
    if unsafe { hew_cont_done(handle) } {
        ResumePoll::Ready
    } else {
        ResumePoll::Pending
    }
}

/// Destroy a completed continuation through its synchronous cleanup entry.
///
/// A completed frame has already released its values, so its destroy entry
/// only calls [`hew_cont_frame_free`]. Cancellation resumes a suspended body,
/// which drains its own cleanup and completes; the destroy entry of a body
/// that is still suspended aborts.
///
/// # Safety
///
/// The caller owns `handle` exclusively. It must be live and not yet destroyed;
/// any required asynchronous cleanup must have completed. The call invalidates
/// the handle, which must never be destroyed twice.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_cont_destroy(handle: *mut c_void) {
    if handle.is_null() {
        return;
    }
    // SAFETY: handle is a live, not-yet-destroyed coroutine frame per contract.
    unsafe { coro_destroy(handle) };
}

/// The prefix of LLVM switched-resume coroutine frames.
/// The runtime reads the null resume entry to detect completion.
#[repr(C)]
#[derive(Debug)]
pub struct CoroFramePrefix {
    pub resume: Option<unsafe extern "C-unwind" fn(*mut c_void)>,
    pub destroy: Option<unsafe extern "C-unwind" fn(*mut c_void)>,
}

/// Run the frame's resume entry.
///
/// # Safety
/// `handle` is a live, suspended coroutine frame (slot 0 = resume fn).
#[inline]
#[cfg(test)]
unsafe fn coro_resume(handle: *mut c_void) {
    let prefix = handle.cast::<CoroFramePrefix>();
    // SAFETY: the live frame holds its resume entry at offset zero.
    if let Some(resume) = unsafe { (*prefix).resume } {
        // SAFETY: the frame retains the exact entry and its argument.
        unsafe { resume(handle) }
    }
}

/// Run the frame's synchronous destroy entry.
///
/// # Safety
/// `handle` is a live, not-yet-destroyed coroutine frame (slot 1 = destroy fn).
#[inline]
#[cfg(test)]
unsafe fn coro_destroy(handle: *mut c_void) {
    let prefix = handle.cast::<CoroFramePrefix>();
    // SAFETY: the live prefix holds its exact destroy entry.
    if let Some(destroy) = unsafe { (*prefix).destroy } {
        // SAFETY: the caller owns this live frame exclusively.
        unsafe { destroy(handle) }
    }
}

#[cfg(not(test))]
unsafe extern "C-unwind" {
    fn hew_llvm_coro_resume(handle: *mut c_void);
    fn hew_llvm_coro_destroy(handle: *mut c_void);
}

// Rust-only fixtures above use C callbacks. Compiled-program acceptance uses
// these LLVM operations, which call real coroutine outlines with fastcc.
#[cfg(not(test))]
#[expect(
    clippy::inline_always,
    reason = "generated code must return to the caller, which holds the turn's record"
)]
#[inline(always)]
unsafe fn coro_resume(handle: *mut c_void) {
    // SAFETY: the caller supplies a live suspended LLVM coroutine.
    unsafe { hew_llvm_coro_resume(handle) };
}

#[cfg(not(test))]
#[inline]
unsafe fn coro_destroy(handle: *mut c_void) {
    // SAFETY: the caller exclusively owns this suspended LLVM coroutine.
    unsafe { hew_llvm_coro_destroy(handle) };
}

/// A continuation is complete when its resume entry is null.
///
/// # Safety
/// `handle` is a live (suspended or completed) coroutine frame.
#[inline]
unsafe fn coro_done(handle: *mut c_void) -> bool {
    let prefix = handle.cast::<CoroFramePrefix>();
    // SAFETY: handle is a live frame; slot 0 is the resume fn-ptr, nulled at
    // the final suspend.
    unsafe { (*prefix).resume.is_none() }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The frame allocator round-trips: a non-zero request returns a usable,
    /// aligned block whose stored layout supplies the symmetric free.
    #[test]
    fn frame_alloc_round_trips_aligned_and_frees_symmetric() {
        // SAFETY: round-trip a well-formed request through the FFI pair.
        unsafe {
            let frame = hew_cont_frame_alloc(56);
            assert!(!frame.is_null(), "non-zero frame request must allocate");
            assert_eq!(
                frame as usize % FRAME_ALIGN,
                0,
                "returned frame must keep FRAME_ALIGN alignment"
            );
            // The full block (header + body) is usable: write across it.
            ptr::write_bytes(frame.cast::<u8>(), 0xAB, 56);
            // Symmetric free reads the stored layout; a leak/double-free here
            // would surface under MallocScribble in the exec test.
            hew_cont_frame_free(frame);
        }
    }

    /// A released small frame is reused by the next request of its class on
    /// the same worker, the cache stays bounded, and observed frame bytes
    /// balance across reuse.
    #[test]
    #[cfg(not(hew_sanitized))]
    fn frame_cache_reuses_bounded_blocks_and_balances_accounting() {
        let before = crate::observe::thread_frame_bytes_for_test();
        // SAFETY: every block below is released exactly once.
        unsafe {
            let first = hew_cont_frame_alloc(100);
            hew_cont_frame_free(first);
            // 100 and 90 bytes share a 128-byte class block.
            let reused = hew_cont_frame_alloc(90);
            assert_eq!(
                reused, first,
                "a same-class request reuses the cached block"
            );
            ptr::write_bytes(reused.cast::<u8>(), 0xCD, 90);
            hew_cont_frame_free(reused);

            let depth = FRAME_CLASS_DEPTH as usize + 4;
            let frames: Vec<_> = (0..depth).map(|_| hew_cont_frame_alloc(100)).collect();
            for frame in &frames {
                hew_cont_frame_free(*frame);
            }
            let class = frame_class(100 + FRAME_HEADER).unwrap();
            FRAME_POOL.with(|pools| {
                assert_eq!(pools[class].cached(), FRAME_CLASS_DEPTH);
            });

            // Beyond the cached range, blocks bypass the cache.
            let large = hew_cont_frame_alloc((FRAME_CLASSES * FRAME_CLASS_BYTES) as u64);
            assert!(!large.is_null());
            hew_cont_frame_free(large);
        }
        assert_eq!(
            crate::observe::thread_frame_bytes_for_test(),
            before,
            "frame accounting balances across cached reuse"
        );
    }

    /// Invalid sizes return null before attempting a heap allocation.
    #[test]
    fn frame_alloc_rejects_unrepresentable_requests() {
        for size in [0, u64::MAX, u64::try_from(isize::MAX).unwrap()] {
            // SAFETY: degenerate or unrepresentable request; must not allocate.
            let frame = unsafe { hew_cont_frame_alloc(size) };
            assert!(
                frame.is_null(),
                "invalid frame size {size} must return null"
            );
        }
    }

    /// Freeing a null frame is a no-op (the `coro.free` conditional path when
    /// the frame was never heap-allocated). Must not crash.
    #[test]
    fn frame_free_null_is_noop() {
        // SAFETY: null free is a documented no-op.
        unsafe { hew_cont_frame_free(ptr::null_mut()) };
    }

    /// `done`/`destroy`/`resume`/`poll` on a null handle are fail-closed: done
    /// reports true (reclaim, don't spin), the others no-op, poll reports Ready.
    #[test]
    fn null_handle_verbs_fail_closed() {
        // SAFETY: every verb documents null as a fail-closed no-op / done.
        unsafe {
            assert!(hew_cont_done(ptr::null_mut()), "null handle reports done");
            assert_eq!(
                hew_cont_poll(ptr::null_mut(), ptr::null_mut()),
                ResumePoll::Ready,
                "polling a null handle reports Ready"
            );
            hew_cont_resume(ptr::null_mut());
            hew_cont_destroy(ptr::null_mut());
        }
    }

    #[test]
    fn caller_owned_frame_resumes_and_destroys_without_allocator_metadata() {
        #[repr(C)]
        struct LocalFrame {
            prefix: CoroFramePrefix,
            visits: u32,
        }
        unsafe extern "C-unwind" fn resume(handle: *mut c_void) {
            // SAFETY: the test passes its exclusively borrowed LocalFrame.
            let frame = unsafe { &mut *handle.cast::<LocalFrame>() };
            frame.visits += 1;
            frame.prefix.resume = None;
        }
        unsafe extern "C-unwind" fn destroy(handle: *mut c_void) {
            // SAFETY: the test retains its LocalFrame through destruction.
            unsafe { (*handle.cast::<LocalFrame>()).visits += 10 };
        }
        let mut frame = LocalFrame {
            prefix: CoroFramePrefix {
                resume: Some(resume),
                destroy: Some(destroy),
            },
            visits: 0,
        };
        let handle = (&raw mut frame).cast();
        // SAFETY: the caller owns the frame and follows its suspend/done protocol.
        unsafe {
            assert!(!hew_cont_done(handle));
            hew_cont_resume(handle);
            assert!(hew_cont_done(handle));
            hew_cont_destroy(handle);
        }
        assert_eq!(frame.visits, 11);
    }

    /// `coro_done` reads slot 0: a frame with a live resume fn-ptr is not done;
    /// nulling it (what `CoroSplit` does at the final suspend) flips it to done.
    /// Exercises the frame-prefix layout the handle ABI commits to.
    #[test]
    fn coro_done_tracks_resume_slot_nulling() {
        unsafe extern "C-unwind" fn noop_resume(_: *mut c_void) {}
        let mut prefix = CoroFramePrefix {
            resume: Some(noop_resume),
            destroy: None,
        };
        let handle = (&raw mut prefix).cast::<c_void>();
        // SAFETY: handle points to a live CoroFramePrefix with a non-null
        // resume slot, then we null it to model the final-suspend transition.
        unsafe {
            assert!(!coro_done(handle), "live resume slot => not done");
            assert!(!hew_cont_done(handle), "ABI mirror agrees: not done");
            (*handle.cast::<CoroFramePrefix>()).resume = None;
            assert!(coro_done(handle), "nulled resume slot => done");
            assert!(hew_cont_done(handle), "ABI mirror agrees: done");
            assert_eq!(
                hew_cont_poll(handle, ptr::null_mut()),
                ResumePoll::Ready,
                "poll reports Ready once done"
            );
        }
    }
}
