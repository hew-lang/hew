//! LLVM switched-resume continuation handles and dispatch crash cleanup.
//!
//! LLVM owns coroutine layout and may elide a frame into its caller. Handle
//! operations read only the shared resume/destroy prefix. Heap allocation and
//! deallocation alone access the private allocation header.
//!
//! Drivers serialize resume and destruction. Checked invocations cooperatively
//! cancel and drain typed cleanup before destroying their completed frames.
//! Actor dispatch crash-state escrow has its own scheduler-owned lifetime.

use std::alloc::{alloc, dealloc, handle_alloc_error, Layout};
use std::cell::{Cell, RefCell};
use std::ffi::c_void;
use std::ptr;
use std::sync::atomic::{AtomicU64, Ordering};

use crate::mem::{hew_alloc, hew_dealloc};

/// Alignment supplied to LLVM's coroutine identity and preserved by the heap
/// allocation header.
const FRAME_ALIGN: usize = 16;

/// Maximum alignment requested for actor-state crash snapshots. Hew's current
/// target ABIs require at most 16 bytes for generated state, while 64 leaves
/// conservative headroom without turning an unusually aligned allocator
/// address (for example, a page boundary) into a multi-kilobyte layout request.
const MAX_STATE_ESCROW_ALIGN: usize = 64;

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

/// `hew_cont_crash_cleanup_arm` result indicating malformed relocation input
/// or a snapshot allocation that could not be represented. Zero is reserved
/// for the ordinary "no active dispatch scope" no-op.
pub const CRASH_CLEANUP_ARM_FAILED: u64 = u64::MAX;

/// Rust-authored cleanup callbacks may explicitly use `C-unwind`, allowing the
/// drain to quarantine their unwind on compatible host builds. Generated LLVM
/// cleanup thunks call plain-`C` runtime symbols: a Rust panic in one of those
/// symbols is process-fatal at that boundary and never reaches this quarantine.
type CrashCleanupThunk = unsafe extern "C-unwind" fn(*mut c_void);
type StateCrashCleanupThunk = unsafe extern "C" fn(*mut c_void);

/// Actor-state drop callback preserving the exact calling convention of its
/// source without transmuting between `extern "C"` and `extern "C-unwind"`.
enum StateDropCallback {
    PlainC(StateCrashCleanupThunk),
    #[cfg(test)]
    CUnwind(CrashCleanupThunk),
}

/// Owned actor-state escrow buffer released automatically on drop unless taken
/// for reuse or explicit snapshot teardown.
#[derive(Default)]
struct EscrowBuf {
    ptr: *mut u8,
    size: u64,
    align: u64,
}

impl Drop for EscrowBuf {
    fn drop(&mut self) {
        let ptr = std::mem::replace(&mut self.ptr, ptr::null_mut());
        if !ptr.is_null() {
            // SAFETY: the escrow buffer was allocated with exactly this
            // recorded size and alignment via `hew_alloc`.
            unsafe { hew_dealloc(ptr, self.size, self.align) };
        }
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
enum CrashCleanupRunState {
    #[default]
    Pending,
    Running,
    Done,
}

/// How a typed slot may be escrowed for cleanup after a caught dispatch unwind.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[repr(u32)]
pub enum CrashCleanupRelocation {
    /// The `ElabDrop` ritual is valid on an ABI-aligned bytewise snapshot.
    Bitwise = 0,
}

/// Where crash cleanup reads the current value.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[repr(u32)]
pub enum CrashCleanupStorage {
    /// The slot lies on a nested synchronous helper stack. Runtime keeps an
    /// ABI-aligned emergency byte snapshot because that helper stack is gone
    /// when the scheduler catches the unwind.
    Snapshot = 1,
}

struct CrashCleanupEntry {
    token: u64,
    owner_registry: *mut CrashCleanupRegistry,
    slot: *mut c_void,
    snapshot: *mut u8,
    size: u64,
    align: u64,
    thunk: CrashCleanupThunk,
    storage: CrashCleanupStorage,
    relocation: CrashCleanupRelocation,
    active: bool,
    order: u64,
    run_state: CrashCleanupRunState,
}

#[derive(Default)]
struct CrashCleanupRegistry {
    /// Entries remain boxed so registry mutation cannot move them while crash
    /// drain owns their typed metadata. Compiler-held tokens are independent,
    /// process-unique generations: a freed Box address can never make a stale
    /// token name a later logical entry.
    entries: Vec<*mut CrashCleanupEntry>,
    next_order: u64,
    /// Dispatch scopes escrow the actor's complete state. The
    /// snapshot is kept structurally drop-safe across field updates by the
    /// generated begin/prepare transaction hooks below.
    state_source: *mut u8,
    state_snapshot: *mut u8,
    state_size: u64,
    state_align: u64,
    state_drop: Option<StateDropCallback>,
    state_run_state: CrashCleanupRunState,
    /// A generated field replacement transaction has begun changing the
    /// escrow's ownership shape. Once true, even a host-only caught Rust unwind
    /// cannot return typed state authority to the original live wrapper: its
    /// field bytes may already name a partially finalized value.
    state_mutation_began: bool,
    /// An actor-state overwrite has neutralized its old escrow field and may
    /// be running a non-idempotent old-value finalizer. Hardware faults,
    /// intentional traps, and unwind attempts in this interval are all
    /// process-fatal; no actor recovery may abandon indeterminate authority.
    state_finalizer_critical: bool,
}

/// Process-wide non-reusing crash-cleanup identity source.
///
/// Zero is the benign "no active dispatch scope" token and `u64::MAX` is the
/// hard-failure sentinel, so neither is ever issued. Exhaustion fails closed
/// rather than wrapping and reviving an ancient token.
static NEXT_CRASH_CLEANUP_TOKEN: AtomicU64 = AtomicU64::new(1);

fn next_crash_cleanup_token() -> Option<u64> {
    NEXT_CRASH_CLEANUP_TOKEN
        .fetch_update(Ordering::Relaxed, Ordering::Relaxed, |next| {
            (next < CRASH_CLEANUP_ARM_FAILED).then(|| next + 1)
        })
        .ok()
}

/// Inline-2 stack of active dispatch crash-cleanup scopes so parking a turn
/// avoids a fresh heap allocation when another turn runs on the same worker.
type DispatchCrashCleanupScopes = smallvec::SmallVec<[*mut CrashCleanupRegistry; 2]>;

/// Most distinct-layout state escrow buffers kept per worker thread so
/// alternating between actors of different state sizes avoids reallocating.
const ESCROW_POOL_DEPTH: usize = 8;

/// Take a cached escrow buffer matching `(size, align)` from this thread's
/// pool, or null when none is cached.
fn take_escrow_buf(size: u64, align: u64) -> *mut u8 {
    SPARE_ESCROW_BUFS
        .try_with(|pool| {
            let Ok(mut pool) = pool.try_borrow_mut() else {
                return ptr::null_mut();
            };
            let Some(idx) = pool
                .iter()
                .rposition(|buf| buf.size == size && buf.align == align)
            else {
                return ptr::null_mut();
            };
            let mut buf = pool.swap_remove(idx);
            std::mem::replace(&mut buf.ptr, ptr::null_mut())
        })
        .unwrap_or(ptr::null_mut())
}

/// Return a discarded normal-dispatch escrow buffer to this thread's pool,
/// evicting the oldest entry if the pool is full.
fn recycle_escrow_buf(buf: EscrowBuf) {
    if buf.ptr.is_null() {
        return;
    }
    let _ = SPARE_ESCROW_BUFS.try_with(|pool| {
        if let Ok(mut pool) = pool.try_borrow_mut() {
            if pool.len() >= ESCROW_POOL_DEPTH {
                drop(pool.remove(0));
            }
            pool.push(buf);
        }
    });
}

thread_local! {
    /// Scheduler-bracketed cooperative crash domains. Ordinary handler and
    /// free-function stack owners attach here. Native and unwind-capable host
    /// recovery detach and drain the top scope; normal completion discards its state
    /// escrow only after generated lexical owners have retired their tokens.
    /// The production wasm32-wasip1 panic=abort artifact has no unwind edge.
    static DISPATCH_CRASH_CLEANUP_SCOPES: RefCell<DispatchCrashCleanupScopes> =
        RefCell::new(DispatchCrashCleanupScopes::new());

    /// Non-zero while a detached registry is invoking generated finalizers.
    /// Registration and recovery APIs fail closed in this phase so re-entry
    /// cannot attach to, or accidentally pop, an older dispatch scope.
    static CRASH_CLEANUP_DRAIN_DEPTH: Cell<u32> = const { Cell::new(0) };

    /// One normally completed dispatch registry kept for this thread's next
    /// dispatch so a turn does not allocate it.
    static SPARE_DISPATCH_REGISTRY: SpareDispatchRegistry =
        const { SpareDispatchRegistry(Cell::new(ptr::null_mut())) };

    /// Inline-8 pool of normally discarded escrow buffers kept on this thread
    /// so switching between actors with different state sizes reuses each
    /// actor's buffer without reallocating.
    static SPARE_ESCROW_BUFS: RefCell<smallvec::SmallVec<[EscrowBuf; ESCROW_POOL_DEPTH]>> =
        RefCell::new(smallvec::SmallVec::new());
}

/// Owner of the thread's spare registry; frees it at thread exit.
struct SpareDispatchRegistry(Cell<*mut CrashCleanupRegistry>);

impl Drop for SpareDispatchRegistry {
    fn drop(&mut self) {
        let spare = self.0.replace(ptr::null_mut());
        if !spare.is_null() {
            // SAFETY: the slot exclusively owns a reset registry box.
            drop(unsafe { Box::from_raw(spare) });
        }
    }
}

/// Take this thread's spare registry, or a new one.
#[expect(
    clippy::unnecessary_box_returns,
    reason = "the registry is published by address to the dispatch scope stack"
)]
fn take_dispatch_registry() -> Box<CrashCleanupRegistry> {
    let spare = SPARE_DISPATCH_REGISTRY
        .try_with(|slot| slot.0.replace(ptr::null_mut()))
        .unwrap_or(ptr::null_mut());
    if spare.is_null() {
        Box::default()
    } else {
        // SAFETY: the slot held the sole owner of a reset registry box.
        unsafe { Box::from_raw(spare) }
    }
}

/// Keep a normally discarded registry for reuse, or free it when this thread
/// already holds a spare.
fn recycle_dispatch_registry(mut registry: Box<CrashCleanupRegistry>) {
    let entries = std::mem::take(&mut registry.entries);
    debug_assert!(entries.is_empty());
    *registry = CrashCleanupRegistry {
        entries,
        ..CrashCleanupRegistry::default()
    };
    let raw = Box::into_raw(registry);
    let kept = SPARE_DISPATCH_REGISTRY
        .try_with(|slot| {
            if slot.0.get().is_null() {
                slot.0.set(raw);
                true
            } else {
                false
            }
        })
        .unwrap_or(false);
    if !kept {
        // SAFETY: the registry was not published to the slot; dropping it
        // reclaims both the box and its cached `EscrowBuf`.
        drop(unsafe { Box::from_raw(raw) });
    }
}

struct CrashCleanupDrainGuard;

#[inline]
fn publish_crash_cleanup_drain_to_signal_handler(active: bool) {
    crate::platform::executor::publish_crash_cleanup_drain_to_signal_handler(active);
}

impl CrashCleanupDrainGuard {
    fn enter() -> Option<Self> {
        CRASH_CLEANUP_DRAIN_DEPTH.with(|depth| {
            let current = depth.get();
            let next = current.checked_add(1)?;
            depth.set(next);
            if current == 0 {
                publish_crash_cleanup_drain_to_signal_handler(true);
            }
            Some(Self)
        })
    }
}

impl Drop for CrashCleanupDrainGuard {
    fn drop(&mut self) {
        CRASH_CLEANUP_DRAIN_DEPTH.with(|depth| {
            let next = depth.get().saturating_sub(1);
            depth.set(next);
            if next == 0 {
                publish_crash_cleanup_drain_to_signal_handler(false);
            }
        });
    }
}

/// Whether this thread is executing a detached crash-cleanup finalizer.
///
/// Trap bridges use this to reject a nested unwind. A finalizer that
/// traps may already have performed non-idempotent work; retrying it or jumping
/// over the durable drain would make memory safety unknowable. The supported
/// policy is therefore: Rust unwinds are caught per entry where unwinding is
/// available, while Hew/hardware traps during finalization abort the process
/// deterministically with a diagnostic.
pub(crate) fn crash_cleanup_drain_active() -> bool {
    CRASH_CLEANUP_DRAIN_DEPTH.with(|depth| depth.get() != 0)
}

/// Reject a cooperative trap raised by a cleanup finalizer.
///
/// An unwind would abandon a registry whose current entry is Running and
/// may already have performed a non-idempotent close. There is no sound retry
/// point. Rust panics crossing the `C-unwind` callback are caught per entry;
/// Hew traps take this explicit process-fatal edge instead.
pub(crate) fn abort_if_crash_cleanup_finalizer_trap(kind: &str) {
    if crash_cleanup_drain_active() || crate::signal::state_field_finalizer_active() {
        eprintln!(
            "fatal: {kind} raised during crash-cleanup finalization; refusing to retry a partially executed finalizer"
        );
        std::process::abort();
    }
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

/// Run one arbitrary crash-cleanup callback without allowing its unwind to
/// escape the runtime's recovery boundary.
fn run_quarantined_crash_cleanup(callback: impl FnOnce()) -> bool {
    let Err(payload) = std::panic::catch_unwind(std::panic::AssertUnwindSafe(callback)) else {
        return false;
    };
    crate::util::quarantine_panic_payload(payload);
    true
}

unsafe fn free_crash_cleanup_entry(entry: *mut CrashCleanupEntry, run: bool) -> bool {
    if entry.is_null() {
        return false;
    }
    // SAFETY: every pointer stored in a registry came from Box::into_raw and
    // is removed exactly once before this reconstruction.
    let mut entry = unsafe { Box::from_raw(entry) };
    let mut faulted = false;
    if run && entry.active && entry.run_state == CrashCleanupRunState::Pending {
        // Commit Running before crossing into arbitrary generated code. If the
        // callback faults, it is never retried: resource finalizers are not
        // generally idempotent and may have completed a partial close.
        entry.run_state = CrashCleanupRunState::Running;
        let cleanup_slot = entry.snapshot.cast();
        // SAFETY: codegen supplied the exact `void(ptr)` ElabDrop thunk for
        // this ABI-aligned byte snapshot. It remains live
        // throughout the call and the abandoned original will never be dropped.
        // A genuinely unwind-capable `C-unwind` callback (including the
        // Rust-authored test/plugin boundary) is quarantined here. Generated
        // LLVM thunks call plain-C runtime symbols, whose Rust panic policy is
        // process-fatal before this catch can observe an Err.
        faulted = run_quarantined_crash_cleanup(|| unsafe {
            (entry.thunk)(cleanup_slot);
        });
        entry.run_state = CrashCleanupRunState::Done;
    }
    if !entry.snapshot.is_null() {
        // SAFETY: snapshot storage, when present, was allocated by arm with the
        // exact stored size/alignment.
        unsafe { hew_dealloc(entry.snapshot, entry.size, entry.align) };
    }
    faulted
}

unsafe fn free_dispatch_state_snapshot(registry: &mut CrashCleanupRegistry, run: bool) -> bool {
    let snapshot = std::mem::replace(&mut registry.state_snapshot, ptr::null_mut());
    if snapshot.is_null() {
        return false;
    }
    let mut faulted = false;
    if run {
        if let Some(drop) = registry.state_drop.take() {
            // SAFETY: dispatch begin copied a fully initialized actor state and
            // every generated field update cleared its range before a
            // potentially trapping release, publishing new bytes only after
            // the replacement became valid. The generated state-drop thunk is
            // therefore valid for this escrow even after an unwind.
            registry.state_run_state = CrashCleanupRunState::Running;
            // This catch remains defensive for a callback that can genuinely
            // cross C-unwind. Current generated state-drop thunks call plain-C
            // runtime symbols and therefore have process-fatal panic behaviour.
            faulted = run_quarantined_crash_cleanup(|| match drop {
                // SAFETY: the state snapshot and generated descriptor remain
                // live for this detached registry's exclusive drain.
                StateDropCallback::PlainC(drop_fn) => unsafe { drop_fn(snapshot.cast()) },
                #[cfg(test)]
                // SAFETY: the test callback uses `C-unwind` matching its slot.
                StateDropCallback::CUnwind(drop_fn) => unsafe { drop_fn(snapshot.cast()) },
            });
            registry.state_run_state = CrashCleanupRunState::Done;
        }
    }
    // SAFETY: begin allocated the escrow with this exact size/alignment.
    unsafe { hew_dealloc(snapshot, registry.state_size, registry.state_align) };
    faulted
}

unsafe fn free_crash_cleanup_registry(
    registry: *mut CrashCleanupRegistry,
    run_entries: bool,
    run_state: bool,
) -> bool {
    if registry.is_null() {
        return false;
    }
    let Some(_drain_guard) = CrashCleanupDrainGuard::enter() else {
        eprintln!("fatal: crash-cleanup drain nesting depth overflow");
        std::process::abort();
    };
    // SAFETY: the registry was detached from its sole TLS owner before
    // this reconstruction.
    let mut registry = unsafe { Box::from_raw(registry) };
    let mut entries = std::mem::take(&mut registry.entries);
    entries.sort_unstable_by_key(|entry| {
        // SAFETY: every registry member is a live stable box.
        unsafe { (**entry).order }
    });
    let mut faulted = false;
    for entry in entries.into_iter().rev() {
        // SAFETY: detachment transferred the sole typed authority here.
        faulted |= unsafe { free_crash_cleanup_entry(entry, run_entries) };
    }
    if !run_entries && !run_state {
        // A normal discard runs no finalizer: keep the escrow buffer and the
        // registry for this thread's next dispatch.
        let snapshot = std::mem::replace(&mut registry.state_snapshot, ptr::null_mut());
        if !snapshot.is_null() {
            recycle_escrow_buf(EscrowBuf {
                ptr: snapshot,
                size: registry.state_size,
                align: registry.state_align,
            });
        }
        recycle_dispatch_registry(registry);
        return faulted;
    }
    // Actor state predates every lexical owner, so it is released last.
    // SAFETY: detachment transferred sole ownership of the escrow allocation
    // and generated typed drop metadata to this drain.
    faulted |= unsafe { free_dispatch_state_snapshot(&mut registry, run_state) };
    faulted
}

fn crash_cleanup_ranges_overlap(
    lhs_slot: *mut c_void,
    lhs_size: u64,
    rhs_slot: *mut c_void,
    rhs_size: u64,
) -> bool {
    let (Ok(lhs_size), Ok(rhs_size)) = (usize::try_from(lhs_size), usize::try_from(rhs_size))
    else {
        return true;
    };
    let lhs_start = lhs_slot as usize;
    let rhs_start = rhs_slot as usize;
    let (Some(lhs_end), Some(rhs_end)) = (
        lhs_start.checked_add(lhs_size),
        rhs_start.checked_add(rhs_size),
    ) else {
        return true;
    };
    lhs_start < rhs_end && rhs_start < lhs_end
}

fn parse_crash_cleanup_storage(value: u32) -> Option<CrashCleanupStorage> {
    match value {
        value if value == CrashCleanupStorage::Snapshot as u32 => {
            Some(CrashCleanupStorage::Snapshot)
        }
        _ => None,
    }
}

fn parse_crash_cleanup_relocation(value: u32) -> Option<CrashCleanupRelocation> {
    match value {
        value if value == CrashCleanupRelocation::Bitwise as u32 => {
            Some(CrashCleanupRelocation::Bitwise)
        }
        _ => None,
    }
}

fn validate_crash_cleanup_slot(slot: *mut c_void, size: u64, align: u64) -> bool {
    let Ok(align_host) = usize::try_from(align) else {
        return false;
    };
    !slot.is_null()
        && size != 0
        && align_host != 0
        && align_host.is_power_of_two()
        && (slot as usize).is_multiple_of(align_host)
}

unsafe fn copy_crash_cleanup_snapshot(entry: &mut CrashCleanupEntry, slot: *mut c_void) -> bool {
    let Ok(align_host) = usize::try_from(entry.align) else {
        return false;
    };
    if align_host == 0 || !align_host.is_power_of_two() {
        return false;
    }
    let Ok(size_host) = usize::try_from(entry.size) else {
        return false;
    };
    if entry.snapshot.is_null() {
        // Perform every fallible descriptor conversion before allocating so a
        // rejected new arm cannot strand an unpublished snapshot pointer.
        // SAFETY: hew_alloc validates the DataLayout-derived size/alignment.
        entry.snapshot = unsafe { hew_alloc(entry.size, entry.align) };
        if entry.snapshot.is_null() {
            return false;
        }
    }
    if !(entry.snapshot as usize).is_multiple_of(align_host) {
        // An allocator contract violation must still fail atomically: release
        // the unpublished escrow before returning the hard-failure sentinel.
        let snapshot = std::mem::replace(&mut entry.snapshot, ptr::null_mut());
        // SAFETY: snapshot came from the matching allocation immediately above
        // or an earlier successful arm with the same immutable descriptor.
        unsafe { hew_dealloc(snapshot, entry.size, entry.align) };
        return false;
    }
    // SAFETY: generated code guarantees the slot holds an initialized value of
    // exactly this descriptor type; the snapshot is a distinct matching block.
    unsafe {
        ptr::copy_nonoverlapping(slot.cast::<u8>(), entry.snapshot, size_host);
    }
    true
}

/// Arm or reactivate one exact typed owner for native crash recovery.
///
/// A zero `token` creates a stable entry in the active dispatch scope. A
/// non-zero token reactivates that entry after reassignment without changing
/// its first-activation order. Each entry keeps an ABI-aligned emergency copy
/// of a synchronous helper's stack slot.
///
/// Returns zero only for a new arm when no dispatch scope is active,
/// [`CRASH_CLEANUP_ARM_FAILED`] for every hard error, or the stable token.
///
/// # Safety
///
/// `slot` must point to a live initialized value of the descriptor type
/// represented by `size`, `align`, and `thunk`. A non-zero `token` must have
/// been returned by an earlier arm of the currently active dispatch scope and
/// must not have been retired.
pub unsafe extern "C" fn hew_cont_crash_cleanup_arm(
    token: u64,
    slot: *mut c_void,
    size: u64,
    align: u64,
    thunk: Option<CrashCleanupThunk>,
    storage: u32,
    relocation: u32,
) -> u64 {
    let Some(registry) = active_dispatch_cleanup_registry() else {
        return if token == 0 {
            0
        } else {
            CRASH_CLEANUP_ARM_FAILED
        };
    };
    let (Some(thunk), Some(storage), Some(relocation)) = (
        thunk,
        parse_crash_cleanup_storage(storage),
        parse_crash_cleanup_relocation(relocation),
    ) else {
        return CRASH_CLEANUP_ARM_FAILED;
    };
    if align == 0 || !align.is_power_of_two() || !validate_crash_cleanup_slot(slot, size, align) {
        return CRASH_CLEANUP_ARM_FAILED;
    }

    // SAFETY: the executing frame has exclusive access to its registry.
    let registry = unsafe { &mut *registry };

    let entry = if token == 0 {
        None
    } else {
        if token == CRASH_CLEANUP_ARM_FAILED {
            return CRASH_CLEANUP_ARM_FAILED;
        }
        let Some(entry) = registry.entries.iter().copied().find(|entry| {
            // SAFETY: all registry members remain live until removed by
            // retirement or whole-frame drain.
            unsafe { (**entry).token == token }
        }) else {
            return CRASH_CLEANUP_ARM_FAILED;
        };
        Some(entry)
    };

    if registry.entries.iter().any(|candidate| {
        if Some(*candidate) == entry {
            return false;
        }
        // SAFETY: all registry members are live stable boxes.
        let candidate = unsafe { &**candidate };
        candidate.active && crash_cleanup_ranges_overlap(candidate.slot, candidate.size, slot, size)
    }) {
        return CRASH_CLEANUP_ARM_FAILED;
    }

    if let Some(entry) = entry {
        // SAFETY: membership proves this is a live stable entry in the current
        // owner frame.
        let entry = unsafe { &mut *entry };
        if entry.owner_registry != ptr::from_mut(registry)
            || entry.active
            || entry.slot != slot
            || entry.size != size
            || entry.align != align
            || entry.thunk as usize != thunk as usize
            || entry.storage != storage
            || entry.relocation != relocation
        {
            return CRASH_CLEANUP_ARM_FAILED;
        }
        // SAFETY: descriptor and allocation metadata were proven unchanged.
        if !unsafe { copy_crash_cleanup_snapshot(entry, slot) } {
            return CRASH_CLEANUP_ARM_FAILED;
        }
        entry.active = true;
        entry.run_state = CrashCleanupRunState::Pending;
        return token;
    }

    let Some(order) = registry.next_order.checked_add(1) else {
        return CRASH_CLEANUP_ARM_FAILED;
    };
    let Some(token) = next_crash_cleanup_token() else {
        return CRASH_CLEANUP_ARM_FAILED;
    };
    registry.next_order = order;
    let mut boxed = Box::new(CrashCleanupEntry {
        token,
        owner_registry: ptr::from_mut(registry),
        slot,
        snapshot: ptr::null_mut(),
        size,
        align,
        thunk,
        storage,
        relocation,
        active: false,
        order,
        run_state: CrashCleanupRunState::Pending,
    });
    // SAFETY: the entry is not yet published and its descriptor is complete.
    if !unsafe { copy_crash_cleanup_snapshot(&mut boxed, slot) } {
        return CRASH_CLEANUP_ARM_FAILED;
    }
    boxed.active = true;
    let entry = Box::into_raw(boxed);
    registry.entries.push(entry);
    token
}

/// Temporarily deactivate an entry before an ownership transfer, drop, or
/// overwrite. The stable token and first-activation order remain available for
/// a later reassignment/reactivation.
///
/// # Safety
///
/// A non-zero `token` must have been returned by
/// [`hew_cont_crash_cleanup_arm`] for the currently active dispatch scope and
/// must still name an active, unretired entry.
#[must_use]
pub unsafe extern "C" fn hew_cont_crash_cleanup_deactivate(token: u64) -> bool {
    if token == 0 {
        return true;
    }
    if token == CRASH_CLEANUP_ARM_FAILED {
        return false;
    }
    let Some(registry) = active_dispatch_cleanup_registry() else {
        return false;
    };
    // Resolve the process-unique generation through the live owner registry.
    // A forged/stale FFI integer therefore fails closed without becoming an
    // arbitrary raw-pointer read or aliasing a recycled allocation address.
    // SAFETY: the executing frame exclusively owns its registry.
    let entries = unsafe { &(*registry).entries };
    let Some(&entry) = entries.iter().find(|entry| {
        // SAFETY: all registry members are live stable boxes.
        unsafe { (***entry).token == token }
    }) else {
        return false;
    };
    // SAFETY: registry membership proves a live stable token.
    let entry = unsafe { &mut *entry };
    if entry.owner_registry != registry || !entry.active {
        return false;
    }
    entry.active = false;
    true
}

/// Permanently retire a stable entry at lexical lifetime end.
///
/// # Safety
///
/// A non-zero `token` must have been returned by
/// [`hew_cont_crash_cleanup_arm`] for the currently active dispatch scope and
/// must not already have been retired.
#[must_use]
pub unsafe extern "C" fn hew_cont_crash_cleanup_retire(token: u64) -> bool {
    if token == 0 {
        return true;
    }
    if token == CRASH_CLEANUP_ARM_FAILED {
        return false;
    }
    let Some(registry) = active_dispatch_cleanup_registry() else {
        return false;
    };
    // SAFETY: the dispatch scope excludes concurrent registry mutation.
    let entries = unsafe { &mut (*registry).entries };
    let Some(index) = entries.iter().position(|entry| {
        // SAFETY: all registry members are live stable boxes.
        unsafe { (**entry).token == token && (**entry).owner_registry == registry }
    }) else {
        return false;
    };
    let removed = entries.remove(index);
    // SAFETY: removal transfers sole ownership of the stable entry.
    unsafe { free_crash_cleanup_entry(removed, false) };
    true
}

fn active_dispatch_cleanup_registry() -> Option<*mut CrashCleanupRegistry> {
    if crash_cleanup_drain_active() {
        return None;
    }
    DISPATCH_CRASH_CLEANUP_SCOPES.with(|scopes| scopes.borrow().last().copied())
}

/// Open one cooperative scheduler dispatch crash domain.
///
/// The actor-state bytes are escrowed before generated handler code runs. The
/// state snapshot is not an independent live owner on the normal path: it is
/// raw-discarded at dispatch completion. Crash recovery instead runs the
/// generated state-drop thunk on the escrow and later raw-frees the abandoned
/// original state wrapper.
///
/// Returns `false` only when the state escrow could not be represented.
///
/// # Safety
///
/// `state`, when non-null, must name `state_size` initialized bytes and remain
/// live through the matching finish/recover call. `state_drop` must be the
/// generated typed drop thunk for those bytes.
pub(crate) unsafe fn begin_dispatch_crash_cleanup(
    state: *mut c_void,
    state_size: usize,
    state_drop: Option<StateCrashCleanupThunk>,
) -> bool {
    if crash_cleanup_drain_active() {
        return false;
    }
    let mut registry = take_dispatch_registry();
    if !state.is_null() && state_size != 0 {
        let Ok(state_size_u64) = u64::try_from(state_size) else {
            recycle_dispatch_registry(registry);
            return false;
        };
        if let Some(drop_cb) = state_drop {
            // Derive a conservative effective alignment from the live state
            // allocation itself. Every valid LLVM actor-state layout's ABI
            // alignment divides this address, so allocating the escrow at the
            // address's largest power-of-two divisor is at least as aligned as the
            // generated typed drop thunk requires. This avoids assuming that every
            // actor state fits the coroutine frame's fixed 16-byte alignment.
            let state_addr = state as usize;
            let state_align = (1usize << state_addr.trailing_zeros()).min(MAX_STATE_ESCROW_ALIGN);
            let Ok(state_align_u64) = u64::try_from(state_align) else {
                recycle_dispatch_registry(registry);
                return false;
            };
            let snapshot = take_escrow_buf(state_size_u64, state_align_u64);
            let snapshot = if snapshot.is_null() {
                // SAFETY: hew_alloc validates this non-zero, power-of-two layout.
                unsafe { hew_alloc(state_size_u64, state_align_u64) }
            } else {
                snapshot
            };
            if snapshot.is_null() {
                recycle_dispatch_registry(registry);
                return false;
            }
            // SAFETY: caller guarantees the source range; snapshot is a distinct
            // allocation of the exact same size.
            unsafe { ptr::copy_nonoverlapping(state.cast::<u8>(), snapshot, state_size) };
            registry.state_snapshot = snapshot;
            registry.state_align = state_align_u64;
            registry.state_drop = Some(StateDropCallback::PlainC(drop_cb));
        }
        registry.state_source = state.cast();
        registry.state_size = state_size_u64;
    }
    let registry = Box::into_raw(registry);
    DISPATCH_CRASH_CLEANUP_SCOPES.with(|scopes| scopes.borrow_mut().push(registry));
    true
}

fn take_dispatch_crash_cleanup_registry() -> Option<*mut CrashCleanupRegistry> {
    if crash_cleanup_drain_active() {
        return None;
    }
    DISPATCH_CRASH_CLEANUP_SCOPES.with(|scopes| scopes.borrow_mut().pop())
}

/// Close a normally returned dispatch scope.
///
/// Returns false if generated code left a typed lexical token registered. The
/// scheduler treats that as a compiler/runtime invariant failure rather than
/// silently discarding an owner.
pub(crate) unsafe fn finish_dispatch_crash_cleanup() -> bool {
    let Some(registry) = take_dispatch_crash_cleanup_registry() else {
        return false;
    };
    // SAFETY: detachment gives this function sole registry access.
    let has_entries = unsafe { !(*registry).entries.is_empty() };
    // A normal return after an unclosed non-idempotent finalizer phase is a
    // compiler/runtime invariant failure, not a recoverable cleanup omission.
    // SAFETY: detachment gives this function sole registry access.
    if unsafe { (*registry).state_finalizer_critical } {
        hew_dispatch_state_cleanup_abort_invariant();
    }
    // SAFETY: normal return owns the original actor state and every lexical
    // value; discard escrow bytes only, never run typed drops.
    let faulted = unsafe { free_crash_cleanup_registry(registry, false, false) };
    debug_assert!(!faulted, "normal cleanup discard cannot invoke finalizers");
    !has_entries
}

/// Drain a crash-abandoned dispatch scope in lexical LIFO order.
///
/// `drop_state` is true for cooperative Hew actor crashes. Test-only/raw Rust
/// unwinds on an unwind-capable host parity build may drain abandoned lexical
/// owners while preserving the original state. Production wasm32-wasip1 is
/// panic=abort and has no recoverable unwind edge.
#[cfg(test)]
unsafe fn recover_dispatch_crash_cleanup(drop_state: bool) -> bool {
    // SAFETY: this wrapper forwards the caller's exclusive recovery authority.
    let outcome = unsafe { recover_dispatch_crash_cleanup_with_outcome(drop_state) };
    outcome.registry_found && !outcome.finalizer_faulted
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(crate) struct DispatchCrashCleanupOutcome {
    pub registry_found: bool,
    /// The detached escrow held the only remaining typed drop authority for
    /// actor state and has now consumed/quarantined it. Final actor teardown
    /// must raw-free the original wrapper without invoking `state_drop` again.
    pub state_authority_consumed: bool,
    pub finalizer_faulted: bool,
}

/// Outcome-bearing crash drain used by schedulers to transfer actor-state
/// teardown authority explicitly. The bool wrapper above remains for existing
/// frame/registry callers that only need success/failure.
pub(crate) unsafe fn recover_dispatch_crash_cleanup_with_outcome(
    drop_state: bool,
) -> DispatchCrashCleanupOutcome {
    let Some(registry) = take_dispatch_crash_cleanup_registry() else {
        return DispatchCrashCleanupOutcome::default();
    };
    // No failure may actor-recover from an indeterminate old-value finalizer.
    // A rejected prepare call leaves the phase active; only a later successful
    // exact-token preparation can close it.
    // SAFETY: detachment transfers exclusive registry ownership here.
    if unsafe { (*registry).state_finalizer_critical } {
        hew_dispatch_state_cleanup_abort_invariant();
    }
    // SAFETY: the registry has been detached from TLS and is exclusively ours.
    // A non-null state snapshot exists iff begin accepted a generated typed
    // state drop. Once its invocation begins it must never be retried, even if
    // that finalizer faults after partially closing a resource.
    let state_mutation_began = unsafe { (*registry).state_mutation_began };
    let consume_state = drop_state || state_mutation_began;
    // SAFETY: the detached registry remains exclusively owned here until the
    // drain call below consumes it.
    let state_authority_consumed =
        consume_state && unsafe { !(*registry).state_snapshot.is_null() };
    // Detach before calling arbitrary generated/user cleanup code so re-entry
    // cannot observe a half-drained scope.
    // SAFETY: the popped TLS entry transfers sole registry ownership here.
    let faulted = unsafe { free_crash_cleanup_registry(registry, true, consume_state) };
    if faulted {
        eprintln!(
            "hew: crash-cleanup finalizer panicked; the failed owner was quarantined and remaining owners were drained"
        );
    }
    DispatchCrashCleanupOutcome {
        registry_found: true,
        state_authority_consumed,
        finalizer_faulted: faulted,
    }
}

fn dispatch_state_snapshot_range(
    field: *mut c_void,
    size: u64,
) -> Option<(*mut CrashCleanupRegistry, *mut u8, *mut u8, usize)> {
    let registry = active_dispatch_cleanup_registry()?;
    let size = usize::try_from(size).ok()?;
    if field.is_null() || size == 0 {
        return None;
    }
    // SAFETY: the active scheduler scope exclusively owns this registry;
    // read its fields through the single raw pointer without creating an
    // intermediate `&mut` reference that Stacked Borrows would invalidate on
    // later raw reads.
    let (state_source, state_size, state_snapshot) = unsafe {
        (
            (*registry).state_source,
            (*registry).state_size,
            (*registry).state_snapshot,
        )
    };
    let source_start = state_source as usize;
    let field_start = field as usize;
    let offset = field_start.checked_sub(source_start)?;
    let state_size = usize::try_from(state_size).ok()?;
    if offset.checked_add(size)? > state_size {
        return None;
    }
    // SAFETY: the validated range lies in both equal-sized source/snapshot
    // allocations.
    let snapshot = if state_snapshot.is_null() {
        ptr::null_mut()
    } else {
        // SAFETY: offset + size was checked inside the escrow range above.
        unsafe { state_snapshot.add(offset) }
    };
    // SAFETY: offset + size was checked within the live source range above.
    Some(unsafe { (registry, state_source.add(offset), snapshot, size) })
}

unsafe fn reset_state_finalizer_critical(registry: *mut CrashCleanupRegistry) {
    // SAFETY: callers hold exclusive active or detached registry authority.
    if unsafe { (*registry).state_finalizer_critical } {
        // Keep the signal-visible depth active until registry state is closed.
        // SAFETY: callers hold exclusive active or detached registry authority.
        unsafe { (*registry).state_finalizer_critical = false };
        if !crate::signal::leave_state_field_finalizer() {
            hew_dispatch_state_cleanup_abort_invariant();
        }
    }
}

/// Enter the non-idempotent actor-state overwrite phase and neutralize the old
/// escrow field before generated code begins its release ritual.
///
/// All validation precedes mutation. Once accepted, hardware faults,
/// intentional Hew traps, and unwind attempts are process-fatal until
/// prepare/prepare-transfer establishes replacement escrow authority.
///
/// # Safety
///
/// `field..field+size` must be a live field range in the current actor state.
pub unsafe extern "C" fn hew_dispatch_state_cleanup_begin_replace(
    field: *mut c_void,
    size: u64,
) -> bool {
    let Some((registry, _source, snapshot, size)) = dispatch_state_snapshot_range(field, size)
    else {
        return false;
    };
    // SAFETY: range validation returned the exclusively active registry.
    if unsafe { (*registry).state_finalizer_critical } {
        return false;
    }
    // Publish one nested process-fatal phase before changing typed escrow
    // bytes. Overflow cannot wrap to zero and conceal active outer phases.
    if !crate::signal::enter_state_field_finalizer() {
        hew_dispatch_state_cleanup_abort_invariant();
    }
    // SAFETY: no fallible work remains after the signal-visible phase begins.
    unsafe {
        (*registry).state_finalizer_critical = true;
        (*registry).state_mutation_began = true;
    }
    if !snapshot.is_null() {
        // SAFETY: range validation proved `size` writable snapshot bytes.
        unsafe { ptr::write_bytes(snapshot, 0, size) };
    }
    true
}

/// Remove one actor-state field from the crash escrow before its old-value
/// release/overwrite begins. Zero is the generated state-drop spine's neutral
/// representation for every owned state leaf (pointer handles and recursively
/// null-filled aggregates).
///
/// # Safety
///
/// `field..field+size` must be a live field range within the actor state named
/// by the current dispatch cleanup scope.
pub unsafe extern "C" fn hew_dispatch_state_cleanup_clear(field: *mut c_void, size: u64) -> bool {
    let Some((registry, _source, snapshot, size)) = dispatch_state_snapshot_range(field, size)
    else {
        return false;
    };
    if snapshot.is_null() {
        return true;
    }
    // Commit the one-way authority transition before touching snapshot bytes.
    // A caught unwind after this point must consume the typed snapshot and raw
    // free the possibly stale live wrapper.
    // SAFETY: range validation returned the active registry exclusively owned
    // by this dispatch.
    unsafe { (*registry).state_mutation_began = true };
    // SAFETY: range validation above proved `size` writable snapshot bytes.
    unsafe { ptr::write_bytes(snapshot, 0, size) };
    true
}

/// Prepare a fully initialized replacement field in crash escrow before the
/// corresponding live actor-state store becomes observable.
///
/// # Safety
///
/// `replacement..replacement+size` must contain the exact initialized bytes
/// that generated code will subsequently store into `field`; the field range
/// must belong to the current dispatch cleanup scope.
pub unsafe extern "C" fn hew_dispatch_state_cleanup_prepare(
    replacement: *const c_void,
    field: *mut c_void,
    size: u64,
) {
    if replacement.is_null() {
        hew_dispatch_state_cleanup_abort_invariant();
    }
    let Some((registry, _source, snapshot, size)) = dispatch_state_snapshot_range(field, size)
    else {
        hew_dispatch_state_cleanup_abort_invariant();
    };
    // SAFETY: range validation returned the exclusively active registry.
    if unsafe { !(*registry).state_finalizer_critical } {
        hew_dispatch_state_cleanup_abort_invariant();
    }
    // Preparation replaces the neutralized escrow field with the incoming owner
    // after generated code releases the old live field and before it exposes the
    // replacement through the live store. Mark it before copying so a fault
    // during this copy remains process-fatal instead of consuming partial bytes.
    // SAFETY: range validation returned the active registry exclusively owned
    // by this dispatch.
    unsafe { (*registry).state_mutation_began = true };
    if !snapshot.is_null() {
        // SAFETY: caller guarantees the initialized replacement range and range
        // validation proved the snapshot destination range.
        unsafe { ptr::copy_nonoverlapping(replacement.cast::<u8>(), snapshot, size) };
    }
    // Replacement escrow is authoritative before the process-fatal phase is
    // relaxed. SAFETY: registry remains exclusively active.
    unsafe { reset_state_finalizer_critical(registry) };
}

/// Terminate on an impossible post-begin actor-state transaction mismatch.
/// Actor recovery would leak an untracked materialized replacement on the
/// no-source path, so this boundary must never degrade to cooperative panic.
#[cold]
pub extern "C" fn hew_dispatch_state_cleanup_abort_invariant() -> ! {
    eprintln!("hew: actor-state cleanup preparation invariant failed");
    std::process::abort();
}

/// Prepare an actor-state replacement from one active lexical cleanup token
/// before the corresponding live store becomes observable.
///
/// Validation is completed before either authority changes. On `false`, the
/// source token remains active and the escrow is untouched. After validation,
/// the escrow holds the exact replacement bytes and the lexical token is
/// inactive, so recovery has one typed authority before and after the live
/// store.
///
/// # Safety
///
/// `token` must name `owner_source`, the initialized lexical owner being
/// consumed. `replacement..replacement+size` must contain the exact bytes
/// generated code will subsequently store into `field`; it may differ from
/// `owner_source` after borrow-gated materialization.
pub unsafe extern "C" fn hew_dispatch_state_cleanup_prepare_transfer(
    token: u64,
    owner_source: *mut c_void,
    replacement: *const c_void,
    field: *mut c_void,
    size: u64,
) -> bool {
    if token == 0 || token == CRASH_CLEANUP_ARM_FAILED || replacement.is_null() {
        return false;
    }
    let Some((registry, _source, snapshot, size)) = dispatch_state_snapshot_range(field, size)
    else {
        return false;
    };
    // SAFETY: range validation returned the exclusively active registry. A
    // transfer outside the begun replace phase is a compiler/runtime mismatch.
    if unsafe { !(*registry).state_finalizer_critical } {
        return false;
    }
    // Scope the shared borrow of `entries` so it ends before any mutation via
    // `registry` (keeping one consistent raw-pointer derivation).
    let entry_ptr = {
        // SAFETY: the executing generated code exclusively owns its current
        // registry and every member remains boxed until retirement/drain.
        let entries = unsafe { &(*registry).entries };
        entries.iter().copied().find(|entry| {
            // SAFETY: registry membership keeps the stable entry live.
            unsafe { (**entry).token == token }
        })
    };
    let Some(entry_ptr) = entry_ptr else {
        return false;
    };
    // SAFETY: membership above proves the stable entry remains live.
    if unsafe {
        (*entry_ptr).owner_registry != registry
            || !(*entry_ptr).active
            || (*entry_ptr).slot != owner_source
            || usize::try_from((*entry_ptr).size).ok() != Some(size)
    } {
        return false;
    }

    // All validation precedes authority mutation. The following flag write,
    // memcpy, and source deactivation call no generated/user code.
    if !snapshot.is_null() {
        // SAFETY: range validation returned the active state registry, and all
        // source-token validation completed before this authority mutation.
        unsafe { (*registry).state_mutation_began = true };
        // SAFETY: caller guarantees the initialized replacement range;
        // dispatch_state_snapshot_range proved the destination range.
        unsafe { ptr::copy_nonoverlapping(replacement.cast::<u8>(), snapshot, size) };
    }
    // Commit lexical handoff only after the replacement bytes are prepared.
    // SAFETY: membership above proves the stable entry remains live.
    unsafe { (*entry_ptr).active = false };
    // Escrow now owns the replacement and the lexical source is inactive.
    // SAFETY: registry remains exclusively active.
    unsafe { reset_state_finalizer_critical(registry) };
    true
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

/// Destroy a generator's coro **companion** — the heap block a `Generator<Y, R>`
/// value points at, laid out
/// `{ ptr handle, ptr env, ptr env_drop_thunk, ptr out_drop_thunk,
///    i8 started, i8 pending, Y out }`
/// and allocated by codegen via [`hew_cont_frame_alloc`]. The four leading
/// `ptr` fields (handle at offset 0, env at offset `ptr_width`, env-drop thunk
/// at offset `2 * ptr_width`, out-drop thunk at offset `3 * ptr_width`) and the
/// two `i8` flags that follow them are read
/// here at fixed offsets without knowing `Y`.
///
/// This is the SOLE teardown owner of a generator value, called exactly once at
/// the generator's scope-exit drop (or early drop while suspended). It:
///   1. reads the coro handle at offset 0 and [`hew_cont_destroy`]s it — the
///      coro `cleanup` funclet drops every value the body still owns in its
///      frame, then frees the coro frame. The just-yielded value in `out` is
///      not among them (the yield moved it into `out`); step 3 drops it.
///   2. reads the heap env and env-drop thunk. When the thunk is non-null it
///      typed-drops the env payload fields, then frees the env allocation via
///      [`hew_cont_frame_free`] (null for a capture-free generator → no-op).
///   3. **typed-drops the `out` value iff it is live and unconsumed.** Until a
///      `.next()` moves it out, the companion is the sole owner of a yielded
///      value; codegen sets `pending` while one is live and clears it when
///      `.next()` consumes it. When `pending != 0` and `out_drop_thunk` is
///      non-null (null when `Y` is `BitCopy`), this calls
///      `out_drop_thunk(companion)`. When `pending == 0` the slot is a stale
///      bit-copy of a consumed value or never written, and dropping it would
///      double-free the consumer's value.
///   4. frees the companion block via [`hew_cont_frame_free`] (the symmetric
///      partner of the `hew_cont_frame_alloc` codegen used).
///
/// Null-safe (a never-constructed / already-dropped generator). After this the
/// companion, its env, and its coro frame are dangling.
///
/// # Safety
///
/// `companion`, if non-null, MUST be a generator companion block from
/// `hew_cont_frame_alloc` whose offset-0 word is a live (or null) coro handle,
/// offset-`ptr_width` word is a live (or null) env block (also from
/// `hew_cont_frame_alloc`), offset-`2*ptr_width` word is a `void(ptr env)` typed
/// env-drop thunk (or null), offset-`3*ptr_width` word is a
/// `void(ptr companion)` typed out-drop thunk (or null), followed by the
/// `started` / `pending` flag bytes — not yet destroyed. Called exactly once
/// per generator value.
#[cfg(not(target_arch = "wasm32"))]
pub unsafe extern "C-unwind" fn hew_gen_coro_destroy(companion: *mut c_void) {
    struct CompanionFreeGuard(*mut c_void);
    impl Drop for CompanionFreeGuard {
        fn drop(&mut self) {
            // SAFETY: companion came from `hew_cont_frame_alloc` and all
            // payload drops have already executed or unwound past this guard.
            unsafe { hew_cont_frame_free(self.0) };
        }
    }

    struct EnvFreeGuard(*mut c_void);
    impl Drop for EnvFreeGuard {
        fn drop(&mut self) {
            // SAFETY: env came from `hew_cont_frame_alloc` (or is null).
            unsafe { hew_cont_frame_free(self.0) };
        }
    }

    struct ThunkDropGuard {
        arg: *mut c_void,
        thunk: Option<unsafe extern "C-unwind" fn(*mut c_void)>,
    }
    impl Drop for ThunkDropGuard {
        fn drop(&mut self) {
            if let Some(thunk) = self.thunk.take() {
                // SAFETY: caller supplied this live `C-unwind` drop thunk for
                // the associated allocation (`env` or `companion`).
                unsafe { thunk(self.arg) };
            }
        }
    }

    if companion.is_null() {
        return;
    }
    // SAFETY: offset 0 of the companion is the coro handle (a `*mut c_void`),
    // written by the `MakeGenerator` codegen. `read` is aligned (the companion
    // is FRAME_ALIGN-aligned and the handle is the first field).
    let handle = unsafe { ptr::read(companion.cast::<*mut c_void>()) };
    // The env pointer is the SECOND field — one pointer-width past the handle.
    // Use the target pointer width (4 bytes on wasm32, 8 on native) so the
    // offset matches the companion layout the codegen emits on this target.
    let ptr_width = core::mem::size_of::<*mut c_void>();
    // SAFETY: offset ptr_width (one pointer past handle) is within the companion
    // block (it has at least the four leading pointer fields), so advancing the
    // base by one pointer width lands at the env-pointer field.
    let env_slot = unsafe { companion.cast::<u8>().add(ptr_width) };
    // SAFETY: the env field is a `*mut c_void` written by the MakeGenerator
    // codegen (or null). `read_unaligned` is sound regardless of the static
    // alignment of the byte-offset cast (the field is in fact pointer-aligned).
    let env = unsafe { ptr::read_unaligned(env_slot.cast::<*mut c_void>()) };
    // SAFETY: offset 2*ptr_width is the env-drop thunk pointer field.
    let env_thunk_slot = unsafe { companion.cast::<u8>().add(ptr_width.saturating_mul(2)) };
    // SAFETY: the thunk field is a `void(ptr)` fn-ptr written by codegen (or null).
    let env_thunk = unsafe {
        ptr::read_unaligned(
            env_thunk_slot.cast::<Option<unsafe extern "C-unwind" fn(*mut c_void)>>(),
        )
    };
    // SAFETY: offset 4*ptr_width+1 is within the companion (after handle, env,
    // thunk pointers and the `started` byte), so advancing the base lands at the
    // `pending` flag byte.
    let pending_slot = unsafe { companion.cast::<u8>().add(ptr_width.saturating_mul(4) + 1) };
    // SAFETY: pending_slot points at the in-bounds `pending` flag byte the
    // MakeGenerator codegen wrote; a single-byte `read` is sound.
    let pending = unsafe { ptr::read(pending_slot) };
    let out_thunk = if pending != 0 {
        // SAFETY: offset 3*ptr_width is the out-drop thunk pointer field, within
        // the four leading pointer fields the codegen always emits.
        let thunk_slot = unsafe { companion.cast::<u8>().add(ptr_width.saturating_mul(3)) };
        // SAFETY: the thunk field is a `void(ptr)` fn-ptr written by the
        // MakeGenerator codegen (or null). `read_unaligned` is sound regardless
        // of the byte-offset cast's static alignment (the field is pointer-aligned).
        unsafe {
            ptr::read_unaligned(
                thunk_slot.cast::<Option<unsafe extern "C-unwind" fn(*mut c_void)>>(),
            )
        }
    } else {
        None
    };

    // Declare RAII guards in reverse teardown order so normal return and any
    // unwind execute: env_thunk -> free(env) -> out_thunk -> free(companion).
    let _companion_free_guard = CompanionFreeGuard(companion);
    let _out_drop_guard = ThunkDropGuard {
        arg: companion,
        thunk: out_thunk,
    };
    let _env_free_guard = EnvFreeGuard(env);
    let _env_drop_guard = ThunkDropGuard {
        arg: env,
        thunk: env_thunk,
    };

    // SAFETY: handle is the generator's coro frame handle (or null); destroy is
    // the single teardown owner and runs the cleanup outline.
    unsafe { hew_cont_destroy(handle) };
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

/// The crash-cleanup scopes of a turn that parks.
pub(crate) struct ParkedCleanupScopes(DispatchCrashCleanupScopes);

/// Take this thread's dispatch crash-cleanup scopes, for a turn about to park.
pub(crate) fn take_cleanup_scopes_for_park() -> ParkedCleanupScopes {
    ParkedCleanupScopes(
        DISPATCH_CRASH_CLEANUP_SCOPES.with(|scopes| std::mem::take(&mut *scopes.borrow_mut())),
    )
}

/// Give a resumed turn back the crash-cleanup scopes it parked with.
pub(crate) fn restore_cleanup_scopes_after_park(parked: ParkedCleanupScopes) {
    DISPATCH_CRASH_CLEANUP_SCOPES.with(|scopes| *scopes.borrow_mut() = parked.0);
}

/// Whether a detached crash-cleanup registry is running finalizers here.
pub(crate) fn crash_cleanup_draining() -> bool {
    CRASH_CLEANUP_DRAIN_DEPTH.with(Cell::get) != 0
}

#[cfg(test)]
mod tests {
    use super::*;

    thread_local! {
        static CRASH_CLEANUP_TEST_DROPS: RefCell<Vec<u64>> =
            const { RefCell::new(Vec::new()) };
        static CRASH_CLEANUP_PANIC_PAYLOAD_DROPS: Cell<u64> = const { Cell::new(0) };
    }

    unsafe extern "C-unwind" fn record_u64_cleanup(slot: *mut c_void) {
        // SAFETY: these tests register only initialized u64 slots/snapshots.
        let value = unsafe { ptr::read_unaligned(slot.cast::<u64>()) };
        CRASH_CLEANUP_TEST_DROPS.with(|drops| drops.borrow_mut().push(value));
    }

    unsafe extern "C" fn record_u64_state_cleanup(slot: *mut c_void) {
        // SAFETY: state-cleanup tests use the same initialized u64 contract.
        unsafe { record_u64_cleanup(slot) };
    }

    struct CleanupPanicPayload {
        _allocation_marker: u64,
    }

    impl Drop for CleanupPanicPayload {
        fn drop(&mut self) {
            CRASH_CLEANUP_PANIC_PAYLOAD_DROPS.with(|drops| drops.set(drops.get() + 1));
            // Payload disposal is itself arbitrary Rust code. This second
            // panic must also remain inside the cleanup quarantine.
            panic!("intentional panic-payload destructor fault");
        }
    }

    fn take_crash_cleanup_panic_payload_drops() -> u64 {
        CRASH_CLEANUP_PANIC_PAYLOAD_DROPS.with(|drops| drops.replace(0))
    }

    unsafe extern "C-unwind" fn record_u64_cleanup_then_panic(slot: *mut c_void) {
        // SAFETY: tests register initialized u64 snapshots.
        unsafe { record_u64_cleanup(slot) };
        std::panic::panic_any(CleanupPanicPayload {
            _allocation_marker: 0x4845_5750_414e_4943,
        });
    }

    #[cfg(unix)]
    unsafe extern "C-unwind" fn raise_sigsegv_during_crash_cleanup(_slot: *mut c_void) {
        // SAFETY: raising SIGSEGV is intentional in the subprocess death test;
        // the installed native handler must take its async-signal-safe fatal
        // edge before this callback can return.
        unsafe { libc::raise(libc::SIGSEGV) };
        panic!("SIGSEGV cleanup finalizer unexpectedly returned");
    }

    unsafe extern "C-unwind" fn trap_during_crash_cleanup(_slot: *mut c_void) {
        crate::actor::hew_panic();
    }

    static NESTED_DRAIN_REENTRY_REFUSED: AtomicU64 = AtomicU64::new(0);

    unsafe extern "C-unwind" fn attempt_nested_dispatch_drain(slot: *mut c_void) {
        // SAFETY: tests register initialized u64 snapshots.
        unsafe { record_u64_cleanup(slot) };
        // A detached drain must hide every older dispatch registry.
        // SAFETY: this callback runs inside the active detached drain whose
        // reentry refusal is the condition under test.
        if !unsafe { recover_dispatch_crash_cleanup(false) } {
            NESTED_DRAIN_REENTRY_REFUSED.fetch_add(1, Ordering::SeqCst);
        }
    }

    fn take_crash_cleanup_test_drops() -> Vec<u64> {
        CRASH_CLEANUP_TEST_DROPS.with(|drops| std::mem::take(&mut *drops.borrow_mut()))
    }

    #[test]
    fn crash_cleanup_new_arm_without_dispatch_is_benign() {
        let mut value = 7_u64;
        // SAFETY: value is a live initialized u64 slot for the duration of arm.
        let token = unsafe {
            hew_cont_crash_cleanup_arm(
                0,
                ptr::from_mut(&mut value).cast(),
                size_of::<u64>() as u64,
                align_of::<u64>() as u64,
                Some(record_u64_cleanup),
                CrashCleanupStorage::Snapshot as u32,
                CrashCleanupRelocation::Bitwise as u32,
            )
        };
        assert_eq!(token, 0, "new arm outside a dispatch scope is a no-op");
        // SAFETY: token zero is the documented benign no-op sibling.
        assert!(unsafe { hew_cont_crash_cleanup_deactivate(token) });
        // SAFETY: token zero is also the documented benign retire no-op.
        assert!(unsafe { hew_cont_crash_cleanup_retire(token) });
    }

    #[test]
    fn dispatch_crash_cleanup_tracks_ordinary_stack_owners_lifo() {
        let _ = take_crash_cleanup_test_drops();
        // SAFETY: the scheduler-style scope brackets both initialized stack
        // snapshots and crash recovery consumes the detached escrow exactly
        // once.
        unsafe {
            assert!(begin_dispatch_crash_cleanup(ptr::null_mut(), 0, None));
            let mut outer_value = 41_u64;
            let mut nested_value = 42_u64;
            for slot in [
                ptr::from_mut(&mut outer_value).cast(),
                ptr::from_mut(&mut nested_value).cast(),
            ] {
                let token = hew_cont_crash_cleanup_arm(
                    0,
                    slot,
                    size_of::<u64>() as u64,
                    align_of::<u64>() as u64,
                    Some(record_u64_cleanup),
                    CrashCleanupStorage::Snapshot as u32,
                    CrashCleanupRelocation::Bitwise as u32,
                );
                assert_ne!(token, 0, "dispatch fallback must issue a real token");
                assert_ne!(token, CRASH_CLEANUP_ARM_FAILED);
            }
            assert!(recover_dispatch_crash_cleanup(true));
        }
        assert_eq!(
            take_crash_cleanup_test_drops(),
            [42, 41],
            "callee/transitive owner must release before its caller owner"
        );
    }

    #[test]
    fn normal_dispatch_retirement_discards_escrow_without_drop() {
        let _ = take_crash_cleanup_test_drops();
        // SAFETY: the initialized stack snapshot remains live through token
        // retirement and the matching normal scope finish.
        unsafe {
            assert!(begin_dispatch_crash_cleanup(ptr::null_mut(), 0, None));
            let mut owner = 51_u64;
            let token = hew_cont_crash_cleanup_arm(
                0,
                ptr::from_mut(&mut owner).cast(),
                size_of::<u64>() as u64,
                align_of::<u64>() as u64,
                Some(record_u64_cleanup),
                CrashCleanupStorage::Snapshot as u32,
                CrashCleanupRelocation::Bitwise as u32,
            );
            assert_ne!(token, 0);
            assert!(hew_cont_crash_cleanup_retire(token));
            assert!(finish_dispatch_crash_cleanup());
        }
        assert!(
            take_crash_cleanup_test_drops().is_empty(),
            "normal return must never run the crash-only typed thunk"
        );
    }

    #[test]
    fn dispatch_state_transfer_rejects_without_registry() {
        let mut field = 90_u64;
        // SAFETY: the field range is valid; absence of a dispatch registry is
        // the condition under test and must fail before any access/mutation.
        assert!(!unsafe {
            hew_dispatch_state_cleanup_prepare_transfer(
                1,
                ptr::from_mut(&mut field).cast(),
                ptr::from_mut(&mut field).cast(),
                ptr::from_mut(&mut field).cast(),
                size_of::<u64>() as u64,
            )
        });
    }

    #[test]
    fn dispatch_state_transfer_failures_leave_source_active() {
        let _ = take_crash_cleanup_test_drops();
        let mut state = 90_u64;
        let mut source = 91_u64;
        let mut replacement = 92_u64;
        // SAFETY: both initialized u64 slots remain live through recovery; the
        // transaction is exercised with forged token/range inputs before the
        // one valid authority handoff.
        unsafe {
            assert!(begin_dispatch_crash_cleanup(
                ptr::from_mut(&mut state).cast(),
                size_of::<u64>(),
                Some(record_u64_state_cleanup),
            ));
            let token = hew_cont_crash_cleanup_arm(
                0,
                ptr::from_mut(&mut source).cast(),
                size_of::<u64>() as u64,
                align_of::<u64>() as u64,
                Some(record_u64_cleanup),
                CrashCleanupStorage::Snapshot as u32,
                CrashCleanupRelocation::Bitwise as u32,
            );
            assert_ne!(token, 0);
            assert_ne!(token, CRASH_CLEANUP_ARM_FAILED);
            assert!(hew_dispatch_state_cleanup_begin_replace(
                ptr::from_mut(&mut state).cast(),
                size_of::<u64>() as u64,
            ));
            assert!(!hew_dispatch_state_cleanup_prepare_transfer(
                token.wrapping_add(1),
                ptr::from_mut(&mut source).cast(),
                ptr::from_mut(&mut replacement).cast(),
                ptr::from_mut(&mut state).cast(),
                size_of::<u64>() as u64,
            ));
            let outside = ptr::from_mut(&mut state)
                .cast::<u8>()
                .wrapping_add(size_of::<u64>());
            assert!(!hew_dispatch_state_cleanup_prepare_transfer(
                token,
                ptr::from_mut(&mut source).cast(),
                ptr::from_mut(&mut replacement).cast(),
                outside.cast(),
                size_of::<u64>() as u64,
            ));

            // Both rejected validations left the source active, so the same
            // token can still complete the one valid transfer.
            assert!(hew_dispatch_state_cleanup_prepare_transfer(
                token,
                ptr::from_mut(&mut source).cast(),
                ptr::from_mut(&mut replacement).cast(),
                ptr::from_mut(&mut state).cast(),
                size_of::<u64>() as u64,
            ));
            // Counterfactual async crash window: the live state still contains
            // its stale old bytes. Prepared escrow must nevertheless own and
            // drop the actual replacement, while the lexical token is inactive.
            assert!(recover_dispatch_crash_cleanup(true));
        }
        assert_eq!(
            take_crash_cleanup_test_drops(),
            [92],
            "pre-store token handoff must drop the materialized replacement, not the stale state or source bytes"
        );
    }

    #[test]
    fn dispatch_state_transfer_rejects_valid_token_for_different_source() {
        let _ = take_crash_cleanup_test_drops();
        let mut state = 71_u64;
        let mut intended = 71_u64;
        let mut forged = 72_u64;
        // SAFETY: all test slots are initialized and remain live through the
        // rejected forged transfer and final authoritative recovery.
        unsafe {
            assert!(begin_dispatch_crash_cleanup(
                ptr::from_mut(&mut state).cast(),
                size_of::<u64>(),
                Some(record_u64_state_cleanup),
            ));
            let intended_token = hew_cont_crash_cleanup_arm(
                0,
                ptr::from_mut(&mut intended).cast(),
                size_of::<u64>() as u64,
                align_of::<u64>() as u64,
                Some(record_u64_cleanup),
                CrashCleanupStorage::Snapshot as u32,
                CrashCleanupRelocation::Bitwise as u32,
            );
            let forged_token = hew_cont_crash_cleanup_arm(
                0,
                ptr::from_mut(&mut forged).cast(),
                size_of::<u64>() as u64,
                align_of::<u64>() as u64,
                Some(record_u64_cleanup),
                CrashCleanupStorage::Snapshot as u32,
                CrashCleanupRelocation::Bitwise as u32,
            );
            assert_ne!(intended_token, CRASH_CLEANUP_ARM_FAILED);
            assert_ne!(forged_token, CRASH_CLEANUP_ARM_FAILED);
            assert!(hew_dispatch_state_cleanup_begin_replace(
                ptr::from_mut(&mut state).cast(),
                size_of::<u64>() as u64,
            ));
            assert!(!hew_dispatch_state_cleanup_prepare_transfer(
                forged_token,
                ptr::from_mut(&mut intended).cast(),
                ptr::from_mut(&mut intended).cast(),
                ptr::from_mut(&mut state).cast(),
                size_of::<u64>() as u64,
            ));
            // The rejected call mutated nothing, so the intended token can
            // still complete preparation and close the critical phase.
            assert!(hew_dispatch_state_cleanup_prepare_transfer(
                intended_token,
                ptr::from_mut(&mut intended).cast(),
                ptr::from_mut(&mut intended).cast(),
                ptr::from_mut(&mut state).cast(),
                size_of::<u64>() as u64,
            ));
            assert!(recover_dispatch_crash_cleanup(true));
        }
        assert_eq!(
            take_crash_cleanup_test_drops(),
            [72, 71],
            "wrong-token rejection must leave both independent source authorities active"
        );
    }

    #[repr(C)]
    struct CrashStatePair {
        updated: *mut u64,
        sibling: *mut u64,
    }

    unsafe extern "C" fn drop_crash_state_pair(state: *mut c_void) {
        let state = state.cast::<CrashStatePair>();
        for field in [
            // SAFETY: the state escrow has this exact repr(C) shape.
            unsafe { &raw mut (*state).updated },
            // SAFETY: the state escrow has this exact repr(C) shape.
            unsafe { &raw mut (*state).sibling },
        ] {
            // SAFETY: field points into the writable snapshot.
            let value = unsafe { ptr::replace(field, ptr::null_mut()) };
            if !value.is_null() {
                // SAFETY: tests populate each live slot from Box::into_raw and
                // crash cleanup is its sole release authority.
                let value = unsafe { Box::from_raw(value) };
                CRASH_CLEANUP_TEST_DROPS.with(|drops| drops.borrow_mut().push(*value));
            }
        }
    }

    #[test]
    fn actor_state_transaction_operations_refuse_a_missing_dispatch_domain() {
        let mut field = 17_u64;
        // SAFETY: the field is live for the exact supplied size. Range
        // validity alone is deliberately insufficient: ordinary handler code
        // must not succeed when the scheduler forgot its state domain.
        unsafe {
            assert!(!hew_dispatch_state_cleanup_clear(
                ptr::from_mut(&mut field).cast(),
                size_of::<u64>() as u64,
            ));
            assert!(!hew_dispatch_state_cleanup_prepare_transfer(
                1,
                ptr::from_mut(&mut field).cast(),
                ptr::from_mut(&mut field).cast(),
                ptr::from_mut(&mut field).cast(),
                size_of::<u64>() as u64,
            ));
        }
    }

    #[test]
    fn actor_state_escrow_alignment_is_clamped_to_supported_abi_headroom() {
        #[repr(C, align(4096))]
        struct PageAlignedState(u64);

        let mut state = PageAlignedState(17);
        // SAFETY: state is initialized and remains live through normal escrow
        // retirement; the test inspects only the active registry metadata.
        unsafe {
            assert!(begin_dispatch_crash_cleanup(
                ptr::from_mut(&mut state).cast(),
                size_of::<PageAlignedState>(),
                Some(record_u64_state_cleanup),
            ));
            let registry = active_dispatch_cleanup_registry().expect("active dispatch registry");
            assert!((*registry).state_align <= MAX_STATE_ESCROW_ALIGN as u64);
            assert!((*registry).state_align.is_power_of_two());
            assert!(finish_dispatch_crash_cleanup());
        }
    }

    #[test]
    fn actor_state_escrow_withholds_only_inflight_field_and_drops_sibling_once() {
        let _ = take_crash_cleanup_test_drops();
        let mut state = CrashStatePair {
            updated: Box::into_raw(Box::new(61)),
            sibling: Box::into_raw(Box::new(62)),
        };
        let abandoned_updated = state.updated;
        // SAFETY: the initialized state remains live through matching recovery;
        // the generated-shape test drop owns the escrow only.
        unsafe {
            assert!(begin_dispatch_crash_cleanup(
                ptr::from_mut(&mut state).cast(),
                size_of::<CrashStatePair>(),
                Some(drop_crash_state_pair),
            ));
            // Model a trap during the old field's release: codegen clears the
            // escrow range before entering that arbitrary close ritual.
            assert!(hew_dispatch_state_cleanup_clear(
                ptr::from_mut(&mut state.updated).cast(),
                size_of::<*mut u64>() as u64,
            ));
            assert!(recover_dispatch_crash_cleanup(true));
            // The live-state wrapper is raw-abandoned on crash. Reclaim only
            // the withheld field's test allocation; sibling was owned by the
            // escrow drop and must not be touched again.
            drop(Box::from_raw(abandoned_updated));
        }
        assert_eq!(
            take_crash_cleanup_test_drops(),
            [62],
            "an in-flight field is withheld while every untouched sibling is released once"
        );
    }

    #[test]
    fn actor_state_escrow_prepares_no_source_owner_before_live_store() {
        let _ = take_crash_cleanup_test_drops();
        let mut state = CrashStatePair {
            updated: Box::into_raw(Box::new(71)),
            sibling: Box::into_raw(Box::new(72)),
        };
        let stale_old = state.updated;
        let replacement: *mut u64 = Box::into_raw(Box::new(73));
        // SAFETY: the initialized state remains live through matching recovery;
        // prepared escrow owns replacement while the stale live field is raw.
        unsafe {
            assert!(begin_dispatch_crash_cleanup(
                ptr::from_mut(&mut state).cast(),
                size_of::<CrashStatePair>(),
                Some(drop_crash_state_pair),
            ));
            assert!(hew_dispatch_state_cleanup_begin_replace(
                ptr::from_mut(&mut state.updated).cast(),
                size_of::<*mut u64>() as u64,
            ));
            // Old release completes under the fatal critical phase.
            drop(Box::from_raw(stale_old));
            hew_dispatch_state_cleanup_prepare(
                std::ptr::from_ref(&replacement).cast(),
                ptr::from_mut(&mut state.updated).cast(),
                size_of::<*mut u64>() as u64,
            );
            // Counterfactual async actor crash immediately before the store.
            assert!(recover_dispatch_crash_cleanup(true));
        }
        assert_eq!(
            take_crash_cleanup_test_drops(),
            [73, 72],
            "pre-store no-source preparation must release the new owner and sibling exactly once"
        );
    }

    #[test]
    fn actor_state_escrow_keeps_prepared_owner_after_live_store() {
        let _ = take_crash_cleanup_test_drops();
        let mut state = CrashStatePair {
            updated: Box::into_raw(Box::new(74)),
            sibling: Box::into_raw(Box::new(75)),
        };
        let replacement = Box::into_raw(Box::new(76));
        // SAFETY: old live ownership is released before the store; prepared
        // escrow remains the crash authority for the replacement afterward.
        unsafe {
            assert!(begin_dispatch_crash_cleanup(
                ptr::from_mut(&mut state).cast(),
                size_of::<CrashStatePair>(),
                Some(drop_crash_state_pair),
            ));
            assert!(hew_dispatch_state_cleanup_begin_replace(
                ptr::from_mut(&mut state.updated).cast(),
                size_of::<*mut u64>() as u64,
            ));
            drop(Box::from_raw(state.updated));
            hew_dispatch_state_cleanup_prepare(
                std::ptr::from_ref(&replacement).cast(),
                ptr::from_mut(&mut state.updated).cast(),
                size_of::<*mut u64>() as u64,
            );
            state.updated = replacement;
            assert_eq!(state.updated, replacement);
            assert!(recover_dispatch_crash_cleanup(true));
        }
        assert_eq!(
            take_crash_cleanup_test_drops(),
            [76, 75],
            "post-store crash must release the new field and untouched sibling exactly once"
        );
    }

    #[test]
    fn normal_actor_state_escrow_does_not_double_drop_live_state() {
        let _ = take_crash_cleanup_test_drops();
        let mut state = CrashStatePair {
            updated: Box::into_raw(Box::new(81)),
            sibling: Box::into_raw(Box::new(82)),
        };
        let replacement = Box::into_raw(Box::new(83));
        // SAFETY: the initialized state remains live through prepare/store and
        // matching finish, after which ordinary teardown is sole authority.
        unsafe {
            assert!(begin_dispatch_crash_cleanup(
                ptr::from_mut(&mut state).cast(),
                size_of::<CrashStatePair>(),
                Some(drop_crash_state_pair),
            ));
            assert!(hew_dispatch_state_cleanup_begin_replace(
                ptr::from_mut(&mut state.updated).cast(),
                size_of::<*mut u64>() as u64,
            ));
            drop(Box::from_raw(state.updated));
            hew_dispatch_state_cleanup_prepare(
                std::ptr::from_ref(&replacement).cast(),
                ptr::from_mut(&mut state.updated).cast(),
                size_of::<*mut u64>() as u64,
            );
            state.updated = replacement;
            assert!(finish_dispatch_crash_cleanup());
            assert!(take_crash_cleanup_test_drops().is_empty());
            // Normal actor teardown remains the sole typed owner.
            drop_crash_state_pair(ptr::from_mut(&mut state).cast());
        }
        assert_eq!(take_crash_cleanup_test_drops(), [83, 82]);
    }

    #[test]
    #[cfg(any(unix, windows))]
    #[cfg_attr(
        miri,
        ignore = "calls init_crash_handling() which installs sigaction and probes foreign hew_debug_has_debug_info"
    )]
    fn nested_state_finalizer_completion_preserves_outer_depth() {
        crate::signal::init_crash_handling();
        crate::signal::init_worker_recovery(u32::MAX);
        assert_eq!(crate::signal::state_field_finalizer_depth(), 0);

        let mut outer = 101_u64;
        let outer_replacement = 102_u64;
        let mut inner = 201_u64;
        let inner_replacement = 202_u64;
        // SAFETY: both nested state slots and their replacements remain live
        // through their exactly nested prepare/finish transactions.
        unsafe {
            assert!(begin_dispatch_crash_cleanup(
                ptr::from_mut(&mut outer).cast(),
                size_of::<u64>(),
                Some(record_u64_state_cleanup),
            ));
            assert!(hew_dispatch_state_cleanup_begin_replace(
                ptr::from_mut(&mut outer).cast(),
                size_of::<u64>() as u64,
            ));
            assert_eq!(crate::signal::state_field_finalizer_depth(), 1);

            assert!(begin_dispatch_crash_cleanup(
                ptr::from_mut(&mut inner).cast(),
                size_of::<u64>(),
                Some(record_u64_state_cleanup),
            ));
            assert!(hew_dispatch_state_cleanup_begin_replace(
                ptr::from_mut(&mut inner).cast(),
                size_of::<u64>() as u64,
            ));
            assert_eq!(crate::signal::state_field_finalizer_depth(), 2);
            hew_dispatch_state_cleanup_prepare(
                ptr::from_ref(&inner_replacement).cast(),
                ptr::from_mut(&mut inner).cast(),
                size_of::<u64>() as u64,
            );
            assert_eq!(
                crate::signal::state_field_finalizer_depth(),
                1,
                "closing an inner transaction must preserve the outer fatal guard"
            );
            assert!(finish_dispatch_crash_cleanup());

            hew_dispatch_state_cleanup_prepare(
                ptr::from_ref(&outer_replacement).cast(),
                ptr::from_mut(&mut outer).cast(),
                size_of::<u64>() as u64,
            );
            assert_eq!(
                crate::signal::state_field_finalizer_depth(),
                0,
                "the final outer preparation must close the last fatal phase"
            );
            assert!(finish_dispatch_crash_cleanup());
        }
    }

    #[test]
    #[cfg(any(unix, windows))]
    #[cfg_attr(
        miri,
        ignore = "calls init_crash_handling() which installs sigaction and probes foreign hew_debug_has_debug_info"
    )]
    fn sequential_state_finalizer_transactions_return_depth_to_zero() {
        crate::signal::init_crash_handling();
        crate::signal::init_worker_recovery(u32::MAX);
        assert_eq!(crate::signal::state_field_finalizer_depth(), 0);

        let mut state = 301_u64;
        let first = 302_u64;
        let second = 303_u64;
        // SAFETY: the state and replacement slots remain initialized and live
        // through both sequential transactions and the matching finish.
        unsafe {
            assert!(begin_dispatch_crash_cleanup(
                ptr::from_mut(&mut state).cast(),
                size_of::<u64>(),
                Some(record_u64_state_cleanup),
            ));
            for replacement in [&first, &second] {
                assert!(hew_dispatch_state_cleanup_begin_replace(
                    ptr::from_mut(&mut state).cast(),
                    size_of::<u64>() as u64,
                ));
                assert_eq!(crate::signal::state_field_finalizer_depth(), 1);
                hew_dispatch_state_cleanup_prepare(
                    ptr::from_ref(replacement).cast(),
                    ptr::from_mut(&mut state).cast(),
                    size_of::<u64>() as u64,
                );
                assert_eq!(crate::signal::state_field_finalizer_depth(), 0);
            }
            assert!(finish_dispatch_crash_cleanup());
        }
    }

    // This verifies Rust unwinding through a `C-unwind` cleanup callback.
    // WASI uses aborting panics, so there is no in-process unwind contract.
    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn rust_c_unwind_cleanup_panic_is_quarantined_and_siblings_run_once() {
        let _ = take_crash_cleanup_test_drops();
        let _ = take_crash_cleanup_panic_payload_drops();
        let mut state = 99_u64;
        let mut older = 11_u64;
        let mut faulty = 22_u64;
        // SAFETY: all registered values remain initialized through the
        // detached drain. This deliberately uses a Rust-authored `C-unwind`
        // callback; generated LLVM thunks call plain-C runtime symbols and a
        // panic there is process-fatal before catch_unwind can observe it.
        unsafe {
            assert!(begin_dispatch_crash_cleanup(
                ptr::from_mut(&mut state).cast(),
                size_of::<u64>(),
                Some(record_u64_state_cleanup),
            ));
            for (slot, thunk) in [
                (
                    ptr::from_mut(&mut older).cast(),
                    record_u64_cleanup as CrashCleanupThunk,
                ),
                (
                    ptr::from_mut(&mut faulty).cast(),
                    record_u64_cleanup_then_panic as CrashCleanupThunk,
                ),
            ] {
                assert_ne!(
                    hew_cont_crash_cleanup_arm(
                        0,
                        slot,
                        size_of::<u64>() as u64,
                        align_of::<u64>() as u64,
                        Some(thunk),
                        CrashCleanupStorage::Snapshot as u32,
                        CrashCleanupRelocation::Bitwise as u32,
                    ),
                    CRASH_CLEANUP_ARM_FAILED
                );
            }
            let outcome = recover_dispatch_crash_cleanup_with_outcome(true);
            assert!(outcome.registry_found);
            assert!(outcome.state_authority_consumed);
            assert!(outcome.finalizer_faulted);
        }
        assert_eq!(
            take_crash_cleanup_test_drops(),
            [22, 11, 99],
            "the failed entry is never retried; independent sibling and state drops continue once"
        );
        assert_eq!(
            take_crash_cleanup_panic_payload_drops(),
            1,
            "the caught entry payload must be disposed even when its destructor also panics"
        );
    }

    // The actor-state snapshot is drained after every lexical owner. Exercise
    // its independent callback path with the same hostile payload used above:
    // the old mem::forget counterfactual leaves the observed drop count at 0.
    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn rust_c_unwind_state_cleanup_panic_is_quarantined_after_siblings_run_once() {
        let _ = take_crash_cleanup_test_drops();
        let _ = take_crash_cleanup_panic_payload_drops();
        let mut state = 99_u64;
        let mut older = 11_u64;
        let mut newer = 22_u64;
        // SAFETY: state and both lexical snapshots remain initialized until
        // the detached drain consumes their sole cleanup authorities.
        unsafe {
            assert!(begin_dispatch_crash_cleanup(
                ptr::from_mut(&mut state).cast(),
                size_of::<u64>(),
                Some(record_u64_state_cleanup),
            ));
            let registry = active_dispatch_cleanup_registry()
                .expect("dispatch begin must publish its cleanup registry");
            // Substitute a genuinely unwind-capable Rust test callback. The
            // production field normally contains a generated plain-C thunk.
            (*registry).state_drop =
                Some(StateDropCallback::CUnwind(record_u64_cleanup_then_panic));
            for slot in [
                ptr::from_mut(&mut older).cast(),
                ptr::from_mut(&mut newer).cast(),
            ] {
                assert_ne!(
                    hew_cont_crash_cleanup_arm(
                        0,
                        slot,
                        size_of::<u64>() as u64,
                        align_of::<u64>() as u64,
                        Some(record_u64_cleanup),
                        CrashCleanupStorage::Snapshot as u32,
                        CrashCleanupRelocation::Bitwise as u32,
                    ),
                    CRASH_CLEANUP_ARM_FAILED
                );
            }
            let outcome = recover_dispatch_crash_cleanup_with_outcome(true);
            assert!(outcome.registry_found);
            assert!(outcome.state_authority_consumed);
            assert!(outcome.finalizer_faulted);
        }
        assert_eq!(
            take_crash_cleanup_test_drops(),
            [22, 11, 99],
            "lexical siblings run once before the failed state snapshot and are never retried"
        );
        assert_eq!(
            take_crash_cleanup_panic_payload_drops(),
            1,
            "the caught state payload must be disposed even when its destructor also panics"
        );
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    #[cfg_attr(
        miri,
        ignore = "spawns a subprocess to observe abort(); Miri cannot posix_spawn"
    )]
    fn hew_trap_during_crash_cleanup_is_deterministically_process_fatal() {
        const HELPER: &str = "cont::tests::_helper_hew_trap_during_crash_cleanup_is_process_fatal";
        let output = std::process::Command::new(std::env::current_exe().unwrap())
            .args(["--exact", "--nocapture", HELPER])
            .env("RUST_TEST_THREADS", "1")
            .env("HEW_CONT_FINALIZER_TRAP_DEATH_TEST", "1")
            .output()
            .expect("spawn crash-cleanup finalizer trap helper");
        assert!(
            !output.status.success(),
            "a Hew trap from arbitrary finalizer code must terminate the process"
        );
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            stderr.contains("Hew panic raised during crash-cleanup finalization"),
            "death helper must identify the non-retriable finalizer edge; stderr:\n{stderr}"
        );
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    fn _helper_hew_trap_during_crash_cleanup_is_process_fatal() {
        if std::env::var_os("HEW_CONT_FINALIZER_TRAP_DEATH_TEST").is_none() {
            return;
        }
        let mut value = 37_u64;
        // SAFETY: one initialized snapshot is registered. Its thunk
        // intentionally invokes the supported deterministic-fatal edge.
        unsafe {
            assert!(begin_dispatch_crash_cleanup(ptr::null_mut(), 0, None));
            assert_ne!(
                hew_cont_crash_cleanup_arm(
                    0,
                    ptr::from_mut(&mut value).cast(),
                    size_of::<u64>() as u64,
                    align_of::<u64>() as u64,
                    Some(trap_during_crash_cleanup),
                    CrashCleanupStorage::Snapshot as u32,
                    CrashCleanupRelocation::Bitwise as u32,
                ),
                CRASH_CLEANUP_ARM_FAILED
            );
            let _ = recover_dispatch_crash_cleanup(true);
        }
        panic!("finalizer trap helper unexpectedly survived");
    }

    #[test]
    #[cfg(unix)]
    #[cfg_attr(
        miri,
        ignore = "spawns a subprocess and raises SIGSEGV; Miri has no native signal handler"
    )]
    fn hardware_fault_during_crash_cleanup_dies_by_the_signal() {
        use std::os::unix::process::ExitStatusExt;

        const HELPER: &str =
            "cont::tests::_helper_hardware_fault_during_crash_cleanup_is_process_fatal";
        let output = std::process::Command::new(std::env::current_exe().unwrap())
            .args(["--exact", "--nocapture", HELPER])
            .env("RUST_TEST_THREADS", "1")
            .env("HEW_CONT_FINALIZER_SIGSEGV_DEATH_TEST", "1")
            .output()
            .expect("spawn crash-cleanup SIGSEGV helper");
        assert_eq!(
            output.status.signal(),
            Some(libc::SIGSEGV),
            "cleanup SIGSEGV must end the process by the signal, not longjmp across the drain; stderr:\n{}",
            String::from_utf8_lossy(&output.stderr)
        );
    }

    #[test]
    #[cfg(unix)]
    #[cfg_attr(
        miri,
        ignore = "spawns subprocesses that raise SIGSEGV/SIGABRT; Miri has no native signal handler"
    )]
    fn state_field_finalizer_phase_is_fatal_for_hardware_and_direct_traps() {
        use std::os::unix::process::ExitStatusExt;

        const HELPER: &str = "cont::tests::_helper_state_field_finalizer_phase_is_process_fatal";
        let hardware = std::process::Command::new(std::env::current_exe().unwrap())
            .args(["--exact", "--nocapture", HELPER])
            .env("RUST_TEST_THREADS", "1")
            .env("HEW_STATE_FINALIZER_FATAL_TEST", "hardware")
            .output()
            .expect("spawn state-finalizer hardware-fault helper");
        assert_eq!(
            hardware.status.signal(),
            Some(libc::SIGSEGV),
            "hardware fault in pre-release phase must end the process by the signal, not actor-longjmp; stderr:\n{}",
            String::from_utf8_lossy(&hardware.stderr)
        );

        let direct = std::process::Command::new(std::env::current_exe().unwrap())
            .args(["--exact", "--nocapture", HELPER])
            .env("RUST_TEST_THREADS", "1")
            .env("HEW_STATE_FINALIZER_FATAL_TEST", "direct")
            .output()
            .expect("spawn state-finalizer direct-trap helper");
        assert_eq!(
            direct.status.signal(),
            Some(libc::SIGABRT),
            "intentional Hew panic in pre-release phase must abort, not actor-longjmp; stderr:\n{}",
            String::from_utf8_lossy(&direct.stderr)
        );

        let prepare_failure = std::process::Command::new(std::env::current_exe().unwrap())
            .args(["--exact", "--nocapture", HELPER])
            .env("RUST_TEST_THREADS", "1")
            .env("HEW_STATE_FINALIZER_FATAL_TEST", "prepare_failure")
            .output()
            .expect("spawn state-finalizer no-source prepare-failure helper");
        assert_eq!(
            prepare_failure.status.signal(),
            Some(libc::SIGABRT),
            "post-begin no-source validation failure must abort, not actor-recover; stderr:\n{}",
            String::from_utf8_lossy(&prepare_failure.stderr)
        );

        let underflow = std::process::Command::new(std::env::current_exe().unwrap())
            .args(["--exact", "--nocapture", HELPER])
            .env("RUST_TEST_THREADS", "1")
            .env("HEW_STATE_FINALIZER_FATAL_TEST", "underflow")
            .output()
            .expect("spawn state-finalizer depth-underflow helper");
        assert_eq!(
            underflow.status.signal(),
            Some(libc::SIGABRT),
            "an unmatched finalizer-depth reset must abort instead of wrapping; stderr:\n{}",
            String::from_utf8_lossy(&underflow.stderr)
        );
    }

    #[test]
    #[cfg(unix)]
    fn _helper_state_field_finalizer_phase_is_process_fatal() {
        let Some(mode) = std::env::var_os("HEW_STATE_FINALIZER_FATAL_TEST") else {
            return;
        };
        crate::signal::init_crash_handling();
        crate::signal::init_worker_recovery(u32::MAX);
        let mut state = 19_u64;
        // SAFETY: state remains live through the death-test process.
        unsafe {
            assert!(begin_dispatch_crash_cleanup(
                ptr::from_mut(&mut state).cast(),
                size_of::<u64>(),
                Some(record_u64_state_cleanup),
            ));
        }
        if mode == "underflow" {
            // Manufacture the impossible registry/counter drift that reset
            // must treat as process-fatal rather than wrapping the depth.
            let registry = active_dispatch_cleanup_registry()
                .expect("underflow helper must have an active registry");
            // SAFETY: this death-test exclusively owns the active registry.
            unsafe { (*registry).state_finalizer_critical = true };
            // SAFETY: deliberate invariant violation under test.
            unsafe { reset_state_finalizer_critical(registry) };
            std::process::exit(79);
        }
        // SAFETY: state remains live and begin_replace validates its exact range
        // before publishing the fatal phase.
        unsafe {
            assert!(hew_dispatch_state_cleanup_begin_replace(
                ptr::from_mut(&mut state).cast(),
                size_of::<u64>() as u64,
            ));
        }
        assert_eq!(crate::signal::state_field_finalizer_depth(), 1);

        // Re-enter through an inner dispatch transaction. Completing it must
        // decrement only its own phase and leave the outer guard observable to
        // both the hardware handler and the intentional direct-trap preamble.
        let mut inner = 29_u64;
        let inner_replacement = 30_u64;
        // SAFETY: inner state and replacement remain live until the nested
        // transaction is prepared and normally finished.
        unsafe {
            assert!(begin_dispatch_crash_cleanup(
                ptr::from_mut(&mut inner).cast(),
                size_of::<u64>(),
                Some(record_u64_state_cleanup),
            ));
            assert!(hew_dispatch_state_cleanup_begin_replace(
                ptr::from_mut(&mut inner).cast(),
                size_of::<u64>() as u64,
            ));
            assert_eq!(crate::signal::state_field_finalizer_depth(), 2);
            hew_dispatch_state_cleanup_prepare(
                ptr::from_ref(&inner_replacement).cast(),
                ptr::from_mut(&mut inner).cast(),
                size_of::<u64>() as u64,
            );
            assert_eq!(crate::signal::state_field_finalizer_depth(), 1);
            assert!(finish_dispatch_crash_cleanup());
        }
        match mode.to_str() {
            Some("hardware") => {
                // SAFETY: intentional death-test signal.
                unsafe { libc::raise(libc::SIGSEGV) };
            }
            Some("prepare_failure") => {
                // SAFETY: null replacement deliberately exercises the
                // process-fatal post-begin no-source invariant boundary.
                unsafe {
                    hew_dispatch_state_cleanup_prepare(
                        ptr::null(),
                        ptr::from_mut(&mut state).cast(),
                        size_of::<u64>() as u64,
                    );
                }
            }
            _ => crate::actor::hew_panic(),
        }
        std::process::exit(78);
    }

    #[test]
    #[cfg(unix)]
    fn _helper_hardware_fault_during_crash_cleanup_is_process_fatal() {
        if std::env::var_os("HEW_CONT_FINALIZER_SIGSEGV_DEATH_TEST").is_none() {
            return;
        }
        crate::signal::init_crash_handling();
        crate::signal::init_worker_recovery(u32::MAX);
        let mut value = 37_u64;
        // SAFETY: value stays initialized through the detached drain; the
        // registered callback deliberately terminates the subprocess.
        unsafe {
            assert!(begin_dispatch_crash_cleanup(ptr::null_mut(), 0, None));
            assert_ne!(
                hew_cont_crash_cleanup_arm(
                    0,
                    ptr::from_mut(&mut value).cast(),
                    size_of::<u64>() as u64,
                    align_of::<u64>() as u64,
                    Some(raise_sigsegv_during_crash_cleanup),
                    CrashCleanupStorage::Snapshot as u32,
                    CrashCleanupRelocation::Bitwise as u32,
                ),
                CRASH_CLEANUP_ARM_FAILED
            );
            let _ = recover_dispatch_crash_cleanup(true);
        }
        panic!("cleanup SIGSEGV helper unexpectedly survived");
    }

    #[test]
    fn crash_cleanup_drain_reentry_cannot_consume_older_dispatch_scope() {
        let _ = take_crash_cleanup_test_drops();
        NESTED_DRAIN_REENTRY_REFUSED.store(0, Ordering::SeqCst);
        // SAFETY: both nested scopes and the registered u64 remain live until
        // their explicit finish/recovery edges below.
        unsafe {
            assert!(begin_dispatch_crash_cleanup(ptr::null_mut(), 0, None));
            assert!(begin_dispatch_crash_cleanup(ptr::null_mut(), 0, None));
            let mut value = 44_u64;
            assert_ne!(
                hew_cont_crash_cleanup_arm(
                    0,
                    ptr::from_mut(&mut value).cast(),
                    size_of::<u64>() as u64,
                    align_of::<u64>() as u64,
                    Some(attempt_nested_dispatch_drain),
                    CrashCleanupStorage::Snapshot as u32,
                    CrashCleanupRelocation::Bitwise as u32,
                ),
                CRASH_CLEANUP_ARM_FAILED
            );
            assert!(recover_dispatch_crash_cleanup(true));
            assert_eq!(NESTED_DRAIN_REENTRY_REFUSED.load(Ordering::SeqCst), 1);
            assert!(
                finish_dispatch_crash_cleanup(),
                "older scope must remain intact"
            );
        }
        assert_eq!(take_crash_cleanup_test_drops(), [44]);
    }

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

    // ── Generator companion typed out-drop dispatch ────────────────────────────
    //
    // These tests model the companion block directly (no LLVM) and assert the
    // out-drop thunk fires exactly once when pending, never when consumed.
    // `hew_gen_coro_destroy` is not emitted for wasm32, so they are gated off it.

    use std::sync::atomic::AtomicU32;

    #[cfg(not(target_arch = "wasm32"))]
    mod native_tests {
        use super::*;

        // Separate counters per test so the dispatch tests stay isolated under
        // nextest's parallel execution (a shared counter would race).
        static PENDING_DROP_CALLS: AtomicU32 = AtomicU32::new(0);
        static CONSUMED_DROP_CALLS: AtomicU32 = AtomicU32::new(0);
        static ENV_DROP_CALLS: AtomicU32 = AtomicU32::new(0);

        /// Stand-in for a codegen-emitted typed out-drop thunk: bumps the
        /// pending-path counter. A real thunk GEPs to the companion's `out` field and
        /// runs `Y`'s drop; the dispatch contract this pins is "called once iff pending".
        unsafe extern "C-unwind" fn pending_counting_thunk(_companion: *mut c_void) {
            PENDING_DROP_CALLS.fetch_add(1, Ordering::SeqCst);
        }

        /// Stand-in thunk for the consumed-path test (bumps a distinct counter).
        unsafe extern "C-unwind" fn consumed_counting_thunk(_companion: *mut c_void) {
            CONSUMED_DROP_CALLS.fetch_add(1, Ordering::SeqCst);
        }

        unsafe extern "C-unwind" fn env_counting_thunk(_env: *mut c_void) {
            ENV_DROP_CALLS.fetch_add(1, Ordering::SeqCst);
        }

        /// Build a minimal companion block matching the codegen layout, with a null
        /// coro handle + null env (so handle/env teardown are no-ops) and the given
        /// `pending` flag + out-drop thunk. Returns the companion pointer (owned by
        /// `hew_cont_frame_alloc`, freed by `hew_gen_coro_destroy`).
        unsafe fn make_companion(
            pending: u8,
            out_thunk: Option<unsafe extern "C-unwind" fn(*mut c_void)>,
            env: *mut c_void,
            env_thunk: Option<unsafe extern "C-unwind" fn(*mut c_void)>,
        ) -> *mut c_void {
            let ptr_width = core::mem::size_of::<*mut c_void>();
            // Four pointers + two flag bytes is the only region the runtime reads;
            // size the block generously past that so the flag/thunk writes are in
            // bounds (the real `out` field follows but the runtime never reads it).
            let size = (ptr_width * 5) as u64;
            // SAFETY: hew_cont_frame_alloc is safe for any size and returns a block
            // freed by hew_gen_coro_destroy below.
            let companion = unsafe { hew_cont_frame_alloc(size) };
            assert!(!companion.is_null());
            // SAFETY: every write below targets an in-bounds field of the companion
            // block just allocated (handle @0, env @ptr_width, env thunk @2*ptr_width,
            // out thunk @3*ptr_width, started @4*ptr_width,
            // pending @4*ptr_width+1), matching the codegen
            // layout the runtime destroy reads.
            unsafe {
                ptr::write(companion.cast::<*mut c_void>(), ptr::null_mut());
                ptr::write_unaligned(
                    companion.cast::<u8>().add(ptr_width).cast::<*mut c_void>(),
                    env,
                );
                ptr::write_unaligned(
                    companion
                        .cast::<u8>()
                        .add(ptr_width * 2)
                        .cast::<Option<unsafe extern "C-unwind" fn(*mut c_void)>>(),
                    env_thunk,
                );
                ptr::write_unaligned(
                    companion
                        .cast::<u8>()
                        .add(ptr_width * 3)
                        .cast::<Option<unsafe extern "C-unwind" fn(*mut c_void)>>(),
                    out_thunk,
                );
                ptr::write(companion.cast::<u8>().add(ptr_width * 4), 0u8);
                ptr::write(companion.cast::<u8>().add(ptr_width * 4 + 1), pending);
            }
            companion
        }

        /// A companion dropped with `pending == 1` and a non-null thunk runs the
        /// typed out-drop EXACTLY once — the leak fix for an un-consumed owned yield.
        /// `hew_gen_coro_destroy` is not emitted for wasm32 (the IR path handles
        /// teardown there); this test covers the native Rust implementation only.
        #[test]
        fn destroy_runs_out_drop_thunk_exactly_once_when_pending() {
            PENDING_DROP_CALLS.store(0, Ordering::SeqCst);
            // SAFETY: companion is a well-formed block from make_companion; destroy
            // is its sole teardown owner.
            unsafe {
                let companion =
                    make_companion(1, Some(pending_counting_thunk), ptr::null_mut(), None);
                hew_gen_coro_destroy(companion);
            }
            assert_eq!(
                PENDING_DROP_CALLS.load(Ordering::SeqCst),
                1,
                "a pending un-consumed owned yield must be typed-dropped exactly once"
            );
        }

        /// A companion dropped with `pending == 0` (the value was consumed by a
        /// `.next()`, or never yielded) must NOT run the thunk — dropping a consumed
        /// value would double-free the copy the consumer now owns.
        #[test]
        fn destroy_skips_out_drop_thunk_when_not_pending() {
            CONSUMED_DROP_CALLS.store(0, Ordering::SeqCst);
            // SAFETY: companion is a well-formed block from make_companion.
            unsafe {
                let companion =
                    make_companion(0, Some(consumed_counting_thunk), ptr::null_mut(), None);
                hew_gen_coro_destroy(companion);
            }
            assert_eq!(
                CONSUMED_DROP_CALLS.load(Ordering::SeqCst),
                0,
                "a consumed (pending == 0) out value must NOT be re-dropped"
            );
        }

        /// A `BitCopy` `Y` plants a null thunk; destroy with pending set must be a
        /// no-op on the drop side (nothing to free) and not deref a null thunk.
        #[test]
        fn destroy_null_thunk_pending_is_noop_drop() {
            // SAFETY: companion has a null thunk; destroy must skip the call.
            unsafe {
                let companion = make_companion(1, None, ptr::null_mut(), None);
                hew_gen_coro_destroy(companion);
            }
            // No crash, no double-free; reaching here is the assertion.
        }

        #[test]
        fn destroy_runs_env_drop_thunk_exactly_once() {
            ENV_DROP_CALLS.store(0, Ordering::SeqCst);
            // SAFETY: both allocations are created by the frame allocator and the
            // companion is destroyed exactly once by the sole teardown owner.
            unsafe {
                let env = hew_cont_frame_alloc(8);
                let companion = make_companion(0, None, env, Some(env_counting_thunk));
                hew_gen_coro_destroy(companion);
            }
            assert_eq!(ENV_DROP_CALLS.load(Ordering::SeqCst), 1);
        }

        static UNWIND_ENV_DROPS: AtomicU32 = AtomicU32::new(0);
        static UNWIND_OUT_DROPS: AtomicU32 = AtomicU32::new(0);
        static UNWIND_CORO_DESTROYS: AtomicU32 = AtomicU32::new(0);

        unsafe extern "C-unwind" fn unwind_recording_env_thunk(_env: *mut c_void) {
            UNWIND_ENV_DROPS.fetch_add(1, Ordering::SeqCst);
        }

        unsafe extern "C-unwind" fn unwind_recording_out_thunk(_companion: *mut c_void) {
            UNWIND_OUT_DROPS.fetch_add(1, Ordering::SeqCst);
        }

        unsafe extern "C-unwind" fn panicking_coro_destroy(handle: *mut c_void) {
            UNWIND_CORO_DESTROYS.fetch_add(1, Ordering::SeqCst);
            // SAFETY: `handle` came from `hew_cont_frame_alloc` for this test fixture.
            unsafe { hew_cont_frame_free(handle) };
            panic!("simulated coroutine destroy unwind");
        }

        unsafe extern "C-unwind" fn panicking_env_thunk(_env: *mut c_void) {
            UNWIND_ENV_DROPS.fetch_add(1, Ordering::SeqCst);
            panic!("simulated env drop unwind");
        }

        unsafe extern "C-unwind" fn panicking_out_thunk(_companion: *mut c_void) {
            UNWIND_OUT_DROPS.fetch_add(1, Ordering::SeqCst);
            panic!("simulated out drop unwind");
        }

        #[test]
        fn gen_coro_destroy_unwind_runs_remaining_destructors_and_frees() {
            static TEST_LOCK: std::sync::Mutex<()> = std::sync::Mutex::new(());
            let _guard = TEST_LOCK.lock().unwrap();

            // 1. Coroutine destroy unwinds: env_thunk, out_thunk, env free, and
            //    companion free must all still execute in RAII order.
            UNWIND_CORO_DESTROYS.store(0, Ordering::SeqCst);
            UNWIND_ENV_DROPS.store(0, Ordering::SeqCst);
            UNWIND_OUT_DROPS.store(0, Ordering::SeqCst);
            // SAFETY: mock handle, env, and companion come from `hew_cont_frame_alloc`
            // and are solely owned by `hew_gen_coro_destroy`.
            let res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| unsafe {
                let handle = hew_cont_frame_alloc(core::mem::size_of::<CoroFramePrefix>() as u64);
                ptr::write(
                    handle.cast::<CoroFramePrefix>(),
                    CoroFramePrefix {
                        resume: None,
                        destroy: Some(panicking_coro_destroy),
                    },
                );
                let env = hew_cont_frame_alloc(8);
                let companion = make_companion(
                    1,
                    Some(unwind_recording_out_thunk),
                    env,
                    Some(unwind_recording_env_thunk),
                );
                ptr::write(companion.cast::<*mut c_void>(), handle);
                hew_gen_coro_destroy(companion);
            }));
            assert!(res.is_err());
            assert_eq!(UNWIND_CORO_DESTROYS.load(Ordering::SeqCst), 1);
            assert_eq!(UNWIND_ENV_DROPS.load(Ordering::SeqCst), 1);
            assert_eq!(UNWIND_OUT_DROPS.load(Ordering::SeqCst), 1);

            // 2. Env thunk unwinds: out_thunk and both frame frees still run.
            UNWIND_ENV_DROPS.store(0, Ordering::SeqCst);
            UNWIND_OUT_DROPS.store(0, Ordering::SeqCst);
            // SAFETY: companion and env are solely owned by `hew_gen_coro_destroy`.
            let res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| unsafe {
                let env = hew_cont_frame_alloc(8);
                let companion = make_companion(
                    1,
                    Some(unwind_recording_out_thunk),
                    env,
                    Some(panicking_env_thunk),
                );
                hew_gen_coro_destroy(companion);
            }));
            assert!(res.is_err());
            assert_eq!(UNWIND_ENV_DROPS.load(Ordering::SeqCst), 1);
            assert_eq!(UNWIND_OUT_DROPS.load(Ordering::SeqCst), 1);

            // 3. Out thunk unwinds: env_thunk already ran and companion is still freed.
            UNWIND_ENV_DROPS.store(0, Ordering::SeqCst);
            UNWIND_OUT_DROPS.store(0, Ordering::SeqCst);
            // SAFETY: companion and env are solely owned by `hew_gen_coro_destroy`.
            let res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| unsafe {
                let env = hew_cont_frame_alloc(8);
                let companion = make_companion(
                    1,
                    Some(panicking_out_thunk),
                    env,
                    Some(unwind_recording_env_thunk),
                );
                hew_gen_coro_destroy(companion);
            }));
            assert!(res.is_err());
            assert_eq!(UNWIND_ENV_DROPS.load(Ordering::SeqCst), 1);
            assert_eq!(UNWIND_OUT_DROPS.load(Ordering::SeqCst), 1);
        }
    }

    #[test]
    fn escrow_pool_caches_multiple_layouts_and_releases_on_drop() {
        // SAFETY: allocates a distinct escrow buffer paired with matching
        // size/alignment inside `EscrowBuf`, whose `Drop` calls `hew_dealloc`.
        let escrow_ptr = unsafe { hew_alloc(64, 16) };
        assert!(!escrow_ptr.is_null());
        drop(EscrowBuf {
            ptr: escrow_ptr,
            size: 64,
            align: 16,
        });

        // Exercise thread-local multi-layout escrow caching and thread-exit
        // cleanup after normal dispatch scopes, proving distinct actor state
        // sizes reuse their buffers without leaking or double-freeing.
        let handle = std::thread::spawn(|| {
            let mut small: u64 = 0xCAFE_BABE;
            let mut large: [u64; 4] = [1, 2, 3, 4];
            // SAFETY: states stay live and aligned until `finish_dispatch_crash_cleanup`.
            unsafe {
                assert!(begin_dispatch_crash_cleanup(
                    (&raw mut small).cast(),
                    core::mem::size_of::<u64>(),
                    Some(record_u64_state_cleanup),
                ));
                assert!(finish_dispatch_crash_cleanup());
                assert!(begin_dispatch_crash_cleanup(
                    (&raw mut large).cast(),
                    core::mem::size_of::<[u64; 4]>(),
                    Some(record_u64_state_cleanup),
                ));
                assert!(finish_dispatch_crash_cleanup());
                let cached_small = take_escrow_buf(
                    core::mem::size_of::<u64>() as u64,
                    (1usize << ((&raw mut small) as usize).trailing_zeros())
                        .min(MAX_STATE_ESCROW_ALIGN) as u64,
                );
                assert!(!cached_small.is_null());
                recycle_escrow_buf(EscrowBuf {
                    ptr: cached_small,
                    size: core::mem::size_of::<u64>() as u64,
                    align: (1usize << ((&raw mut small) as usize).trailing_zeros())
                        .min(MAX_STATE_ESCROW_ALIGN) as u64,
                });
                assert!(begin_dispatch_crash_cleanup(ptr::null_mut(), 0, None));
                assert!(finish_dispatch_crash_cleanup());
            }
        });
        handle.join().expect("thread cleanup panicked");
    }
}
