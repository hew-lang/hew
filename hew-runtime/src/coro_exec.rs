//! Poll/resume executor guards for parked continuations.
//!
//! `cont.rs` provides the continuation frame and its C ABI but holds no
//! scheduler state, so it cannot detect a double resume, a double destroy, or
//! a concurrent resume and destroy on a dangling handle. This module
//! serializes those operations:
//!
//! - **FG1 — single teardown owner.** [`destroy_parked`] transitions the
//!   per-continuation [`ContTag`] to `Destroyed` exactly once; a second
//!   destroy refuses. The parked handle's frame is reclaimed by exactly one
//!   `hew_cont_destroy`.
//! - **FG2 — no concurrent resume/destroy.** The tag CAS gates `resume`
//!   (`Parked → Resuming`) and `destroy` (`Done`/`Parked → Destroyed`); a
//!   handle being resumed cannot be destroyed concurrently and vice versa.
//!   The per-actor state lock is RELEASED while suspended, so this tag — not
//!   the lock — is the serialization point.
//! - **FG3 — two-phase park.** [`begin_park`] / [`finish_park`] /
//!   [`take_pending_wake`] implement Go's `pdNil → pdWait → pdReady` so a wake
//!   arriving in the register/park window is observed, not lost.
//! - **FG4 — no use-after-destroy.** [`destroy_parked`] nulls the actor's
//!   `suspended_cont` slot in the SAME critical section as the `Destroyed`
//!   transition, so no later activation reads the freed handle. [`resume_park`]
//!   refuses a null / non-`Parked` slot.
//!
//! Every transition refuses on an unexpected current tag and returns
//! [`ExecGuard::Refused`]; internal-invariant transitions also `debug_assert`.
//!
//! The same code runs on native (any worker thread) and on the single-threaded
//! wasm scheduler.

use std::ffi::c_void;
use std::ptr;
use std::sync::atomic::Ordering;

use crate::actor::HewActor;
use crate::cont::{self, ResumePoll};
use crate::internal::types::ContTag;

/// Test-only deterministic rendezvous hook inside the `Resuming` window —
/// between the `Parked → Resuming` CAS and `hew_cont_resume` — keyed by the
/// target actor's address so sibling tests calling `resume_park` concurrently
/// on other actors never observe it.
#[cfg(test)]
type ResumingWindowHook = Option<(
    usize,
    std::sync::Arc<std::sync::Barrier>,
    std::sync::Arc<std::sync::Barrier>,
)>;

#[cfg(test)]
static RESUMING_WINDOW_HOOK: std::sync::Mutex<ResumingWindowHook> = std::sync::Mutex::new(None);

#[cfg(test)]
struct ResumingWindowHookGuard;

#[cfg(test)]
impl ResumingWindowHookGuard {
    fn install(
        actor: &HewActor,
        entered: std::sync::Arc<std::sync::Barrier>,
        release: std::sync::Arc<std::sync::Barrier>,
    ) -> Self {
        let mut guard = RESUMING_WINDOW_HOOK
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        assert!(guard.is_none(), "resuming window hook already installed");
        *guard = Some((ptr::from_ref(actor) as usize, entered, release));
        Self
    }
}

#[cfg(test)]
impl Drop for ResumingWindowHookGuard {
    fn drop(&mut self) {
        *RESUMING_WINDOW_HOOK
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner) = None;
    }
}

/// Outcome of an executor guard transition. On `Refused` the caller must not
/// proceed with the guarded resume or destroy.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ExecGuard {
    /// The CAS succeeded; the caller owns the guarded operation.
    Ok,
    Refused,
}

impl ExecGuard {
    #[must_use]
    pub fn is_ok(self) -> bool {
        matches!(self, ExecGuard::Ok)
    }
}

/// A raw value outside the legal range decodes to `Destroyed`, on which every
/// further operation refuses.
fn load_tag(a: &HewActor) -> ContTag {
    let raw = a.cont_tag.load(Ordering::Acquire);
    ContTag::from_i32(raw).unwrap_or(ContTag::Destroyed)
}

/// Guard against external misuse: a refusal here is the guard catching a
/// double resume or destroy, not an executor bug, so it does not
/// `debug_assert`.
fn cas_tag(a: &HewActor, expected: ContTag, next: ContTag) -> ExecGuard {
    match a.cont_tag.compare_exchange(
        expected as i32,
        next as i32,
        Ordering::AcqRel,
        Ordering::Acquire,
    ) {
        Ok(_) => ExecGuard::Ok,
        Err(_) => ExecGuard::Refused,
    }
}

/// Like [`cas_tag`], for transitions the executor's own logic must uphold
/// (such as settling a resume it just started): a refusal is an executor bug,
/// so it also trips a `debug_assert`.
fn cas_tag_strict(a: &HewActor, expected: ContTag, next: ContTag) -> ExecGuard {
    let outcome = cas_tag(a, expected, next);
    if !outcome.is_ok() {
        let actual = a.cont_tag.load(Ordering::Acquire);
        debug_assert!(
            false,
            "coro_exec: internal-invariant tag transition {expected:?} -> {next:?} refused; \
             actual tag = {:?} (raw {actual})",
            ContTag::from_i32(actual)
        );
    }
    outcome
}

// ── FG3: two-phase park ───────────────────────────────────────────────────

/// Phase 1 of the suspend edge: publish the park intent (`Parked`) before
/// storing the handle, so a wake firing mid-park is not lost.
///
/// The prior tag must be `Empty` (first suspend) or `Resuming` (parking again
/// after a non-final resume).
///
/// This does not clear `pending_wake`: the readiness source is armed inside
/// the coroutine body, before this park edge, so a reply can already have
/// marked a wake. Clearing it would lose that wake and hang the caller. Each
/// drain consumes the flag instead, so it never goes stale across cycles
/// (Go's `pdReady`-before-`pdWait` case).
#[must_use]
pub fn begin_park(a: &HewActor) -> ExecGuard {
    let cur = load_tag(a);
    match cur {
        ContTag::Empty => cas_tag_strict(a, ContTag::Empty, ContTag::Parked),
        ContTag::Resuming => cas_tag_strict(a, ContTag::Resuming, ContTag::Parked),
        _ => {
            debug_assert!(false, "coro_exec: begin_park from illegal tag {cur:?}");
            ExecGuard::Refused
        }
    }
}

/// Phase 2 of the suspend edge: store the handle into the actor's resume slot
/// AFTER [`begin_park`] published `Parked`. Pairs with [`take_pending_wake`].
///
/// # Safety
///
/// `cont` must be a live, suspended continuation handle (a `coro.begin` frame
/// pointer) that the caller is parking on `a`. After this call the executor
/// (via [`resume_park`] / [`destroy_parked`]) is its single owner (FG1).
pub unsafe fn finish_park(a: &HewActor, cont: *mut c_void) {
    a.suspended_cont.store(cont, Ordering::Release);
}

/// Consume the FG3 lost-wake flag. Called by the suspend edge after
/// [`finish_park`]: when it returns `true` the suspend edge must re-enqueue the
/// actor itself, because the wake's own `Suspended → Runnable` CAS failed
/// before the park was published.
#[must_use]
pub fn take_pending_wake(a: &HewActor) -> bool {
    a.pending_wake.swap(false, Ordering::AcqRel)
}

/// Record that a wake arrived before the park completed (FG3). Called by the
/// wake edge when its `Suspended → Runnable` CAS fails because the actor is not
/// yet published as `Suspended`. The suspend edge drains this via
/// [`take_pending_wake`] and re-enqueues, so the wake is observed exactly once.
pub fn mark_pending_wake(a: &HewActor) {
    // Read the park edge's drain as well as publishing readiness. If that
    // drain already ran, its release orders the preceding Suspended state
    // before the waker's following state recheck. A release-only store permits
    // that recheck to observe Running while the drain misses this marker.
    a.pending_wake.swap(true, Ordering::AcqRel);
}

// ── FG2/FG4: resume ───────────────────────────────────────────────────────

/// Begin a resume: CAS the tag `Parked → Resuming`, refusing if the handle is
/// not currently parked (already resuming, done, destroyed, or empty).
///
/// The caller must also verify the slot is non-null (FG4; see
/// [`resume_park`]).
#[must_use]
pub fn begin_resume(a: &HewActor) -> ExecGuard {
    cas_tag(a, ContTag::Parked, ContTag::Resuming)
}

/// Settle a resume that observed [`ResumePoll::Pending`]: the tag returns to
/// `Parked`. The caller holds the only `Resuming` permit.
#[must_use]
pub fn settle_pending(a: &HewActor) -> ExecGuard {
    cas_tag_strict(a, ContTag::Resuming, ContTag::Parked)
}

/// Settle a resume that observed [`ResumePoll::Ready`]: the tag advances to
/// `Done` and awaits exactly one [`destroy_parked`]. The caller holds the only
/// `Resuming` permit.
#[must_use]
pub fn settle_ready(a: &HewActor) -> ExecGuard {
    cas_tag_strict(a, ContTag::Resuming, ContTag::Done)
}

/// Resume the actor's parked continuation once and report the poll outcome.
///
/// Returns:
/// - `Some(ResumePoll::Pending)` — suspended again; the tag is back to
///   `Parked`.
/// - `Some(ResumePoll::Ready)` — completed; the tag is `Done` and the caller
///   must [`destroy_parked`] exactly once.
/// - `None` — refused: the slot was null or the tag was not `Parked`.
///
/// # Safety
///
/// `a` must be a live `HewActor`. The parked handle (if any) must be a valid
/// `coro.begin` frame the executor owns; this is upheld by the single-owner
/// park/destroy discipline.
#[must_use]
pub unsafe fn resume_park(a: &HewActor) -> Option<ResumePoll> {
    // SAFETY: forwarded from this function's contract; external callers do not
    // prove they sit at the base of a fiber stack.
    unsafe { resume_park_with(a, |handle| cont::hew_cont_resume(handle)) }
}

/// Internal variant of [`resume_park`] that lets the activation pass a
/// base-aware resume function without coupling `coro_exec` to `fiber`.
///
/// # Safety
/// Same as [`resume_park`]; `resume` must drive `handle` once and return when
/// it suspends or completes.
#[must_use]
pub(crate) unsafe fn resume_park_with(
    a: &HewActor,
    resume: impl FnOnce(*mut c_void),
) -> Option<ResumePoll> {
    let handle = a.suspended_cont.load(Ordering::Acquire);
    if handle.is_null() {
        return None;
    }
    if !begin_resume(a).is_ok() {
        return None;
    }
    // Pause inside the Resuming window so a concurrent test `destroy_parked`
    // observes `ContTag::Resuming`.
    #[cfg(test)]
    {
        let hook = {
            let mut guard = RESUMING_WINDOW_HOOK
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            if guard
                .as_ref()
                .is_some_and(|(target, _, _)| *target == ptr::from_ref(a) as usize)
            {
                guard.take().map(|(_, entered, release)| (entered, release))
            } else {
                None
            }
        };
        if let Some((entered, release)) = hook {
            entered.wait();
            release.wait();
        }
    }
    // SAFETY: the tag is now `Resuming` (we hold the only resume permit), the
    // slot was non-null when we latched the tag, and the single-owner
    // discipline guarantees no concurrent destroy can run while `Resuming`.
    resume(handle);
    // SAFETY: same live handle; poll reads the done state.
    let poll = unsafe { cont::hew_cont_poll(handle, ptr::null_mut()) };
    match poll {
        ResumePoll::Pending => {
            let _ = settle_pending(a);
        }
        ResumePoll::Ready => {
            let _ = settle_ready(a);
        }
    }
    Some(poll)
}

// ── FG1/FG4: destroy ──────────────────────────────────────────────────────

/// Destroy the actor's parked continuation exactly once (FG1) and null the
/// slot in the same critical section (FG4).
///
/// Legal from `Done` or `Parked`. Refuses on `Resuming` (FG2), `Destroyed`
/// (FG1) or `Empty`, and while the turn's checked invocation is bound. Returns
/// `Ok` when this call performed the single destroy.
///
/// Compiled code never has a suspended frame destroyed here, which would abort:
/// a handler or hook binds its invocation before it can suspend and releases it
/// as it completes, so its frame is refused until it is done. A `Parked` frame
/// without an invocation comes only from the runtime's own test frames.
///
/// # Safety
///
/// `a` must be a live `HewActor`. The parked handle (if the transition wins)
/// must be a valid, not-yet-destroyed `coro.begin` frame — upheld by the tag
/// gate (only one caller wins the `… → Destroyed` CAS).
#[must_use]
pub unsafe fn destroy_parked(a: &HewActor) -> ExecGuard {
    // Acquire the published park before reading its invocation borrow. Reading
    // the borrow first could miss a checked turn that parks between the loads.
    let cur = load_tag(a);
    if !a.checked_invocation.load(Ordering::Acquire).is_null() {
        // Checked turns must first cooperatively drain their scoped work.
        // The owning adapter clears this borrow only after terminal cleanup.
        return ExecGuard::Refused;
    }
    let won = match cur {
        ContTag::Done => cas_tag(a, ContTag::Done, ContTag::Destroyed),
        ContTag::Parked => cas_tag(a, ContTag::Parked, ContTag::Destroyed),
        _ => return ExecGuard::Refused,
    };
    if !won.is_ok() {
        return ExecGuard::Refused;
    }
    // FG4: null the slot before destroying the frame, so no later activation
    // can read the freed handle.
    let handle = a.suspended_cont.swap(ptr::null_mut(), Ordering::AcqRel);
    // SAFETY: we won the single `… -> Destroyed` CAS, so we are the sole owner
    // of this teardown; `handle` (if non-null) is the live, not-yet-destroyed
    // frame. `hew_cont_destroy` tolerates a null handle as a no-op.
    unsafe { cont::hew_cont_destroy(handle) };
    ExecGuard::Ok
}

/// Reclaim a continuation abandoned mid-resume by a caught language unwind.
///
/// When a Hew `panic()` or trap fires inside the `.resume` outline, the
/// scheduler's `catch_unwind` regains control with the tag still `Resuming`
/// and the slot still holding the frame. This transitions
/// `Resuming → Destroyed`, nulls the slot, and frees the frame's heap block
/// with [`cont::hew_cont_frame_free`].
///
/// It does not run [`cont::hew_cont_destroy`]: the crash interrupted the body
/// between suspend points, and `coro.destroy` would run the cleanup keyed to
/// the last suspend point, whose resume edge already released that suspend's
/// registrations (for `sleep_ms`, a double free of the await-cancel
/// registration). Crash unwind has already run the root's typed field drops,
/// so this owns only the frame allocation.
///
/// [`destroy_parked`] refuses `Resuming` to protect a live resume (FG2); here
/// the resume is dead and the worker owns the actor exclusively, so without
/// this the free path would spin to its deadline and leak the frame.
///
/// Returns `Refused` if the tag was not `Resuming`, meaning the resume settled
/// normally and the standard paths own teardown.
///
/// # Safety
///
/// `a` must be a live `HewActor` the caller owns exclusively (the crash-recovery
/// worker frame). Caller guarantees no concurrent resume/destroy can run. The
/// parked handle (if any) is a `coro.begin` frame from [`cont::hew_cont_frame_alloc`]
/// — actor-handler coroutines suspend across scheduler boundaries, so their
/// frame is always heap-allocated (LLVM cannot elide a frame that outlives the
/// activation stack).
#[must_use]
pub unsafe fn abandon_resuming_after_crash(a: &HewActor) -> ExecGuard {
    if !cas_tag(a, ContTag::Resuming, ContTag::Destroyed).is_ok() {
        return ExecGuard::Refused;
    }
    let handle = a.suspended_cont.swap(ptr::null_mut(), Ordering::AcqRel);
    // SAFETY: we won the single `Resuming -> Destroyed` CAS, so we are the sole
    // owner of this teardown; `handle` (if non-null) is the heap-allocated
    // `coro.begin` frame the crashed resume left running. `hew_cont_frame_free`
    // tolerates a null handle as a no-op. We free the block WITHOUT running the
    // cleanup outline (see the doc comment): the coroutine was running, not
    // suspended, so `coro.destroy` would double-free the last suspend's
    // already-released registrations.
    unsafe { cont::hew_cont_frame_free(handle) };
    ExecGuard::Ok
}

/// Whether the actor currently has a live (non-`Empty`, non-`Destroyed`)
/// parked continuation that the free path must destroy before reclaiming the
/// box.
#[must_use]
pub fn has_live_parked_cont(a: &HewActor) -> bool {
    matches!(
        load_tag(a),
        ContTag::Parked | ContTag::Resuming | ContTag::Done
    )
}

// ── Quiescent re-arm for multi-await actors ───────────────────────────────

/// Re-arm a reclaimed continuation slot (`Destroyed → Empty`) so the actor can
/// park again.
///
/// `destroy_parked` leaves the tag at `Destroyed`, which [`begin_park`]
/// refuses, so without this an actor's second `await` would leak its handle
/// and drop the activation. Runs on the quiescent edge, after the slot is
/// nulled. Refuses when the slot is non-null (re-arming would orphan a parked
/// handle) or the tag is not `Destroyed`; `Refused` is the normal steady state
/// for an actor that never suspended.
#[must_use]
pub fn re_arm(a: &HewActor) -> ExecGuard {
    if !a.suspended_cont.load(Ordering::Acquire).is_null() {
        return ExecGuard::Refused;
    }
    cas_tag(a, ContTag::Destroyed, ContTag::Empty)
}

#[cfg(test)]
pub(crate) mod test_support {
    //! A scratch switched-resume coroutine the executor can drive without
    //! codegen. The frame mirrors the
    //! `{ resume_fn, destroy_fn, ... }` layout `CoroSplit` commits to (see
    //! `cont.rs`): slot 0 is the resume fn-ptr (nulled at the final suspend,
    //! which is exactly what `coro.done` tests), slot 1 is the destroy fn-ptr.
    //!
    //! The frame counts how many times it was resumed and reaches its final
    //! suspend after `suspends_before_done` resumes, then records that destroy
    //! ran exactly once — the accounting the FG tests assert against.
    //!
    //! `heap_guard` is a REAL heap allocation that the destroy outline FREES.
    //! The resume outline reads from it; if FG2 is broken (destroy runs while
    //! the tag is `Resuming`) the resume's read hits freed memory, which
    //! `MallocScribble`/`MallocGuardEdges` surface as a fault. An atomic
    //! increment on a stack counter would never catch this class of regression.

    use crate::cont;
    use std::ffi::c_void;
    use std::ops::{Deref, DerefMut};
    use std::ptr::NonNull;
    use std::sync::atomic::{AtomicPtr, AtomicU32, Ordering};

    /// `#[repr(C)]` prefix matching the `CoroFramePrefix` `cont.rs` drives:
    /// resume fn-ptr, destroy fn-ptr, then scratch state.
    #[repr(C)]
    pub struct ScratchFrame {
        pub resume: Option<unsafe extern "C-unwind" fn(*mut c_void)>,
        pub destroy: Option<unsafe extern "C-unwind" fn(*mut c_void)>,
        pub resumes: AtomicU32,
        /// Resumes before the frame nulls its resume slot (reaches `done`).
        pub suspends_before_done: u32,
        /// Set to 1 by the destroy outline so a double-destroy is observable.
        pub destroyed: AtomicU32,
        /// A real heap allocation the destroy outline frees and the resume
        /// outline reads, so allocator guards surface a use-after-free when
        /// FG2 is violated.
        pub heap_guard: AtomicPtr<u64>,
    }

    /// Count the resume, touch `heap_guard`, and on the final resume null the
    /// resume slot so `coro.done` flips.
    unsafe extern "C-unwind" fn scratch_resume(frame: *mut c_void) {
        // SAFETY: `frame` is a live ScratchFrame the test owns.
        let f = unsafe { &*frame.cast::<ScratchFrame>() };
        let n = f.resumes.fetch_add(1, Ordering::AcqRel) + 1;
        let g = f.heap_guard.load(Ordering::Acquire);
        if !g.is_null() {
            // SAFETY: while FG2 holds, `destroy_parked` refuses `Resuming`, so
            // `g` is live. This
            // unsafe block is intentionally the UAF-detection surface: when
            // FG2 is broken, touching `g` here is the expected fault point.
            let _ = unsafe { g.read_volatile() };
        }
        if n >= f.suspends_before_done {
            // CoroSplit's done signal; the frame stays live for destroy.
            // SAFETY: single-owner Resuming tag; no concurrent access.
            unsafe { (*frame.cast::<ScratchFrame>()).resume = None };
        }
    }

    /// Free `heap_guard` and record teardown in `destroyed`.
    unsafe extern "C-unwind" fn scratch_destroy(frame: *mut c_void) {
        // SAFETY: `frame` is a live ScratchFrame the test owns; we are the
        // sole winner of the `… → Destroyed` CAS (FG1).
        let f = unsafe { &*frame.cast::<ScratchFrame>() };
        let g = f.heap_guard.swap(std::ptr::null_mut(), Ordering::AcqRel);
        if !g.is_null() {
            // SAFETY: `g` was allocated by `Box::new(0u64)` in `ScratchFrame::new`
            // and this is the sole owner (FG1 CAS). `Box::from_raw` drops the
            // allocation, which is what MallocScribble/MallocGuardEdges detect.
            drop(unsafe { Box::from_raw(g) });
        }
        f.destroyed.fetch_add(1, Ordering::AcqRel);
    }

    /// Owning test handle for a scratch continuation frame.
    ///
    /// Executor-owned roots use the coroutine heap allocator so crash
    /// abandonment can free their storage directly. This owner retains the
    /// payload for post-destroy accounting in tests that keep ownership.
    pub struct ScratchFrameOwner {
        frame: NonNull<ScratchFrame>,
    }

    impl ScratchFrameOwner {
        pub fn new(suspends_before_done: u32) -> Self {
            // SAFETY: the frame allocator accepts the exact payload size and
            // returns storage released by this owner's Drop implementation.
            let raw =
                unsafe { cont::hew_cont_frame_alloc(std::mem::size_of::<ScratchFrame>() as u64) }
                    .cast::<ScratchFrame>();
            let frame = NonNull::new(raw).expect("scratch continuation frame allocation");
            // SAFETY: frame points to aligned, writable ScratchFrame-sized
            // storage and is not yet initialized.
            unsafe {
                frame
                    .as_ptr()
                    .write(ScratchFrame::new(suspends_before_done));
            }
            Self { frame }
        }

        pub fn handle(&self) -> *mut c_void {
            self.frame.as_ptr().cast::<c_void>()
        }

        /// Transfer the heap allocation to an actor/executor while keeping
        /// the inspection-only scratch destroy outline (which does not free the
        /// outer frame). The test must later reconstruct exactly one owner with
        /// [`Self::from_handle`].
        pub fn into_handle(self) -> *mut c_void {
            let handle = self.handle();
            std::mem::forget(self);
            handle
        }

        /// Reclaim ownership previously transferred by [`Self::into_handle`].
        ///
        /// # Safety
        ///
        /// `handle` must come from `ScratchFrameOwner::into_handle`, must still
        /// name the live outer frame allocation, and must have no other owner.
        pub unsafe fn from_handle(handle: *mut c_void) -> Self {
            Self {
                frame: NonNull::new(handle.cast::<ScratchFrame>())
                    .expect("non-null scratch continuation handle"),
            }
        }
    }

    impl Deref for ScratchFrameOwner {
        type Target = ScratchFrame;

        fn deref(&self) -> &Self::Target {
            // SAFETY: the owner keeps the allocator payload live until Drop.
            unsafe { self.frame.as_ref() }
        }
    }

    impl DerefMut for ScratchFrameOwner {
        fn deref_mut(&mut self) -> &mut Self::Target {
            // SAFETY: the test owner has unique mutable access before handoff
            // to any worker thread.
            unsafe { self.frame.as_mut() }
        }
    }

    impl Drop for ScratchFrameOwner {
        fn drop(&mut self) {
            // SAFETY: this owner is the sole allocation owner after all test
            // worker threads join. Run the Rust safety-net Drop, then release
            // the exact frame allocation.
            unsafe {
                self.frame.as_ptr().drop_in_place();
                cont::hew_cont_frame_free(self.handle());
            }
        }
    }

    /// Destroy outline for an executor-owned scratch frame. Like a real
    /// `CoroSplit` destroy outline it also frees the frame, since dispatch
    /// tests hand the raw handle to the scheduler and retain no owner.
    unsafe extern "C-unwind" fn scratch_destroy_and_free(frame: *mut c_void) {
        // SAFETY: `frame` is the live executor-owned ScratchFrame and this is
        // its sole destroy call under the executor's FG1 transition.
        unsafe { scratch_destroy(frame) };
        // SAFETY: `into_executor_owned_handle` initialized a ScratchFrame in an
        // exact allocator payload. Run its now-no-op safety-net Drop,
        // then symmetrically free the frame allocation.
        unsafe {
            frame.cast::<ScratchFrame>().drop_in_place();
            cont::hew_cont_frame_free(frame);
        }
    }

    impl ScratchFrame {
        /// A scratch frame that completes after `suspends_before_done` resumes.
        /// Initialize it in a [`ScratchFrameOwner`] so the handle has the
        /// allocator header the continuation ABI requires.
        pub fn new(suspends_before_done: u32) -> Self {
            ScratchFrame {
                resume: Some(scratch_resume),
                destroy: Some(scratch_destroy),
                resumes: AtomicU32::new(0),
                suspends_before_done: suspends_before_done.max(1),
                destroyed: AtomicU32::new(0),
                heap_guard: AtomicPtr::new(Box::into_raw(Box::new(0u64))),
            }
        }

        /// Allocate a scratch frame whose raw handle is owned by the executor;
        /// its destroy outline frees the outer frame too.
        pub fn into_executor_owned_handle(suspends_before_done: u32) -> *mut c_void {
            // SAFETY: allocate the exact payload using the coroutine allocator.
            let frame = unsafe { cont::hew_cont_frame_alloc(std::mem::size_of::<Self>() as u64) }
                .cast::<Self>();
            assert!(!frame.is_null(), "scratch continuation frame allocation");
            // SAFETY: frame is aligned, writable, and exactly Self-sized.
            unsafe {
                frame.write(Self::new(suspends_before_done));
                (*frame).destroy = Some(scratch_destroy_and_free);
            }
            frame.cast::<c_void>()
        }
    }

    impl Drop for ScratchFrame {
        /// Free `heap_guard` if the destroy outline never ran.
        fn drop(&mut self) {
            let g = self.heap_guard.swap(std::ptr::null_mut(), Ordering::AcqRel);
            if !g.is_null() {
                // SAFETY: allocated in `new` via `Box::into_raw(Box::new(0u64))`.
                drop(unsafe { Box::from_raw(g) });
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::test_support::ScratchFrameOwner;
    use super::*;
    use crate::internal::types::HewActorState;
    use std::sync::atomic::{AtomicBool, AtomicI32, AtomicPtr, AtomicU64};

    fn exec_test_actor() -> Box<HewActor> {
        Box::new(HewActor {
            sched_link_next: AtomicPtr::new(ptr::null_mut()),
            id: 1,
            state: ptr::null_mut(),
            state_size: 0,
            dispatch: None,
            mailbox: ptr::null_mut(),
            actor_state: AtomicI32::new(HewActorState::Suspended as i32),
            budget: AtomicI32::new(1),
            init_state: ptr::null_mut(),
            init_state_size: 0,
            coalesce_match_fn: None,
            terminate_fn: None,
            state_drop_fn: None,
            state_clone_fn: None,
            terminate_called: AtomicBool::new(false),
            terminate_finished: AtomicBool::new(false),
            dispatch_active: AtomicBool::new(false),
            error_code: AtomicI32::new(0),
            supervisor: ptr::null_mut(),
            supervisor_child_index: -1,
            priority: AtomicI32::new(crate::actor::HEW_PRIORITY_NORMAL),
            idle_count: AtomicI32::new(0),
            hibernation_threshold: AtomicI32::new(0),
            hibernating: AtomicI32::new(0),
            prof_messages_processed: AtomicU64::new(0),
            prof_processing_time_ns: AtomicU64::new(0),
            suspended_cont: AtomicPtr::new(ptr::null_mut()),
            cont_tag: AtomicI32::new(ContTag::Empty as i32),
            pending_wake: AtomicBool::new(false),
            suspended_reply_channel: AtomicPtr::new(std::ptr::null_mut()),
            suspended_cancel_token: AtomicPtr::new(std::ptr::null_mut()),
            runtime_id: crate::runtime_id::RuntimeId::DEFAULT,
            runtime: crate::platform::executor::RuntimeHandle::null(),
            send_pin_count: std::sync::atomic::AtomicU32::new(0),
            local_pid_id: crate::lifetime::local_handles::HewLocalPidId::INVALID,
            sys_dispatch: None,
            state_drop_consumed: AtomicBool::new(false),
            parked_ask_channel: AtomicPtr::new(std::ptr::null_mut()),
            checked_invocation: AtomicPtr::new(std::ptr::null_mut()),
            #[cfg(not(target_arch = "wasm32"))]
            external_trap: crate::actor::ExternalTrap::new(),
            #[cfg(not(target_arch = "wasm32"))]
            native: None,
            parse_errors: crate::parse_error_slot::ActorParseErrors::new(),
            state_lock: crate::actor::ActorStateLock::new(),
        })
    }

    /// The resume re-entry keys off a non-null `suspended_cont` slot and a
    /// `Parked` tag; the park edge must set both.
    #[test]
    fn park_carries_resume_discriminator() {
        let a = exec_test_actor();
        let frame = ScratchFrameOwner::new(1);
        let handle = frame.handle();

        assert!(a.suspended_cont.load(Ordering::Acquire).is_null());
        assert_eq!(load_tag(&a), ContTag::Empty);
        assert!(!has_live_parked_cont(&a));

        assert!(begin_park(&a).is_ok());
        // SAFETY: scratch frame outlives this scope.
        unsafe { finish_park(&a, handle) };

        assert_eq!(
            a.suspended_cont.load(Ordering::Acquire),
            handle,
            "park must carry the handle the resume re-entry reads"
        );
        assert_eq!(
            load_tag(&a),
            ContTag::Parked,
            "park must carry the Parked tag the resume re-entry keys off"
        );
        assert!(has_live_parked_cont(&a));

        // SAFETY: parked handle is live and not yet destroyed.
        assert!(unsafe { destroy_parked(&a) }.is_ok());
    }

    /// A full suspend → resume(Pending) → resume(Ready) → destroy round-trip
    /// over the scratch continuation: the tag walks Parked → Resuming → Parked
    /// → Resuming → Done → Destroyed, and destroy runs exactly once.
    #[test]
    fn resume_round_trip_pending_then_ready_then_destroy_once() {
        let a = exec_test_actor();
        let frame = ScratchFrameOwner::new(2); // done on the 2nd resume
        let handle = frame.handle();

        assert!(begin_park(&a).is_ok());
        // SAFETY: scratch frame outlives this scope.
        unsafe { finish_park(&a, handle) };

        // SAFETY: parked handle is live.
        let p1 = unsafe { resume_park(&a) };
        assert_eq!(p1, Some(ResumePoll::Pending));
        assert_eq!(load_tag(&a), ContTag::Parked);

        // SAFETY: parked handle is live.
        let p2 = unsafe { resume_park(&a) };
        assert_eq!(p2, Some(ResumePoll::Ready));
        assert_eq!(load_tag(&a), ContTag::Done);

        // SAFETY: Done handle, single owner.
        assert!(unsafe { destroy_parked(&a) }.is_ok());
        assert_eq!(load_tag(&a), ContTag::Destroyed);
        assert!(
            a.suspended_cont.load(Ordering::Acquire).is_null(),
            "FG4: slot nulled in the Destroyed critical section"
        );
        assert_eq!(
            frame.destroyed.load(Ordering::Acquire),
            1,
            "destroy outline ran exactly once"
        );
    }

    /// FG1 — single teardown owner: a Ready continuation is destroyed exactly
    /// once; a second destroy REFUSES (the tag is already `Destroyed`) and the
    /// destroy outline does NOT run again — no double-free.
    #[test]
    fn fg1_destroy_after_destroy_refuses() {
        let a = exec_test_actor();
        let frame = ScratchFrameOwner::new(1);
        let handle = frame.handle();

        assert!(begin_park(&a).is_ok());
        // SAFETY: scratch frame outlives this scope.
        unsafe { finish_park(&a, handle) };
        // SAFETY: parked handle is live.
        assert_eq!(unsafe { resume_park(&a) }, Some(ResumePoll::Ready));

        // SAFETY: Done handle.
        assert!(unsafe { destroy_parked(&a) }.is_ok());
        assert_eq!(frame.destroyed.load(Ordering::Acquire), 1);

        // SAFETY: tag is Destroyed; destroy_parked refuses without touching it.
        assert_eq!(unsafe { destroy_parked(&a) }, ExecGuard::Refused);
        assert_eq!(
            frame.destroyed.load(Ordering::Acquire),
            1,
            "FG1: the destroy outline must not run a second time"
        );
    }

    /// FG2 — no resume after the continuation completed: once `Done`, a resume
    /// REFUSES (the tag is not `Parked`), so a completed coroutine is never
    /// re-driven (which would be UB per the cont.rs contract).
    #[test]
    fn fg2_resume_after_ready_refuses() {
        let a = exec_test_actor();
        let frame = ScratchFrameOwner::new(1);
        let handle = frame.handle();

        assert!(begin_park(&a).is_ok());
        // SAFETY: scratch frame outlives this scope.
        unsafe { finish_park(&a, handle) };
        // SAFETY: parked handle is live.
        assert_eq!(unsafe { resume_park(&a) }, Some(ResumePoll::Ready));
        assert_eq!(load_tag(&a), ContTag::Done);

        // SAFETY: tag is Done; resume_park refuses without resuming.
        assert_eq!(unsafe { resume_park(&a) }, None);
        assert_eq!(
            frame.resumes.load(Ordering::Acquire),
            1,
            "FG2: a completed continuation must not be resumed again"
        );

        // SAFETY: Done handle, single owner.
        assert!(unsafe { destroy_parked(&a) }.is_ok());
    }

    /// FG2 — destroy refuses while a resume is in progress: with the tag
    /// `Resuming`, `destroy_parked` REFUSES so a concurrent resume+destroy
    /// cannot tear down a frame being driven.
    #[test]
    fn fg2_destroy_refused_while_resuming() {
        let a = exec_test_actor();
        let frame = ScratchFrameOwner::new(2);
        let handle = frame.handle();

        assert!(begin_park(&a).is_ok());
        // SAFETY: scratch frame outlives this scope.
        unsafe { finish_park(&a, handle) };

        // Model a worker inside hew_cont_resume.
        assert!(begin_resume(&a).is_ok());
        assert_eq!(load_tag(&a), ContTag::Resuming);

        // SAFETY: tag is Resuming; destroy_parked refuses without teardown.
        assert_eq!(unsafe { destroy_parked(&a) }, ExecGuard::Refused);
        assert_eq!(
            frame.destroyed.load(Ordering::Acquire),
            0,
            "FG2: no teardown may run while a resume is in progress"
        );

        assert!(settle_pending(&a).is_ok());
        // SAFETY: Parked handle, single owner (abandon path).
        assert!(unsafe { destroy_parked(&a) }.is_ok());
        assert_eq!(frame.destroyed.load(Ordering::Acquire), 1);
    }

    /// FG3 — two-phase park drains a wake that fires before the park completes:
    /// `mark_pending_wake` during the park window is observed by
    /// `take_pending_wake` after the park, so the wake is delivered exactly
    /// once, not lost.
    #[test]
    fn fg3_wake_in_park_window_is_not_lost() {
        let a = exec_test_actor();
        let frame = ScratchFrameOwner::new(1);
        let handle = frame.handle();

        assert!(begin_park(&a).is_ok());
        mark_pending_wake(&a);
        // SAFETY: scratch frame outlives this scope.
        unsafe { finish_park(&a, handle) };

        assert!(
            take_pending_wake(&a),
            "FG3: a wake in the park window must be observed, not lost"
        );
        assert!(!take_pending_wake(&a), "the wake is delivered exactly once");

        // SAFETY: Parked handle, single owner.
        assert!(unsafe { destroy_parked(&a) }.is_ok());
    }

    /// FG4 — no use-after-destroy: after `destroy_parked` the slot is null and
    /// the tag is `Destroyed`, so a resume re-entry reads a null slot and
    /// REFUSES rather than dereferencing the freed frame.
    #[test]
    fn fg4_resume_after_destroy_reads_null_slot_and_refuses() {
        let a = exec_test_actor();
        let frame = ScratchFrameOwner::new(1);
        let handle = frame.handle();

        assert!(begin_park(&a).is_ok());
        // SAFETY: scratch frame outlives this scope.
        unsafe { finish_park(&a, handle) };
        // SAFETY: parked handle is live.
        assert_eq!(unsafe { resume_park(&a) }, Some(ResumePoll::Ready));
        // SAFETY: Done handle, single owner.
        assert!(unsafe { destroy_parked(&a) }.is_ok());

        assert!(a.suspended_cont.load(Ordering::Acquire).is_null());
        assert_eq!(load_tag(&a), ContTag::Destroyed);
        assert!(!has_live_parked_cont(&a));

        // SAFETY: slot is null; resume_park returns None without resuming.
        assert_eq!(unsafe { resume_park(&a) }, None);
        assert_eq!(
            frame.resumes.load(Ordering::Acquire),
            1,
            "FG4: the destroyed frame must never be resumed"
        );
    }

    /// An actor that parks, completes and is destroyed can park a second
    /// continuation after `re_arm`; each is destroyed exactly once.
    #[test]
    fn p1b_re_arm_allows_a_second_park_after_destroy() {
        let a = exec_test_actor();

        let frame1 = ScratchFrameOwner::new(1);
        let handle1 = frame1.handle();
        assert!(begin_park(&a).is_ok());
        // SAFETY: frame1 outlives this scope.
        unsafe { finish_park(&a, handle1) };
        // SAFETY: parked handle is live.
        assert_eq!(unsafe { resume_park(&a) }, Some(ResumePoll::Ready));
        // SAFETY: Done handle, single owner.
        assert!(unsafe { destroy_parked(&a) }.is_ok());
        assert_eq!(load_tag(&a), ContTag::Destroyed);
        assert_eq!(frame1.destroyed.load(Ordering::Acquire), 1);

        assert!(
            re_arm(&a).is_ok(),
            "re_arm must transition Destroyed -> Empty once the slot is null"
        );
        assert_eq!(load_tag(&a), ContTag::Empty);
        assert!(!has_live_parked_cont(&a));

        let frame2 = ScratchFrameOwner::new(1);
        let handle2 = frame2.handle();
        assert!(
            begin_park(&a).is_ok(),
            "after re_arm the actor must park a SECOND continuation"
        );
        // SAFETY: frame2 outlives this scope.
        unsafe { finish_park(&a, handle2) };
        assert_eq!(
            a.suspended_cont.load(Ordering::Acquire),
            handle2,
            "the second park carries the new handle, not the destroyed first one"
        );
        // SAFETY: parked handle is live.
        assert_eq!(unsafe { resume_park(&a) }, Some(ResumePoll::Ready));
        // SAFETY: Done handle, single owner.
        assert!(unsafe { destroy_parked(&a) }.is_ok());
        assert_eq!(
            frame2.destroyed.load(Ordering::Acquire),
            1,
            "the second continuation is destroyed exactly once"
        );
        assert_eq!(frame1.destroyed.load(Ordering::Acquire), 1);
    }

    /// `re_arm` refuses while a handle is still parked.
    #[test]
    fn p1b_re_arm_refuses_with_a_live_parked_handle() {
        let a = exec_test_actor();
        let frame = ScratchFrameOwner::new(2);
        let handle = frame.handle();

        assert!(begin_park(&a).is_ok());
        // SAFETY: frame outlives this scope.
        unsafe { finish_park(&a, handle) };
        assert_eq!(load_tag(&a), ContTag::Parked);

        assert_eq!(
            re_arm(&a),
            ExecGuard::Refused,
            "re_arm must refuse while a handle is parked (non-null slot)"
        );
        assert_eq!(load_tag(&a), ContTag::Parked, "tag untouched on refusal");

        // SAFETY: Parked handle, single owner.
        assert!(unsafe { destroy_parked(&a) }.is_ok());
    }

    /// `re_arm` is a no-op refusal on an already-`Empty` actor.
    #[test]
    fn p1b_re_arm_refuses_when_already_empty() {
        let a = exec_test_actor();
        assert_eq!(load_tag(&a), ContTag::Empty);
        assert_eq!(
            re_arm(&a),
            ExecGuard::Refused,
            "re_arm on an already-Empty actor is a harmless refusal"
        );
        assert_eq!(load_tag(&a), ContTag::Empty);
    }

    /// FG1 — abandoning a still-`Parked` continuation destroys it exactly once.
    #[test]
    fn fg1_abandon_parked_continuation_destroys_once() {
        let a = exec_test_actor();
        let frame = ScratchFrameOwner::new(5); // never completes here
        let handle = frame.handle();

        assert!(begin_park(&a).is_ok());
        // SAFETY: scratch frame outlives this scope.
        unsafe { finish_park(&a, handle) };
        assert_eq!(load_tag(&a), ContTag::Parked);

        // SAFETY: Parked handle, single owner.
        assert!(unsafe { destroy_parked(&a) }.is_ok());
        assert_eq!(frame.destroyed.load(Ordering::Acquire), 1);
        assert!(a.suspended_cont.load(Ordering::Acquire).is_null());

        // SAFETY: tag is Destroyed; refuses.
        assert_eq!(unsafe { destroy_parked(&a) }, ExecGuard::Refused);
        assert_eq!(frame.destroyed.load(Ordering::Acquire), 1);
    }
}

/// Forced-ordering concurrency probes for the suspend/resume/destroy
/// lifecycle: two OS threads contend on one parked handle, run under allocator
/// guards to surface any use-after-free or double free the single-threaded FG
/// tests cannot.
#[cfg(all(test, not(target_arch = "wasm32")))]
mod forced_ordering_probe {
    use super::test_support::ScratchFrameOwner;
    use super::*;
    use crate::internal::types::HewActorState;
    use std::sync::atomic::{AtomicBool, AtomicI32, AtomicPtr, AtomicU64};
    use std::sync::{Arc, Barrier};

    #[derive(Clone, Copy)]
    struct ActorPtr(*const HewActor);
    // SAFETY: the actor box outlives the joined threads; all touched fields are
    // atomic, so concurrent guard calls are data-race-free.
    unsafe impl Send for ActorPtr {}

    fn probe_actor() -> Box<HewActor> {
        Box::new(HewActor {
            sched_link_next: AtomicPtr::new(std::ptr::null_mut()),
            id: 1,
            state: ptr::null_mut(),
            state_size: 0,
            dispatch: None,
            mailbox: ptr::null_mut(),
            actor_state: AtomicI32::new(HewActorState::Suspended as i32),
            budget: AtomicI32::new(1),
            init_state: ptr::null_mut(),
            init_state_size: 0,
            coalesce_match_fn: None,
            terminate_fn: None,
            state_drop_fn: None,
            state_clone_fn: None,
            terminate_called: AtomicBool::new(false),
            terminate_finished: AtomicBool::new(false),
            dispatch_active: AtomicBool::new(false),
            error_code: AtomicI32::new(0),
            supervisor: ptr::null_mut(),
            supervisor_child_index: -1,
            priority: AtomicI32::new(crate::actor::HEW_PRIORITY_NORMAL),
            idle_count: AtomicI32::new(0),
            hibernation_threshold: AtomicI32::new(0),
            hibernating: AtomicI32::new(0),
            prof_messages_processed: AtomicU64::new(0),
            prof_processing_time_ns: AtomicU64::new(0),
            suspended_cont: AtomicPtr::new(ptr::null_mut()),
            cont_tag: AtomicI32::new(ContTag::Empty as i32),
            pending_wake: AtomicBool::new(false),
            suspended_reply_channel: AtomicPtr::new(std::ptr::null_mut()),
            suspended_cancel_token: AtomicPtr::new(std::ptr::null_mut()),
            runtime_id: crate::runtime_id::RuntimeId::DEFAULT,
            runtime: crate::platform::executor::RuntimeHandle::null(),
            send_pin_count: std::sync::atomic::AtomicU32::new(0),
            local_pid_id: crate::lifetime::local_handles::HewLocalPidId::INVALID,
            sys_dispatch: None,
            state_drop_consumed: AtomicBool::new(false),
            parked_ask_channel: AtomicPtr::new(std::ptr::null_mut()),
            checked_invocation: AtomicPtr::new(std::ptr::null_mut()),
            #[cfg(not(target_arch = "wasm32"))]
            external_trap: crate::actor::ExternalTrap::new(),
            #[cfg(not(target_arch = "wasm32"))]
            native: None,
            parse_errors: crate::parse_error_slot::ActorParseErrors::new(),
            state_lock: crate::actor::ActorStateLock::new(),
        })
    }

    /// A continuation parked on one thread can be resumed on another, and the
    /// parking thread observes the published tag transition.
    #[test]
    fn cross_worker_park_then_resume_on_other_thread() {
        let actor = probe_actor();
        let frame = ScratchFrameOwner::new(1); // Ready on resume #1
        let handle = frame.handle();
        assert_eq!(
            handle as usize % cont::frame_alignment_for_test(),
            0,
            "forced-ordering handles must match production frame alignment"
        );

        assert!(begin_park(&actor).is_ok());
        // SAFETY: scratch frame outlives the join.
        unsafe { finish_park(&actor, handle) };

        let ap = ActorPtr(&raw const *actor);
        let resume_h = std::thread::spawn(move || {
            let ap = ap;
            // SAFETY: actor outlives the join; guards are atomic.
            let a = unsafe { &*ap.0 };
            // SAFETY: parked handle is the executor-owned frame.
            unsafe { resume_park(a) }
        });
        let outcome = resume_h.join().expect("resume thread panicked");
        assert_eq!(outcome, Some(ResumePoll::Ready));
        assert_eq!(frame.resumes.load(Ordering::Acquire), 1);
        assert_eq!(load_tag(&actor), ContTag::Done);

        // SAFETY: Done handle, single owner (resume thread joined).
        assert!(unsafe { destroy_parked(&actor) }.is_ok());
        assert_eq!(frame.destroyed.load(Ordering::Acquire), 1);
        assert!(actor.suspended_cont.load(Ordering::Acquire).is_null());
    }

    /// FG2 forced-ordering: destroy is deterministically REFUSED while the tag
    /// is `Resuming`.
    ///
    /// `RESUMING_WINDOW_HOOK` holds the resume thread between the
    /// `Parked → Resuming` CAS and `hew_cont_resume`, so the destroy thread
    /// observes `Resuming` on every round without timing dependence. If a
    /// `Resuming → Destroyed` arm were added to `destroy_parked`, the destroy
    /// outline would free `heap_guard` before the resume reads it.
    #[test]
    fn fg2_destroy_refused_in_resuming_window_with_real_free() {
        const ROUNDS: usize = 100;
        for round in 0..ROUNDS {
            let actor = probe_actor();
            // suspends_before_done = 5: the frame never reaches Done in this
            // round, so the resume settles back to Parked (Pending).
            let frame = ScratchFrameOwner::new(5);
            let handle = frame.handle();

            assert!(begin_park(&actor).is_ok());
            // SAFETY: scratch frame outlives both threads (joined below).
            unsafe { finish_park(&actor, handle) };

            let entered = Arc::new(Barrier::new(2));
            let release = Arc::new(Barrier::new(2));
            let _hook = ResumingWindowHookGuard::install(
                &actor,
                Arc::clone(&entered),
                Arc::clone(&release),
            );
            let ap = ActorPtr(&raw const *actor);

            let resume_h = std::thread::spawn(move || {
                let ap = ap;
                // SAFETY: actor outlives the join; guards are atomic.
                let a = unsafe { &*ap.0 };
                // SAFETY: parked handle is live; resume_park enforces FG2.
                unsafe { resume_park(a) }
            });

            entered.wait();
            assert_eq!(load_tag(&actor), ContTag::Resuming);

            // SAFETY: FG2: tag is Resuming, so destroy_parked must return Refused.
            let destroy_outcome = unsafe { destroy_parked(&actor) };
            assert_eq!(
                destroy_outcome,
                ExecGuard::Refused,
                "round {round}: destroy_parked must refuse while tag is Resuming (FG2)"
            );
            assert_eq!(
                frame.destroyed.load(Ordering::Acquire),
                0,
                "round {round}: refused destroy must not reclaim frame"
            );

            release.wait();
            let resume_outcome = resume_h.join().expect("resume thread panicked");
            assert_eq!(
                resume_outcome,
                Some(ResumePoll::Pending),
                "round {round}: resume must settle to Pending after refused destroy"
            );

            // Now that resume settled back to Parked, destroy succeeds exactly once.
            // SAFETY: resume thread joined; tag is Parked.
            let destroy_outcome = unsafe { destroy_parked(&actor) };
            assert_eq!(
                destroy_outcome,
                ExecGuard::Ok,
                "round {round}: destroy must succeed once resume has settled"
            );
            assert_eq!(
                frame.destroyed.load(Ordering::Acquire),
                1,
                "round {round}: handle must be destroyed exactly once"
            );
            assert_eq!(load_tag(&actor), ContTag::Destroyed);
            assert!(actor.suspended_cont.load(Ordering::Acquire).is_null());
        }
    }
}
