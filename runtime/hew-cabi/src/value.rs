//! Shared value layout and semantic copy/drop protocol.
//!
//! Collections copy this descriptor into their own storage; callback code must
//! outlive every value managed through it. Size and alignment describe storage,
//! while callbacks define ownership of the concrete value's fields.
//!
//! Before cloning, the caller copies all source bytes into the destination.
//! The clone callback replaces owning fields with independent logical copies;
//! scalar fields and tags are already initialized. On failure it releases its
//! partial copies and leaves no live destination obligation. A raw byte copy
//! alone is a semantic copy only for plain values; move-in operations instead
//! transfer the existing cleanup obligation without invoking clone glue.
//!
//! Drop callbacks release nested owners without freeing the outer storage.
//! Release-only descriptors may omit cloning, but copy operations reject them.

use core::ffi::c_void;

/// Descriptor-level ownership discipline for runtime-managed aggregate values.
#[repr(u8)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum HewTypeOwnershipKind {
    /// Values can be copied and dropped as raw bytes.
    Plain = 0,
    /// String values with refcounted retain/release ownership. Descriptor
    /// callbacks supply the concrete representation's clone/drop operations.
    String = 1,
    /// Values use the descriptor's clone and drop callbacks.
    LayoutManaged = 2,
    /// Values are `bytes` values (`BytesTriple` at the ABI). Used by the
    /// channel/stream element witness, where a bytes element travels as its
    /// contents (the queue envelope IS the value, matching what platform
    /// stream backings produce natively). Collection constructors reject this
    /// kind fail-closed — `Vec`/`HashMap` describe bytes values through
    /// their own dedicated paths, never through this discriminant.
    Bytes = 3,
}

/// Thunk that clones an owned value from `src` to `dst`.
///
/// - `src` — non-null read-only pointer to the source value blob.
/// - `dst` — non-null mutable pointer to the destination slot. The caller MUST
///   have memcpy'd `dst <- src` (size bytes) BEFORE invoking this thunk so that
///   `BitCopy` fields and any enum tag/inactive bytes are already correct; the
///   thunk deep-clones only the owned (heap-owning) fields in place.
/// - Returns 0 on success, non-zero when a partial clone was rolled back.
///
pub type HewValueCloneThunk = unsafe extern "C" fn(src: *const c_void, dst: *mut c_void) -> i32;

/// Thunk that drops an owned value in place.
///
/// - `slot` — non-null mutable pointer to the owned value blob. The thunk
///   releases the value's managed fields and nested containers, but does
///   not deallocate the storage itself — the caller owns and releases it.
/// - Invoked exactly once for each destroyed value obligation, including
///   replacement, removal and final release.
/// - Unwinds when a `#[resource]` element's own `close` fails outside a
///   collection release, which is why this is `C-unwind`: the runtime entry
///   points that invoke it carry that unwind to the actor's crash boundary.
///
pub type HewValueDropThunk = unsafe extern "C-unwind" fn(slot: *mut c_void);

/// Start consuming one value through resumable destruction. The slot remains
/// allocated until the returned continuation completes. The invocation state
/// belongs to cleanup and shields the close body from the caller's cancellation.
/// Completion publishes the private status in that state and transfers any
/// fault through `fault_out`; the caller then destroys the continuation and
/// releases the outer slot storage without invoking `drop_fn` again.
pub type HewValueReleaseStart = unsafe extern "C" fn(
    slot: *mut c_void,
    fault_out: *mut *mut c_void,
    invocation_state: *mut c_void,
) -> *mut c_void;

// Rust guarantees fn pointers are non-null, so `Option<fn>` niche-optimizes to
// the underlying fn-pointer width — the null value is the `None` discriminant.
// These asserts lock the invariant so a future Rust change breaks loudly here
// rather than silently at the C boundary.
const _: () = assert!(
    size_of::<Option<HewValueCloneThunk>>() == size_of::<HewValueCloneThunk>(),
    "Option<HewValueCloneThunk> must be niche-optimized to the same size as HewValueCloneThunk",
);
const _: () = assert!(
    size_of::<Option<HewValueDropThunk>>() == size_of::<HewValueDropThunk>(),
    "Option<HewValueDropThunk> must be niche-optimized to the same size as HewValueDropThunk",
);

/// How far before an indirect enum node its owner count sits, where the enum
/// shares its nodes. The count is one `usize`.
pub const VARIANT_NODE_OWNERS: usize = 8;

/// Shared layout and ownership protocol for a concrete Hew value type.
///
/// The callbacks implement the concrete value's semantic copy and cleanup.
/// Plain values may omit both; release-only values may omit cloning.
///
/// # C layout
///
/// `#[repr(C)]` guarantees field order and alignment match the C struct:
///
/// ```c
/// typedef struct {
///     size_t                  size;
///     size_t                  align;
///     HewTypeOwnershipKind    ownership_kind;
///     uint8_t                 release_flags;
///     /* padding to pointer alignment */
///     HewValueCloneThunk       clone_fn;  /* NULL for plain or release-only values */
///     HewValueDropThunk        drop_fn;   /* synchronous cleanup, or NULL with release_start */
///     HewValueReleaseStart    release_start; /* optional consuming continuation */
///     const HewCodeLeaseSlot *code_owner;    /* null for statically resident code */
///     const HewManagedValueDescriptor *managed; /* canonical payload facts */
/// } HewValueLayout;
/// ```
#[repr(C)]
#[derive(Debug, Clone, Copy)]
pub struct HewValueLayout {
    /// Size of one value in bytes. Zero-sized values copy no payload bytes.
    pub size: usize,
    /// Required alignment in bytes (a non-zero power of two).
    pub align: usize,
    /// Ownership discipline of the value type.
    pub ownership_kind: HewTypeOwnershipKind,
    /// Compiler-computed release capability bits. `0` always fails safe to the
    /// cursor release path; bit `DIRECT_DROP` (`0x01`) certifies that releasing
    /// this value runs no user code, raises no fault, and never suspends.
    pub release_flags: u8,
    /// Semantic clone thunk invoked when creating an independent value. `None`
    /// is valid for Plain values and release-only descriptors; copy operations reject a
    /// missing thunk when semantic cloning is required.
    pub clone_fn: Option<HewValueCloneThunk>,
    /// Synchronous cleanup when `release_start` is absent. Owned values may
    /// omit this thunk only when they supply consuming `release_start`.
    pub drop_fn: Option<HewValueDropThunk>,
    /// Consuming destruction continuation for values whose release can suspend.
    /// The synchronous drop slot is used only when this callback is absent.
    pub release_start: Option<HewValueReleaseStart>,
    /// Defining code for this descriptor and its callbacks. Owning containers,
    /// callable carriers and active callback frames retain their own roots.
    /// Null denotes statically resident code with no lease bookkeeping.
    pub code_owner: *const crate::code::HewCodeLeaseSlot,
    /// Canonical payload width and typed backing traversal. Null means the
    /// provider has not supplied accounting facts; bounded adoption refuses it.
    pub managed: *const crate::managed::HewManagedValueDescriptor,
}

impl HewValueLayout {
    /// Bit in [`Self::release_flags`] certifying that releasing this value
    /// runs no user code, raises no fault, and never suspends, so a displaced
    /// element may drop directly via `drop_fn` without boxing a release cursor.
    pub const DIRECT_DROP: u8 = 0x01;

    /// Bit in [`Self::release_flags`] certifying that the complete recursive
    /// type graph contains no transfer provider (`Rc`/`Weak`, closure/fn,
    /// `dyn` trait object, `#[resource]`, `Stream`/`Sink`, `Generator`,
    /// `Task`, `ActorCall`, actor handle, or opaque handle), so moving a value
    /// between two unbudgeted turns needs no freeze or rebind walk. `0` fails
    /// safe to walking.
    pub const TRANSFER_INERT_UNBUDGETED: u8 = 0x02;

    /// Whether a displaced value of this layout may drop directly via `drop_fn`.
    #[inline]
    #[must_use]
    pub const fn can_direct_drop(&self) -> bool {
        (self.release_flags & Self::DIRECT_DROP) != 0
            && self.release_start.is_none()
            && self.drop_fn.is_some()
    }

    /// Whether this layout is compiler-certified to contain no transfer
    /// providers anywhere in its recursive type graph.
    #[inline]
    #[must_use]
    pub const fn is_transfer_inert_unbudgeted(&self) -> bool {
        (self.release_flags & Self::TRANSFER_INERT_UNBUDGETED) != 0
    }
}

// SAFETY: descriptors and their code-owner slots are immutable after host
// publication. Their callbacks must support every thread using the value.
unsafe impl Send for HewValueLayout {}
// SAFETY: shared descriptor reads never mutate either the layout or its slot.
unsafe impl Sync for HewValueLayout {}

#[cfg(target_pointer_width = "64")]
const _: () = {
    assert!(core::mem::offset_of!(HewValueLayout, size) == 0);
    assert!(core::mem::offset_of!(HewValueLayout, align) == 8);
    assert!(core::mem::offset_of!(HewValueLayout, ownership_kind) == 16);
    assert!(core::mem::offset_of!(HewValueLayout, release_flags) == 17);
    assert!(core::mem::offset_of!(HewValueLayout, clone_fn) == 24);
    assert!(core::mem::offset_of!(HewValueLayout, drop_fn) == 32);
    assert!(core::mem::offset_of!(HewValueLayout, release_start) == 40);
    assert!(core::mem::offset_of!(HewValueLayout, code_owner) == 48);
    assert!(core::mem::offset_of!(HewValueLayout, managed) == 56);
    assert!(core::mem::size_of::<HewValueLayout>() == 64);
};

#[cfg(target_pointer_width = "32")]
const _: () = {
    assert!(core::mem::offset_of!(HewValueLayout, size) == 0);
    assert!(core::mem::offset_of!(HewValueLayout, align) == 4);
    assert!(core::mem::offset_of!(HewValueLayout, ownership_kind) == 8);
    assert!(core::mem::offset_of!(HewValueLayout, release_flags) == 9);
    assert!(core::mem::offset_of!(HewValueLayout, clone_fn) == 12);
    assert!(core::mem::offset_of!(HewValueLayout, drop_fn) == 16);
    assert!(core::mem::offset_of!(HewValueLayout, release_start) == 20);
    assert!(core::mem::offset_of!(HewValueLayout, code_owner) == 24);
    assert!(core::mem::offset_of!(HewValueLayout, managed) == 28);
    assert!(core::mem::size_of::<HewValueLayout>() == 32);
};
