//! Shared `HewVec` type definitions and runtime ABI declarations.
//!
//! This module re-declares the `HewVec` struct and `ElemKind` enum so that
//! native package crates can reference them without depending on the full
//! hew-runtime.  The actual `hew_vec_*` function bodies live in hew-runtime;
//! here we provide `extern "C"` declarations that resolve at link time.

use crate::string::HewString;
pub use crate::value::{
    HewTypeOwnershipKind, HewValueCloneThunk, HewValueDropThunk, HewValueLayout,
};
use core::ffi::c_void;

/// Runtime-visible layout descriptor for a plain Hew value type.
///
/// This remains the per-call descriptor for the legacy `BitCopy` `_layout`
/// operations. `HewVec` stores only the thunk-bearing [`HewValueLayout`]
/// witness, so clone/drop never depend on this thunk-less shape.
#[repr(C)]
#[derive(Debug, Clone, Copy)]
pub struct HewTypeLayout {
    /// Size of one value in bytes.
    pub size: usize,
    /// Required alignment in bytes.
    pub align: usize,
    /// Ownership discipline used by layout-aware collection operations.
    pub ownership_kind: HewTypeOwnershipKind,
}

/// Discriminator for element ownership semantics.
///
/// Legacy size-only producers use this tag to select string retain and
/// release callbacks. Typed vectors carry the complete descriptor.
#[repr(u8)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ElemKind {
    /// Plain value type (i32, i64, f64, structs, etc.) — no special handling.
    Plain = 0,
    /// Managed string (`*const HewString`). Push/set retain the borrowed input;
    /// slice/append retain each stored owner. Get returns a retained owner
    /// and pop transfers the removed owner to the caller. The caller releases
    /// either result with `string_release`; free/truncate release stored owners.
    /// Null is the canonical empty string and remains a valid element.
    /// Legacy descriptor-less string storage. Typed string constructors now
    /// publish a `HewValueLayout`.
    String = 1,
}

/// Dynamic array matching the C `HewVec` layout.
#[repr(C)]
#[derive(Debug)]
pub struct HewVec {
    /// Pointer to the first live element. The allocation begins `front`
    /// elements before this address. The descriptor and payload belong to a
    /// single counted owner shared by all copies. A mutator borrows an owning
    /// handle slot exclusively and publishes its replacement into that slot.
    pub data: *mut u8,
    /// Number of elements currently stored.
    pub len: usize,
    /// Consumed prefix of the allocation, in elements. `data` starts after it.
    pub front: usize,
    /// Allocated capacity, including the consumed prefix, in elements.
    pub cap: usize,
    /// Size of each element in bytes.
    pub elem_size: usize,
    /// Element ownership semantics.
    pub elem_kind: ElemKind,
    /// Runtime element descriptor. Only untyped size-only vectors omit it.
    ///
    /// When non-null, always points into `layout_storage` (same allocation).
    /// Callers must not assume this pointer outlives the `HewVec`.
    pub layout: *const HewValueLayout,
    /// Inline storage for the descriptor copied in by
    /// `hew_vec_new_with_layout` or `hew_vec_new_with_elem_layout`.
    ///
    /// Keeping the descriptor inside the vec allocation means the pointer above
    /// never dangles. Plain `_layout` constructors widen their thunk-less
    /// `HewTypeLayout` argument into this authoritative shape with null thunks.
    pub layout_storage: HewValueLayout,
    /// Physical owners including snapshots and cursors. Only the runtime
    /// changes this count. The final release destroys all live elements.
    pub owners: core::sync::atomic::AtomicUsize,
}

// Vectors use the shared `HewValueLayout` value protocol.
// Plain values may omit callbacks; owning values require semantic clone/drop.
// The descriptor is copied into each vector, so its storage outlives the call
// that creates the vector. Callback code must outlive every vector using it.
//
// Copy-in push/set borrow their input and create an independent logical value.
// Move-in push/set transfer the input's cleanup obligation. Pop moves a value
// out. `get_owned` returns an interior borrow valid until mutation or release;
// `get_clone` instead writes an independent value that may outlive the vector.
// Clear, overwrite and release destroy each removed live value exactly once.
//
// Before invoking a clone callback, the runtime copies the complete element
// bytes into the destination. The callback replaces owning fields with their
// semantic copies; scalar fields and tags are already initialized. On failure,
// it releases its partial copies and leaves no live destination obligation.
// A release-only descriptor may omit cloning, but copy operations reject it.

#[cfg(target_pointer_width = "64")]
const _: () = {
    assert!(core::mem::offset_of!(HewVec, data) == 0);
    assert!(core::mem::offset_of!(HewVec, len) == 8);
    assert!(core::mem::offset_of!(HewVec, front) == 16);
    assert!(core::mem::offset_of!(HewVec, cap) == 24);
    assert!(core::mem::offset_of!(HewVec, elem_size) == 32);
    assert!(core::mem::offset_of!(HewVec, elem_kind) == 40);
    assert!(core::mem::offset_of!(HewVec, layout) == 48);
    assert!(core::mem::offset_of!(HewVec, layout_storage) == 56);
    assert!(core::mem::offset_of!(HewVec, owners) == 120);
    assert!(core::mem::size_of::<HewVec>() == 128);
};

#[cfg(target_pointer_width = "32")]
const _: () = {
    assert!(core::mem::offset_of!(HewVec, data) == 0);
    assert!(core::mem::offset_of!(HewVec, len) == 4);
    assert!(core::mem::offset_of!(HewVec, front) == 8);
    assert!(core::mem::offset_of!(HewVec, cap) == 12);
    assert!(core::mem::offset_of!(HewVec, elem_size) == 16);
    assert!(core::mem::offset_of!(HewVec, elem_kind) == 20);
    assert!(core::mem::offset_of!(HewVec, layout) == 24);
    assert!(core::mem::offset_of!(HewVec, layout_storage) == 28);
    assert!(core::mem::offset_of!(HewVec, owners) == 60);
    assert!(core::mem::size_of::<HewVec>() == 64);
};

// ---------------------------------------------------------------------------
// Extern declarations — resolved at link time against libhew_runtime.a
// ---------------------------------------------------------------------------

extern "C" {
    /// Check whether an owner can mutate its backing in place.
    pub fn hew_vec_is_unique(v: *const HewVec) -> bool;
    /// Detach shared element storage, replacing the owner in this slot.
    pub fn hew_vec_make_unique(v: *mut *mut HewVec);
    // Constructors
    pub fn hew_vec_new() -> *mut HewVec;
    pub fn hew_vec_new_i64() -> *mut HewVec;
    pub fn hew_vec_new_f64() -> *mut HewVec;
    pub fn hew_vec_new_str() -> *mut HewVec;
    /// Has no element descriptor: a `#[max_heap]` actor that receives the
    /// vector traps with `HeapExceeded`. Use `hew_vec_new_with_elem_layout`.
    pub fn hew_vec_new_with_elem_size(elem_size: i64) -> *mut HewVec;
    pub fn hew_vec_new_with_layout(layout: *const HewTypeLayout) -> *mut HewVec;
    // Owned-element constructor. Stamps `elem_layout` from the
    // descriptor; the owned ops below read the clone/drop thunks from it.
    pub fn hew_vec_new_with_elem_layout(layout: *const HewValueLayout) -> *mut HewVec;

    // Push
    pub fn hew_vec_push_i32(v: *mut *mut HewVec, val: i32);
    pub fn hew_vec_push_i64(v: *mut *mut HewVec, val: i64);
    pub fn hew_vec_push_f64(v: *mut *mut HewVec, val: f64);
    /// Retain a borrowed managed string, including canonical empty.
    pub fn hew_vec_push_str(v: *mut *mut HewVec, val: *const HewString);
    pub fn hew_vec_push_layout(
        v: *mut *mut HewVec,
        data: *const c_void,
        layout: *const HewTypeLayout,
    );
    // Owned-element push: seed the slot and apply its clone recipe.
    pub fn hew_vec_push_owned(v: *mut *mut HewVec, data: *const c_void);
    // Owned-element push by MOVE: memcpy only, no clone_fn. For a fresh,
    // single-use element source (the array-literal desugar) whose heap
    // ownership transfers to the Vec; the source is dead after the call.
    pub fn hew_vec_push_owned_move(v: *mut *mut HewVec, data: *const c_void);

    // Get
    pub fn hew_vec_get_i64(v: *mut HewVec, index: i64) -> i64;
    /// Return one retained managed owner; the caller must release it.
    pub fn hew_vec_get_str(v: *mut HewVec, index: i64) -> *const HewString;
    // Owned-element get: borrow into the live buffer (no clone/drop).
    pub fn hew_vec_get_owned(v: *const HewVec, index: i64) -> *const c_void;
    // Trait-routed `Vec::get` choke point: fresh-owner `Option<T>` getter.
    // Bounds-checks, writes a freshly retained/cloned owner into `out` and
    // returns `true` on hit; `false` (out untouched) on OOB. The single
    // drop-safe Vec-get site.

    // Set
    /// Retain the borrowed replacement and release the previous stored owner.
    pub fn hew_vec_set_str(v: *mut *mut HewVec, index: i64, val: *const HewString);
    // Owned-element set: drop_fn old, then memcpy + clone_fn new.
    pub fn hew_vec_set_owned(v: *mut *mut HewVec, index: i64, data: *const c_void);

    // Pop
    /// Transfer the removed managed owner to the caller for release.
    pub fn hew_vec_pop_str(v: *mut *mut HewVec) -> *const HewString;
    // Owned-element pop: memcpy to `out` (move out), NO drop.
    pub fn hew_vec_pop_owned(v: *mut *mut HewVec, out: *mut c_void) -> i32;

    // Queries
    pub fn hew_vec_len(v: *mut HewVec) -> i64;

    // Mutation
    pub fn hew_vec_clear(v: *mut *mut HewVec);
    pub fn hew_vec_free(v: *mut HewVec);
    pub fn hew_vec_clone(v: *const HewVec) -> *mut HewVec;
    // Descriptor-driven clone/free pair, using the same recursive protocol as
    // `hew_vec_clone`/`hew_vec_free`.
    pub fn hew_vec_clone_owned(v: *const HewVec) -> *mut HewVec;
    pub fn hew_vec_free_owned(v: *mut HewVec);
    pub fn hew_vec_swap(v: *mut *mut HewVec, i: i64, j: i64);

    // Contains
    /// Compare complete managed text, including embedded NUL and empty values.
    pub fn hew_vec_contains_str(v: *const HewVec, val: *const HewString) -> i32;
    pub fn hew_vec_slice_range_owned(v: *mut HewVec, start: i64, end: i64) -> *mut HewVec;

    // Remove
}

// ---------------------------------------------------------------------------
// Tests — struct layout and discriminant values
// ---------------------------------------------------------------------------

#[cfg(test)]
mod tests {
    use super::*;

    // ── ElemKind discriminant values (ABI contract) ──────────────────────

    #[test]
    fn elem_kind_plain_is_zero() {
        assert_eq!(ElemKind::Plain as u8, 0, "Plain must be 0 for C interop");
    }

    #[test]
    fn elem_kind_string_is_one() {
        assert_eq!(ElemKind::String as u8, 1, "String must be 1 for C interop");
    }

    #[test]
    fn elem_kind_size_is_one_byte() {
        assert_eq!(
            std::mem::size_of::<ElemKind>(),
            1,
            "repr(u8) must be exactly 1 byte"
        );
    }

    // ── HewTypeLayout ABI scaffold ───────────────────────────────────────

    #[test]
    fn ownership_kind_discriminants_are_stable() {
        assert_eq!(HewTypeOwnershipKind::Plain as u8, 0);
        assert_eq!(HewTypeOwnershipKind::String as u8, 1);
        assert_eq!(HewTypeOwnershipKind::LayoutManaged as u8, 2);
        assert_eq!(HewTypeOwnershipKind::Bytes as u8, 3);
    }

    #[test]
    fn ownership_kind_size_is_one_byte() {
        assert_eq!(std::mem::size_of::<HewTypeOwnershipKind>(), 1);
    }

    // ── HewVec layout (must match the C struct) ─────────────────────────

    #[test]
    fn hewvec_is_repr_c() {
        // Verify the struct size is the sum of its fields with C alignment.
        // On 64-bit: data pointer, len/cap/elem_size, elem_kind, layout pointer.
        let size = std::mem::size_of::<HewVec>();
        let align = std::mem::align_of::<HewVec>();
        // Must be pointer-aligned for C interop.
        assert_eq!(align, std::mem::align_of::<*mut u8>());
        assert!(
            size > 5 * std::mem::size_of::<usize>(),
            "HewVec too small: {size}"
        );
    }
}
