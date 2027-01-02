//! Runtime ABI types for `dyn Trait` (trait-object) values.
//!
//! Dispatch itself (load the vtable slot, indirect call) is emitted inline by
//! codegen: routing it through a runtime helper would force argument boxing,
//! since the runtime does not know the trait's signature.
//!
//! - [`HewTraitObject`] is a two-word fat pointer (data, vtable), returned
//!   by value in two integer registers on every Hew target.
//! - [`HewVtable`] models the vtable prefix (`drop_in_place`, `size_of`,
//!   `align_of`, `value_layout`). Codegen-emitted vtables append one function
//!   pointer per trait method, in source-declaration order, after the prefix.

use std::alloc::{self, Layout};
use std::ffi::c_void;

/// Fat-pointer representation of an owned `dyn Trait` value.
///
/// `#[repr(C)]` with two pointer-width fields; the drop slot (`vtable[0]`)
/// runs at scope exit, after which the storage is freed. A static assertion
/// below pins the size.
#[repr(C)]
#[derive(Debug)]
pub struct HewTraitObject {
    /// Pointer to the underlying value. Caller-owned storage.
    pub data: *mut u8,
    /// Pointer to the per-`(Trait, ImplType)` vtable constant. Null is a
    /// program bug.
    pub vtable: *const HewVtable,
}

/// Vtable prefix shared by every trait-object vtable. Codegen widens it with
/// one function-pointer slot per trait method; only the prefix is modelled
/// here.
#[repr(C)]
#[derive(Debug)]
pub struct HewVtable {
    /// Runs the value's drop code without freeing its storage.
    ///
    /// # Safety
    ///
    /// `data` must point at a live value of the impl type the vtable was
    /// emitted for; afterwards only its backing storage may be freed.
    pub drop_in_place: unsafe extern "C" fn(data: *mut u8),
    /// `size_of::<ImplType>()`, used to free heap-boxed storage.
    pub size_of: usize,
    /// `align_of::<ImplType>()` — companion to `size_of`.
    pub align_of: usize,
    /// Exact concrete value descriptor used for consuming release. Null is
    /// reserved for foreign synchronous tables that provide only a drop slot.
    pub value_layout: *const hew_cabi::value::HewValueLayout,
}

// SAFETY: a vtable and its optional value descriptor are immutable and live
// for every object that references them, including objects on other workers.
unsafe impl Sync for HewVtable {}

// Codegen builds the fat pointer as an `insertvalue` pair and indexes
// through `*const HewVtable`; layout drift would break every dispatch site.
const _: () = assert!(
    std::mem::size_of::<HewTraitObject>() == 2 * std::mem::size_of::<*const c_void>(),
    "HewTraitObject must be exactly two pointer-widths for codegen's \
     insertvalue/extractvalue pair to be ABI-correct."
);
const _: () = assert!(
    std::mem::align_of::<HewTraitObject>() == std::mem::align_of::<*const c_void>(),
    "HewTraitObject must align to pointer width."
);

// Codegen indexes method slots past this prefix, so drift renumbers them.
const _: () = assert!(
    std::mem::size_of::<HewVtable>() == 4 * std::mem::size_of::<*const c_void>(),
    "HewVtable prefix must be exactly four pointer-widths \
     (drop_in_place, size_of, align_of, value_layout)."
);

/// Build the panic message that [`hew_vtable_dispatch_panic_on_oob`] emits.
/// Separate so tests can check it: `panic = "abort"` stops `catch_unwind`
/// from observing the extern-C entry.
#[must_use]
pub fn vtable_dispatch_oob_message(slot: u32, max: u32) -> String {
    format!(
        "hew_vtable_dispatch_panic_on_oob: slot {slot} is out of range \
         for a vtable with {max} method slot(s) (valid: 0..{max}). \
         This indicates a codegen or producer bug — every reachable \
         dispatch site must name a slot the trait declares."
    )
}

/// Diagnostic helper: trap with a slot-out-of-range message.
///
/// Codegen emits this on the unreachable arm of a vtable-slot match
/// when the static slot index falls outside `[0, max)` for the
/// trait at hand. It is also the wire target codegen uses to fail
/// closed on a null vtable pointer — both conditions indicate a
/// codegen or producer bug rather than a recoverable runtime
/// condition, so the helper diverges (`-> !`).
///
/// Registered in `compiler/hew-types/src/runtime_call/family_row.rs` and in
/// `scripts/runtime-export-classification.toml`'s `stable` list.
///
/// # Parameters
///
/// - `slot`: the offending slot index that codegen tried to dispatch.
/// - `max`: the trait's known method-slot count (slots `3..3+N`),
///   passed through so the panic message names the trait's
///   advertised width rather than a magic number.
///
/// # Panics
///
/// Always, with the message built by [`vtable_dispatch_oob_message`].
/// Under the workspace's `panic = "abort"` profile this terminates the
/// process.
#[no_mangle]
pub extern "C" fn hew_vtable_dispatch_panic_on_oob(slot: u32, max: u32) -> ! {
    panic!("{}", vtable_dispatch_oob_message(slot, max));
}

// ---------------------------------------------------------------------------
// Heap-box ABI for return-by-value `dyn Trait` values
// ---------------------------------------------------------------------------
//
// A function returning `dyn Trait` cannot point `data` at callee-frame storage,
// so it heap-allocates a buffer from the vtable's `(size_of, align_of)`,
// copies the value in, and returns `(heap_ptr, vtable_ptr)`. The receiver runs
// slot 0 and then `hew_dyn_box_free` with the same `(size, align)`.
//
// Invalid layouts and a null `ptr` to free are codegen bugs and panic; OOM
// goes through `handle_alloc_error`. A ZST concrete type is legal, so a
// zero-size alloc returns `align as *mut u8` (as `NonNull::dangling()` does)
// and a zero-size free is a no-op.

/// Validate `(size, align)`. Both entries call this before the `size == 0`
/// short-circuit so invalid ZST layouts such as `(0, 3)` still fail closed.
fn dyn_box_layout(size: usize, align: usize) -> Result<Layout, std::alloc::LayoutError> {
    Layout::from_size_align(size, align)
}

/// Allocate a heap buffer of `size` bytes with `align` alignment to back
/// a returned `dyn Trait` value.
///
/// Returns a non-null, uninitialized buffer of at least `size` bytes aligned
/// to `align`.
///
/// # Panics
///
/// If `(size, align)` is not a valid `Layout`, or on allocation failure.
///
/// # Safety
///
/// The returned pointer must be released exactly once via
/// [`hew_dyn_box_free`] with the same `(size, align)` pair.
#[no_mangle]
pub unsafe extern "C" fn hew_dyn_box_alloc(size: usize, align: usize) -> *mut u8 {
    let layout = match dyn_box_layout(size, align) {
        Ok(layout) => layout,
        Err(err) => panic!(
            "hew_dyn_box_alloc: invalid layout (size={size}, align={align}): {err}. \
             Codegen must source size/align from the vtable's prefix slots, which \
             are core::mem::size_of/align_of of a real concrete type."
        ),
    };
    if size == 0 {
        return align as *mut u8;
    }
    // SAFETY: `layout` is valid and has non-zero size.
    let ptr = unsafe { alloc::alloc(layout) };
    if ptr.is_null() {
        alloc::handle_alloc_error(layout);
    }
    ptr
}

/// Release a heap buffer previously returned by [`hew_dyn_box_alloc`].
///
/// Codegen calls this after vtable slot 0 has run on the value.
///
/// # Panics
///
/// If `(size, align)` is not a valid `Layout`, or `ptr` is null for a
/// non-zero `size`.
///
/// # Safety
///
/// `(ptr, size, align)` must be exactly the triple a prior
/// `hew_dyn_box_alloc` returned, not yet freed.
#[no_mangle]
pub unsafe extern "C" fn hew_dyn_box_free(ptr: *mut u8, size: usize, align: usize) {
    let layout = match dyn_box_layout(size, align) {
        Ok(layout) => layout,
        Err(err) => panic!(
            "hew_dyn_box_free: invalid layout (size={size}, align={align}): {err}. \
             Must match the layout the corresponding hew_dyn_box_alloc was \
             called with."
        ),
    };
    if size == 0 {
        return;
    }
    assert!(
        !ptr.is_null(),
        "hew_dyn_box_free: ptr must be non-null for non-zero size \
         (got size={size}, align={align}). A null pointer here indicates \
         a producer double-free or a stale fat pointer reaching drop \
         elaboration."
    );
    // SAFETY: the caller guarantees `ptr` came from `hew_dyn_box_alloc` with
    // the same `(size, align)`.
    unsafe { alloc::dealloc(ptr, layout) };
}

/// Release an already-consumed erased box, its charge and its defining-code
/// owner.
/// # Safety
/// `data` is an allocation from `hew_dyn_box_alloc` whose concrete value has
/// been consumed. `vtable` is its exact table and carries one code root.
#[no_mangle]
pub unsafe extern "C" fn hew_dyn_box_release(data: *mut u8, vtable: *const HewVtable) {
    // SAFETY: the caller retains the table through the transferred carrier root.
    let table = unsafe { &*vtable };
    // SAFETY: generated descriptors are valid, or null for static foreign tables.
    let _code = unsafe { table.value_layout.as_ref() }.map(|layout| {
        // SAFETY: the consumed carrier transfers exactly one descriptor root.
        unsafe { crate::code_owner::CodeRoot::take(layout.code_owner) }
    });
    // The box leaves the account before its address can name another one.
    // SAFETY: the retained root pins the concrete value's descriptor.
    let managed = unsafe {
        table
            .value_layout
            .as_ref()
            .and_then(|layout| layout.managed.as_ref())
    };
    if let (Some(managed), Some(owner)) = (managed, crate::owned_value_budget::current_owner()) {
        owner.release_backing(data.cast(), managed.slot_bytes);
    }
    // SAFETY: the table carries this exact allocation's geometry.
    unsafe { hew_dyn_box_free(data, table.size_of, table.align_of) };
}

/// Consume a trait object's concrete value using its authoritative descriptor.
/// # Safety
/// `slot` is null or a unique live carrier. `free_storage` is one for heap
/// storage, zero for storage retained by the enclosing continuation frame.
#[no_mangle]
pub unsafe extern "C" fn hew_trait_object_release_begin(
    slot: *mut HewTraitObject,
    free_storage: i32,
) -> *mut crate::release_walker::HewReleaseCursor {
    use crate::release_walker::{HewReleaseCursor, ReleaseItem};
    let mut pending = Vec::new();
    if !slot.is_null() {
        // SAFETY: the caller transfers the carrier before any callback executes.
        let value = unsafe {
            slot.replace(HewTraitObject {
                data: core::ptr::null_mut(),
                vtable: core::ptr::null(),
            })
        };
        if !value.data.is_null() {
            // SAFETY: a live data pointer retains its exact immutable vtable.
            let table = unsafe { &*value.vtable };
            // SAFETY: the unique carrier transfers its defining-code root.
            if let Some(layout) = unsafe { table.value_layout.as_ref() } {
                // SAFETY: the retained descriptor root moves to the walk's tail.
                pending.push(ReleaseItem::CodeRoot(unsafe {
                    crate::code_owner::CodeRoot::take(layout.code_owner)
                }));
            }
            if free_storage != 0 {
                pending.push(ReleaseItem::Allocation {
                    pointer: value.data.cast(),
                    size: table.size_of,
                    align: table.align_of,
                    // SAFETY: the vtable retains its exact concrete descriptor through cleanup.
                    // SAFETY: the retained vtable pins its exact concrete value descriptor.
                    managed_bytes: unsafe {
                        table
                            .value_layout
                            .as_ref()
                            .and_then(|layout| layout.managed.as_ref())
                    }
                    .map(|managed| managed.slot_bytes),
                });
            }
            // SAFETY: generated tables retain a static concrete descriptor;
            // foreign synchronous tables may omit it and retain their drop ABI.
            if let Some(layout) = unsafe { table.value_layout.as_ref() } {
                pending.push(ReleaseItem::Value {
                    slot: value.data.cast(),
                    layout: *layout,
                });
            } else {
                // SAFETY: a descriptor-less table promises synchronous destruction.
                unsafe { (table.drop_in_place)(value.data) };
            }
        }
    }
    HewReleaseCursor::new(pending)
}

#[cfg(test)]
mod tests {
    //! Unit tests for the layout-validation helper.
    //!
    //! The FFI entries themselves panic on bad input, and the workspace
    //! profile is `panic = "abort"`, which neither `catch_unwind` nor
    //! `#[should_panic]` can observe. The validation contract is
    //! therefore exercised through `dyn_box_layout`, whose `Result`
    //! return is directly testable.

    use super::dyn_box_layout;

    #[test]
    fn dyn_box_layout_accepts_well_formed_pairs() {
        // Representative concrete-type layouts codegen will emit.
        for &(size, align) in &[(0_usize, 1_usize), (4, 4), (8, 8), (16, 8), (64, 64)] {
            let layout = dyn_box_layout(size, align)
                .unwrap_or_else(|err| panic!("({size}, {align}) must be accepted: {err}"));
            assert_eq!(layout.size(), size);
            assert_eq!(layout.align(), align);
        }
    }

    #[test]
    fn dyn_box_layout_rejects_zero_align_regardless_of_size() {
        // Zero alignment is a codegen invariant violation. It must be
        // rejected for both non-zero and zero `size` — the ZST
        // short-circuit in the FFI entries must not run before this
        // check.
        for size in [0_usize, 1, 4, 8, 64] {
            assert!(
                dyn_box_layout(size, 0).is_err(),
                "(size={size}, align=0) must be rejected by dyn_box_layout"
            );
        }
    }

    #[test]
    fn dyn_box_layout_rejects_non_power_of_two_align_for_zst() {
        // Pin the blocking-review regression: a zero-size pair with a
        // non-power-of-two alignment (e.g. align=3) is an invalid
        // layout and must fail closed, NOT take the ZST sentinel /
        // no-op fast path. Pre-revision this case slipped past the
        // `size == 0` short-circuit in both alloc and free.
        for &align in &[3_usize, 5, 6, 7, 9, 10, 12] {
            assert!(
                dyn_box_layout(0, align).is_err(),
                "(size=0, align={align}) must be rejected — align is not a power of two"
            );
        }
    }

    #[test]
    fn dyn_box_layout_rejects_non_power_of_two_align_for_non_zero_size() {
        for &(size, align) in &[(4_usize, 3_usize), (8, 5), (16, 6)] {
            assert!(
                dyn_box_layout(size, align).is_err(),
                "(size={size}, align={align}) must be rejected — align is not a power of two"
            );
        }
    }

    #[test]
    fn dyn_box_layout_rejects_size_overflowing_isize_max_when_rounded() {
        // `Layout::from_size_align` rejects sizes that, rounded up to
        // alignment, exceed `isize::MAX`. Pick a size just past the
        // boundary at the largest power-of-two alignment we use.
        let bad_size = (isize::MAX as usize) + 1;
        assert!(
            dyn_box_layout(bad_size, 8).is_err(),
            "size > isize::MAX must be rejected"
        );
    }
}

mod shared;
pub use shared::*;
