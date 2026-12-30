//! Stack scratch storage and direct-drop dispatch for detached owned values.
//!
//! Shared between `hew-runtime` and the vector verification host so formal
//! proofs exercise the production staging and direct-drop paths directly.

use core::ffi::c_void;
use core::mem::MaybeUninit;
use core::ptr;

use hew_cabi::value::HewValueLayout;

use crate::release_walker::HewReleaseCursor;

/// Inline stack scratch slot for small displaced or staged values, falling back
/// to `hew_alloc` only when `size > 128` or `align > 16`.
#[repr(C, align(16))]
pub(crate) struct StackSlot {
    inline: [MaybeUninit<u8>; 128],
    heap: *mut u8,
    size: usize,
    align: usize,
}

impl StackSlot {
    /// Allocate a writable buffer with at least `size` bytes and `align` alignment.
    ///
    /// # Safety
    /// `align` must be zero or a valid power-of-two alignment.
    #[inline]
    pub(crate) unsafe fn new(size: usize, align: usize) -> Self {
        let heap = if size > 128 || align > 16 {
            // SAFETY: caller supplies valid layout geometry.
            unsafe { crate::mem::hew_alloc(size.max(1) as u64, align.max(1) as u64) }
        } else {
            ptr::null_mut()
        };
        Self {
            inline: [MaybeUninit::uninit(); 128],
            heap,
            size,
            align,
        }
    }

    #[inline]
    pub(crate) fn as_mut_ptr(&mut self) -> *mut u8 {
        if self.heap.is_null() {
            self.inline.as_mut_ptr().cast()
        } else {
            self.heap
        }
    }
}

impl Drop for StackSlot {
    fn drop(&mut self) {
        if !self.heap.is_null() {
            // SAFETY: allocated by `StackSlot::new` with matching geometry.
            unsafe {
                crate::mem::hew_dealloc(
                    self.heap,
                    self.size.max(1) as u64,
                    self.align.max(1) as u64,
                );
            }
        }
    }
}

/// Whether a displaced owner may drop directly without boxing a release cursor.
#[inline]
pub(crate) const fn can_direct_drop(layout: &HewValueLayout) -> bool {
    layout.can_direct_drop() && layout.drop_fn.is_some()
}

/// Drop an already-stashed value directly when permitted, or move it into a
/// `HewReleaseCursor`. Returns null when dropped directly or when the layout
/// needs no release.
///
/// # Safety
/// `slot` holds an initialized value matching `layout`, detached from any
/// collection buffer whose borrows have already ended.
pub(crate) unsafe fn release_or_detach(
    slot: *mut c_void,
    layout: HewValueLayout,
) -> *mut HewReleaseCursor {
    if layout.drop_fn.is_none() && layout.release_start.is_none() {
        return ptr::null_mut();
    }
    if can_direct_drop(&layout) {
        if let Some(drop_fn) = layout.drop_fn {
            // SAFETY: `slot` is detached and `CodeRoot` pins the defining code.
            unsafe {
                let _code = crate::code_owner::CodeRoot::acquire(layout.code_owner);
                drop_fn(slot);
            }
        }
        return ptr::null_mut();
    }
    // SAFETY: forwarded to existing detached cursor path.
    unsafe { HewReleaseCursor::detached(slot, layout) }
}
