//! The slot that hands one reply from its sender to its receiver.
//!
//! The sender fills the slot while other threads hold references to the
//! channel, so the contents sit in an `UnsafeCell` and every access is ordered
//! by one of two edges, whatever the reply holds:
//!
//! - **`ready`.** Until it publishes, the sole sender owns the contents. Its
//!   release store in [`ReplySlot::publish`] follows its last write, and the
//!   receiver reads or clears the contents only after an acquire load in
//!   [`ReplySlot::is_ready`] returns true. Every ending publishes through that
//!   store: an ordinary reply, a checked reply, and the empty reply of a
//!   cancelled, failed, refused, crashed or orphaned handler.
//! - **The channel's reference count.** A receiver that abandons the channel
//!   before `ready` leaves the contents alone. Whichever owner releases the
//!   last reference then has the slot to itself: the sender's release decrement
//!   follows its last write, and the final decrement acquires it.
//!
//! The cancelled flag and the failure reason order nothing here. An expiry or
//! a refusal that only sets them never fills the slot, and the receiver finds
//! it unpublished.
//!
//! The slot names its primitives through the parent's `sync` module, so the
//! Loom models compile this same file against Loom's.

use super::sync::{AtomicBool, Ordering, UnsafeCell};
use std::ffi::c_void;
use std::ptr;

/// The widest plain reply stored in the slot itself.
pub(super) const INLINE_BYTES: usize = 16;

struct Contents {
    /// Reply payload in its own sized-block allocation.
    value: *mut c_void,
    /// Size of the reply in bytes.
    size: usize,
    /// Small plain scalar replies, which need no allocation.
    inline: [u8; INLINE_BYTES],
    /// True when `inline` holds the reply instead of `value`.
    is_inline: bool,
}

pub(super) struct ReplySlot {
    /// Set once the reply, empty or not, has been deposited.
    ready: AtomicBool,
    contents: UnsafeCell<Contents>,
}

impl ReplySlot {
    pub(super) fn new() -> Self {
        Self {
            ready: AtomicBool::new(false),
            contents: UnsafeCell::new(Contents {
                value: ptr::null_mut(),
                size: 0,
                inline: [0; INLINE_BYTES],
                is_inline: false,
            }),
        }
    }

    /// Whether the reply is published, which makes the receiver its owner.
    pub(super) fn is_ready(&self) -> bool {
        self.ready.load(Ordering::Acquire)
    }

    /// Hand the contents to the receiver.
    pub(super) fn publish(&self) {
        self.ready.store(true, Ordering::Release);
    }

    /// Store an allocated or empty reply.
    /// # Safety
    /// The caller is the sole sender and has not published.
    pub(super) unsafe fn deposit(&self, value: *mut c_void, size: usize) {
        // SAFETY: the sender owns the contents until it publishes.
        self.contents.with_mut(|contents| unsafe {
            (*contents).value = value;
            (*contents).size = size;
        });
    }

    /// Store a plain reply in the slot itself.
    /// # Safety
    /// The caller is the sole sender and has not published. `bytes` holds
    /// `size` initialized bytes, at most [`INLINE_BYTES`].
    pub(super) unsafe fn deposit_inline(&self, bytes: *const u8, size: usize) {
        // SAFETY: the sender owns the contents until it publishes.
        self.contents.with_mut(|contents| unsafe {
            ptr::copy_nonoverlapping(bytes, (&raw mut (*contents).inline).cast(), size);
            (*contents).value = ptr::null_mut();
            (*contents).is_inline = true;
            (*contents).size = size;
        });
    }

    /// The allocated reply, which stays in the slot.
    /// # Safety
    /// The caller owns the contents: the receiver after `ready`, the sender
    /// before it, or the holder of the channel's last reference.
    pub(super) unsafe fn value(&self) -> *mut c_void {
        // SAFETY: the caller owns the contents.
        self.contents.with(|contents| unsafe { (*contents).value })
    }

    /// Whether the slot holds a reply of exactly `size` bytes.
    /// # Safety
    /// As for [`Self::value`].
    pub(super) unsafe fn holds(&self, size: usize) -> bool {
        // SAFETY: the caller owns the contents.
        self.contents.with(|contents| unsafe {
            (*contents).size == size
                && (size == 0 || !(*contents).value.is_null() || (*contents).is_inline)
        })
    }

    /// Take the allocated reply and its size, leaving the slot empty.
    /// # Safety
    /// The caller is the sole receiver and has seen `ready`.
    pub(super) unsafe fn take(&self) -> (*mut c_void, usize) {
        // SAFETY: publication made the receiver the owner of the contents.
        self.contents.with_mut(|contents| unsafe {
            let value = ptr::replace(&raw mut (*contents).value, ptr::null_mut());
            (value, (*contents).size)
        })
    }

    /// Move an inline reply to `output`. False when the reply is not inline.
    /// # Safety
    /// The caller is the sole receiver and has seen `ready`. `output` has
    /// `size` writable bytes, the size of the reply.
    pub(super) unsafe fn take_inline(&self, output: *mut c_void, size: usize) -> bool {
        // SAFETY: publication made the receiver the owner of the contents.
        self.contents.with_mut(|contents| unsafe {
            if !(*contents).is_inline {
                return false;
            }
            (*contents).is_inline = false;
            if size != 0 {
                ptr::copy_nonoverlapping((&raw const (*contents).inline).cast(), output, size);
            }
            true
        })
    }

    /// Empty the slot for a receiver that abandons the channel, returning a
    /// published allocated reply. An unpublished slot is still its sender's and
    /// stays untouched, since a sender may deposit without the channel's lock.
    /// # Safety
    /// The caller is the sole receiver.
    pub(super) unsafe fn abandon(&self) -> (*mut c_void, usize) {
        if !self.is_ready() {
            return (ptr::null_mut(), 0);
        }
        // SAFETY: publication made the receiver the owner of the contents.
        unsafe {
            self.contents
                .with_mut(|contents| (*contents).is_inline = false);
            self.take()
        }
    }
}
