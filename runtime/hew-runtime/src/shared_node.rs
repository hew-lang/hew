//! Shared nodes of indirect enums.
//!
//! An indirect enum that owns only plain data shares its nodes, as strings and
//! collections share their storage: copying a value takes one more reference
//! to its node, and the last owner releases the node and what it holds. Code
//! that takes the payload out of a node with other owners copies it first. The
//! compiler puts the owner count in front of the node, so the node itself has
//! the same layout as one that is never shared.

use core::ffi::c_void;
use core::sync::atomic::{AtomicUsize, Ordering};

use hew_cabi::managed::HewManagedValueDescriptor;
use hew_cabi::value::VARIANT_NODE_OWNERS;

/// # Safety
/// `node` is a live shared node.
unsafe fn owners<'a>(node: *const c_void) -> &'a AtomicUsize {
    // SAFETY: the compiler allocates an aligned count right before the node.
    unsafe { &*node.byte_sub(VARIANT_NODE_OWNERS).cast::<AtomicUsize>() }
}

/// Take one more reference to a shared node.
///
/// # Safety
/// The caller holds a reference to the live node `node`.
#[no_mangle]
pub unsafe extern "C" fn hew_variant_retain(node: *mut c_void) -> *mut c_void {
    // SAFETY: the caller's reference keeps the node alive.
    unsafe { owners(node) }.fetch_add(1, Ordering::Relaxed);
    node
}

/// Charge the running account for its own copy of what `node` holds, before
/// the caller gives up its reference to the node.
///
/// # Safety
/// The caller holds a reference to the live node `node`, which `managed`
/// describes.
#[no_mangle]
pub unsafe extern "C" fn hew_variant_retain_payload(
    node: *mut c_void,
    managed: *const HewManagedValueDescriptor,
) {
    if let Some(owner) = crate::owned_value_budget::current_owner() {
        // SAFETY: forwarded node ownership and descriptor.
        unsafe { crate::owned_value_budget::retain_node_payload(&owner, node, &*managed) };
    }
}

/// Give up one reference to a shared node, and release the node through
/// [`crate::release_walker::hew_variant_free_walk`] when it was the last.
///
/// # Safety
/// The caller transfers a reference to the live node `node`, which `managed`
/// describes. `drop` and `code_owner` are as for the release walk.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_variant_release_shared(
    node: *mut c_void,
    drop: unsafe extern "C" fn(*mut c_void),
    code_owner: *const hew_cabi::code::HewCodeLeaseSlot,
    managed: *const HewManagedValueDescriptor,
) {
    // SAFETY: the caller's reference keeps the node alive until it is given
    // up here, and the last owner has the node to itself.
    unsafe {
        if last_owner(node, managed) {
            crate::release_walker::hew_variant_free_walk(node, drop, code_owner);
        }
    }
}

/// Give up one reference, and say whether it was the last.
unsafe fn last_owner(node: *mut c_void, managed: *const HewManagedValueDescriptor) -> bool {
    // SAFETY: the caller transfers one reference to the live node.
    unsafe {
        let owners = owners(node);
        // A sole owner needs no atomic update. `Acquire` orders what every
        // earlier owner did before the release.
        if owners.load(Ordering::Acquire) == 1 {
            return true;
        }
        let account = crate::owned_value_budget::current_owner();
        let release = account.as_ref().map(|account| {
            crate::owned_value_budget::prepare_shared_node_release(account, node, &*managed)
        });
        if owners.fetch_sub(1, Ordering::Release) == 1 {
            // A load and not a fence, which ThreadSanitizer does not model.
            owners.load(Ordering::Acquire);
            // The last owner refunds while it releases the node.
            return true;
        }
        if let Some(release) = release {
            release.commit();
        }
        false
    }
}
