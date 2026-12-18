//! Checked vector mutation and copied-result publication. The existing vector
//! implementation remains the authority for allocation and element semantics.

use super::{
    abort_oob, bounds::checked_index, buffer_start, capacity_for, handle, hew_vec_append,
    hew_vec_get_clone, hew_vec_make_unique, hew_vec_set_owned_move_release,
    hew_vec_set_owned_release, owned_descriptor, HewValueLayout, HewVec, OldVector,
};
use crate::coro_state::HewCoroState;
use crate::owned_value_budget::{
    materialize::{invocation_owner, HewManagedInput, MaterializationPermit},
    BackingChange, ManagedStorage, ValueOwner,
};
use crate::release_walker::HewReleaseCursor;
use core::{ffi::c_void, ptr};
use hew_cabi::managed::HEAP_EXCEEDED;

/// Reserve the replacement and only the children retained in its prefix.
/// The caller holds the shared source live until publication succeeds.
pub(super) unsafe fn detach_prefix(
    owner: &ValueOwner,
    slot: *mut *mut HewVec,
    len: usize,
    capacity: usize,
) -> Result<OldVector, i32> {
    // SAFETY: the exclusive slot owns an initialized vector of at least len elements.
    unsafe {
        let vector = *slot;
        let width = crate::owned_value_budget::visit::slot_bytes(owned_descriptor(vector))?;
        let bytes = width.checked_mul(capacity as u64).ok_or(HEAP_EXCEEDED)?;
        let backing = owner
            .prepare_backing_change(None, bytes, false)
            .map_err(|_| HEAP_EXCEEDED)?;
        let children = crate::owned_value_budget::prepare_vector_detach(owner, vector, len)?;
        let detached = super::copy_vector(vector, len, capacity);
        children.commit_vector(detached);
        backing.commit(buffer_start(detached) as usize);
        slot.write(detached);
        Ok(OldVector(vector))
    }
}

/// Run only after checking every other input. A shared receiver keeps its old
/// physical reference through the mutation, including reads of borrowed inputs.
unsafe fn prepare_backing(
    owner: &ValueOwner,
    slot: *mut *mut HewVec,
    needed: usize,
) -> Result<(Option<BackingChange>, OldVector), i32> {
    // SAFETY: caller supplies the validated handle slot and typed live inputs.
    unsafe {
        let vector = *slot;
        let capacity = capacity_for((*vector).cap, needed).ok_or(HEAP_EXCEEDED)?;
        if !super::hew_vec_is_unique(vector) {
            let old = detach_prefix(owner, slot, (*vector).len, capacity)?;
            return Ok((None, old));
        }
        if capacity == (*vector).cap {
            return Ok((None, OldVector(ptr::null_mut())));
        }
        let width = crate::owned_value_budget::visit::slot_bytes(owned_descriptor(vector))?;
        let bytes = width.checked_mul(capacity as u64).ok_or(HEAP_EXCEEDED)?;
        let old = if (*vector).data.is_null() {
            None
        } else {
            Some(ManagedStorage {
                identity: buffer_start(vector) as usize,
                bytes: width
                    .checked_mul((*vector).cap as u64)
                    .ok_or(HEAP_EXCEEDED)?,
            })
        };
        let growth = owner
            .prepare_backing_change(old, bytes, true)
            .map_err(|_| HEAP_EXCEEDED)?;
        Ok((Some(growth), OldVector(ptr::null_mut())))
    }
}

unsafe fn element_permit(
    owner: ValueOwner,
    layout: &HewValueLayout,
    data: *const c_void,
    moved: bool,
) -> Result<MaterializationPermit, i32> {
    // SAFETY: the caller keeps the typed input live until mutation succeeds.
    unsafe {
        MaterializationPermit::prepare(
            owner,
            0,
            &[HewManagedInput {
                layout,
                slot: data,
                copies: u64::from(!moved),
                consume: u8::from(moved),
            }],
        )
    }
}

/// Push through a checked managed-storage boundary before changing any input.
/// # Safety
/// Vector slot, element and invocation are live and match the compiler descriptor.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_push_managed(
    slot: *mut *mut HewVec,
    data: *const c_void,
    moved: u32,
    invocation: *const HewCoroState,
) -> i32 {
    // SAFETY: the caller lends the receiver slot and matching source.
    unsafe {
        let vector = handle(slot);
        if vector.is_null() || (data.is_null() && super::vec_needs_slot_data(vector)) {
            return hew_cabi::managed::UNDESCRIBED;
        }
        if let Some(owner) = invocation_owner(invocation) {
            return push_bounded(slot, data, moved, &owner);
        }
        if moved != 0 {
            super::hew_vec_push_owned_move(slot, data);
        } else {
            super::hew_vec_push_owned(slot, data);
        }
        0
    }
}

#[inline(never)]
unsafe fn push_bounded(
    slot: *mut *mut HewVec,
    data: *const c_void,
    moved: u32,
    owner: &ValueOwner,
) -> i32 {
    // SAFETY: caller retains all inputs until publication succeeds.
    unsafe {
        let vector = *slot;
        let layout = *owned_descriptor(vector);
        let index = (*vector).len;
        let Some(needed) = index.checked_add(1) else {
            return HEAP_EXCEEDED;
        };
        let element = match element_permit(owner.clone(), &layout, data, moved != 0) {
            Ok(permit) => permit,
            Err(status) => return status,
        };
        let (growth, _old) = match prepare_backing(owner, slot, needed) {
            Ok(prepared) => prepared,
            Err(status) => return status,
        };
        if moved != 0 {
            super::hew_vec_push_owned_move(slot, data);
        } else {
            super::hew_vec_push_owned(slot, data);
        }
        if let Some(growth) = growth {
            growth.commit(buffer_start(*slot) as usize);
        }
        if element
            .commit(&layout, (**slot).data.add(index * layout.size).cast())
            .is_err()
        {
            std::process::abort();
        }
        0
    }
}

/// Detach shared vector storage before a checked mutation.
/// # Safety
/// The vector and optional invocation remain live through this exclusive call.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_make_unique_managed(
    slot: *mut *mut HewVec,
    invocation: *const HewCoroState,
) -> i32 {
    // SAFETY: the caller exclusively lends its owner slot.
    let vector = unsafe { handle(slot) };
    cabi_guard!(vector.is_null(), hew_cabi::managed::UNDESCRIBED);
    // SAFETY: source ownership is unchanged until exact preflight succeeds.
    unsafe {
        let Some(owner) = invocation_owner(invocation) else {
            hew_vec_make_unique(slot);
            return 0;
        };
        if let Err(status) = prepare_backing(&owner, slot, (*vector).len) {
            return status;
        }
        0
    }
}

/// Replace an element only after backing and copied descendants fit.
/// # Safety
/// The checked index is in bounds; source and output cursor are live and typed.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_set_managed(
    slot: *mut *mut HewVec,
    index: i64,
    data: *const c_void,
    moved: u32,
    invocation: *const HewCoroState,
    cleanup: *mut *mut HewReleaseCursor,
) -> i32 {
    // SAFETY: the caller exclusively lends its owner slot.
    let vector = unsafe { handle(slot) };
    cabi_guard!(cleanup.is_null(), hew_cabi::managed::UNDESCRIBED);
    // SAFETY: caller retains cleanup writable; clear it before checking inputs.
    unsafe { cleanup.write(ptr::null_mut()) };
    cabi_guard!(vector.is_null(), hew_cabi::managed::UNDESCRIBED);
    // SAFETY: `vector` was verified non-null above.
    if data.is_null() && unsafe { super::vec_needs_slot_data(vector) } {
        return hew_cabi::managed::UNDESCRIBED;
    }
    // SAFETY: the caller retains the original inputs until success.
    unsafe {
        let Some(element_index) = checked_index(index, (*vector).len) else {
            abort_oob("Vec.set()", index as usize, (*vector).len);
        };
        let owner = invocation_owner(invocation);
        let layout = *owned_descriptor(vector);
        let element = match &owner {
            Some(owner) => match element_permit(owner.clone(), &layout, data, moved != 0) {
                Ok(element) => Some(element),
                Err(status) => return status,
            },
            None => None,
        };
        let _old = if let Some(owner) = owner {
            match prepare_backing(&owner, slot, (*vector).len) {
                Ok((_, old)) => Some(old),
                Err(status) => return status,
            }
        } else {
            None
        };
        let displaced = if moved != 0 {
            hew_vec_set_owned_move_release(slot, index, data)
        } else {
            hew_vec_set_owned_release(slot, index, data)
        };
        let vector = *slot;
        if let Some(element) = element {
            if element
                .commit(
                    &layout,
                    (*vector).data.add(element_index * layout.size).cast(),
                )
                .is_err()
            {
                std::process::abort();
            }
        }
        cleanup.write(displaced);
        0
    }
}

/// Append borrowed elements without changing the receiver on quota refusal.
/// # Safety
/// Both vectors have identical typed element layouts and remain live.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_append_managed(
    slot: *mut *mut HewVec,
    source: *const HewVec,
    invocation: *const HewCoroState,
) -> i32 {
    // SAFETY: the caller exclusively lends its owner slot.
    let destination = unsafe { handle(slot) };
    cabi_guard!(
        destination.is_null() || source.is_null(),
        hew_cabi::managed::UNDESCRIBED
    );
    // SAFETY: every source element remains borrowed until all plans succeed.
    unsafe {
        let Some(owner) = invocation_owner(invocation) else {
            hew_vec_append(slot, source);
            return 0;
        };
        let count = (*source).len;
        if count == 0 {
            return 0;
        }
        let Some(needed) = (*destination).len.checked_add(count) else {
            return HEAP_EXCEEDED;
        };
        let layout = *owned_descriptor(destination);
        let mut elements = Vec::with_capacity(count);
        for index in 0..count {
            let slot = (*source).data.add(index * layout.size).cast();
            match element_permit(owner.clone(), &layout, slot, false) {
                Ok(permit) => elements.push(permit),
                Err(status) => return status,
            }
        }
        let first = (*destination).len;
        let (backing, _old) = match prepare_backing(&owner, slot, needed) {
            Ok(backing) => backing,
            Err(status) => return status,
        };
        hew_vec_append(slot, source);
        let destination = *slot;
        if let Some(backing) = backing {
            backing.commit(buffer_start(destination) as usize);
        }
        for (index, permit) in elements.into_iter().enumerate() {
            if permit
                .commit(
                    &layout,
                    (*destination)
                        .data
                        .add((first + index) * layout.size)
                        .cast(),
                )
                .is_err()
            {
                std::process::abort();
            }
        }
        0
    }
}

/// Copy one element after reserving its canonical cloned payload.
/// # Safety
/// The descriptor and output storage match the vector's element type.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_get_clone_managed(
    vector: *const HewVec,
    index: i64,
    output: *mut c_void,
    invocation: *const HewCoroState,
    status: *mut i32,
) -> bool {
    cabi_guard!(status.is_null(), false);
    // SAFETY: status is writable; clear it before inspecting remaining pointers.
    unsafe { status.write(0) };
    cabi_guard!(vector.is_null() || output.is_null(), false);
    // SAFETY: no output is initialized until source bounds and quota succeed.
    unsafe {
        let Some(index_in_vec) = checked_index(index, (*vector).len) else {
            return false;
        };
        let Some(owner) = invocation_owner(invocation) else {
            return hew_vec_get_clone(vector, index, output);
        };
        let layout = owned_descriptor(vector);
        let source = (*vector).data.add(index_in_vec * layout.size).cast();
        let permit = match owner.reserve_clone(layout, source) {
            Ok(permit) => permit,
            Err(failure) => {
                status.write(failure);
                return false;
            }
        };
        if !hew_vec_get_clone(vector, index, output) {
            std::process::abort();
        }
        if permit.commit_value(layout, output).is_err() {
            std::process::abort();
        }
        true
    }
}
