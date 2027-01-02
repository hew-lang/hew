//! Checked vector mutation and copied-result publication. The existing vector
//! implementation remains the authority for allocation and element semantics.

use super::{
    abort_oob, bounds::checked_index, buffer_start, capacity_for, handle, inline_buf_ptr,
    inline_tail_bytes, owned_descriptor, set_owned_release, try_append, try_get_clone,
    try_push_owned, try_push_owned_move, try_unique, HewTypeOwnershipKind, HewValueLayout, HewVec,
    OldVector, LAZY_INLINE_CAP,
};
use crate::coro_state::HewCoroState;
use crate::owned_value_budget::{
    copying::abandon_value,
    materialize::{invocation_owner, HewManagedInput, MaterializationPermit},
    BackingChange, ManagedStorage, ValueOwner,
};
use crate::release_walker::HewReleaseCursor;
use core::sync::atomic::Ordering;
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
        let backing = owner.reserve_new(bytes).map_err(|_| HEAP_EXCEEDED)?;
        let mut children = crate::owned_value_budget::prepare_vector_detach(owner, vector, len)?;
        let detached = children.copying(|| super::copy_vector(vector, len, capacity))?;
        if let Err(status) = children.commit_vector(detached) {
            drop(backing);
            super::abandon_vector(detached);
            return Err(status);
        }
        backing.commit(&[ManagedStorage {
            identity: buffer_start(detached) as usize,
            bytes,
        }]);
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
/// An element that refuses its copy also returns its status here.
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
        if slot.is_null() {
            return hew_cabi::managed::UNDESCRIBED;
        }
        let v = *slot;
        if v.is_null()
            || data.is_null()
            || crate::owned_value_budget::has_live_owners()
            || (*v).owners.load(Ordering::Acquire) != 1
        {
            return push_managed_slow(slot, data, moved, invocation);
        }
        let layout = (*v).layout;
        if layout.is_null()
            || (moved == 0
                && ((*layout).ownership_kind != HewTypeOwnershipKind::Plain
                    || (*layout).clone_fn.is_some()))
        {
            return push_managed_slow(slot, data, moved, invocation);
        }
        let elem_size = (*layout).size;
        let len = (*v).len;
        let Some(new_len) = len.checked_add(1) else {
            return push_managed_slow(slot, data, moved, invocation);
        };
        if (*v).cap - (*v).front < new_len {
            let tail = if (*v).data.is_null() && new_len <= LAZY_INLINE_CAP {
                inline_tail_bytes(v)
            } else {
                0
            };
            if tail > 0
                && elem_size > 0
                && elem_size
                    .checked_mul(LAZY_INLINE_CAP)
                    .is_some_and(|bytes| bytes <= tail)
            {
                (*v).data = inline_buf_ptr(v);
                (*v).front = 0;
                (*v).cap = LAZY_INLINE_CAP;
            } else {
                return push_managed_slow(slot, data, moved, invocation);
            }
        }
        let dst = (*v).data.add(len * elem_size);
        match elem_size {
            8 => {
                // SAFETY: `data` and `dst` are non-overlapping 8-byte slots.
                dst.cast::<u64>()
                    .write_unaligned(data.cast::<u64>().read_unaligned());
            }
            4 => {
                // SAFETY: `data` and `dst` are non-overlapping 4-byte slots.
                dst.cast::<u32>()
                    .write_unaligned(data.cast::<u32>().read_unaligned());
            }
            0 => {}
            _ => {
                core::ptr::copy_nonoverlapping(data.cast::<u8>(), dst, elem_size);
            }
        }
        (*v).len = new_len;
        0
    }
}

#[cold]
#[inline(never)]
unsafe fn push_managed_slow(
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
        super::push_unbounded(slot, data, moved)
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
        let mut element = match element_permit(owner.clone(), &layout, data, moved != 0) {
            Ok(permit) => permit,
            Err(status) => return status,
        };
        let (growth, _old) = match prepare_backing(owner, slot, needed) {
            Ok(prepared) => prepared,
            Err(status) => return status,
        };
        let pushed = if moved != 0 {
            try_push_owned_move(slot, data)
        } else {
            element.copying(|| try_push_owned(slot, data))
        };
        if let Some(growth) = growth {
            growth.commit(buffer_start(*slot) as usize);
        }
        if let Err(status) = pushed {
            return status;
        }
        let copy = (**slot).data.add(index * layout.size).cast();
        if let Err(status) = element.commit_copy(&layout, copy) {
            super::abandon_tail(*slot, index);
            return status;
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
            return try_unique(slot, 0).err().unwrap_or(0);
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
        if checked_index(index, (*vector).len).is_none() {
            abort_oob("Vec.set()", index as usize, (*vector).len);
        }
        let owner = invocation_owner(invocation);
        let layout = *owned_descriptor(vector);
        let element = match &owner {
            // A moved replacement brings its own charge.
            Some(owner) if moved == 0 => {
                match element_permit(owner.clone(), &layout, data, false) {
                    Ok(element) => Some(element),
                    Err(status) => return status,
                }
            }
            _ => None,
        };
        let _old = if let Some(owner) = owner {
            match prepare_backing(&owner, slot, (*vector).len) {
                Ok((_, old)) => Some(old),
                Err(status) => return status,
            }
        } else {
            None
        };
        let displaced = match set_owned_release(slot, index, data, moved == 0, element) {
            Ok(displaced) => displaced,
            Err(status) => return status,
        };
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
            return try_append(slot, source).err().unwrap_or(0);
        };
        let count = (*source).len;
        if count == 0 {
            return 0;
        }
        let Some(needed) = (*destination).len.checked_add(count) else {
            return HEAP_EXCEEDED;
        };
        let layout = *owned_descriptor(destination);
        let copies: Vec<_> = (0..count)
            .map(|index| {
                let element: *const u8 = (*source).data.add(index * layout.size);
                (&layout, element.cast::<c_void>(), 1)
            })
            .collect();
        let mut elements = match owner.reserve_materialization(0, &copies) {
            Ok(reservation) => reservation,
            Err(status) => return status,
        };
        let first = (*destination).len;
        let (backing, _old) = match prepare_backing(&owner, slot, needed) {
            Ok(backing) => backing,
            Err(status) => return status,
        };
        let appended = elements.copying(|| try_append(slot, source));
        let destination = *slot;
        if let Some(backing) = backing {
            backing.commit(buffer_start(destination) as usize);
        }
        if let Err(status) = appended {
            return status;
        }
        if let Err(status) = elements.commit_elements(destination, first) {
            super::abandon_tail(destination, first);
            return status;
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
            return match try_get_clone(vector, index, output) {
                Ok(found) => found,
                Err(refused) => {
                    status.write(refused);
                    false
                }
            };
        };
        let layout = owned_descriptor(vector);
        let source = (*vector).data.add(index_in_vec * layout.size).cast();
        let mut permit = match owner.reserve_clone(layout, source) {
            Ok(permit) => permit,
            Err(failure) => {
                status.write(failure);
                return false;
            }
        };
        match permit.copying(|| try_get_clone(vector, index, output)) {
            Ok(true) => {}
            Ok(false) => std::process::abort(),
            Err(refused) => {
                status.write(refused);
                return false;
            }
        }
        if let Err(refused) = permit.commit_copy(layout, output) {
            abandon_value(output, *layout);
            status.write(refused);
            return false;
        }
        true
    }
}
