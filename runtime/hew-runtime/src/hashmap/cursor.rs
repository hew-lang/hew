//! Snapshot cursors store a retained table and a position in the Hew record.
//! The temporary below borrows that table for a single synchronous step.

use super::{
    hew_hashmap_iter_next_layout,
    probe::{copy_input, input_permit},
    HewLayoutHashMap, HewLayoutHashMapIter,
};
use crate::vec::release_abandoned_value;
use core::{ffi::c_void, ptr};
use hew_cabi::managed::UNDESCRIBED;

unsafe fn entry(
    map: &HewLayoutHashMap,
    position: i64,
) -> Option<(i64, *const c_void, *const c_void)> {
    if let Ok(next_slot) = usize::try_from(position) {
        let mut cursor = HewLayoutHashMapIter { map, next_slot };
        let (mut key, mut value) = (ptr::null(), ptr::null());
        // SAFETY: the caller pins this table and both outputs are local.
        if unsafe { hew_hashmap_iter_next_layout(&raw mut cursor, &raw mut key, &raw mut value) } {
            return Some((i64::try_from(cursor.next_slot).ok()?, key, value));
        }
        return None;
    }
    // Reverse set positions count from the end, starting at -1.
    let cap = i64::try_from(map.cap).ok()?;
    let mut index = usize::try_from(cap.checked_add(position)?).ok()?;
    loop {
        crate::observe::record_collection_traversal(1);
        // SAFETY: negative positions start strictly below capacity.
        if let Some((key, value)) = unsafe { map.managed_slot(index) } {
            return Some((i64::try_from(index).ok()? - cap - 1, key, value));
        }
        index = index.checked_sub(1)?;
    }
}

/// Yield one occupied slot. A set omits the zero-sized value output.
///
/// # Safety
/// The caller holds a live table and supplies separate writable output slots
/// matching its descriptors. The position belongs to this immutable snapshot.
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_cursor_next_layout(
    map: *const HewLayoutHashMap,
    position: i64,
    next: *mut i64,
    key_out: *mut c_void,
    value_out: *mut c_void,
    status: *mut i32,
) -> bool {
    cabi_guard!(status.is_null(), false);
    // SAFETY: the record retains the map until both outputs have been adopted.
    unsafe {
        status.write(UNDESCRIBED);
        let Some(map) = map.as_ref() else {
            return false;
        };
        if next.is_null() || key_out.is_null() || (value_out.is_null() && map.val_layout.size != 0)
        {
            return false;
        }
        status.write(0);
        let Some((slot, key, value)) = entry(map, position) else {
            return false;
        };
        let key_layout = &map.key_layout.value;
        let key_permit = match input_permit(key_layout, key, true) {
            Ok(permit) => permit,
            Err(error) => {
                status.write(error);
                return false;
            }
        };
        let value_permit = if value_out.is_null() {
            None
        } else {
            match input_permit(&raw const map.val_layout, value, true) {
                Ok(permit) => permit,
                Err(error) => {
                    status.write(error);
                    return false;
                }
            }
        };
        if let Err(error) = copy_input(key_permit, key_layout, key.cast(), key_out) {
            status.write(error);
            return false;
        }
        if !value_out.is_null() {
            let layout = &map.val_layout;
            if let Err(error) = copy_input(value_permit, layout, value.cast(), value_out) {
                release_abandoned_value(key_out, *key_layout);
                status.write(error);
                return false;
            }
        }
        next.write(slot);
        true
    }
}
