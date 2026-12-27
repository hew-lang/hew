//! Checked allocation boundaries for owned encoding results.

#![allow(
    clippy::wildcard_imports,
    reason = "checked sibling shares its provider module's concrete helpers"
)]

use super::*;
use hew_cabi::value::HewValueLayout;

/// Construct and acquire the result before publishing it to Hew.
///
/// # Safety
/// Inputs meet [`hew_json_clone`]'s contract. `layout` describes the result
/// and `status` points to a writable status slot.
#[no_mangle]
pub unsafe extern "C" fn hew_json_clone_checked(
    val: *const HewJsonValue,
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewJsonValue {
    // SAFETY: the borrowed inputs satisfy the physical constructor contract.
    let value =
        hew_runtime::owned_value_budget::with_value_owner(&None, || unsafe { hew_json_clone(val) });
    // SAFETY: result representation and disposal follow this provider's ABI.
    unsafe {
        crate::managed_tree::publish(value, core::ptr::null_mut(), layout, status, |value| {
            hew_json_free(value);
        })
    }
}

/// Construct and acquire the result before publishing it to Hew.
///
/// # Safety
/// Inputs meet [`hew_json_parse`]'s contract. `layout` describes the result
/// and `status` points to a writable status slot.
#[no_mangle]
pub unsafe extern "C" fn hew_json_parse_checked(
    json_str: *const HewString,
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewJsonValue {
    // SAFETY: the borrowed inputs satisfy the physical constructor contract.
    let value = hew_runtime::owned_value_budget::with_value_owner(&None, || unsafe {
        hew_json_parse(json_str)
    });
    // SAFETY: result representation and disposal follow this provider's ABI.
    unsafe {
        crate::managed_tree::publish(value, core::ptr::null_mut(), layout, status, |value| {
            hew_json_free(value);
        })
    }
}

/// Construct and acquire the result before publishing it to Hew.
///
/// # Safety
/// Inputs meet [`hew_json_last_error`]'s contract. `layout` describes the result
/// and `status` points to a writable status slot.
#[no_mangle]
pub unsafe extern "C" fn hew_json_last_error_checked(
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewString {
    // SAFETY: the borrowed inputs satisfy the physical constructor contract.
    let value = hew_runtime::owned_value_budget::with_value_owner(&None, || hew_json_last_error());
    // SAFETY: result representation and disposal follow this provider's ABI.
    unsafe {
        crate::managed_tree::publish(value, core::ptr::null_mut(), layout, status, |value| {
            string_release(value);
        })
    }
}

/// Construct and acquire the result before publishing it to Hew.
///
/// # Safety
/// Inputs meet [`hew_json_stringify`]'s contract. `layout` describes the result
/// and `status` points to a writable status slot.
#[no_mangle]
pub unsafe extern "C" fn hew_json_stringify_checked(
    val: *const HewJsonValue,
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewString {
    // SAFETY: the borrowed inputs satisfy the physical constructor contract.
    let value = hew_runtime::owned_value_budget::with_value_owner(&None, || unsafe {
        hew_json_stringify(val)
    });
    // SAFETY: result representation and disposal follow this provider's ABI.
    unsafe {
        crate::managed_tree::publish(value, core::ptr::null_mut(), layout, status, |value| {
            string_release(value);
        })
    }
}

/// Construct and acquire the result before publishing it to Hew.
///
/// # Safety
/// Inputs meet [`hew_json_get_string`]'s contract. `layout` describes the result
/// and `status` points to a writable status slot.
#[no_mangle]
pub unsafe extern "C" fn hew_json_get_string_checked(
    val: *const HewJsonValue,
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewString {
    // SAFETY: the borrowed inputs satisfy the physical constructor contract.
    let value = hew_runtime::owned_value_budget::with_value_owner(&None, || unsafe {
        hew_json_get_string(val)
    });
    // SAFETY: result representation and disposal follow this provider's ABI.
    unsafe {
        crate::managed_tree::publish(value, core::ptr::null_mut(), layout, status, |value| {
            string_release(value);
        })
    }
}

/// Construct and acquire the result before publishing it to Hew.
///
/// # Safety
/// Inputs meet [`hew_json_get_field`]'s contract. `layout` describes the result
/// and `status` points to a writable status slot.
#[no_mangle]
pub unsafe extern "C" fn hew_json_get_field_checked(
    val: *const HewJsonValue,
    key: *const HewString,
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewJsonValue {
    // SAFETY: the borrowed inputs satisfy the physical constructor contract.
    let value = hew_runtime::owned_value_budget::with_value_owner(&None, || unsafe {
        hew_json_get_field(val, key)
    });
    // SAFETY: result representation and disposal follow this provider's ABI.
    unsafe {
        crate::managed_tree::publish(value, core::ptr::null_mut(), layout, status, |value| {
            hew_json_free(value);
        })
    }
}

/// Construct and acquire the result before publishing it to Hew.
///
/// # Safety
/// Inputs meet [`hew_json_array_get`]'s contract. `layout` describes the result
/// and `status` points to a writable status slot.
#[no_mangle]
pub unsafe extern "C" fn hew_json_array_get_checked(
    val: *const HewJsonValue,
    index: i32,
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewJsonValue {
    // SAFETY: the borrowed inputs satisfy the physical constructor contract.
    let value = hew_runtime::owned_value_budget::with_value_owner(&None, || unsafe {
        hew_json_array_get(val, index)
    });
    // SAFETY: result representation and disposal follow this provider's ABI.
    unsafe {
        crate::managed_tree::publish(value, core::ptr::null_mut(), layout, status, |value| {
            hew_json_free(value);
        })
    }
}

/// Construct and acquire the result before publishing it to Hew.
///
/// # Safety
/// Inputs meet [`hew_json_object_keys`]'s contract. `layout` describes the result
/// and `status` points to a writable status slot.
#[no_mangle]
pub unsafe extern "C" fn hew_json_object_keys_checked(
    val: *const HewJsonValue,
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewJsonValue {
    // SAFETY: the borrowed inputs satisfy the physical constructor contract.
    let value = hew_runtime::owned_value_budget::with_value_owner(&None, || unsafe {
        hew_json_object_keys(val)
    });
    // SAFETY: result representation and disposal follow this provider's ABI.
    unsafe {
        crate::managed_tree::publish(value, core::ptr::null_mut(), layout, status, |value| {
            hew_json_free(value);
        })
    }
}

/// Construct and acquire the result before publishing it to Hew.
///
/// # Safety
/// Inputs meet [`hew_json_object_new`]'s contract. `layout` describes the result
/// and `status` points to a writable status slot.
#[no_mangle]
pub unsafe extern "C" fn hew_json_object_new_checked(
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewJsonValue {
    // SAFETY: the borrowed inputs satisfy the physical constructor contract.
    let value = hew_runtime::owned_value_budget::with_value_owner(&None, || hew_json_object_new());
    // SAFETY: result representation and disposal follow this provider's ABI.
    unsafe {
        crate::managed_tree::publish(value, core::ptr::null_mut(), layout, status, |value| {
            hew_json_free(value);
        })
    }
}

/// Construct and acquire the result before publishing it to Hew.
///
/// # Safety
/// Inputs meet [`hew_json_array_new`]'s contract. `layout` describes the result
/// and `status` points to a writable status slot.
#[no_mangle]
pub unsafe extern "C" fn hew_json_array_new_checked(
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewJsonValue {
    // SAFETY: the borrowed inputs satisfy the physical constructor contract.
    let value = hew_runtime::owned_value_budget::with_value_owner(&None, || hew_json_array_new());
    // SAFETY: result representation and disposal follow this provider's ABI.
    unsafe {
        crate::managed_tree::publish(value, core::ptr::null_mut(), layout, status, |value| {
            hew_json_free(value);
        })
    }
}

/// Construct and acquire the result before publishing it to Hew.
///
/// # Safety
/// Inputs meet [`hew_json_from_bool`]'s contract. `layout` describes the result
/// and `status` points to a writable status slot.
#[no_mangle]
pub unsafe extern "C" fn hew_json_from_bool_checked(
    val: i32,
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewJsonValue {
    // SAFETY: the borrowed inputs satisfy the physical constructor contract.
    let value =
        hew_runtime::owned_value_budget::with_value_owner(&None, || hew_json_from_bool(val));
    // SAFETY: result representation and disposal follow this provider's ABI.
    unsafe {
        crate::managed_tree::publish(value, core::ptr::null_mut(), layout, status, |value| {
            hew_json_free(value);
        })
    }
}

/// Construct and acquire the result before publishing it to Hew.
///
/// # Safety
/// Inputs meet [`hew_json_from_int`]'s contract. `layout` describes the result
/// and `status` points to a writable status slot.
#[no_mangle]
pub unsafe extern "C" fn hew_json_from_int_checked(
    val: i64,
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewJsonValue {
    // SAFETY: the borrowed inputs satisfy the physical constructor contract.
    let value = hew_runtime::owned_value_budget::with_value_owner(&None, || hew_json_from_int(val));
    // SAFETY: result representation and disposal follow this provider's ABI.
    unsafe {
        crate::managed_tree::publish(value, core::ptr::null_mut(), layout, status, |value| {
            hew_json_free(value);
        })
    }
}

/// Construct and acquire the result before publishing it to Hew.
///
/// # Safety
/// Inputs meet [`hew_json_from_u64`]'s contract. `layout` describes the result
/// and `status` points to a writable status slot.
#[no_mangle]
pub unsafe extern "C" fn hew_json_from_u64_checked(
    val: u64,
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewJsonValue {
    // SAFETY: the borrowed inputs satisfy the physical constructor contract.
    let value = hew_runtime::owned_value_budget::with_value_owner(&None, || hew_json_from_u64(val));
    // SAFETY: result representation and disposal follow this provider's ABI.
    unsafe {
        crate::managed_tree::publish(value, core::ptr::null_mut(), layout, status, |value| {
            hew_json_free(value);
        })
    }
}

/// Construct and acquire the result before publishing it to Hew.
///
/// # Safety
/// Inputs meet [`hew_json_from_float`]'s contract. `layout` describes the result
/// and `status` points to a writable status slot.
#[no_mangle]
pub unsafe extern "C" fn hew_json_from_float_checked(
    val: f64,
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewJsonValue {
    // SAFETY: the borrowed inputs satisfy the physical constructor contract.
    let value =
        hew_runtime::owned_value_budget::with_value_owner(&None, || hew_json_from_float(val));
    // SAFETY: result representation and disposal follow this provider's ABI.
    unsafe {
        crate::managed_tree::publish(value, core::ptr::null_mut(), layout, status, |value| {
            hew_json_free(value);
        })
    }
}

/// Construct and acquire the result before publishing it to Hew.
///
/// # Safety
/// Inputs meet [`hew_json_from_string`]'s contract. `layout` describes the result
/// and `status` points to a writable status slot.
#[no_mangle]
pub unsafe extern "C" fn hew_json_from_string_checked(
    val: *const HewString,
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewJsonValue {
    // SAFETY: the borrowed inputs satisfy the physical constructor contract.
    let value = hew_runtime::owned_value_budget::with_value_owner(&None, || unsafe {
        hew_json_from_string(val)
    });
    // SAFETY: result representation and disposal follow this provider's ABI.
    unsafe {
        crate::managed_tree::publish(value, core::ptr::null_mut(), layout, status, |value| {
            hew_json_free(value);
        })
    }
}

/// Construct and acquire the result before publishing it to Hew.
///
/// # Safety
/// Inputs meet [`hew_json_from_null`]'s contract. `layout` describes the result
/// and `status` points to a writable status slot.
#[no_mangle]
pub unsafe extern "C" fn hew_json_from_null_checked(
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewJsonValue {
    // SAFETY: the borrowed inputs satisfy the physical constructor contract.
    let value = hew_runtime::owned_value_budget::with_value_owner(&None, || hew_json_from_null());
    // SAFETY: result representation and disposal follow this provider's ABI.
    unsafe {
        crate::managed_tree::publish(value, core::ptr::null_mut(), layout, status, |value| {
            hew_json_free(value);
        })
    }
}

use super::value::visit_node_backings;
use hew_cabi::managed::{
    HewManagedStorageVisitor, HewManagedValueDescriptor, HEAP_EXCEEDED, UNDESCRIBED,
};
use hew_codec::managed_tree::{HANDLE_BYTES, JSON_NODE_BYTES};
use hew_runtime::owned_value_budget::{current_owner, ManagedStorage, ResizeError, ValueOwner};
use std::collections::BTreeMap;

unsafe extern "C" fn visit_json_node_slot(
    slot: *const core::ffi::c_void,
    visitor: *const HewManagedStorageVisitor,
) -> i32 {
    // SAFETY: caller supplies a valid visitor or null.
    let Some(visitor) = (unsafe { visitor.as_ref() }) else {
        return UNDESCRIBED;
    };
    // SAFETY: caller supplies a live pointer to a JsonValue.
    let node = unsafe { &*slot.cast::<JsonValue>() };
    // SAFETY: visitor and context remain live throughout traversal.
    match unsafe { visit_node_backings(visitor, node) } {
        Ok(()) => 0,
        Err(status) => status,
    }
}

fn json_handle_layout() -> HewValueLayout {
    static MANAGED: HewManagedValueDescriptor = HewManagedValueDescriptor {
        slot_bytes: 8,
        visit: Some(hew_managed_visit_json),
    };
    HewValueLayout {
        size: core::mem::size_of::<usize>(),
        align: core::mem::align_of::<usize>(),
        ownership_kind: hew_cabi::value::HewTypeOwnershipKind::LayoutManaged,
        clone_fn: None,
        drop_fn: None,
        release_start: None,
        code_owner: core::ptr::null(),
        managed: &raw const MANAGED,
    }
}

fn json_node_layout() -> HewValueLayout {
    static MANAGED: HewManagedValueDescriptor = HewManagedValueDescriptor {
        slot_bytes: 0,
        visit: Some(visit_json_node_slot),
    };
    HewValueLayout {
        size: core::mem::size_of::<JsonValue>(),
        align: core::mem::align_of::<JsonValue>(),
        ownership_kind: hew_cabi::value::HewTypeOwnershipKind::LayoutManaged,
        clone_fn: None,
        drop_fn: None,
        release_start: None,
        code_owner: core::ptr::null(),
        managed: &raw const MANAGED,
    }
}

fn release_node(owner: &ValueOwner, node: &JsonValue) {
    let layout = json_node_layout();
    // SAFETY: node is live and belongs to owner's retained graph.
    unsafe { owner.release_value(&layout, core::ptr::from_ref(node).cast()) }
        .expect("owned JSON child release");
}

fn acquire_existing_node(owner: &ValueOwner, node: &JsonValue) {
    let layout = json_node_layout();
    // SAFETY: node's backings are already retained by owner via the detached alias.
    unsafe { owner.acquire_value(&layout, core::ptr::from_ref(node).cast()) }
        .expect("already retained JSON child")
        .commit();
}

fn acquire_existing_str(owner: &ValueOwner, text: &JsonStr) {
    if let Some((identity, bytes)) = text.heap_storage() {
        owner
            .acquire(&[ManagedStorage { identity, bytes }])
            .expect("already retained JSON key")
            .commit();
    }
}

// A child supplied by a checked primitive setter is private construction;
// an explicit Value argument keeps its existing ownership until admission.
enum Child {
    Private(JsonValue),
    Owned(*mut HewJsonValue),
}

fn child_inline_bytes(value: &JsonValue) -> u64 {
    match value {
        JsonValue::String(s) => s.inline_bytes(),
        _ => 0,
    }
}

struct ArrayPlan {
    new_shallow: u64,
    growth: Option<Vec<JsonValue>>,
}

fn plan_array_push(arr: &JsonArray, child: &JsonValue, unique: bool) -> Option<ArrayPlan> {
    let child_inline = child_inline_bytes(child);
    let old_shallow = arr.shallow_bytes()?;
    let (new_cap, growth) = match arr {
        JsonArray::Empty => {
            let mut vec = Vec::new();
            vec.try_reserve_exact(4).ok()?;
            (4, Some(vec))
        }
        JsonArray::Frozen(slice) => {
            let cap = slice.len().checked_mul(2)?.max(4);
            let mut vec = Vec::new();
            vec.try_reserve_exact(cap).ok()?;
            (cap, Some(vec))
        }
        JsonArray::Owned(arc) if unique => {
            let growth = crate::managed_tree::array_growth(arc).ok()?;
            let cap = growth.as_ref().map_or(arc.capacity(), Vec::capacity);
            (cap, growth)
        }
        JsonArray::Owned(arc) => {
            let needed = arc.len().checked_add(1)?;
            let cap = if needed > arc.capacity() {
                arc.capacity().checked_mul(2)?.max(4)
            } else {
                arc.capacity().max(4)
            };
            let mut vec = Vec::new();
            vec.try_reserve_exact(cap).ok()?;
            (cap, Some(vec))
        }
    };
    let delta_slots = u64::try_from(new_cap.checked_sub(arr.capacity())?)
        .ok()?
        .checked_mul(JSON_NODE_BYTES)?;
    let new_shallow = old_shallow
        .checked_add(delta_slots)?
        .checked_add(child_inline)?;
    Some(ArrayPlan {
        new_shallow,
        growth,
    })
}

fn plan_object_set(obj: &JsonObject, key: &str, child: &JsonValue) -> Option<(u64, bool)> {
    let old_shallow = obj.shallow_bytes()?;
    let child_inline = child_inline_bytes(child);
    if let Some(existing) = obj.get(key) {
        let new_shallow = old_shallow
            .checked_sub(child_inline_bytes(existing))?
            .checked_add(child_inline)?;
        Some((new_shallow, true))
    } else {
        let key_inline = if key.len() <= super::value::INLINE_STR_CAP {
            u64::try_from(key.len()).ok()?
        } else {
            0
        };
        let new_shallow = old_shallow
            .checked_add(HANDLE_BYTES + JSON_NODE_BYTES)?
            .checked_add(key_inline)?
            .checked_add(child_inline)?;
        Some((new_shallow, false))
    }
}

struct ObjectEditCtx<'a> {
    key: &'a str,
    new_key_str: Option<JsonStr>,
    dest_unique: bool,
    same_owner_alias: bool,
    replacing_existing_key: bool,
    owner: &'a ValueOwner,
}

fn commit_object_edit(
    obj: &mut JsonObject,
    child_value: JsonValue,
    ctx: ObjectEditCtx<'_>,
) -> (usize, Option<JsonValue>) {
    let mut overwritten = None;
    if ctx.dest_unique {
        match obj {
            JsonObject::Empty => {
                let mut map = BTreeMap::new();
                map.insert(
                    ctx.new_key_str.unwrap_or_else(|| JsonStr::new(ctx.key)),
                    child_value,
                );
                let arc = Arc::new(map);
                let id = Arc::as_ptr(&arc).cast::<()>() as usize;
                *obj = JsonObject::Owned(arc);
                (id, None)
            }
            JsonObject::Frozen(entries) => {
                let mut map: BTreeMap<JsonStr, JsonValue> = entries.iter().cloned().collect();
                if let Some(slot) = map.get_mut(ctx.key) {
                    overwritten = Some(core::mem::replace(slot, child_value));
                } else {
                    map.insert(
                        ctx.new_key_str.unwrap_or_else(|| JsonStr::new(ctx.key)),
                        child_value,
                    );
                }
                let arc = Arc::new(map);
                let id = Arc::as_ptr(&arc).cast::<()>() as usize;
                *obj = JsonObject::Owned(arc);
                (id, overwritten)
            }
            JsonObject::Owned(arc) => {
                let map = Arc::get_mut(arc).expect("unique owned JSON object");
                if let Some(slot) = map.get_mut(ctx.key) {
                    overwritten = Some(core::mem::replace(slot, child_value));
                } else {
                    map.insert(
                        ctx.new_key_str.unwrap_or_else(|| JsonStr::new(ctx.key)),
                        child_value,
                    );
                }
                (Arc::as_ptr(arc).cast::<()>() as usize, overwritten)
            }
        }
    } else {
        // Detaching a shared object: build a new Owned map with shallow clones.
        let mut map = BTreeMap::new();
        for (k, v) in &*obj {
            if k.as_str() == ctx.key {
                if ctx.same_owner_alias {
                    acquire_existing_str(ctx.owner, k);
                } else {
                    overwritten = Some(v.clone());
                }
                map.insert(k.clone(), child_value.clone());
            } else {
                if ctx.same_owner_alias {
                    acquire_existing_str(ctx.owner, k);
                    acquire_existing_node(ctx.owner, v);
                }
                map.insert(k.clone(), v.clone());
            }
        }
        if !ctx.replacing_existing_key {
            map.insert(
                ctx.new_key_str.unwrap_or_else(|| JsonStr::new(ctx.key)),
                child_value,
            );
        }
        let arc = Arc::new(map);
        let id = Arc::as_ptr(&arc).cast::<()>() as usize;
        *obj = JsonObject::Owned(arc);
        (id, overwritten)
    }
}

fn commit_array_edit(
    arr: &mut JsonArray,
    array_growth: Option<Vec<JsonValue>>,
    child_value: JsonValue,
    dest_unique: bool,
    same_owner_alias: bool,
    owner: &ValueOwner,
) -> usize {
    if dest_unique {
        match arr {
            JsonArray::Empty => {
                let mut vec = array_growth.expect("initial array allocation");
                vec.push(child_value);
                let arc = Arc::new(vec);
                let id = Arc::as_ptr(&arc).cast::<()>() as usize;
                *arr = JsonArray::Owned(arc);
                id
            }
            JsonArray::Frozen(slice) => {
                let mut vec = array_growth.expect("frozen array detach allocation");
                vec.extend(slice.iter().cloned());
                vec.push(child_value);
                let arc = Arc::new(vec);
                let id = Arc::as_ptr(&arc).cast::<()>() as usize;
                *arr = JsonArray::Owned(arc);
                id
            }
            JsonArray::Owned(arc) => {
                let vec = Arc::get_mut(arc).expect("unique owned JSON array");
                crate::managed_tree::push(vec, array_growth, child_value);
                Arc::as_ptr(arc).cast::<()>() as usize
            }
        }
    } else {
        let mut vec = array_growth.expect("shared array detach allocation");
        for elem in arr.as_slice() {
            if same_owner_alias {
                acquire_existing_node(owner, elem);
            }
            vec.push(elem.clone());
        }
        vec.push(child_value);
        let arc = Arc::new(vec);
        let id = Arc::as_ptr(&arc).cast::<()>() as usize;
        *arr = JsonArray::Owned(arc);
        id
    }
}

unsafe fn edit(destination: *mut HewJsonValue, key: Option<&str>, child: Child, status: *mut i32) {
    // SAFETY: checked calls supply a writable status slot and live handles.
    unsafe { status.write(0) };
    let owner = current_owner();
    let child_pointer = match &child {
        Child::Owned(pointer) => *pointer,
        Child::Private(_) => core::ptr::null_mut(),
    };
    if matches!(child, Child::Owned(pointer) if pointer.is_null()) {
        return;
    }
    // SAFETY: the receiver is borrowed until quota admission.
    let destination_value = unsafe { destination.as_ref() };
    let valid = destination_value.is_some_and(|value| {
        matches!(
            (&value.inner, key),
            (JsonValue::Object(_), Some(_)) | (JsonValue::Array(_), None)
        )
    });
    if !valid {
        if !child_pointer.is_null() {
            // SAFETY: successful no-op calls consume their owned child too.
            unsafe { hew_json_free_managed(child_pointer) };
        }
        return;
    }

    // Fast path for unbounded actors and physical host callers: zero budget
    // walks, zero temporary vectors, COW-detach only when shared.
    let Some(owner) = owner else {
        let child_value = consume_child(child);
        // SAFETY: checked source calls hold exclusive mutable receiver access.
        match (&mut unsafe { &mut *destination }.inner, key) {
            (JsonValue::Object(obj), Some(key)) => obj.insert_unbounded(key, child_value),
            (JsonValue::Array(arr), None) => arr.push_unbounded(child_value),
            _ => unreachable!(),
        }
        return;
    };

    // SAFETY: receiver and child are validated live pointers for this call.
    unsafe { edit_bounded(&owner, destination, key, child, child_pointer, status) };
}

fn consume_child(child: Child) -> JsonValue {
    match child {
        Child::Private(value) => value,
        Child::Owned(pointer) => {
            // SAFETY: caller transfers unique ownership of this handle box.
            let value = unsafe { Box::from_raw(pointer) };
            #[cfg(test)]
            record_value_box_consumed();
            value.inner
        }
    }
}

struct BoundedEditPlan {
    old_backing: Option<ManagedStorage>,
    dest_unique: bool,
    same_owner_alias: bool,
    new_shallow: u64,
    array_growth: Option<Vec<JsonValue>>,
    replacing_existing_key: bool,
}

fn plan_bounded_edit(
    owner: &ValueOwner,
    destination: &HewJsonValue,
    key: Option<&str>,
    child_value: &JsonValue,
) -> Option<BoundedEditPlan> {
    let (old_backing, dest_unique) = match &destination.inner {
        JsonValue::Object(obj) => (
            obj.backing_identity().map(|identity| ManagedStorage {
                identity,
                bytes: obj.shallow_bytes().expect("live object payload"),
            }),
            obj.is_unique(),
        ),
        JsonValue::Array(arr) => (
            arr.backing_identity().map(|identity| ManagedStorage {
                identity,
                bytes: arr.shallow_bytes().expect("live array payload"),
            }),
            arr.is_unique(),
        ),
        _ => unreachable!(),
    };
    let same_owner_alias = old_backing.is_some_and(|old| {
        !dest_unique
            && matches!(
                owner.prepare_resize(old, old.bytes),
                Err(ResizeError::SharedStorage)
            )
    });
    let (new_shallow, array_growth, replacing_existing_key) = match (&destination.inner, key) {
        (JsonValue::Object(obj), Some(key)) => {
            let (bytes, exists) = plan_object_set(obj, key, child_value)?;
            (bytes, None, exists)
        }
        (JsonValue::Array(arr), None) => {
            let plan = plan_array_push(arr, child_value, dest_unique)?;
            (plan.new_shallow, plan.growth, false)
        }
        _ => unreachable!(),
    };
    Some(BoundedEditPlan {
        old_backing,
        dest_unique,
        same_owner_alias,
        new_shallow,
        array_growth,
        replacing_existing_key,
    })
}

struct ExtraStringReservation {
    reservation: Option<hew_runtime::owned_value_budget::StorageReservation>,
    entries: [ManagedStorage; 2],
    len: usize,
}

impl ExtraStringReservation {
    fn reserve(
        owner: &ValueOwner,
        new_key_str: Option<&JsonStr>,
        child: &Child,
    ) -> Result<Self, i32> {
        let mut entries = [ManagedStorage {
            identity: 0,
            bytes: 0,
        }; 2];
        let mut len = 0usize;
        let mut extra_bytes = 0u64;
        if let Some((identity, bytes)) = new_key_str.and_then(JsonStr::heap_storage) {
            entries[len] = ManagedStorage { identity, bytes };
            len += 1;
            extra_bytes = extra_bytes.checked_add(bytes).ok_or(HEAP_EXCEEDED)?;
        }
        if let Child::Private(JsonValue::String(s)) = child {
            if let Some((identity, bytes)) = s.heap_storage() {
                entries[len] = ManagedStorage { identity, bytes };
                len += 1;
                extra_bytes = extra_bytes.checked_add(bytes).ok_or(HEAP_EXCEEDED)?;
            }
        }
        let reservation = if extra_bytes > 0 {
            Some(owner.reserve_new(extra_bytes).map_err(|_| HEAP_EXCEEDED)?)
        } else {
            None
        };
        Ok(Self {
            reservation,
            entries,
            len,
        })
    }

    fn commit(self) {
        if let Some(reservation) = self.reservation {
            reservation.commit(&self.entries[..self.len]);
        }
    }
}

unsafe fn edit_bounded(
    owner: &ValueOwner,
    destination: *mut HewJsonValue,
    key: Option<&str>,
    child: Child,
    child_pointer: *mut HewJsonValue,
    status: *mut i32,
) {
    let child_value = match &child {
        Child::Private(value) => value,
        // SAFETY: validated non-null owned child remains live until commit.
        Child::Owned(pointer) => &unsafe { &**pointer }.inner,
    };
    // SAFETY: validated receiver stays borrowed until quota admission.
    let destination_value = unsafe { &*destination };
    let Some(plan) = plan_bounded_edit(owner, destination_value, key, child_value) else {
        // SAFETY: writable status slot.
        unsafe { status.write(HEAP_EXCEEDED) };
        return;
    };

    // Reserve any newly constructed heap strings (a >22-byte key on insert, or
    // a >22-byte private string child from `set_string`/`push_string`).
    let new_key_str = key
        .filter(|_| !plan.replacing_existing_key)
        .map(JsonStr::new);
    let extra = match ExtraStringReservation::reserve(owner, new_key_str.as_ref(), &child) {
        Ok(extra) => extra,
        Err(failure) => {
            // SAFETY: refusal leaves receiver and child intact.
            unsafe { status.write(failure) };
            return;
        }
    };

    let mut retired = [(
        ManagedStorage {
            identity: 0,
            bytes: 0,
        },
        false,
    ); 2];
    let mut retired_len = 0usize;
    if let Some(old) = plan.old_backing {
        retired[retired_len] = (old, plan.dest_unique);
        retired_len += 1;
    }
    if !child_pointer.is_null() {
        let Some(handle_bytes) = child_value.handle_self_bytes() else {
            // SAFETY: writable status slot.
            unsafe { status.write(HEAP_EXCEEDED) };
            return;
        };
        retired[retired_len] = (
            ManagedStorage {
                identity: child_pointer as usize,
                bytes: handle_bytes,
            },
            true,
        );
        retired_len += 1;
    }

    let permit = match crate::managed_tree::replacement(
        Some(owner),
        &retired[..retired_len],
        Some(plan.new_shallow),
    ) {
        Ok(permit) => permit,
        Err(failure) => {
            // SAFETY: refusal leaves both the receiver and owned child intact.
            unsafe { status.write(failure) };
            return;
        }
    };

    let child_value = consume_child(child);
    // Commit physical edit, keeping track of any overwritten entry and whether
    // a shared detach duplicated surviving child edges within the same owner.
    // SAFETY: checked source calls hold exclusive mutable receiver access.
    let (new_backing_id, overwritten) = match (&mut unsafe { &mut *destination }.inner, key) {
        (JsonValue::Object(obj), Some(key)) => commit_object_edit(
            obj,
            child_value,
            ObjectEditCtx {
                key,
                new_key_str,
                dest_unique: plan.dest_unique,
                same_owner_alias: plan.same_owner_alias,
                replacing_existing_key: plan.replacing_existing_key,
                owner,
            },
        ),
        (JsonValue::Array(arr), None) => (
            commit_array_edit(
                arr,
                plan.array_growth,
                child_value,
                plan.dest_unique,
                plan.same_owner_alias,
                owner,
            ),
            None,
        ),
        _ => unreachable!(),
    };

    if let Some(permit) = permit {
        permit.commit(new_backing_id);
    }
    extra.commit();
    if let Some(old_val) = overwritten {
        release_node(owner, &old_val);
    }
}

/// Insert a child only after admitting the complete replacement tree.
///
/// # Safety
/// Inputs meet [`hew_json_object_set`]'s contract; `status` is writable.
#[no_mangle]
pub unsafe extern "C" fn hew_json_object_set_checked(
    obj: *mut HewJsonValue,
    key: *const HewString,
    val: *mut HewJsonValue,
    status: *mut i32,
) {
    // SAFETY: borrowed key and owned input stay live until edit commits.
    // SAFETY: all borrowed inputs and the writable status slot remain live.
    unsafe { edit(obj, Some(string_as_str(key)), Child::Owned(val), status) };
}

/// Append a child only after admitting the complete replacement tree.
///
/// # Safety
/// Inputs meet [`hew_json_array_push`]'s contract; `status` is writable.
#[no_mangle]
pub unsafe extern "C" fn hew_json_array_push_checked(
    arr: *mut HewJsonValue,
    val: *mut HewJsonValue,
    status: *mut i32,
) {
    // SAFETY: borrowed receiver and owned input stay live until edit commits.
    // SAFETY: all borrowed inputs and the writable status slot remain live.
    unsafe { edit(arr, None, Child::Owned(val), status) };
}

/// Apply a checked primitive edit without changing inputs on quota refusal.
///
/// # Safety
/// Inputs meet [`hew_json_object_set_bool`]'s contract; `status` is writable.
pub(super) unsafe fn hew_json_object_set_bool_checked(
    obj: *mut HewJsonValue,
    key: *const HewString,
    val: i32,
    status: *mut i32,
) {
    // SAFETY: the checked ABI retains all borrowed inputs and status.
    let child = JsonValue::Bool(val != 0);
    // SAFETY: all borrowed inputs and the writable status slot remain live.
    unsafe { edit(obj, Some(string_as_str(key)), Child::Private(child), status) };
}

/// Apply a checked primitive edit without changing inputs on quota refusal.
///
/// # Safety
/// Inputs meet [`hew_json_object_set_int`]'s contract; `status` is writable.
pub(super) unsafe fn hew_json_object_set_int_checked(
    obj: *mut HewJsonValue,
    key: *const HewString,
    val: i64,
    status: *mut i32,
) {
    // SAFETY: the checked ABI retains all borrowed inputs and status.
    let child = JsonValue::from(val);
    // SAFETY: all borrowed inputs and the writable status slot remain live.
    unsafe { edit(obj, Some(string_as_str(key)), Child::Private(child), status) };
}

/// Apply a checked primitive edit without changing inputs on quota refusal.
///
/// # Safety
/// Inputs meet [`hew_json_object_set_float`]'s contract; `status` is writable.
pub(super) unsafe fn hew_json_object_set_float_checked(
    obj: *mut HewJsonValue,
    key: *const HewString,
    val: f64,
    status: *mut i32,
) {
    // SAFETY: the checked ABI retains all borrowed inputs and status.
    let child = if let Some(number) = serde_json::Number::from_f64(val) {
        JsonValue::Number(number)
    } else {
        // SAFETY: the checked ABI provides a writable status slot.
        unsafe { status.write(0) };
        return;
    };
    // SAFETY: all borrowed inputs and the writable status slot remain live.
    unsafe { edit(obj, Some(string_as_str(key)), Child::Private(child), status) };
}

/// Apply a checked primitive edit without changing inputs on quota refusal.
///
/// # Safety
/// Inputs meet [`hew_json_object_set_string`]'s contract; `status` is writable.
pub(super) unsafe fn hew_json_object_set_string_checked(
    obj: *mut HewJsonValue,
    key: *const HewString,
    val: *const HewString,
    status: *mut i32,
) {
    // SAFETY: the checked ABI retains all borrowed inputs and status.
    let child = JsonValue::String(JsonStr::new(unsafe { string_as_str(val) }));
    // SAFETY: all borrowed inputs and the writable status slot remain live.
    unsafe { edit(obj, Some(string_as_str(key)), Child::Private(child), status) };
}

/// Apply a checked primitive edit without changing inputs on quota refusal.
///
/// # Safety
/// Inputs meet [`hew_json_object_set_null`]'s contract; `status` is writable.
pub(super) unsafe fn hew_json_object_set_null_checked(
    obj: *mut HewJsonValue,
    key: *const HewString,
    status: *mut i32,
) {
    // SAFETY: the checked ABI retains all borrowed inputs and status.
    let child = JsonValue::Null;
    // SAFETY: all borrowed inputs and the writable status slot remain live.
    unsafe { edit(obj, Some(string_as_str(key)), Child::Private(child), status) };
}

/// Apply a checked primitive edit without changing inputs on quota refusal.
///
/// # Safety
/// Inputs meet [`hew_json_object_set_char`]'s contract; `status` is writable.
pub(super) unsafe fn hew_json_object_set_char_checked(
    obj: *mut HewJsonValue,
    key: *const HewString,
    val: i64,
    status: *mut i32,
) {
    // SAFETY: the checked ABI retains all borrowed inputs and status.
    let child = JsonValue::from(val);
    // SAFETY: all borrowed inputs and the writable status slot remain live.
    unsafe { edit(obj, Some(string_as_str(key)), Child::Private(child), status) };
}

/// Apply a checked primitive edit without changing inputs on quota refusal.
///
/// # Safety
/// Inputs meet [`hew_json_object_set_duration`]'s contract; `status` is writable.
pub(super) unsafe fn hew_json_object_set_duration_checked(
    obj: *mut HewJsonValue,
    key: *const HewString,
    val: i64,
    status: *mut i32,
) {
    // SAFETY: the checked ABI retains all borrowed inputs and status.
    let child = JsonValue::from(val);
    // SAFETY: all borrowed inputs and the writable status slot remain live.
    unsafe { edit(obj, Some(string_as_str(key)), Child::Private(child), status) };
}

/// Apply a checked primitive edit without changing inputs on quota refusal.
///
/// # Safety
/// Inputs meet [`hew_json_array_push_bool`]'s contract; `status` is writable.
pub(super) unsafe fn hew_json_array_push_bool_checked(
    arr: *mut HewJsonValue,
    val: i32,
    status: *mut i32,
) {
    // SAFETY: the checked ABI retains all borrowed inputs and status.
    let child = JsonValue::Bool(val != 0);
    // SAFETY: all borrowed inputs and the writable status slot remain live.
    unsafe { edit(arr, None, Child::Private(child), status) };
}

/// Apply a checked primitive edit without changing inputs on quota refusal.
///
/// # Safety
/// Inputs meet [`hew_json_array_push_int`]'s contract; `status` is writable.
pub(super) unsafe fn hew_json_array_push_int_checked(
    arr: *mut HewJsonValue,
    val: i64,
    status: *mut i32,
) {
    // SAFETY: the checked ABI retains all borrowed inputs and status.
    let child = JsonValue::from(val);
    // SAFETY: all borrowed inputs and the writable status slot remain live.
    unsafe { edit(arr, None, Child::Private(child), status) };
}

/// Apply a checked primitive edit without changing inputs on quota refusal.
///
/// # Safety
/// Inputs meet [`hew_json_array_push_float`]'s contract; `status` is writable.
pub(super) unsafe fn hew_json_array_push_float_checked(
    arr: *mut HewJsonValue,
    val: f64,
    status: *mut i32,
) {
    // SAFETY: the checked ABI retains all borrowed inputs and status.
    let child = if let Some(number) = serde_json::Number::from_f64(val) {
        JsonValue::Number(number)
    } else {
        // SAFETY: the checked ABI provides a writable status slot.
        unsafe { status.write(0) };
        return;
    };
    // SAFETY: all borrowed inputs and the writable status slot remain live.
    unsafe { edit(arr, None, Child::Private(child), status) };
}

/// Apply a checked primitive edit without changing inputs on quota refusal.
///
/// # Safety
/// Inputs meet [`hew_json_array_push_string`]'s contract; `status` is writable.
pub(super) unsafe fn hew_json_array_push_string_checked(
    arr: *mut HewJsonValue,
    val: *const HewString,
    status: *mut i32,
) {
    // SAFETY: the checked ABI retains all borrowed inputs and status.
    let child = JsonValue::String(JsonStr::new(unsafe { string_as_str(val) }));
    // SAFETY: all borrowed inputs and the writable status slot remain live.
    unsafe { edit(arr, None, Child::Private(child), status) };
}

/// Apply a checked primitive edit without changing inputs on quota refusal.
///
/// # Safety
/// Inputs meet [`hew_json_array_push_null`]'s contract; `status` is writable.
pub(super) unsafe fn hew_json_array_push_null_checked(arr: *mut HewJsonValue, status: *mut i32) {
    // SAFETY: the checked ABI retains all borrowed inputs and status.
    let child = JsonValue::Null;
    // SAFETY: all borrowed inputs and the writable status slot remain live.
    unsafe { edit(arr, None, Child::Private(child), status) };
}

/// Release one semantic tree interest before physically freeing its handle.
///
/// # Safety
/// `val` is null or an owned live handle in the current retained account.
#[no_mangle]
pub unsafe extern "C" fn hew_json_free_managed(val: *mut HewJsonValue) {
    if !val.is_null() {
        if let Some(owner) = current_owner() {
            let layout = json_handle_layout();
            // SAFETY: the semantic caller retains the handle through its leaf release.
            unsafe { owner.release_value(&layout, (&raw const val).cast()) }
                .expect("owned JSON value release");
        }
    }
    hew_runtime::owned_value_budget::with_value_owner(&None, || {
        // SAFETY: accounting has ended; this frees only the physical owner.
        unsafe { hew_json_free(val) };
    });
}

#[cfg(test)]
mod tests {
    use super::*;
    use hew_runtime::owned_value_budget::with_value_owner;

    fn layout() -> HewValueLayout {
        static MANAGED: HewManagedValueDescriptor = HewManagedValueDescriptor {
            slot_bytes: 8,
            visit: Some(hew_managed_visit_json),
        };
        crate::managed_tree::tests::layout(&MANAGED)
    }

    unsafe fn release(value: *mut HewJsonValue) {
        // SAFETY: this acquired handle belongs to the test's current account.
        unsafe { hew_json_free_managed(value) };
    }

    #[test]
    fn checked_constructor_refuses_without_publishing_or_leaking() {
        let before = live_value_boxes();
        let owner = ValueOwner::new(Some(12 - 1));
        let layout = layout();
        let mut status = -1;
        with_value_owner(&Some(owner.clone()), || {
            // SAFETY: live descriptor and writable status cover the call.
            let result = unsafe { hew_json_object_new_checked(&raw const layout, &raw mut status) };
            assert!(result.is_null());
            assert_eq!(status, HEAP_EXCEEDED);
            assert_eq!(owner.live_bytes(), 0);
        });
        assert_eq!(live_value_boxes(), before);
    }

    #[test]
    fn checked_object_edit_moves_child_and_rolls_back_refusal() {
        let layout = layout();
        let key = string_from_str("k");
        for limit in [33 - 1, 33] {
            let owner = ValueOwner::new(Some(limit));
            with_value_owner(&Some(owner.clone()), || {
                let mut status = -1;
                // SAFETY: each handle is uniquely retained until edit or release.
                unsafe {
                    let object = hew_json_object_new_checked(&raw const layout, &raw mut status);
                    assert_eq!(status, 0);
                    let child = hew_json_from_int_checked(42, &raw const layout, &raw mut status);
                    assert_eq!(status, 0);
                    assert_eq!(owner.live_bytes(), 12 * 2);
                    hew_json_object_set_checked(object, key, child, &raw mut status);
                    if limit == 33 {
                        assert_eq!(status, 0);
                        assert_eq!(owner.live_bytes(), 33);
                        let field = hew_json_get_field(object, key);
                        assert_eq!(hew_json_get_int(field), 42);
                        hew_json_free(field);
                    } else {
                        assert_eq!(status, HEAP_EXCEEDED);
                        assert!(hew_json_get_field(object, key).is_null());
                        assert_eq!(hew_json_get_int(child), 42);
                        assert_eq!(owner.live_bytes(), 12 * 2);
                        release(child);
                    }
                    release(object);
                    assert_eq!(owner.live_bytes(), 0);
                }
            });
        }
        // SAFETY: this unbounded test-owned input remains live through both calls.
        unsafe { string_release(key) };
    }

    #[test]
    fn checked_array_growth_preserves_inputs_on_refusal() {
        let layout = layout();
        // The first array reserves four canonical slots, plus its root.
        for limit in [12 * 5 - 1, 12 * 5] {
            let owner = ValueOwner::new(Some(limit));
            with_value_owner(&Some(owner.clone()), || {
                let mut status = -1;
                // SAFETY: acquired handles retain their ownership until commit.
                unsafe {
                    let array = hew_json_array_new_checked(&raw const layout, &raw mut status);
                    let child = hew_json_from_int_checked(7, &raw const layout, &raw mut status);
                    assert_eq!(status, 0);
                    hew_json_array_push_checked(array, child, &raw mut status);
                    if limit == 12 * 5 {
                        assert_eq!(status, 0);
                        assert_eq!(hew_json_array_len(array), 1);
                        assert_eq!(owner.live_bytes(), 12 * 5);
                    } else {
                        assert_eq!(status, HEAP_EXCEEDED);
                        assert_eq!(hew_json_array_len(array), 0);
                        assert_eq!(hew_json_get_int(child), 7);
                        release(child);
                    }
                    release(array);
                    assert_eq!(owner.live_bytes(), 0);
                }
            });
        }
    }

    #[test]
    fn shared_subtree_extraction_charges_backing_once_and_releases_in_either_order() {
        let layout = layout();
        let doc = string_from_str(
            r#"{"mid":{"leaf":[1,2,3],"long_key_exceeding_22_bytes":"long_value_exceeding_22_bytes_here"}}"#,
        );
        let mid_key = string_from_str("mid");
        let leaf_key = string_from_str("leaf");

        for free_root_first in [true, false] {
            let owner = ValueOwner::new(Some(64 * 1024));
            with_value_owner(&Some(owner.clone()), || {
                let mut status = -1;
                // SAFETY: handles are acquired and released exactly once under `owner`.
                unsafe {
                    let root = hew_json_parse_checked(doc, &raw const layout, &raw mut status);
                    assert_eq!(status, 0);
                    let root_bytes = owner.live_bytes();
                    assert!(root_bytes > HANDLE_BYTES * 4);

                    let mid = hew_json_get_field_checked(
                        root,
                        mid_key,
                        &raw const layout,
                        &raw mut status,
                    );
                    assert_eq!(status, 0);
                    // Sharing `mid` charges only its new handle box, not a copy of the subtree.
                    assert_eq!(owner.live_bytes(), root_bytes + JSON_NODE_BYTES);

                    let leaf = hew_json_get_field_checked(
                        mid,
                        leaf_key,
                        &raw const layout,
                        &raw mut status,
                    );
                    assert_eq!(status, 0);
                    assert_eq!(owner.live_bytes(), root_bytes + JSON_NODE_BYTES * 2);

                    if free_root_first {
                        release(root);
                        // `mid` and `leaf` remain live and charged after parent release.
                        assert!(owner.live_bytes() > JSON_NODE_BYTES * 2);
                        assert_eq!(hew_json_array_len(leaf), 3);
                        release(mid);
                        assert!(owner.live_bytes() > JSON_NODE_BYTES);
                        release(leaf);
                    } else {
                        release(leaf);
                        assert_eq!(owner.live_bytes(), root_bytes + JSON_NODE_BYTES);
                        release(mid);
                        assert_eq!(owner.live_bytes(), root_bytes);
                        release(root);
                    }
                    assert_eq!(owner.live_bytes(), 0);
                }
            });
        }

        // SAFETY: test-owned input strings.
        unsafe {
            string_release(doc);
            string_release(mid_key);
            string_release(leaf_key);
        }
    }

    #[test]
    fn shared_subtree_cow_detach_preserves_original_and_accounts_nested_children() {
        let layout = layout();
        let doc = string_from_str(
            r#"{"nested":{"a":"short","long_key_over_22_bytes_here":"long_value_over_22_bytes_here","arr":[10,20]}}"#,
        );
        let nested_key = string_from_str("nested");
        let a_key = string_from_str("a");
        let long_key = string_from_str("long_key_over_22_bytes_here");
        let extra_long_key = string_from_str("another_heap_key_over_22_bytes");
        let arr_key = string_from_str("arr");
        let new_short = string_from_str("replaced");
        let new_long = string_from_str("replaced_heap_string_exceeding_22_bytes");

        for free_original_first in [true, false] {
            let owner = ValueOwner::new(Some(64 * 1024));
            with_value_owner(&Some(owner.clone()), || {
                let mut status = -1;
                // SAFETY: all handles belong to `owner` and are released once.
                unsafe {
                    let root = hew_json_parse_checked(doc, &raw const layout, &raw mut status);
                    assert_eq!(status, 0);
                    let alias = hew_json_get_field_checked(
                        root,
                        nested_key,
                        &raw const layout,
                        &raw mut status,
                    );
                    assert_eq!(status, 0);

                    // Mutate shared object: overwrite short string, overwrite heap string,
                    // insert new heap key + heap string.
                    hew_json_object_set_string_checked(alias, a_key, new_short, &raw mut status);
                    assert_eq!(status, 0);
                    hew_json_object_set_string_checked(alias, long_key, new_long, &raw mut status);
                    assert_eq!(status, 0);
                    hew_json_object_set_string_checked(
                        alias,
                        extra_long_key,
                        new_long,
                        &raw mut status,
                    );
                    assert_eq!(status, 0);

                    // Shared array with duplicate sibling reference: push triggers COW detach.
                    let arr_orig = hew_json_get_field_checked(
                        root,
                        nested_key,
                        &raw const layout,
                        &raw mut status,
                    );
                    let arr_a = hew_json_get_field_checked(
                        arr_orig,
                        arr_key,
                        &raw const layout,
                        &raw mut status,
                    );
                    let arr_b = hew_json_clone_checked(arr_a, &raw const layout, &raw mut status);
                    assert_eq!(status, 0);
                    hew_json_array_push_int_checked(arr_b, 30, &raw mut status);
                    assert_eq!(status, 0);
                    assert_eq!(hew_json_array_len(arr_a), 2);
                    assert_eq!(hew_json_array_len(arr_b), 3);

                    // Verify original `root` is completely unchanged.
                    let orig_nested = hew_json_get_field(root, nested_key);
                    let orig_a = hew_json_get_field(orig_nested, a_key);
                    let orig_a_str = hew_json_get_string(orig_a);
                    assert_eq!(string_as_str(orig_a_str), "short");
                    assert!(hew_json_get_field(orig_nested, extra_long_key).is_null());
                    string_release(orig_a_str);
                    hew_json_free(orig_a);
                    hew_json_free(orig_nested);

                    // Verify `alias` saw every mutation.
                    let alias_a = hew_json_get_field(alias, a_key);
                    let alias_a_str = hew_json_get_string(alias_a);
                    assert_eq!(string_as_str(alias_a_str), "replaced");
                    string_release(alias_a_str);
                    hew_json_free(alias_a);

                    if free_original_first {
                        release(root);
                        release(arr_orig);
                        release(arr_a);
                        release(arr_b);
                        release(alias);
                    } else {
                        release(alias);
                        release(arr_b);
                        release(arr_a);
                        release(arr_orig);
                        release(root);
                    }
                    assert_eq!(owner.live_bytes(), 0);
                }
            });
        }

        // SAFETY: test-owned input strings.
        unsafe {
            string_release(doc);
            string_release(nested_key);
            string_release(a_key);
            string_release(long_key);
            string_release(extra_long_key);
            string_release(arr_key);
            string_release(new_short);
            string_release(new_long);
        }
    }

    #[test]
    fn cross_actor_shared_subtree_detach_and_overwrite_account_both_owners() {
        let layout = layout();
        let doc =
            string_from_str(r#"{"k":{"inner":[1,2]},"keep":"long_shared_string_over_22_bytes"}"#);
        let k_key = string_from_str("k");

        let owner_a = ValueOwner::new(Some(64 * 1024));
        let owner_b = ValueOwner::new(Some(64 * 1024));
        let mut status = -1;

        // Actor A parses the document.
        let handle_a = with_value_owner(&Some(owner_a.clone()), || {
            // SAFETY: live descriptor and status slot.
            unsafe { hew_json_parse_checked(doc, &raw const layout, &raw mut status) }
        });
        assert_eq!(status, 0);
        let a_bytes = owner_a.live_bytes();

        // Actor B receives a shallow clone sharing the exact same Arc backings.
        let handle_b = with_value_owner(&Some(owner_b.clone()), || {
            // SAFETY: handle_a is live while cloning into actor B's account.
            unsafe { hew_json_clone_checked(handle_a, &raw const layout, &raw mut status) }
        });
        assert_eq!(status, 0);
        assert_eq!(owner_b.live_bytes(), a_bytes);

        // Actor B overwrites `k` (detaching with `same_owner_alias == false` and
        // releasing the overwritten `{"inner":[1,2]}` subtree from `owner_b` only).
        with_value_owner(&Some(owner_b.clone()), || {
            // SAFETY: handle_b belongs to owner_b.
            unsafe {
                hew_json_object_set_int_checked(handle_b, k_key, 99, &raw mut status);
            }
        });
        assert_eq!(status, 0);
        assert_eq!(owner_a.live_bytes(), a_bytes);
        assert!(owner_b.live_bytes() < a_bytes);

        // Actor A still sees the original nested object under `k`.
        // SAFETY: handle_a and handle_b are live.
        unsafe {
            let a_k = hew_json_get_field(handle_a, k_key);
            assert_eq!(hew_json_type(a_k), 6);
            hew_json_free(a_k);
            let b_k = hew_json_get_field(handle_b, k_key);
            assert_eq!(hew_json_get_int(b_k), 99);
            hew_json_free(b_k);
        }

        // Release both actors' handles and confirm zero live bytes in both accounts.
        with_value_owner(&Some(owner_b.clone()), || {
            // SAFETY: handle_b belongs to owner_b.
            unsafe { release(handle_b) };
        });
        assert_eq!(owner_b.live_bytes(), 0);
        assert_eq!(owner_a.live_bytes(), a_bytes);

        with_value_owner(&Some(owner_a.clone()), || {
            // SAFETY: handle_a belongs to owner_a.
            unsafe { release(handle_a) };
        });
        assert_eq!(owner_a.live_bytes(), 0);

        // SAFETY: test-owned input strings.
        unsafe {
            string_release(doc);
            string_release(k_key);
        }
    }

    #[test]
    fn shared_subtree_cow_detach_refusal_rolls_back_cleanly() {
        let layout = layout();
        let doc = string_from_str(r#"{"a":1,"b":2}"#);
        let c_key = string_from_str("c");

        // Measure exact bytes for root + one shared clone handle.
        let probe_owner = ValueOwner::new(Some(64 * 1024));
        let exact_shared_bytes = with_value_owner(&Some(probe_owner.clone()), || {
            let mut status = -1;
            // SAFETY: handles are released within the same scope.
            unsafe {
                let r = hew_json_parse_checked(doc, &raw const layout, &raw mut status);
                let c = hew_json_clone_checked(r, &raw const layout, &raw mut status);
                let bytes = probe_owner.live_bytes();
                release(c);
                release(r);
                assert_eq!(probe_owner.live_bytes(), 0);
                bytes
            }
        });

        // Allow root + clone handle + child int handle, but refuse COW detach of the map.
        let owner = ValueOwner::new(Some(exact_shared_bytes + JSON_NODE_BYTES));
        with_value_owner(&Some(owner.clone()), || {
            let mut status = -1;
            // SAFETY: handles belong to `owner`.
            unsafe {
                let root = hew_json_parse_checked(doc, &raw const layout, &raw mut status);
                assert_eq!(status, 0);
                let alias = hew_json_clone_checked(root, &raw const layout, &raw mut status);
                assert_eq!(status, 0);
                let child = hew_json_from_int_checked(3, &raw const layout, &raw mut status);
                assert_eq!(status, 0);

                hew_json_object_set_checked(alias, c_key, child, &raw mut status);
                assert_eq!(status, HEAP_EXCEEDED);
                assert!(hew_json_get_field(alias, c_key).is_null());
                assert!(hew_json_get_field(root, c_key).is_null());
                assert_eq!(hew_json_get_int(child), 3);

                release(child);
                release(alias);
                release(root);
                assert_eq!(owner.live_bytes(), 0);
            }
        });

        // SAFETY: test-owned input strings.
        unsafe {
            string_release(doc);
            string_release(c_key);
        }
    }

    #[test]
    fn self_insertion_and_duplicate_array_children_account_to_zero() {
        let layout = layout();
        let k_key = string_from_str("k");
        let existing_key = string_from_str("existing");
        let long_key = string_from_str("long_key_exceeding_22_bytes");
        let leaf_doc =
            string_from_str(r#"{"leaf":[1,2,3],"text":"long_value_exceeding_22_bytes_here"}"#);

        // 1. Array self-insertion: `a.push(a)` (cloned handle pushed into receiver).
        let owner = ValueOwner::new(Some(64 * 1024));
        with_value_owner(&Some(owner.clone()), || {
            let mut status = -1;
            // SAFETY: handles are acquired and released once under `owner`.
            unsafe {
                let arr = hew_json_array_new_checked(&raw const layout, &raw mut status);
                assert_eq!(status, 0);
                let leaf = hew_json_parse_checked(leaf_doc, &raw const layout, &raw mut status);
                assert_eq!(status, 0);
                hew_json_array_push_checked(arr, leaf, &raw mut status);
                assert_eq!(status, 0);

                // Push a clone of `arr` into `arr` itself (`a.push(a)`).
                let self_clone = hew_json_clone_checked(arr, &raw const layout, &raw mut status);
                assert_eq!(status, 0);
                hew_json_array_push_checked(arr, self_clone, &raw mut status);
                assert_eq!(status, 0);
                assert_eq!(hew_json_array_len(arr), 2);
                let nested = hew_json_array_get(arr, 1);
                assert_eq!(hew_json_array_len(nested), 1);
                hew_json_free(nested);

                release(arr);
                assert_eq!(owner.live_bytes(), 0);
            }
        });

        // 2. Object self-insertion: `o.set("k", o)` for both a new key and an existing key.
        let owner = ValueOwner::new(Some(64 * 1024));
        with_value_owner(&Some(owner.clone()), || {
            let mut status = -1;
            // SAFETY: handles are acquired and released once under `owner`.
            unsafe {
                let obj = hew_json_object_new_checked(&raw const layout, &raw mut status);
                assert_eq!(status, 0);
                let leaf = hew_json_parse_checked(leaf_doc, &raw const layout, &raw mut status);
                assert_eq!(status, 0);
                hew_json_object_set_checked(obj, existing_key, leaf, &raw mut status);
                assert_eq!(status, 0);
                hew_json_object_set_int_checked(obj, long_key, 7, &raw mut status);
                assert_eq!(status, 0);

                // Insert `o` under a new key `"k"`.
                let self_clone_new =
                    hew_json_clone_checked(obj, &raw const layout, &raw mut status);
                assert_eq!(status, 0);
                hew_json_object_set_checked(obj, k_key, self_clone_new, &raw mut status);
                assert_eq!(status, 0);

                // Overwrite `"existing"` with `o` itself (`o.set("existing", o)`).
                let self_clone_existing =
                    hew_json_clone_checked(obj, &raw const layout, &raw mut status);
                assert_eq!(status, 0);
                hew_json_object_set_checked(
                    obj,
                    existing_key,
                    self_clone_existing,
                    &raw mut status,
                );
                assert_eq!(status, 0);

                release(obj);
                assert_eq!(owner.live_bytes(), 0);
            }
        });

        // 3. Array holding the exact same child backing twice (`[leaf, leaf]`),
        //    plus a shared COW push on that array.
        let owner = ValueOwner::new(Some(64 * 1024));
        with_value_owner(&Some(owner.clone()), || {
            let mut status = -1;
            // SAFETY: handles are acquired and released once under `owner`.
            unsafe {
                let arr = hew_json_array_new_checked(&raw const layout, &raw mut status);
                assert_eq!(status, 0);
                let leaf1 = hew_json_parse_checked(leaf_doc, &raw const layout, &raw mut status);
                assert_eq!(status, 0);
                let leaf2 = hew_json_clone_checked(leaf1, &raw const layout, &raw mut status);
                assert_eq!(status, 0);
                hew_json_array_push_checked(arr, leaf1, &raw mut status);
                assert_eq!(status, 0);
                hew_json_array_push_checked(arr, leaf2, &raw mut status);
                assert_eq!(status, 0);
                assert_eq!(hew_json_array_len(arr), 2);

                // Clone the `[leaf, leaf]` array and push a third copy to exercise
                // shared COW detach with duplicate sibling references.
                let arr_copy = hew_json_clone_checked(arr, &raw const layout, &raw mut status);
                assert_eq!(status, 0);
                hew_json_array_push_int_checked(arr_copy, 99, &raw mut status);
                assert_eq!(status, 0);
                assert_eq!(hew_json_array_len(arr), 2);
                assert_eq!(hew_json_array_len(arr_copy), 3);

                release(arr);
                release(arr_copy);
                assert_eq!(owner.live_bytes(), 0);
            }
        });

        // SAFETY: test-owned input strings.
        unsafe {
            string_release(k_key);
            string_release(existing_key);
            string_release(long_key);
            string_release(leaf_doc);
        }
    }
}
