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

use hew_cabi::managed::HEAP_EXCEEDED;
use hew_codec::json_value::{PushPlan, SetPlan};
use hew_runtime::owned_value_budget::{current_owner, ManagedStorage};

fn payload(value: &JsonValue) -> Option<u64> {
    value.payload_bytes(false)
}

// A child supplied by a checked primitive setter is private construction;
// an explicit Value argument keeps its existing ownership until admission.
enum Child {
    Private(JsonValue),
    Owned(*mut HewJsonValue),
}

enum EditPlan {
    Object(SetPlan),
    Array(PushPlan),
}

impl EditPlan {
    fn planned_payload(&self) -> Option<u64> {
        match self {
            Self::Object(plan) => plan.planned_payload(),
            Self::Array(plan) => plan.planned_payload(),
        }
    }
}

fn plan_edit(destination: &JsonValue, key: Option<&str>, child: &JsonValue) -> Option<EditPlan> {
    match (destination, key) {
        (JsonValue::Object(values), Some(key)) => {
            Some(EditPlan::Object(values.plan_set(key, child)))
        }
        (JsonValue::Array(values), None) => values.plan_push(child).map(EditPlan::Array),
        _ => unreachable!(),
    }
}

fn admit_edit(
    owner: &hew_runtime::owned_value_budget::ValueOwner,
    destination: usize,
    destination_value: &JsonValue,
    child_pointer: usize,
    child_value: &JsonValue,
    edit_plan: &EditPlan,
) -> Result<Option<hew_runtime::owned_value_budget::BackingChange>, i32> {
    let old_bytes = payload(destination_value).ok_or(HEAP_EXCEEDED)?;
    let child_bytes = payload(child_value).ok_or(HEAP_EXCEEDED)?;
    let planned = edit_plan.planned_payload().ok_or(HEAP_EXCEEDED)?;
    let mut retired = [(
        ManagedStorage {
            identity: destination,
            bytes: old_bytes,
        },
        true,
    ); 2];
    let retired_len = if child_pointer == 0 {
        1
    } else {
        retired[1] = (
            ManagedStorage {
                identity: child_pointer,
                bytes: child_bytes,
            },
            true,
        );
        2
    };
    crate::managed_tree::replacement(Some(owner), &retired[..retired_len], Some(planned))
}

unsafe fn edit(destination: *mut HewJsonValue, key: Option<&str>, child: Child, status: *mut i32) {
    // SAFETY: checked calls supply a writable status slot and live handles.
    unsafe { status.write(0) };
    let owner = current_owner();
    let child_pointer = match &child {
        Child::Owned(pointer) => *pointer,
        Child::Private(_) => core::ptr::null_mut(),
    };
    let child_value = match &child {
        Child::Private(value) => value,
        // SAFETY: an owned argument remains live and unconsumed until commit.
        Child::Owned(pointer) => match unsafe { pointer.as_ref() } {
            Some(value) => &value.inner,
            None => return,
        },
    };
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
            if let Some(owner) = owner {
                owner.release(&[ManagedStorage {
                    identity: child_pointer as usize,
                    bytes: payload(child_value).expect("live encoding payload"),
                }]);
            }
            // SAFETY: successful no-op calls consume their owned child too.
            unsafe { hew_json_free(child_pointer) };
        }
        return;
    }
    let destination_value = destination_value.expect("validated receiver");
    let Some(edit_plan) = plan_edit(&destination_value.inner, key, child_value) else {
        // SAFETY: no live value changes when capacity overflows usize.
        unsafe { status.write(HEAP_EXCEEDED) };
        return;
    };
    let permit = if let Some(owner) = owner.as_ref() {
        match admit_edit(
            owner,
            destination as usize,
            &destination_value.inner,
            child_pointer as usize,
            child_value,
            &edit_plan,
        ) {
            Ok(permit) => permit,
            Err(failure) => {
                // SAFETY: refusal leaves both the receiver and owned child intact.
                unsafe { status.write(failure) };
                return;
            }
        }
    } else {
        None
    };
    let child_value = match child {
        Child::Private(value) => value,
        Child::Owned(pointer) => {
            // SAFETY: quota admission commits ownership of this unique box.
            let value = unsafe { Box::from_raw(pointer) };
            #[cfg(test)]
            record_value_box_consumed();
            value.inner
        }
    };
    // SAFETY: checked source calls hold exclusive mutable receiver access.
    match (&mut unsafe { &mut *destination }.inner, key, edit_plan) {
        (JsonValue::Object(values), Some(key), EditPlan::Object(plan)) => {
            values.apply_set(plan, key, child_value);
        }
        (JsonValue::Array(values), None, EditPlan::Array(plan)) => {
            values.apply_push(plan, child_value);
        }
        _ => unreachable!(),
    }
    if let Some(permit) = permit {
        permit.commit(destination as usize);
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
    // SAFETY: the semantic caller retains the handle through its leaf release.
    if let (Some(value), Some(owner)) = (unsafe { val.as_ref() }, current_owner()) {
        owner.release(&[ManagedStorage {
            identity: val as usize,
            bytes: payload(&value.inner).expect("owned encoding payload"),
        }]);
    }
    hew_runtime::owned_value_budget::with_value_owner(&None, || {
        // SAFETY: accounting has ended; this frees only the physical owner.
        unsafe { hew_json_free(val) };
    });
}

#[cfg(test)]
mod tests {
    use super::*;
    use hew_cabi::managed::HewManagedValueDescriptor;
    use hew_runtime::owned_value_budget::{with_value_owner, ValueOwner};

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
}
