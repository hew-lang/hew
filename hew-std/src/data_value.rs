//! Hew `std::encoding::value`: one data value for JSON, YAML and TOML text.
//!
//! Text inputs borrow managed [`HewString`] handles and text results transfer
//! an independent managed owner; null is the canonical empty string. Every
//! returned [`HewDataValue`] is a `Box` that [`hew_data_free`] releases.
//!
//! The compiler calls the `_checked` exports, which charge a result to the
//! calling actor's heap budget before it becomes visible. The unsuffixed
//! constructors hold the operation itself.
pub mod host_api;

mod edit;

use hew_cabi::string::{string_as_str, string_from_str, string_release, HewString};
use hew_cabi::value::HewValueLayout;
use hew_codec::data_value::{
    parse, to_string, DataArray, DataObject, DataStr, DataValue, TextFormat,
};
use hew_runtime::owned_value_budget::with_value_owner;
use hew_runtime::parse_error_slot::{clear_error, get_error, set_error, ErrorSlotKind};

pub use edit::{hew_data_array_push_checked, hew_data_free_managed, hew_data_object_set_checked};

/// Opaque owner of one copy-on-write [`DataValue`].
#[derive(Debug)]
pub struct HewDataValue {
    inner: DataValue,
}

/// Visit the canonical payload of a value without copying or mutating it.
///
/// # Safety
/// `slot` contains a live value handle (or null); visitor/context remain live.
#[no_mangle]
pub unsafe extern "C" fn hew_managed_visit_data(
    slot: *const core::ffi::c_void,
    visitor: *const hew_cabi::managed::HewManagedStorageVisitor,
) -> i32 {
    // SAFETY: the compiler's descriptor supplies this concrete handle slot.
    let value = unsafe { slot.cast::<*const HewDataValue>().read().as_ref() };
    let Some(value) = value else {
        return 0;
    };
    // SAFETY: the borrowed tree and visitor remain live throughout traversal.
    unsafe {
        crate::managed_tree::tree(visitor, core::ptr::from_ref(value).cast(), |copy| {
            value
                .inner
                .payload_bytes(copy)
                .ok_or(hew_cabi::managed::HEAP_EXCEEDED)
        })
    }
}

#[cfg(test)]
std::thread_local! {
    /// Live outer boxes. A child that moves into its parent's tree gives up
    /// its box, so a balanced count proves both releases and transfers.
    static LIVE_VALUE_BOXES: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

fn boxed(inner: DataValue) -> *mut HewDataValue {
    #[cfg(test)]
    LIVE_VALUE_BOXES.with(|live| live.set(live.get() + 1));
    Box::into_raw(Box::new(HewDataValue { inner }))
}

/// Take the tree out of an owned box.
///
/// # Safety
/// `value` is one unique live owner returned by [`boxed`].
unsafe fn unboxed(value: *mut HewDataValue) -> DataValue {
    #[cfg(test)]
    LIVE_VALUE_BOXES.with(|live| live.set(live.get().checked_sub(1).expect("live box")));
    // SAFETY: the caller transfers the unique owner.
    unsafe { Box::from_raw(value) }.inner
}

/// Publish a text result and record whether the operation failed.
fn record<T>(result: Result<T, String>) -> Option<T> {
    match result {
        Ok(value) => {
            clear_error(ErrorSlotKind::DataValue);
            Some(value)
        }
        Err(message) => {
            set_error(ErrorSlotKind::DataValue, message);
            None
        }
    }
}

fn format(code: i32) -> TextFormat {
    TextFormat::from_code(code).expect("the compiler passes a std.encoding.value.Format")
}

/// Create an independent copy, borrowing `val`. Null input returns null.
///
/// # Safety
/// `val` is null or a live value.
#[no_mangle]
pub unsafe extern "C" fn hew_data_clone(val: *const HewDataValue) -> *mut HewDataValue {
    // SAFETY: the caller supplies null or a live value.
    unsafe { val.as_ref() }.map_or(core::ptr::null_mut(), |value| {
        boxed(value.inner.compact_share())
    })
}

/// Return 1 when two values are equal and 0 otherwise. A null handle equals
/// nothing. Integers and floats are distinct kinds; floats compare by IEEE.
///
/// # Safety
/// Each input is null or a live value.
#[no_mangle]
pub unsafe extern "C" fn hew_data_eq(lhs: *const HewDataValue, rhs: *const HewDataValue) -> i32 {
    // SAFETY: the caller supplies null or live values.
    match unsafe { (lhs.as_ref(), rhs.as_ref()) } {
        (Some(lhs), Some(rhs)) => i32::from(lhs.inner == rhs.inner),
        _ => 0,
    }
}

/// Read one document, or return null and record the diagnostic for
/// [`hew_data_last_error`].
///
/// # Safety
/// `text` is a live managed string (null means empty).
#[must_use]
pub unsafe fn hew_data_parse(text: *const HewString, format_code: i32) -> *mut HewDataValue {
    // SAFETY: the caller borrows a live managed string.
    let text = unsafe { string_as_str(text) };
    record(parse(text, format(format_code))).map_or(core::ptr::null_mut(), boxed)
}

/// Return a copy of this actor's last parse or write failure, or empty.
#[must_use]
pub fn hew_data_last_error() -> *mut HewString {
    string_from_str(&get_error(ErrorSlotKind::DataValue).unwrap_or_default())
}

/// Write one document. A failure returns empty text and always records a
/// diagnostic; success clears it. Empty text can also be a valid document (an
/// empty TOML table), so a caller asks [`hew_data_last_error`].
///
/// # Safety
/// `val` is a live value, or null (a failure).
#[must_use]
pub unsafe fn hew_data_stringify(val: *const HewDataValue, format_code: i32) -> *mut HewString {
    // SAFETY: the caller supplies null or a live value.
    let result = match unsafe { val.as_ref() } {
        Some(value) => to_string(&value.inner, format(format_code)),
        None => Err("invalid value handle".to_owned()),
    };
    record(result).map_or(core::ptr::null_mut(), |text| string_from_str(&text))
}

/// Return the kind: 0 null, 1 bool, 2 integer, 3 float, 4 string, 5 array,
/// 6 object, 7 date-time, or -1 for a null handle.
///
/// # Safety
/// `val` is null or a live value.
#[no_mangle]
pub unsafe extern "C" fn hew_data_type(val: *const HewDataValue) -> i32 {
    // SAFETY: the caller supplies null or a live value.
    match unsafe { val.as_ref() }.map(|value| &value.inner) {
        None => -1,
        Some(DataValue::Null) => 0,
        Some(DataValue::Bool(_)) => 1,
        Some(DataValue::Int(_) | DataValue::Uint(_)) => 2,
        Some(DataValue::Float(_)) => 3,
        Some(DataValue::String(_)) => 4,
        Some(DataValue::Array(_)) => 5,
        Some(DataValue::Object(_)) => 6,
        Some(DataValue::Datetime(_)) => 7,
    }
}

/// Return 1 for `true`, and 0 for `false` or another kind.
///
/// # Safety
/// `val` is null or a live value.
#[no_mangle]
pub unsafe extern "C" fn hew_data_get_bool(val: *const HewDataValue) -> i32 {
    // SAFETY: the caller supplies null or a live value.
    i32::from(unsafe { val.as_ref() }.and_then(|value| value.inner.as_bool()) == Some(true))
}

/// Return the integer when it fits `i64`, otherwise 0. [`hew_data_int_status`]
/// tells the two apart.
///
/// # Safety
/// `val` is null or a live value.
#[no_mangle]
pub unsafe extern "C" fn hew_data_get_int(val: *const HewDataValue) -> i64 {
    // SAFETY: the caller supplies null or a live value.
    unsafe { val.as_ref() }
        .and_then(|value| value.inner.as_i64())
        .unwrap_or(0)
}

/// Return the integer when it fits `u64`, otherwise 0. [`hew_data_int_status`]
/// tells the two apart.
///
/// # Safety
/// `val` is null or a live value.
#[no_mangle]
pub unsafe extern "C" fn hew_data_get_u64(val: *const HewDataValue) -> u64 {
    // SAFETY: the caller supplies null or a live value.
    unsafe { val.as_ref() }
        .and_then(|value| value.inner.as_u64())
        .unwrap_or(0)
}

/// Return 1 for an integer that fits `i64`, 0 for one above it, and -1 for
/// another kind or a null handle.
///
/// # Safety
/// `val` is null or a live value.
#[no_mangle]
pub unsafe extern "C" fn hew_data_int_status(val: *const HewDataValue) -> i32 {
    // SAFETY: the caller supplies null or a live value.
    match unsafe { val.as_ref() }.map(|value| &value.inner) {
        Some(DataValue::Int(_)) => 1,
        Some(DataValue::Uint(_)) => 0,
        _ => -1,
    }
}

/// Return the number of a float, or 0 for another kind.
///
/// # Safety
/// `val` is null or a live value.
#[no_mangle]
pub unsafe extern "C" fn hew_data_get_float(val: *const HewDataValue) -> f64 {
    // SAFETY: the caller supplies null or a live value.
    unsafe { val.as_ref() }
        .and_then(|value| value.inner.as_f64())
        .unwrap_or(0.0)
}

/// Return the text of a string or a date-time, or empty for another kind.
///
/// # Safety
/// `val` is null or a live value.
#[must_use]
pub unsafe fn hew_data_get_string(val: *const HewDataValue) -> *mut HewString {
    // SAFETY: the caller supplies null or a live value.
    match unsafe { val.as_ref() }.map(|value| &value.inner) {
        Some(DataValue::String(text) | DataValue::Datetime(text)) => string_from_str(text.as_str()),
        _ => core::ptr::null_mut(),
    }
}

/// Return an independent copy of an object's field, or null when there is none.
///
/// # Safety
/// `val` is null or a live value; `key` is a live managed string.
#[must_use]
pub unsafe fn hew_data_get_field(
    val: *const HewDataValue,
    key: *const HewString,
) -> *mut HewDataValue {
    // SAFETY: the caller borrows a live managed string.
    let key = unsafe { string_as_str(key) };
    // SAFETY: the caller supplies null or a live value.
    unsafe { val.as_ref() }
        .and_then(|value| value.inner.get(key))
        .map_or(core::ptr::null_mut(), |field| boxed(field.compact_share()))
}

/// Return an array's length, or -1 for another kind.
///
/// # Safety
/// `val` is null or a live value.
#[no_mangle]
pub unsafe extern "C" fn hew_data_array_len(val: *const HewDataValue) -> i64 {
    // SAFETY: the caller supplies null or a live value.
    unsafe { val.as_ref() }
        .and_then(|value| value.inner.as_array())
        .map_or(-1, |items| i64::try_from(items.len()).unwrap_or(i64::MAX))
}

/// Return an independent copy of an array's element, or null when there is none.
///
/// # Safety
/// `val` is null or a live value.
#[must_use]
pub unsafe fn hew_data_array_get(val: *const HewDataValue, index: i64) -> *mut HewDataValue {
    let Ok(index) = usize::try_from(index) else {
        return core::ptr::null_mut();
    };
    // SAFETY: the caller supplies null or a live value.
    unsafe { val.as_ref() }
        .and_then(|value| value.inner.as_array()?.get(index))
        .map_or(core::ptr::null_mut(), |item| boxed(item.compact_share()))
}

/// Return an object's keys as an array of strings, or null for another kind.
///
/// # Safety
/// `val` is null or a live value.
#[must_use]
pub unsafe fn hew_data_object_keys(val: *const HewDataValue) -> *mut HewDataValue {
    // SAFETY: the caller supplies null or a live value.
    unsafe { val.as_ref() }
        .and_then(|value| value.inner.as_object())
        .map_or(core::ptr::null_mut(), |object| {
            let mut keys = Vec::new();
            keys.reserve_exact(object.len());
            keys.extend(object.iter().map(|(key, _)| DataValue::String(key.clone())));
            boxed(DataValue::Array(DataArray::from_compact_vec(keys)))
        })
}

/// Release one value and its tree. Null is accepted.
///
/// # Safety
/// `val` is null or one live owner that nothing uses again.
#[no_mangle]
pub unsafe extern "C" fn hew_data_free(val: *mut HewDataValue) {
    if !val.is_null() {
        // SAFETY: the caller transfers the unique owner.
        drop(unsafe { unboxed(val) });
    }
}

/// Create an empty object.
#[must_use]
pub fn hew_data_object_new() -> *mut HewDataValue {
    boxed(DataValue::Object(DataObject::empty()))
}

/// Create an empty array.
#[must_use]
pub fn hew_data_array_new() -> *mut HewDataValue {
    boxed(DataValue::Array(DataArray::empty()))
}

/// Create a boolean from a C truth value.
#[must_use]
pub fn hew_data_from_bool(val: i32) -> *mut HewDataValue {
    boxed(DataValue::Bool(val != 0))
}

/// Create an integer.
#[must_use]
pub fn hew_data_from_int(val: i64) -> *mut HewDataValue {
    boxed(DataValue::from(val))
}

/// Create an integer that may be above `i64::MAX`.
#[must_use]
pub fn hew_data_from_u64(val: u64) -> *mut HewDataValue {
    boxed(DataValue::from(val))
}

/// Create a float. NaN and the infinities are values; JSON refuses to write them.
#[must_use]
pub fn hew_data_from_float(val: f64) -> *mut HewDataValue {
    boxed(DataValue::Float(val))
}

/// Create a string from a copy of `val`.
///
/// # Safety
/// `val` is a live managed string (null means empty).
#[must_use]
pub unsafe fn hew_data_from_string(val: *const HewString) -> *mut HewDataValue {
    // SAFETY: the caller borrows a live managed string.
    boxed(DataValue::String(DataStr::new(unsafe {
        string_as_str(val)
    })))
}

/// Create a null value, which is not a null handle.
#[must_use]
pub fn hew_data_from_null() -> *mut HewDataValue {
    boxed(DataValue::Null)
}

/// Build a value outside the caller's budget, then charge it before Hew sees it.
///
/// # Safety
/// `layout` describes the result and `status` is writable.
unsafe fn checked_value(
    layout: *const HewValueLayout,
    status: *mut i32,
    build: impl FnOnce() -> *mut HewDataValue,
) -> *mut HewDataValue {
    let value = with_value_owner(&None, build);
    // SAFETY: the result has this layout and is released only when unpublished.
    unsafe {
        crate::managed_tree::publish(value, core::ptr::null_mut(), layout, status, |value| {
            hew_data_free(value);
        })
    }
}

/// The text form of [`checked_value`].
///
/// # Safety
/// `layout` describes the result and `status` is writable.
unsafe fn checked_text(
    layout: *const HewValueLayout,
    status: *mut i32,
    build: impl FnOnce() -> *mut HewString,
) -> *mut HewString {
    let text = with_value_owner(&None, build);
    // SAFETY: the result has this layout and is released only when unpublished.
    unsafe {
        crate::managed_tree::publish(text, core::ptr::null_mut(), layout, status, |text| {
            string_release(text);
        })
    }
}

/// [`hew_data_clone`], charged to the calling actor.
///
/// # Safety
/// Inputs meet [`hew_data_clone`]'s contract; `layout` describes the result and
/// `status` is writable.
#[no_mangle]
pub unsafe extern "C" fn hew_data_clone_checked(
    val: *const HewDataValue,
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewDataValue {
    // SAFETY: the caller meets both contracts.
    unsafe { checked_value(layout, status, || hew_data_clone(val)) }
}

/// [`hew_data_parse`], charged to the calling actor.
///
/// # Safety
/// Inputs meet [`hew_data_parse`]'s contract; `layout` describes the result and
/// `status` is writable.
#[no_mangle]
pub unsafe extern "C" fn hew_data_parse_checked(
    text: *const HewString,
    format_code: i32,
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewDataValue {
    // SAFETY: the caller meets both contracts.
    unsafe { checked_value(layout, status, || hew_data_parse(text, format_code)) }
}

/// [`hew_data_last_error`], charged to the calling actor.
///
/// # Safety
/// `layout` describes the result and
/// `status` is writable.
#[no_mangle]
pub unsafe extern "C" fn hew_data_last_error_checked(
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewString {
    // SAFETY: the caller meets both contracts.
    unsafe { checked_text(layout, status, hew_data_last_error) }
}

/// [`hew_data_stringify`], charged to the calling actor.
///
/// # Safety
/// Inputs meet [`hew_data_stringify`]'s contract; `layout` describes the result and
/// `status` is writable.
#[no_mangle]
pub unsafe extern "C" fn hew_data_stringify_checked(
    val: *const HewDataValue,
    format_code: i32,
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewString {
    // SAFETY: the caller meets both contracts.
    unsafe { checked_text(layout, status, || hew_data_stringify(val, format_code)) }
}

/// [`hew_data_get_string`], charged to the calling actor.
///
/// # Safety
/// Inputs meet [`hew_data_get_string`]'s contract; `layout` describes the result and
/// `status` is writable.
#[no_mangle]
pub unsafe extern "C" fn hew_data_get_string_checked(
    val: *const HewDataValue,
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewString {
    // SAFETY: the caller meets both contracts.
    unsafe { checked_text(layout, status, || hew_data_get_string(val)) }
}

/// [`hew_data_get_field`], charged to the calling actor.
///
/// # Safety
/// Inputs meet [`hew_data_get_field`]'s contract; `layout` describes the result and
/// `status` is writable.
#[no_mangle]
pub unsafe extern "C" fn hew_data_get_field_checked(
    val: *const HewDataValue,
    key: *const HewString,
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewDataValue {
    // SAFETY: the caller meets both contracts.
    unsafe { checked_value(layout, status, || hew_data_get_field(val, key)) }
}

/// [`hew_data_array_get`], charged to the calling actor.
///
/// # Safety
/// Inputs meet [`hew_data_array_get`]'s contract; `layout` describes the result and
/// `status` is writable.
#[no_mangle]
pub unsafe extern "C" fn hew_data_array_get_checked(
    val: *const HewDataValue,
    index: i64,
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewDataValue {
    // SAFETY: the caller meets both contracts.
    unsafe { checked_value(layout, status, || hew_data_array_get(val, index)) }
}

/// [`hew_data_object_keys`], charged to the calling actor.
///
/// # Safety
/// Inputs meet [`hew_data_object_keys`]'s contract; `layout` describes the result and
/// `status` is writable.
#[no_mangle]
pub unsafe extern "C" fn hew_data_object_keys_checked(
    val: *const HewDataValue,
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewDataValue {
    // SAFETY: the caller meets both contracts.
    unsafe { checked_value(layout, status, || hew_data_object_keys(val)) }
}

/// [`hew_data_object_new`], charged to the calling actor.
///
/// # Safety
/// `layout` describes the result and
/// `status` is writable.
#[no_mangle]
pub unsafe extern "C" fn hew_data_object_new_checked(
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewDataValue {
    // SAFETY: the caller meets both contracts.
    unsafe { checked_value(layout, status, hew_data_object_new) }
}

/// [`hew_data_array_new`], charged to the calling actor.
///
/// # Safety
/// `layout` describes the result and
/// `status` is writable.
#[no_mangle]
pub unsafe extern "C" fn hew_data_array_new_checked(
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewDataValue {
    // SAFETY: the caller meets both contracts.
    unsafe { checked_value(layout, status, hew_data_array_new) }
}

/// [`hew_data_from_bool`], charged to the calling actor.
///
/// # Safety
/// `layout` describes the result and
/// `status` is writable.
#[no_mangle]
pub unsafe extern "C" fn hew_data_from_bool_checked(
    val: i32,
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewDataValue {
    // SAFETY: the caller meets both contracts.
    unsafe { checked_value(layout, status, || hew_data_from_bool(val)) }
}

/// [`hew_data_from_int`], charged to the calling actor.
///
/// # Safety
/// `layout` describes the result and
/// `status` is writable.
#[no_mangle]
pub unsafe extern "C" fn hew_data_from_int_checked(
    val: i64,
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewDataValue {
    // SAFETY: the caller meets both contracts.
    unsafe { checked_value(layout, status, || hew_data_from_int(val)) }
}

/// [`hew_data_from_u64`], charged to the calling actor.
///
/// # Safety
/// `layout` describes the result and
/// `status` is writable.
#[no_mangle]
pub unsafe extern "C" fn hew_data_from_u64_checked(
    val: u64,
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewDataValue {
    // SAFETY: the caller meets both contracts.
    unsafe { checked_value(layout, status, || hew_data_from_u64(val)) }
}

/// [`hew_data_from_float`], charged to the calling actor.
///
/// # Safety
/// `layout` describes the result and
/// `status` is writable.
#[no_mangle]
pub unsafe extern "C" fn hew_data_from_float_checked(
    val: f64,
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewDataValue {
    // SAFETY: the caller meets both contracts.
    unsafe { checked_value(layout, status, || hew_data_from_float(val)) }
}

/// [`hew_data_from_string`], charged to the calling actor.
///
/// # Safety
/// Inputs meet [`hew_data_from_string`]'s contract; `layout` describes the result and
/// `status` is writable.
#[no_mangle]
pub unsafe extern "C" fn hew_data_from_string_checked(
    val: *const HewString,
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewDataValue {
    // SAFETY: the caller meets both contracts.
    unsafe { checked_value(layout, status, || hew_data_from_string(val)) }
}

/// [`hew_data_from_null`], charged to the calling actor.
///
/// # Safety
/// `layout` describes the result and
/// `status` is writable.
#[no_mangle]
pub unsafe extern "C" fn hew_data_from_null_checked(
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewDataValue {
    // SAFETY: the caller meets both contracts.
    unsafe { checked_value(layout, status, hew_data_from_null) }
}

#[cfg(test)]
pub(crate) mod tests;
