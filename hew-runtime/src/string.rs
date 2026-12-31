//! Hew runtime: `string` module.
//!
//! String operations exposed with C ABI for use by compiled Hew programs.
//! Every ordinary Hew string is a value with indexed, valid UTF-8
//! [`HewString`] allocation. Null is the canonical empty value. Owned handles
//! are released through [`hew_string_drop`], and [`hew_string_clone`] retains
//! the same allocation; unique owners may grow in place. Foreign C strings cross only explicitly
//! named adapter boundaries; they are never accepted as managed handles.

use crate::internal::types::HEW_TRAP_INDEX_OUT_OF_BOUNDS;
use crate::trap_code::{fmt_decimal_i64, fmt_decimal_u64, fmt_decimal_usize, runtime_bounds_trap};
use hew_cabi::hash_policy::hash_bytes;
use hew_cabi::string::{
    string_alloc_utf8_unchecked, string_append, string_as_bytes, string_as_str,
    string_byte_scalar_offset, string_from_ascii_unchecked, string_from_bool, string_from_str,
    string_from_str_nonnull, string_is_ascii, string_is_immortal_or_exact, string_join,
    string_release, string_retain, string_scalar_at, string_scalar_byte_offset, string_scalar_len,
    HewString,
};
use std::ffi::{c_void, CStr};
use std::io::Write as _;
use std::os::raw::c_char;

#[derive(Debug, Default)]
pub struct HewStringBuilder {
    bytes: Vec<u8>,
}

/// Initialize a compiler literal's output with one managed string owner.
/// Allocation failure aborts; this private entry point does not unwind.
///
/// # Safety
///
/// `data` must contain `len` readable UTF-8 bytes, including any embedded NUL,
/// or be null when
/// `len` is zero. `out` must be aligned, uniquely writable storage for an
/// uninitialized string pointer. Release the resulting owner with
/// [`hew_string_drop`].
#[no_mangle]
pub unsafe extern "C" fn hew_string_literal_new(
    data: *const u8,
    len: u32,
    out: *mut *mut HewString,
) {
    cabi_guard!(out.is_null());
    let len = if data.is_null() { 0 } else { len };
    // SAFETY: compiler literals are valid UTF-8 and readable for `len` bytes.
    let value = unsafe { string_alloc_utf8_unchecked(data, len as usize) };
    // SAFETY: the caller supplies unique output storage, not an existing owner.
    unsafe { out.write(value) };
}

unsafe fn structural_builder_mut<'a>(builder: *mut c_void) -> &'a mut HewStringBuilder {
    if builder.is_null() {
        // SAFETY: `libc::abort()` terminates cleanly without unwinding across FFI.
        unsafe { libc::abort() };
    }
    // SAFETY: non-null `builder` was created by `hew_string_builder_new` and is uniquely borrowed.
    unsafe { &mut *builder.cast::<HewStringBuilder>() }
}

pub(crate) unsafe fn structural_builder_append(builder: *mut c_void, bytes: &[u8]) {
    // SAFETY: `builder` is live and uniquely borrowed per contract.
    unsafe { structural_builder_mut(builder) }
        .bytes
        .extend_from_slice(bytes);
}

#[no_mangle]
pub extern "C" fn hew_string_builder_new() -> *mut c_void {
    Box::into_raw(Box::new(HewStringBuilder::default())).cast()
}

/// Append a compiler literal: the punctuation and source names a structural
/// rendering spells around its values.
///
/// # Safety
///
/// `builder` must be live and `data` must contain `len` readable UTF-8 bytes,
/// or be null when `len` is zero.
#[no_mangle]
pub unsafe extern "C" fn hew_string_builder_append_literal(
    builder: *mut c_void,
    data: *const u8,
    len: u32,
) {
    let bytes = if data.is_null() || len == 0 {
        &[][..]
    } else {
        // SAFETY: compiler literals are valid UTF-8 and readable for `len` bytes.
        unsafe { std::slice::from_raw_parts(data, len as usize) }
    };
    // SAFETY: `builder` is live per the FFI contract.
    unsafe { structural_builder_append(builder, bytes) };
}

/// Append a borrowed managed Hew string.
///
/// # Safety
///
/// `builder` must be live and `value` must be a managed string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_string_builder_append_string(
    builder: *mut c_void,
    value: *const HewString,
) {
    // SAFETY: the caller supplies a live managed value; null is canonical empty.
    let bytes = unsafe { string_as_bytes(value) };
    // SAFETY: `builder` is live per the FFI contract.
    unsafe { structural_builder_append(builder, bytes) };
}

/// Append a signed integer.
///
/// # Safety
///
/// `builder` must be a live structural string builder.
#[no_mangle]
pub unsafe extern "C" fn hew_string_builder_append_i64(builder: *mut c_void, value: i64) {
    let mut buf = [0u8; 20];
    let bytes = fmt_decimal_i64(value, &mut buf);
    // SAFETY: `builder` is live per the FFI contract.
    unsafe { structural_builder_append(builder, bytes) };
}

/// Append an unsigned integer.
///
/// # Safety
///
/// `builder` must be a live structural string builder.
#[no_mangle]
pub unsafe extern "C" fn hew_string_builder_append_u64(builder: *mut c_void, value: u64) {
    let mut buf = [0u8; 20];
    let bytes = fmt_decimal_u64(value, &mut buf);
    // SAFETY: `builder` is live per the FFI contract.
    unsafe { structural_builder_append(builder, bytes) };
}

/// Append a floating-point value.
///
/// # Safety
///
/// `builder` must be a live structural string builder.
#[no_mangle]
pub unsafe extern "C" fn hew_string_builder_append_f64(builder: *mut c_void, value: f64) {
    // SAFETY: `builder` is live per the FFI contract.
    let builder = unsafe { structural_builder_mut(builder) };
    let _ = write!(&mut builder.bytes, "{value}");
}

/// Append a Hew boolean byte.
///
/// # Safety
///
/// `builder` must be a live structural string builder.
#[no_mangle]
pub unsafe extern "C" fn hew_string_builder_append_bool(builder: *mut c_void, value: u8) {
    // SAFETY: `builder` is live per the FFI contract.
    unsafe {
        structural_builder_append(builder, if value == 0 { b"false" } else { b"true" });
    }
}

/// Append a Unicode scalar value.
///
/// # Safety
///
/// `builder` must be a live structural string builder.
#[no_mangle]
pub unsafe extern "C" fn hew_string_builder_append_char(builder: *mut c_void, value: u32) {
    let ch = char::from_u32(value).unwrap_or(char::REPLACEMENT_CHARACTER);
    let mut bytes = [0u8; 4];
    // SAFETY: `builder` is live per the FFI contract.
    unsafe { structural_builder_append(builder, ch.encode_utf8(&mut bytes).as_bytes()) };
}

/// Append an opaque identity without exposing its representation bits.
///
/// # Safety
///
/// `builder` must be live and `type_name` must be null or NUL-terminated.
#[no_mangle]
pub unsafe extern "C" fn hew_string_builder_append_identity(
    builder: *mut c_void,
    type_name: *const c_char,
    identity: *const c_void,
) {
    let name = if type_name.is_null() {
        "<opaque>"
    } else {
        // SAFETY: `type_name` is non-null and NUL-terminated per the FFI contract.
        unsafe { CStr::from_ptr(type_name) }
            .to_str()
            .unwrap_or("<opaque>")
    };
    // SAFETY: `builder` is live per the FFI contract.
    let builder = unsafe { structural_builder_mut(builder) };
    let _ = write!(&mut builder.bytes, "<{name}@{identity:p}>");
}

/// Finish the builder and transfer one owned Hew string to the caller.
///
/// # Safety
///
/// `builder` must be a live pointer returned by [`hew_string_builder_new`] and
/// must not be used again after this call.
#[no_mangle]
pub unsafe extern "C" fn hew_string_builder_finish(builder: *mut c_void) -> *mut HewString {
    if builder.is_null() {
        // SAFETY: `libc::abort()` terminates cleanly without unwinding across FFI.
        unsafe { libc::abort() };
    }
    // SAFETY: `builder` was allocated by `hew_string_builder_new` and is uniquely owned here.
    let builder = unsafe { Box::from_raw(builder.cast::<HewStringBuilder>()) };
    let Ok(text) = std::str::from_utf8(&builder.bytes) else {
        // SAFETY: structural builder accumulates valid UTF-8; abort fail-closed on corruption.
        unsafe { libc::abort() };
    };
    string_from_str(text)
}

use crate::trap_code::write_stderr;

/// Concatenate two managed strings. Caller owns the result.
///
/// # Safety
///
/// Both handles must be null or live managed strings.
#[no_mangle]
pub unsafe extern "C" fn hew_string_concat(
    a: *const HewString,
    b: *const HewString,
) -> *mut HewString {
    // SAFETY: both arguments satisfy the managed-handle contract.
    let result = unsafe { hew_cabi::string::string_concat(a, b) };
    if crate::observe::observe_hot_tier_enabled() && !result.is_null() {
        // Joining with an empty operand can share the other one, which copies
        // no text.
        if result.cast_const() != a && result.cast_const() != b {
            // SAFETY: the freshly allocated result is live.
            crate::observe::record_string_copy(
                unsafe { hew_cabi::string::string_as_bytes(result) }.len(),
            );
        // SAFETY: the shared operand is live.
        } else if !unsafe { hew_cabi::string::string_is_immortal(result) } {
            crate::observe::record_string_retain();
        }
    }
    result
}

/// Where `needle` first occurs in `haystack`. `memchr` reads many bytes at a
/// time where `str::find` steps through them.
fn find_bytes(haystack: &[u8], needle: &[u8]) -> Option<usize> {
    match needle {
        [byte] => memchr::memchr(*byte, haystack),
        _ => memchr::memmem::find(haystack, needle),
    }
}

/// Find the first occurrence of `substr` in `s`. Returns its codepoint offset or -1.
///
/// # Safety
///
/// Both arguments must be null or live managed string handles.
#[no_mangle]
pub unsafe extern "C" fn hew_string_find(s: *const HewString, substr: *const HewString) -> i64 {
    // SAFETY: both arguments are live managed string handles; null is empty.
    let (bytes, needle) = unsafe { (string_as_bytes(s), string_as_bytes(substr)) };
    let Some(byte_offset) = find_bytes(bytes, needle) else {
        return -1;
    };
    // SAFETY: a UTF-8 substring search returns a scalar boundary in `s`.
    let scalar = unsafe { string_byte_scalar_offset(s, byte_offset) }
        .unwrap_or_else(|| std::process::abort());
    i64::try_from(scalar).unwrap_or_else(|_| std::process::abort())
}

/// Check if `s` starts with `prefix`.
///
/// # Safety
///
/// Both arguments must be null or live managed string handles.
#[no_mangle]
pub unsafe extern "C" fn hew_string_starts_with(
    s: *const HewString,
    prefix: *const HewString,
) -> bool {
    // SAFETY: both arguments are live managed handles.
    unsafe { string_as_str(s) }.starts_with(unsafe { string_as_str(prefix) })
}

/// Check if `s` ends with `suffix`.
///
/// # Safety
///
/// Both arguments must be null or live managed string handles.
#[no_mangle]
pub unsafe extern "C" fn hew_string_ends_with(
    s: *const HewString,
    suffix: *const HewString,
) -> bool {
    // SAFETY: both arguments are live managed handles.
    unsafe { string_as_str(s) }.ends_with(unsafe { string_as_str(suffix) })
}

/// Check if `s` contains `substr`.
///
/// # Safety
///
/// Both arguments must be null or live managed string handles.
#[no_mangle]
pub unsafe extern "C" fn hew_string_contains(
    s: *const HewString,
    substr: *const HewString,
) -> bool {
    // SAFETY: both arguments are live managed handles.
    unsafe { string_as_str(s) }.contains(unsafe { string_as_str(substr) })
}

/// Check if a string is empty (zero length).
///
/// # Safety
///
/// `s` must be null or a live managed string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_string_is_empty(s: *const HewString) -> bool {
    // SAFETY: `s` is a live managed handle; null is empty.
    unsafe { string_as_bytes(s) }.is_empty()
}

/// Convert an `i32` to its decimal string representation. Caller must free the result with `hew_string_drop`.
///
/// # Safety
///
/// Called from compiled Hew programs via C ABI. No preconditions.
#[no_mangle]
pub unsafe extern "C" fn hew_int_to_string(n: i32) -> *mut HewString {
    let mut buf = [0u8; 20];
    let bytes = fmt_decimal_i64(i64::from(n), &mut buf);
    // SAFETY: `fmt_decimal_i64` writes valid ASCII decimal bytes.
    unsafe { string_from_ascii_unchecked(bytes) }
}

/// Convert a `u8` to its decimal string representation. Caller must free the result with `hew_string_drop`.
///
/// # Safety
///
/// Called from compiled Hew programs via C ABI. No preconditions.
#[no_mangle]
pub unsafe extern "C" fn hew_u8_to_string(n: u8) -> *mut HewString {
    let mut buf = [0u8; 20];
    let bytes = fmt_decimal_u64(u64::from(n), &mut buf);
    // SAFETY: `fmt_decimal_u64` writes valid ASCII decimal bytes.
    unsafe { string_from_ascii_unchecked(bytes) }
}

/// Convert a `u32` to its decimal string representation. Caller must free the result with `hew_string_drop`.
///
/// # Safety
///
/// Called from compiled Hew programs via C ABI. No preconditions.
#[no_mangle]
pub unsafe extern "C" fn hew_uint_to_string(n: u32) -> *mut HewString {
    let mut buf = [0u8; 20];
    let bytes = fmt_decimal_u64(u64::from(n), &mut buf);
    // SAFETY: `fmt_decimal_u64` writes valid ASCII decimal bytes.
    unsafe { string_from_ascii_unchecked(bytes) }
}

/// Convert an `i64` to its decimal string representation. Caller must free the result with `hew_string_drop`.
///
/// # Safety
///
/// Called from compiled Hew programs via C ABI. No preconditions.
#[no_mangle]
pub unsafe extern "C" fn hew_i64_to_string(n: i64) -> *mut HewString {
    let mut buf = [0u8; 20];
    let bytes = fmt_decimal_i64(n, &mut buf);
    // SAFETY: `fmt_decimal_i64` writes valid ASCII decimal bytes.
    unsafe { string_from_ascii_unchecked(bytes) }
}

/// Convert a `u64` to its decimal string representation. Caller must free the result with `hew_string_drop`.
///
/// # Safety
///
/// Called from compiled Hew programs via C ABI. No preconditions.
#[no_mangle]
pub unsafe extern "C" fn hew_u64_to_string(n: u64) -> *mut HewString {
    let mut buf = [0u8; 20];
    let bytes = fmt_decimal_u64(n, &mut buf);
    // SAFETY: `fmt_decimal_u64` writes valid ASCII decimal bytes.
    unsafe { string_from_ascii_unchecked(bytes) }
}

fn parse_strict_i64(bytes: &[u8]) -> i64 {
    std::str::from_utf8(bytes)
        .ok()
        .and_then(|s| s.parse::<i64>().ok())
        .unwrap_or(0)
}

/// Parse a managed string as an `int`/`i64` using `std::string.to_int` semantics.
///
/// # Safety
///
/// `s` must be null or a live managed string handle. Empty returns 0.
#[must_use]
pub unsafe extern "C" fn hew_string_to_int(s: *const HewString) -> i64 {
    // SAFETY: `s` is a live managed handle; null is empty.
    parse_strict_i64(unsafe { string_as_bytes(s) })
}

/// Parse decimal text as the nearest `f64`: the conversion behind
/// `std.string.to_float`, which accepts the text against its own grammar
/// first. Rust's parser rounds correctly and takes time linear in the text,
/// however large the exponent. Text it refuses, which that grammar never
/// passes, is `NaN`.
///
/// # Safety
///
/// `s` must be null or a live managed string handle. Null is empty.
#[no_mangle]
pub unsafe extern "C" fn hew_string_parse_float(s: *const HewString) -> f64 {
    // SAFETY: `s` is a live managed handle; null is empty.
    let bytes = unsafe { string_as_bytes(s) };
    std::str::from_utf8(bytes)
        .ok()
        .and_then(|text| text.parse::<f64>().ok())
        .unwrap_or(f64::NAN)
}

/// Maximum decimal places accepted by [`hew_float_to_fixed`].
/// Larger values are clamped to bound allocation size while still representing
/// every exact normal `f64` decimal expansion.
const MAX_FIXED_DECIMALS: u16 = 325;

/// Convert an `f64` to fixed-point decimal notation with `decimals` fractional
/// digits (`decimals` clamped to `0..=325`). Caller must free the result with
/// `hew_string_drop`.
///
/// `NaN` formats as `"NaN"`, infinities as `"inf"` / `"-inf"`, `-0.0` retains
/// its negative sign, and finite values round half-to-even.
///
/// # Safety
///
/// Called from compiled Hew programs via C ABI. No preconditions.
#[no_mangle]
pub unsafe extern "C" fn hew_float_to_fixed(value: f64, decimals: i64) -> *mut HewString {
    if value.is_nan() {
        return string_from_str("NaN");
    }
    if value.is_infinite() {
        return string_from_str(if value.is_sign_negative() {
            "-inf"
        } else {
            "inf"
        });
    }
    let prec = usize::try_from(decimals.clamp(0, i64::from(MAX_FIXED_DECIMALS))).unwrap_or(0);
    let formatted = format!("{value:.prec$}");
    string_from_str(&formatted)
}

/// Convert an `f64` to its string representation. Caller must free the result with `hew_string_drop`.
///
/// # Safety
///
/// Called from compiled Hew programs via C ABI. No preconditions.
#[no_mangle]
pub unsafe extern "C" fn hew_float_to_string(f: f64) -> *mut HewString {
    let text = crate::print::render_f64(f);
    let text = text.as_str();
    // SAFETY: the rendering is valid UTF-8 of its own length.
    unsafe { string_alloc_utf8_unchecked(text.as_ptr(), text.len()) }
}

/// Convert a `bool` to `"true"` or `"false"`. Caller must release the result with `hew_string_drop`.
///
/// Returns a static immortal [`HewString`] handle so boolean stringification
/// performs zero heap allocations.
///
/// # Safety
///
/// Called from compiled Hew programs via C ABI. No preconditions.
#[no_mangle]
pub unsafe extern "C" fn hew_bool_to_string(b: bool) -> *mut HewString {
    string_from_bool(b)
}

/// Trim leading and trailing Unicode whitespace. Caller must free the result with `hew_string_drop`.
///
/// # Safety
///
/// `s` must be null or a live managed string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_string_trim(s: *const HewString) -> *mut HewString {
    // SAFETY: `s` is a live managed handle; null is empty.
    let text = unsafe { string_as_str(s) };
    let trimmed = text.trim();
    if trimmed.is_empty() {
        return core::ptr::null_mut();
    }
    // SAFETY: `s` is non-empty, hence a live non-null managed handle.
    if trimmed.len() == text.len() && unsafe { string_is_immortal_or_exact(s) } {
        // SAFETY: `s` is a live managed handle with immortal or exact storage.
        return unsafe { share_string(s) };
    }
    string_from_str(trimmed)
}

/// Replace all occurrences of `old_str` with `new_str`. Caller must free the result with `hew_string_drop`.
///
/// # Safety
///
/// All three arguments must be null or live managed string handles.
#[no_mangle]
pub unsafe extern "C" fn hew_string_replace(
    s: *const HewString,
    old_str: *const HewString,
    new_str: *const HewString,
) -> *mut HewString {
    // SAFETY: all arguments are live managed handles; null is empty.
    let (text, old, new) = unsafe {
        (
            string_as_str(s),
            string_as_str(old_str),
            string_as_str(new_str),
        )
    };
    if text.is_empty() {
        return core::ptr::null_mut();
    }
    if old.is_empty() || old == new {
        // SAFETY: `s` is non-empty, hence a live non-null managed handle.
        if unsafe { string_is_immortal_or_exact(s) } {
            // SAFETY: `s` is a live managed handle with immortal or exact storage.
            return unsafe { share_string(s) };
        }
        return string_from_str(text);
    }
    let Some(first) = text.find(old) else {
        // SAFETY: `s` is non-empty, hence a live non-null managed handle.
        if unsafe { string_is_immortal_or_exact(s) } {
            // SAFETY: `s` is a live managed handle with immortal or exact storage.
            return unsafe { share_string(s) };
        }
        return string_from_str(text);
    };
    let mut out = String::with_capacity(text.len());
    out.push_str(&text[..first]);
    out.push_str(new);
    let mut rest = &text[first + old.len()..];
    while let Some(pos) = rest.find(old) {
        out.push_str(&rest[..pos]);
        out.push_str(new);
        rest = &rest[pos + old.len()..];
    }
    out.push_str(rest);
    string_from_str(&out)
}

/// Convert a Unicode codepoint to its UTF-8 string representation.
/// Returns a fresh managed string. The caller owns the result.
///
/// `c` is a Unicode scalar value passed as `i32` (codepoints fit in `[0, 0x10_FFFF]`).
/// Invalid codepoints (values that `char::from_u32` rejects) produce the replacement
/// character U+FFFD so the caller always receives a valid UTF-8 string.
///
/// # Safety
///
/// Called from compiled Hew programs via C ABI. No preconditions beyond a valid `i32`.
#[expect(
    clippy::cast_sign_loss,
    reason = "C ABI passes codepoints as i32; reinterpreting as u32 for char::from_u32 is correct"
)]
#[no_mangle]
pub unsafe extern "C" fn hew_char_to_string(c: i32) -> *mut HewString {
    // Decode the Unicode scalar; fall back to U+FFFD for invalid codepoints.
    let ch = char::from_u32(c as u32).unwrap_or('\u{FFFD}');
    let mut buf = [0u8; 4];
    let encoded = ch.encode_utf8(&mut buf);
    let nbytes = encoded.len();
    // SAFETY: buf contains nbytes valid UTF-8 bytes for this codepoint; buf is alive
    // for the duration of the call.
    unsafe { string_alloc_utf8_unchecked(buf.as_ptr(), nbytes) }
}

/// Return the number of Unicode codepoints in a managed string.
///
/// # Safety
///
/// `s` must be null or a live managed string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_string_length(s: *const HewString) -> i64 {
    // SAFETY: the caller supplies a live managed string handle.
    let length = unsafe { string_scalar_len(s) };
    i64::try_from(length).unwrap_or_else(|_| std::process::abort())
}

/// Lexicographic comparison of two managed strings by their UTF-8 bytes.
/// Returns −1 if `a < b`, 0 if `a == b`, 1 if `a > b`.
/// Null is the canonical empty string.
///
/// # Safety
///
/// Both arguments must be null or live managed string handles.
#[no_mangle]
pub unsafe extern "C" fn hew_string_compare(a: *const HewString, b: *const HewString) -> i32 {
    // SAFETY: both arguments satisfy the managed-handle contract.
    match unsafe { string_as_bytes(a) }.cmp(unsafe { string_as_bytes(b) }) {
        std::cmp::Ordering::Less => -1,
        std::cmp::Ordering::Equal => 0,
        std::cmp::Ordering::Greater => 1,
    }
}

/// Compare two managed strings for equality. Returns 1 if equal, 0 otherwise.
///
/// # Safety
///
/// Both arguments must be null or live managed string handles.
#[no_mangle]
pub unsafe extern "C" fn hew_string_equals(a: *const HewString, b: *const HewString) -> i32 {
    // SAFETY: both arguments satisfy the managed-handle contract.
    i32::from(unsafe { string_as_bytes(a) } == unsafe { string_as_bytes(b) })
}

/// Hash a managed string's complete UTF-8 byte range, starting from `state`.
///
/// This is the hash twin of [`hew_string_equals`], including bytes after an
/// embedded NUL. A null handle hashes like the empty byte range.
///
/// # Safety
///
/// `s` must be null or a live managed string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_string_hash(state: u64, s: *const HewString) -> u64 {
    // SAFETY: the caller supplies a live managed string handle.
    hash_bytes(state, unsafe { string_as_bytes(s) })
}

/// Split a string by `delim` into a `HewVec` of strings. Caller must free
/// the returned vec with [`crate::vec::hew_vec_free`].
///
/// # Safety
///
/// Both arguments must be null or live managed string handles.
#[no_mangle]
pub unsafe extern "C" fn hew_string_split(
    s: *const HewString,
    delim: *const HewString,
) -> *mut crate::vec::HewVec {
    const STACK_DELIMS: usize = 32;

    // SAFETY: both arguments are live managed handles; null is empty.
    let (bytes, sep_bytes, is_ascii) = unsafe {
        (
            string_as_bytes(s),
            string_as_bytes(delim),
            string_is_ascii(s),
        )
    };
    let alloc_piece = |piece: &[u8]| -> *mut HewString {
        if is_ascii {
            // SAFETY: every slice of an ASCII string is pure ASCII.
            unsafe { string_from_ascii_unchecked(piece) }
        } else {
            // SAFETY: callers only slice at valid UTF-8 boundaries of `bytes`.
            unsafe { string_alloc_utf8_unchecked(piece.as_ptr(), piece.len()) }
        }
    };

    if sep_bytes.is_empty() {
        if is_ascii {
            // SAFETY: initializes all `bytes.len()` slots with single-byte ASCII handles.
            return unsafe {
                crate::vec::vec_new_str_with_slots(bytes.len(), |slots| {
                    for (slot, &b) in slots.iter_mut().zip(bytes) {
                        slot.write(string_from_ascii_unchecked(&[b]));
                    }
                })
            };
        }
        // SAFETY: `s` is a live managed handle with valid UTF-8 and known scalar count.
        let (text, count) = unsafe { (string_as_str(s), string_scalar_len(s)) };
        // SAFETY: initializes all `count` slots with one scalar handle each.
        return unsafe {
            crate::vec::vec_new_str_with_slots(count, |slots| {
                for (slot, ch) in slots.iter_mut().zip(text.chars()) {
                    let mut buf = [0_u8; 4];
                    slot.write(string_from_str(ch.encode_utf8(&mut buf)));
                }
            })
        };
    }

    if let [byte] = *sep_bytes {
        // Scan once: collect delimiter positions on the stack, spilling to a
        // Vec only when a string contains more than STACK_DELIMS separators.
        // Because `byte` is a 1-byte UTF-8 string (< 0x80), every match index
        // and `pos + 1` is guaranteed to be a UTF-8 scalar boundary.
        let mut stack = [core::mem::MaybeUninit::<usize>::uninit(); STACK_DELIMS];
        let mut stack_len = 0usize;
        let mut overflow: Option<Vec<usize>> = None;
        for pos in memchr::memchr_iter(byte, bytes) {
            if let Some(vec) = overflow.as_mut() {
                vec.push(pos);
            } else if stack_len < STACK_DELIMS {
                stack[stack_len].write(pos);
                stack_len += 1;
            } else {
                let mut vec = Vec::with_capacity(STACK_DELIMS * 2);
                // SAFETY: all `STACK_DELIMS` entries were initialized before spilling.
                let initialized = unsafe {
                    core::slice::from_raw_parts(stack.as_ptr().cast::<usize>(), STACK_DELIMS)
                };
                vec.extend_from_slice(initialized);
                vec.push(pos);
                overflow = Some(vec);
            }
        }
        // SAFETY: `stack[..stack_len]` was initialized in order above.
        let stack_positions =
            unsafe { core::slice::from_raw_parts(stack.as_ptr().cast::<usize>(), stack_len) };
        let positions: &[usize] = overflow.as_deref().unwrap_or(stack_positions);
        // SAFETY: initializes all `positions.len() + 1` slots with owned pieces.
        return unsafe {
            crate::vec::vec_new_str_with_slots(positions.len() + 1, |slots| {
                let mut start = 0usize;
                for (slot, &pos) in slots.iter_mut().zip(positions) {
                    slot.write(alloc_piece(&bytes[start..pos]));
                    start = pos + 1;
                }
                slots[positions.len()].write(alloc_piece(&bytes[start..]));
            })
        };
    }

    // SAFETY: both handles are valid UTF-8.
    let (text, separator) = unsafe { (string_as_str(s), string_as_str(delim)) };
    // Counting first gives the result the exact capacity that `#[max_heap]`
    // charges, as for every other separator.
    // SAFETY: `split` yields the same pieces both times, one for each slot.
    unsafe {
        crate::vec::vec_new_str_with_slots(text.split(separator).count(), |slots| {
            for (slot, part) in slots.iter_mut().zip(text.split(separator)) {
                slot.write(alloc_piece(part.as_bytes()));
            }
        })
    }
}

/// Split a string into lines (on `\n`), stripping `\r`. A final newline ends the
/// last line, and an empty string has no lines. Returns a `HewVec` of strings.
/// Caller must free the returned vec with [`crate::vec::hew_vec_free`].
///
/// # Safety
///
/// `s` must be null or a live managed string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_string_lines(s: *const HewString) -> *mut crate::vec::HewVec {
    // SAFETY: `s` is a live managed handle; null is empty.
    let lines = unsafe { string_as_str(s) }.split_terminator('\n');
    // SAFETY: the clone yields the same lines, one for each slot.
    unsafe {
        crate::vec::vec_new_str_with_slots(lines.clone().count(), |slots| {
            for (slot, line) in slots.iter_mut().zip(lines) {
                slot.write(string_from_str(line.strip_suffix('\r').unwrap_or(line)));
            }
        })
    }
}

/// Join a `Vec<String>` into a single string with `sep` between elements.
/// An empty vector joins to the empty string. Caller must free the result
/// with `hew_string_drop`.
///
/// # Safety
///
/// `v` must be a valid `HewVec` of managed string handles. `sep` must be null
/// or a live managed string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_join_str(
    v: *mut crate::vec::HewVec,
    sep: *const HewString,
) -> *mut HewString {
    cabi_guard!(v.is_null(), core::ptr::null_mut());
    // SAFETY: `v` is a live string `HewVec` and `sep` is null or a live managed handle.
    unsafe {
        let parts = crate::vec::vec_as_str_slice(v);
        let joined = string_join(parts, sep);
        // One part joins to itself when its storage can be shared.
        if let [only] = parts {
            if !joined.is_null()
                && joined.cast_const() == *only
                && !hew_cabi::string::string_is_immortal(joined)
            {
                crate::observe::record_string_retain();
            }
        }
        joined
    }
}

/// Convert a managed string to Unicode lowercase. The caller owns the result.
///
/// # Safety
///
/// `s` must be null or a live managed string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_string_to_lowercase(s: *const HewString) -> *mut HewString {
    // SAFETY: the caller supplies a live managed string handle.
    string_from_str(&unsafe { string_as_str(s) }.to_lowercase())
}

/// Convert a managed string to Unicode uppercase. The caller owns the result.
///
/// # Safety
///
/// `s` must be null or a live managed string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_string_to_uppercase(s: *const HewString) -> *mut HewString {
    // SAFETY: the caller supplies a live managed string handle.
    string_from_str(&unsafe { string_as_str(s) }.to_uppercase())
}

/// Return the Unicode scalar at codepoint offset `idx`, or -1 if out of bounds.
///
/// # Safety
///
/// `s` must be null or a live managed string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_string_get(s: *const HewString, idx: i64) -> i32 {
    if idx < 0 {
        return -1;
    }
    let Ok(idx) = usize::try_from(idx) else {
        return -1;
    };
    // SAFETY: `s` is a live managed handle; null is empty.
    unsafe { string_scalar_at(s, idx) }.map_or(-1, |ch| ch as i32)
}

/// Whether an append leaves the receiver as it is, or replaces an empty one
/// with a shared handle. Neither copies text into new storage.
fn appends_nothing_owned(value: *const HewString, added: &[u8]) -> bool {
    added.is_empty() || (value.is_null() && hew_cabi::string::string_shared(added).is_some())
}

/// Record UTF-8 bytes copied by appending `added` bytes to `value`, including
/// the existing prefix whenever storage must grow or detach.
///
/// # Safety
/// `value` must be null or a live managed string handle.
unsafe fn record_string_append_copy(value: *const HewString, added: &[u8]) {
    if appends_nothing_owned(value, added) {
        return;
    }
    if crate::observe::observe_hot_tier_enabled() {
        // SAFETY: `value` is null or a live managed handle.
        let (capacity, unique) =
            unsafe { hew_cabi::string::string_append_plan(value, added.len()) }
                .unwrap_or_else(|| std::process::abort());
        // SAFETY: `value` is null or a live managed handle.
        let prefix =
            if !unique || capacity != unsafe { hew_cabi::string::string_payload_capacity(value) } {
                // SAFETY: `value` is null or a live managed handle.
                unsafe { hew_cabi::string::string_as_bytes(value) }.len()
            } else {
                0
            };
        crate::observe::record_string_copy(prefix + added.len());
    }
}

/// Append a borrowed suffix, consuming and returning the receiver owner.
///
/// # Safety
/// `s` is an owned live handle; `suffix` is a borrowed live handle. Null is empty.
#[no_mangle]
pub unsafe extern "C" fn hew_string_append(
    s: *mut HewString,
    suffix: *const HewString,
) -> *mut HewString {
    // SAFETY: the caller transfers the receiver and borrows the suffix.
    unsafe {
        let added = hew_cabi::string::string_as_bytes(suffix);
        record_string_append_copy(s, added);
        string_append(s, suffix)
    }
}

#[inline]
fn encode_scalar_or_abort(scalar: u32, buf: &mut [u8; 4]) -> &[u8] {
    if scalar < 0x80 {
        #[expect(clippy::cast_possible_truncation, reason = "guarded by scalar < 0x80")]
        {
            buf[0] = scalar as u8;
        }
        &buf[..1]
    } else {
        let ch = char::from_u32(scalar).unwrap_or_else(|| std::process::abort());
        ch.encode_utf8(buf).as_bytes()
    }
}

/// Append a Unicode scalar, consuming and returning the receiver owner.
///
/// # Safety
/// `s` is an owned live handle; `scalar` is a valid Unicode scalar. Null is empty.
#[no_mangle]
pub unsafe extern "C" fn hew_string_push(s: *mut HewString, scalar: u32) -> *mut HewString {
    if s.is_null() && scalar < 0x80 {
        #[expect(clippy::cast_possible_truncation, reason = "guarded by scalar < 0x80")]
        let byte = scalar as u8;
        // SAFETY: a single ASCII byte is valid UTF-8 and returns an immortal handle.
        return unsafe { hew_cabi::string::string_from_ascii_unchecked(&[byte]) };
    }
    let mut buf = [0u8; 4];
    let encoded = encode_scalar_or_abort(scalar, &mut buf);
    // SAFETY: the caller transfers the receiver owner.
    unsafe {
        if hew_cabi::string::string_try_push_bytes_in_place(s, encoded) {
            if crate::observe::observe_hot_tier_enabled() {
                crate::observe::record_string_copy(encoded.len());
            }
            return s;
        }
        if crate::observe::observe_hot_tier_enabled() {
            record_string_append_copy(s, encoded);
        }
        hew_cabi::string::string_push_bytes(s, encoded)
    }
}

#[inline]
unsafe fn prepare_string_append(
    value: *mut HewString,
    added: &[u8],
) -> Result<Option<crate::owned_value_budget::BackingChange>, i32> {
    use crate::owned_value_budget::{current_owner, ManagedStorage};
    let Some(owner) = current_owner() else {
        return Ok(None);
    };
    if appends_nothing_owned(value, added) {
        return Ok(None);
    }
    // SAFETY: the checked caller retains its immutable input until reservation.
    let (capacity, unique) = unsafe { hew_cabi::string::string_append_plan(value, added.len()) }
        .ok_or(hew_cabi::managed::HEAP_EXCEEDED)?;
    // An immortal literal owns no heap storage, so the append charges only
    // its fresh copy.
    // SAFETY: the same original handle remains initialized.
    let old = if value.is_null() || unsafe { hew_cabi::string::string_is_immortal(value) } {
        None
    } else {
        Some(ManagedStorage {
            identity: value as usize,
            // SAFETY: the same original handle remains initialized.
            bytes: unsafe { hew_cabi::string::string_payload_capacity(value) } as u64,
        })
    };
    owner
        .prepare_backing_change(old, capacity as u64, unique)
        .map(Some)
        .map_err(|_| hew_cabi::managed::HEAP_EXCEEDED)
}

/// Append only after canonical capacity acquisition succeeds.
/// # Safety
/// Input handles and status are live; refusal leaves the receiver owned by caller.
#[no_mangle]
pub unsafe extern "C" fn hew_string_append_checked(
    value: *mut HewString,
    suffix: *const HewString,
    out_status: *mut i32,
) -> *mut HewString {
    cabi_guard!(out_status.is_null(), core::ptr::null_mut());
    // SAFETY: the caller lends both handles throughout the checked boundary.
    unsafe {
        out_status.write(0);
        let added = hew_cabi::string::string_as_bytes(suffix);
        let permit = match prepare_string_append(value, added) {
            Ok(permit) => permit,
            Err(status) => {
                out_status.write(status);
                return core::ptr::null_mut();
            }
        };
        record_string_append_copy(value, added);
        let result = string_append(value, suffix);
        if let Some(permit) = permit {
            permit.commit(result as usize);
        }
        result
    }
}

/// Push only after canonical UTF-8 capacity acquisition succeeds.
/// # Safety
/// Receiver and status are live, and `scalar` is a valid Unicode scalar.
#[no_mangle]
pub unsafe extern "C" fn hew_string_push_checked(
    value: *mut HewString,
    scalar: u32,
    out_status: *mut i32,
) -> *mut HewString {
    cabi_guard!(out_status.is_null(), core::ptr::null_mut());
    // SAFETY: the caller transfers the receiver and lends the status.
    unsafe {
        out_status.write(0);
        if value.is_null() && scalar < 0x80 {
            #[expect(clippy::cast_possible_truncation, reason = "guarded by scalar < 0x80")]
            let byte = scalar as u8;
            return hew_cabi::string::string_from_ascii_unchecked(&[byte]);
        }
        let mut buf = [0u8; 4];
        let encoded = encode_scalar_or_abort(scalar, &mut buf);
        // Unique in-place push keeps the exact same allocation identity and
        // payload capacity, so the actor's heap ledger does not change.
        if hew_cabi::string::string_try_push_bytes_in_place(value, encoded) {
            if crate::observe::observe_hot_tier_enabled() {
                crate::observe::record_string_copy(encoded.len());
            }
            return value;
        }
        let permit = if crate::owned_value_budget::current_owner().is_some() {
            match prepare_string_append(value, encoded) {
                Ok(permit) => permit,
                Err(status) => {
                    out_status.write(status);
                    return core::ptr::null_mut();
                }
            }
        } else {
            None
        };
        if crate::observe::observe_hot_tier_enabled() {
            record_string_append_copy(value, encoded);
        }
        let result = hew_cabi::string::string_push_bytes(value, encoded);
        if let Some(permit) = permit {
            permit.commit(result as usize);
        }
        result
    }
}

/// Append `text` only after canonical capacity acquisition succeeds. A
/// refusal writes its status and leaves the receiver owned by the caller.
unsafe fn append_text_checked(
    value: *mut HewString,
    text: &str,
    out_status: *mut i32,
) -> *mut HewString {
    cabi_guard!(out_status.is_null(), core::ptr::null_mut());
    // SAFETY: the original receiver stays initialized until reservation commits.
    unsafe {
        out_status.write(0);
        let permit = match prepare_string_append(value, text.as_bytes()) {
            Ok(permit) => permit,
            Err(status) => {
                out_status.write(status);
                return core::ptr::null_mut();
            }
        };
        record_string_append_copy(value, text.as_bytes());
        let result = hew_cabi::string::string_append_str(value, text);
        if let Some(permit) = permit {
            permit.commit(result as usize);
        }
        result
    }
}

/// Append a decimal signed integer to an interpolation accumulator.
/// # Safety
/// The receiver is owned by the caller and the status is writable.
#[no_mangle]
pub unsafe extern "C" fn hew_string_append_i64_checked(
    value: *mut HewString,
    number: i64,
    out_status: *mut i32,
) -> *mut HewString {
    cabi_guard!(out_status.is_null(), core::ptr::null_mut());
    let mut buf = [0u8; 20];
    let bytes = fmt_decimal_i64(number, &mut buf);
    // SAFETY: the caller transfers the receiver and lends the status.
    unsafe { append_text_checked(value, str::from_utf8_unchecked(bytes), out_status) }
}

/// Append a decimal unsigned integer to an interpolation accumulator.
/// # Safety
/// The receiver is owned by the caller and the status is writable.
#[no_mangle]
pub unsafe extern "C" fn hew_string_append_u64_checked(
    value: *mut HewString,
    number: u64,
    out_status: *mut i32,
) -> *mut HewString {
    cabi_guard!(out_status.is_null(), core::ptr::null_mut());
    let mut buf = [0u8; 20];
    let bytes = fmt_decimal_u64(number, &mut buf);
    // SAFETY: the caller transfers the receiver and lends the status.
    unsafe { append_text_checked(value, str::from_utf8_unchecked(bytes), out_status) }
}

/// Append a float, rendered as `hew_float_to_string` renders it.
/// # Safety
/// The receiver is owned by the caller and the status is writable.
#[no_mangle]
pub unsafe extern "C" fn hew_string_append_f64_checked(
    value: *mut HewString,
    number: f64,
    out_status: *mut i32,
) -> *mut HewString {
    cabi_guard!(out_status.is_null(), core::ptr::null_mut());
    let text = crate::print::render_f64(number);
    // SAFETY: the caller transfers the receiver and lends the status.
    unsafe { append_text_checked(value, text.as_str(), out_status) }
}

/// Append `true` or `false`.
/// # Safety
/// The receiver is owned by the caller and the status is writable.
#[no_mangle]
pub unsafe extern "C" fn hew_string_append_bool_checked(
    value: *mut HewString,
    flag: u8,
    out_status: *mut i32,
) -> *mut HewString {
    cabi_guard!(out_status.is_null(), core::ptr::null_mut());
    let text = if flag == 0 { "false" } else { "true" };
    // SAFETY: the caller transfers the receiver and lends the status.
    unsafe { append_text_checked(value, text, out_status) }
}

/// Append a compiler literal segment without materializing it.
/// # Safety
/// The receiver is owned by the caller, the status is writable and `data`
/// holds `len` readable UTF-8 bytes.
#[no_mangle]
pub unsafe extern "C" fn hew_string_append_literal_checked(
    value: *mut HewString,
    data: *const u8,
    len: u32,
    out_status: *mut i32,
) -> *mut HewString {
    cabi_guard!(out_status.is_null(), core::ptr::null_mut());
    let text = if len == 0 || data.is_null() {
        ""
    } else {
        // SAFETY: compiler literals are valid UTF-8 and readable for their length.
        unsafe { std::str::from_utf8_unchecked(std::slice::from_raw_parts(data, len as usize)) }
    };
    // SAFETY: the caller transfers the receiver and lends the status.
    unsafe { append_text_checked(value, text, out_status) }
}

/// Consume the string's semantic owner and return the canonical empty handle.
/// # Safety
/// The caller transfers one initialized, accounted source string.
#[no_mangle]
pub unsafe extern "C" fn hew_string_clear_managed(value: *mut HewString) -> *mut HewString {
    // SAFETY: clear ends the same source ownership obligation as ordinary drop.
    unsafe { hew_string_drop_managed(value) };
    core::ptr::null_mut()
}

/// Clear a string, consuming its owner and returning the canonical empty value.
///
/// # Safety
/// `s` is an owned live handle or null.
#[no_mangle]
pub unsafe extern "C" fn hew_string_clear(s: *mut HewString) -> *mut HewString {
    // SAFETY: the caller transfers one owner.
    unsafe { string_release(s) };
    std::ptr::null_mut()
}

/// Find a suffix occurrence at or after a scalar offset; return -1 on a miss.
///
/// # Safety
/// Both handles are live borrowed strings or null.
#[no_mangle]
pub unsafe extern "C" fn hew_string_find_from(
    s: *const HewString,
    needle: *const HewString,
    start: i64,
) -> i64 {
    let Ok(start) = usize::try_from(start) else {
        return -1;
    };
    // SAFETY: both handles are live borrowed strings; null is empty.
    unsafe {
        let Some(byte_start) = string_scalar_byte_offset(s, start) else {
            return -1;
        };
        let text = &string_as_bytes(s)[byte_start..];
        let Some(found) = find_bytes(text, string_as_bytes(needle)) else {
            return -1;
        };
        string_byte_scalar_offset(s, byte_start + found)
            .and_then(|offset| i64::try_from(offset).ok())
            .unwrap_or(-1)
    }
}

/// Repeat a string `count` times. Caller must free the result with `hew_string_drop`.
/// A count of zero or less is the empty string; a result that cannot be
/// allocated aborts, as every infallible stable producer does.
///
/// # Safety
///
/// `s` must be null or a live managed string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_string_repeat(s: *const HewString, count: i64) -> *mut HewString {
    if count <= 0 {
        return core::ptr::null_mut();
    }
    // A count past the address space, as on wasm32, fits only empty text.
    let count = usize::try_from(count).unwrap_or(usize::MAX);
    // SAFETY: `s` is null or a live managed handle.
    unsafe { hew_cabi::string::string_try_repeat(s, count) }
        .unwrap_or_else(|| std::process::abort())
}

/// Whether the running code's account has room for `len` bytes of new text.
/// Text of one byte is one ASCII character, which is shared and free.
fn new_text_fits(len: usize) -> bool {
    len <= 1
        || crate::owned_value_budget::current_owner()
            .is_none_or(|owner| owner.reserve_new(len as u64).is_ok())
}

/// Compiler-facing `string.repeat`. A length that does not fit in memory, or
/// in a bounded actor's budget, sets `out_status` to `HEAP_EXCEEDED` and
/// returns null before anything is allocated, so the caller faults instead of
/// the process aborting. The caller charges an accepted result.
///
/// # Safety
///
/// `s` must be null or a live managed string handle, and `out_status` writable.
#[no_mangle]
pub unsafe extern "C" fn hew_string_repeat_checked(
    s: *const HewString,
    count: i64,
    out_status: *mut i32,
) -> *mut HewString {
    cabi_guard!(out_status.is_null(), core::ptr::null_mut());
    // SAFETY: the caller lends a writable status.
    unsafe { out_status.write(0) };
    if count <= 0 {
        return core::ptr::null_mut();
    }
    // A count past the address space, as on wasm32, cannot fit either.
    let count = usize::try_from(count).unwrap_or(usize::MAX);
    // SAFETY: `s` is null or a live managed handle.
    let admitted =
        unsafe { hew_cabi::string::string_repeat_len(s, count) }.is_some_and(new_text_fits);
    let repeated = if admitted {
        // SAFETY: `s` is null or a live managed handle.
        unsafe { hew_cabi::string::string_try_repeat(s, count) }
    } else {
        None
    };
    repeated.unwrap_or_else(|| {
        // SAFETY: the caller lends a writable status.
        unsafe { out_status.write(hew_cabi::managed::HEAP_EXCEEDED) };
        core::ptr::null_mut()
    })
}

/// Compiler-facing `string.pad_left` and `string.pad_right`: `s` padded with
/// `pad` to `width` scalars in one write, so a bounded actor pays only for
/// the result. A value already that wide is shared as it is. A length that
/// does not fit in memory, or in a bounded actor's budget, sets `out_status`
/// to `HEAP_EXCEEDED` and returns null before anything is allocated. The
/// caller charges an accepted result.
///
/// # Safety
///
/// `s` must be null or a live managed string handle, `pad` a Unicode scalar,
/// and `out_status` writable.
#[no_mangle]
pub unsafe extern "C" fn hew_string_pad_checked(
    s: *const HewString,
    width: i64,
    pad: u32,
    left: bool,
    out_status: *mut i32,
) -> *mut HewString {
    cabi_guard!(out_status.is_null(), core::ptr::null_mut());
    // SAFETY: the caller lends a writable status.
    unsafe { out_status.write(0) };
    let pad = char::from_u32(pad).unwrap_or_else(|| std::process::abort());
    // A width past the address space, as on wasm32, cannot fit either.
    let width = usize::try_from(width.max(0)).unwrap_or(usize::MAX);
    // SAFETY: `s` is null or a live managed handle.
    if unsafe { hew_cabi::string::string_scalar_len(s) } >= width {
        // SAFETY: as above.
        return unsafe { share_string(s) };
    }
    // SAFETY: `s` is null or a live managed handle.
    let admitted =
        unsafe { hew_cabi::string::string_pad_len(s, width, pad) }.is_some_and(new_text_fits);
    let padded = if admitted {
        // SAFETY: `s` is null or a live managed handle narrower than `width`.
        unsafe { hew_cabi::string::string_try_pad(s, width, pad, left) }
    } else {
        None
    };
    padded.unwrap_or_else(|| {
        // SAFETY: the caller lends a writable status.
        unsafe { out_status.write(hew_cabi::managed::HEAP_EXCEEDED) };
        core::ptr::null_mut()
    })
}

/// Release one owner of a string. `String` is refcounted: this decrements
/// the refcount and frees the allocation only when the last owner drops it.
/// Null is the canonical empty value and is a no-op.
///
/// # Safety
///
/// `s` must be null or one owned handle returned by the managed string
/// allocator. Foreign or interior pointers are never accepted.
#[no_mangle]
pub unsafe extern "C" fn hew_string_drop(s: *mut HewString) {
    // SAFETY: the caller transfers one managed owner; null is canonical empty.
    unsafe { string_release(s) };
}

/// Release a compiler-owned language string and its account edge.
/// # Safety
/// `s` is an initialized owned string charged to the current incarnation.
#[no_mangle]
pub unsafe extern "C" fn hew_string_drop_managed(s: *mut HewString) {
    if s.is_null() {
        return;
    }
    let owner = crate::owned_value_budget::current_owner();
    // SAFETY: forwarded from this function's contract.
    unsafe { release_owned(s, owner.as_ref()) };
}

/// Release a language string charged to `owner`, the current account.
///
/// # Safety
/// As [`hew_string_drop_managed`].
#[inline]
pub(crate) unsafe fn release_owned(
    s: *mut HewString,
    owner: Option<&crate::owned_value_budget::ValueOwner>,
) {
    if let Some(owner) = owner {
        // SAFETY: the caller transfers a live string; an immortal one is
        // uncharged.
        if !s.is_null() && !unsafe { hew_cabi::string::string_is_immortal(s) } {
            // SAFETY: the source owner retains this exact string backing.
            let bytes = unsafe { hew_cabi::string::string_payload_capacity(s) } as u64;
            owner.release_backing(s.cast(), bytes);
        }
    }
    // SAFETY: the semantic release transfers this one native reference.
    unsafe { string_release(s) };
}

/// Add an owner of `s` and count it.
///
/// # Safety
///
/// `s` must be null or a live managed string handle.
unsafe fn share_string(s: *const HewString) -> *mut HewString {
    // SAFETY: the caller supplies a live managed handle.
    if !s.is_null() && !unsafe { hew_cabi::string::string_is_immortal(s) } {
        crate::observe::record_string_retain();
    }
    // SAFETY: as above.
    unsafe { string_retain(s) }
}

/// Retain (share) a string. `String` is immutable-shareable, so cloning is a
/// refcount bump that returns the same opaque handle — both owners alias one
/// buffer (the copy-on-write win). The result must still be released with
/// [`hew_string_drop`], which decrements the refcount and frees only when the
/// last owner drops it.
///
/// # Safety
///
/// `s` must be null or a live managed string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_string_clone(s: *const HewString) -> *mut HewString {
    // SAFETY: the caller borrows a live managed value; null is canonical empty.
    unsafe { share_string(s) }
}

// ---------------------------------------------------------------------------
// UTF-8 aware string operations
// ---------------------------------------------------------------------------

/// Return the UTF-8 byte length of a managed string.
///
/// This differs from [`hew_string_length`] for multibyte codepoints.
///
/// # Safety
///
/// `s` must be null or a live managed string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_string_byte_length(s: *const HewString) -> i64 {
    // SAFETY: the caller supplies a live managed string handle.
    let length = unsafe { string_as_bytes(s) }.len();
    i64::try_from(length).unwrap_or_else(|_| std::process::abort())
}

/// Returns 1 if all bytes are ASCII, 0 otherwise. Returns 1 for null (vacuous
/// truth).
///
/// # Safety
///
/// `s` must be null or a live managed string handle.
#[must_use]
pub unsafe extern "C" fn hew_string_is_ascii(s: *const HewString) -> i32 {
    // SAFETY: `s` is a live managed handle; null is empty.
    i32::from(unsafe { string_as_bytes(s) }.is_ascii())
}

/// Convert a string to a `bytes` value (the canonical by-value
/// [`crate::bytes::BytesTriple`] codegen materializes for a `bytes` return).
///
/// The string's complete byte range, including any embedded NUL, is copied into a fresh,
/// refcount-1 buffer the caller owns; the Hew drop spine releases it via
/// `hew_bytes_drop`. Returns an empty triple (`null` ptr, len 0) for null or
/// empty input. This is the `string -> bytes` analogue of
/// [`crate::bytes::hew_bytes_from_str`] and shares its construction/ownership.
///
/// # Safety
///
/// `s` must be null or a live managed string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_string_to_bytes(s: *const HewString) -> crate::bytes::BytesTriple {
    // SAFETY: the caller supplies a live managed string handle.
    let bytes = unsafe { string_as_bytes(s) };
    let len = u32::try_from(bytes.len()).unwrap_or_else(|_| std::process::abort());
    // SAFETY: `bytes` is readable for its exact checked length.
    unsafe { crate::bytes::hew_bytes_from_static(bytes.as_ptr(), len) }
}

/// Initialize an owned bytes result through the private physical calling ABI.
///
/// The input remains borrowed. The output owns a fresh copy of its UTF-8 bytes,
/// including any embedded NUL, and must be released with `hew_bytes_drop`.
/// Using output storage avoids target-specific C aggregate return conventions.
///
/// # Safety
///
/// `value` must be null or a live managed string handle. `out` must point to aligned,
/// writable, uninitialized storage distinct from the input allocation.
#[no_mangle]
pub unsafe extern "C" fn hew_string_to_bytes_owned(
    value: *const HewString,
    out: *mut crate::bytes::BytesTriple,
) {
    cabi_guard!(out.is_null());
    // SAFETY: the caller supplies a valid borrowed string and unique output
    // storage. The conversion transfers its sole result owner into that storage.
    unsafe { out.write(hew_string_to_bytes(value)) };
}

/// Return the selected scalar range as a fresh, non-null string, or null on invalid bounds.
///
/// # Safety
/// `s` is a live borrowed managed handle or null.
#[no_mangle]
pub unsafe extern "C" fn hew_string_get_range(
    s: *const HewString,
    start: i64,
    end: i64,
    inclusive: bool,
    open_end: bool,
) -> *mut HewString {
    // SAFETY: the caller supplies a live borrowed handle; null is empty.
    unsafe {
        let Some((start, end)) = string_range_offsets(s, start, end, inclusive, open_end) else {
            return std::ptr::null_mut();
        };
        string_from_str_nonnull(&string_as_str(s)[start..end])
    }
}

/// Copy a scalar range, returning null for the compiler's checked bounds-failure edge.
///
/// # Safety
/// `s` is a live borrowed managed handle or null. The caller must check the result.
#[no_mangle]
pub unsafe extern "C" fn hew_string_slice_range(
    s: *const HewString,
    start: i64,
    end: i64,
    inclusive: bool,
    open_end: bool,
) -> *mut HewString {
    // SAFETY: the same borrowed-string and nullable-result contract applies.
    unsafe { hew_string_get_range(s, start, end, inclusive, open_end) }
}

/// Test whether a borrowed scalar range starts with `prefix` without copying
/// the slice. Returns `1` on match, `0` on mismatch, or `-1` when the range is
/// out of bounds (matching `hew_string_slice_range`).
///
/// # Safety
/// `s` and `prefix` are live borrowed managed handles or null.
#[no_mangle]
pub unsafe extern "C" fn hew_string_slice_range_starts_with(
    s: *const HewString,
    start: i64,
    end: i64,
    inclusive: bool,
    open_end: bool,
    prefix: *const HewString,
) -> i32 {
    // SAFETY: both handles are live borrowed managed strings or null.
    unsafe {
        let Some((start, end)) = string_range_offsets(s, start, end, inclusive, open_end) else {
            return -1;
        };
        i32::from(string_as_bytes(s)[start..end].starts_with(string_as_bytes(prefix)))
    }
}

/// Test whether a borrowed scalar range equals `other` without copying the
/// slice. Returns `1` on match, `0` on mismatch, or `-1` when the range is out
/// of bounds (matching `hew_string_slice_range`).
///
/// # Safety
/// `s` and `other` are live borrowed managed handles or null.
#[no_mangle]
pub unsafe extern "C" fn hew_string_slice_range_equals(
    s: *const HewString,
    start: i64,
    end: i64,
    inclusive: bool,
    open_end: bool,
    other: *const HewString,
) -> i32 {
    // SAFETY: both handles are live borrowed managed strings or null.
    unsafe {
        let Some((start, end)) = string_range_offsets(s, start, end, inclusive, open_end) else {
            return -1;
        };
        i32::from(&string_as_bytes(s)[start..end] == string_as_bytes(other))
    }
}

unsafe fn string_range_offsets(
    s: *const HewString,
    start: i64,
    end: i64,
    inclusive: bool,
    open_end: bool,
) -> Option<(usize, usize)> {
    let start = usize::try_from(start).ok()?;
    let end = if open_end {
        // SAFETY: the caller holds a live managed owner.
        unsafe { string_scalar_len(s) }
    } else {
        let end = usize::try_from(end).ok()?;
        if inclusive {
            end.checked_add(1)?
        } else {
            end
        }
    };
    if start > end {
        return None;
    }
    // SAFETY: both offsets are validated by the indexed accessors.
    unsafe {
        Some((
            string_scalar_byte_offset(s, start)?,
            string_scalar_byte_offset(s, end)?,
        ))
    }
}

unsafe fn string_index_oob_trap(index: i64, len: Option<usize>) -> ! {
    // SAFETY: this is a terminal index bounds path.
    unsafe {
        let mut index_buf = [0u8; 20];
        write_stderr(b"PANIC: string[i] ");
        if let Some(len) = len {
            let mut len_buf = [0u8; 20];
            write_stderr(b"index ");
            write_stderr(fmt_decimal_i64(index, &mut index_buf));
            write_stderr(b" out of bounds (len ");
            write_stderr(fmt_decimal_usize(len, &mut len_buf));
            write_stderr(b")\n");
        } else {
            write_stderr(b"invalid index ");
            write_stderr(fmt_decimal_i64(index, &mut index_buf));
            write_stderr(b"\n");
        }
        runtime_bounds_trap(HEW_TRAP_INDEX_OUT_OF_BOUNDS);
    }
}

unsafe fn string_slice_oob_trap(start: i64, end: i64, len: Option<usize>) -> ! {
    // SAFETY: this is a terminal slice bounds path.
    unsafe {
        let mut start_buf = [0u8; 20];
        let mut end_buf = [0u8; 20];
        write_stderr(b"PANIC: string slice ");
        if let Some(len) = len {
            let mut len_buf = [0u8; 20];
            write_stderr(b"range ");
            write_stderr(fmt_decimal_i64(start, &mut start_buf));
            write_stderr(b"..");
            write_stderr(fmt_decimal_i64(end, &mut end_buf));
            write_stderr(b" out of bounds (len ");
            write_stderr(fmt_decimal_usize(len, &mut len_buf));
            write_stderr(b")\n");
        } else {
            write_stderr(b"invalid range ");
            write_stderr(fmt_decimal_i64(start, &mut start_buf));
            write_stderr(b"..");
            write_stderr(fmt_decimal_i64(end, &mut end_buf));
            write_stderr(b"\n");
        }
        runtime_bounds_trap(HEW_TRAP_INDEX_OUT_OF_BOUNDS);
    }
}

/// One compiler-generated step over an immutable string snapshot.
#[repr(C)]
#[derive(Debug, Clone, Copy)]
pub struct HewStringCursorStep {
    /// Unicode scalar at the input byte offset.
    pub scalar: u32,
    /// Byte offset immediately following the scalar.
    pub next_byte: i64,
}

/// Decode one scalar at a UTF-8 boundary. The compiler walks from byte zero to
/// the captured byte length. An invalid cursor returns (NUL, -1).
///
/// # Safety
/// `s` must be null or a live managed string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_string_cursor_step(
    s: *const HewString,
    offset: i64,
) -> HewStringCursorStep {
    // SAFETY: the caller keeps the immutable string live for this call.
    let text = unsafe { string_as_str(s) };
    let step = usize::try_from(offset).ok().and_then(|at| {
        let scalar = text.get(at..)?.chars().next()?;
        Some(HewStringCursorStep {
            scalar: u32::from(scalar),
            next_byte: i64::try_from(at + scalar.len_utf8()).ok()?,
        })
    });
    step.unwrap_or(HewStringCursorStep {
        scalar: 0,
        next_byte: -1,
    })
}

/// Decode the scalar immediately preceding the UTF-8 boundary `end_offset`,
/// returning `(scalar, start_byte)`. An invalid or empty cursor returns
/// `(NUL, -1)`.
///
/// # Safety
/// `s` must be null or a live managed string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_string_cursor_step_back(
    s: *const HewString,
    end_offset: i64,
) -> HewStringCursorStep {
    // SAFETY: the caller keeps the immutable string live for this call.
    let text = unsafe { string_as_str(s) };
    let step = usize::try_from(end_offset).ok().and_then(|end| {
        let scalar = text.get(..end)?.chars().next_back()?;
        Some(HewStringCursorStep {
            scalar: u32::from(scalar),
            next_byte: i64::try_from(end - scalar.len_utf8()).ok()?,
        })
    });
    step.unwrap_or(HewStringCursorStep {
        scalar: 0,
        next_byte: -1,
    })
}

/// Read the Unicode scalar at `index` in constant time.
/// Out-of-range indices fault; the compiler's normal path supplies its own
/// checked cleanup edge before calling this entry.
///
/// # Safety
/// `s` must be null or a live managed string handle.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_string_index(s: *const HewString, index: i64) -> i32 {
    let scalar = usize::try_from(index).ok().and_then(|index| {
        // SAFETY: the caller keeps the managed string live for this read.
        unsafe { string_scalar_at(s, index) }
    });
    if let Some(scalar) = scalar {
        return scalar as i32;
    }
    // SAFETY: the string is live, and this is the terminal bounds path.
    unsafe { string_index_oob_trap(index, Some(string_scalar_len(s))) }
}

/// Copy the scalar range `[start, end)` into a fresh managed string.
/// Endpoints take constant time; copying and indexing the result are linear
/// in the selected range's length.
///
/// # Safety
/// `s` must be null or a live managed string handle.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_string_slice_codepoints(
    s: *const HewString,
    start: i64,
    end: i64,
) -> *mut HewString {
    let bounds = usize::try_from(start)
        .ok()
        .zip(usize::try_from(end).ok())
        .filter(|(start, end)| start <= end)
        .and_then(|(start, end)| {
            // SAFETY: the caller keeps the string live for both boundary reads.
            unsafe { string_scalar_byte_offset(s, start).zip(string_scalar_byte_offset(s, end)) }
        });
    let Some((start_byte, end_byte)) = bounds else {
        // SAFETY: the string is live, and this is the terminal bounds path.
        unsafe { string_slice_oob_trap(start, end, Some(string_scalar_len(s))) }
    };
    // SAFETY: the checked boundaries enclose valid UTF-8 within the live owner.
    string_from_str(&unsafe { string_as_str(s) }[start_byte..end_byte])
}

/// Copy the scalar range from `start` to the end of `s`.
///
/// # Safety
/// `s` must be null or a live managed string handle.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_string_slice_codepoints_from(
    s: *const HewString,
    start: i64,
) -> *mut HewString {
    // SAFETY: the caller holds the same string throughout both operations.
    unsafe { hew_string_slice_codepoints(s, start, hew_string_length(s)) }
}

// ---------------------------------------------------------------------------
// Unicode scalar classification and conversion
// ---------------------------------------------------------------------------
//
// These functions operate on a Unicode scalar value (Unicode codepoint) passed
// as `i32`, matching the Hew `i64` ABI after Hew's widening cast. They back
// `unicode.is_upper`, `unicode.is_lower`, `unicode.is_space`, `unicode.is_digit`,
// `unicode.is_letter`, `unicode.is_alnum`, `unicode.to_upper`, `unicode.to_lower`.
//
// The `-1` input is used as an "invalid codepoint" sentinel by the Hew caller
// (e.g. from `char_at_utf8` returning -1 on OOB). All functions return
// `false`/original-codepoint for invalid inputs rather than panicking.

// Bitmasks of ASCII codepoints in Unicode General Category P* (Pc/Pd/Ps/Pe/Pi/Pf/Po).
// Verified exhaustively against `finl_unicode` for 0..128 in unit tests.
const ASCII_UNICODE_PUNCT_LO: u64 = 0x8c00_f7ee_0000_0000;
const ASCII_UNICODE_PUNCT_HI: u64 = 0x2800_0000_b800_0001;

/// Test whether the Unicode codepoint `cp` is an uppercase letter.
///
/// Returns `false` for invalid codepoints.
///
/// # Safety
///
/// Called from compiled Hew programs via C ABI. No preconditions.
#[expect(
    clippy::cast_sign_loss,
    reason = "negative cp reinterprets as a high u32 value that char::from_u32 rejects — \
              the sign-loss is the intentional invalid-codepoint guard"
)]
#[no_mangle]
pub unsafe extern "C" fn hew_char_is_upper(cp: i32) -> bool {
    let raw = cp as u32;
    if raw < 0x80 {
        return raw.wrapping_sub(u32::from(b'A')) <= 25;
    }
    char::from_u32(raw).is_some_and(char::is_uppercase)
}

/// Test whether the Unicode codepoint `cp` is a lowercase letter.
///
/// Returns `false` for invalid codepoints.
///
/// # Safety
///
/// Called from compiled Hew programs via C ABI. No preconditions.
#[expect(
    clippy::cast_sign_loss,
    reason = "negative cp reinterprets as a high u32 value that char::from_u32 rejects — \
              the sign-loss is the intentional invalid-codepoint guard"
)]
#[no_mangle]
pub unsafe extern "C" fn hew_char_is_lower(cp: i32) -> bool {
    let raw = cp as u32;
    if raw < 0x80 {
        return raw.wrapping_sub(u32::from(b'a')) <= 25;
    }
    char::from_u32(raw).is_some_and(char::is_lowercase)
}

/// Test whether the Unicode codepoint `cp` is a whitespace character.
///
/// Returns `false` for invalid codepoints.
///
/// # Safety
///
/// Called from compiled Hew programs via C ABI. No preconditions.
#[expect(
    clippy::cast_sign_loss,
    reason = "negative cp reinterprets as a high u32 value that char::from_u32 rejects — \
              the sign-loss is the intentional invalid-codepoint guard"
)]
#[no_mangle]
pub unsafe extern "C" fn hew_char_is_whitespace(cp: i32) -> bool {
    let raw = cp as u32;
    if raw < 0x80 {
        return raw == 0x20 || raw.wrapping_sub(0x09) <= 4;
    }
    char::from_u32(raw).is_some_and(char::is_whitespace)
}

/// Test whether the Unicode codepoint `cp` is a decimal digit (0–9).
///
/// Returns `false` for invalid codepoints.
///
/// # Safety
///
/// Called from compiled Hew programs via C ABI. No preconditions.
#[expect(
    clippy::cast_sign_loss,
    reason = "negative cp reinterprets as a high u32 value that char::from_u32 rejects — \
              the sign-loss is the intentional invalid-codepoint guard"
)]
#[no_mangle]
pub unsafe extern "C" fn hew_char_is_digit(cp: i32) -> bool {
    (cp as u32).wrapping_sub(u32::from(b'0')) <= 9
}

/// Test whether the Unicode codepoint `cp` is a Unicode letter (alphabetic).
///
/// Returns `false` for invalid codepoints.
///
/// # Safety
///
/// Called from compiled Hew programs via C ABI. No preconditions.
#[expect(
    clippy::cast_sign_loss,
    reason = "negative cp reinterprets as a high u32 value that char::from_u32 rejects — \
              the sign-loss is the intentional invalid-codepoint guard"
)]
#[no_mangle]
pub unsafe extern "C" fn hew_char_is_letter(cp: i32) -> bool {
    let raw = cp as u32;
    if raw < 0x80 {
        return (raw | 0x20).wrapping_sub(u32::from(b'a')) <= 25;
    }
    char::from_u32(raw).is_some_and(char::is_alphabetic)
}

/// Test whether the Unicode codepoint `cp` is a Unicode letter or decimal digit.
///
/// Returns `false` for invalid codepoints.
///
/// # Safety
///
/// Called from compiled Hew programs via C ABI. No preconditions.
#[expect(
    clippy::cast_sign_loss,
    reason = "negative cp reinterprets as a high u32 value that char::from_u32 rejects — \
              the sign-loss is the intentional invalid-codepoint guard"
)]
#[no_mangle]
pub unsafe extern "C" fn hew_char_is_alphanumeric(cp: i32) -> bool {
    let raw = cp as u32;
    if raw < 0x80 {
        return (raw | 0x20).wrapping_sub(u32::from(b'a')) <= 25
            || raw.wrapping_sub(u32::from(b'0')) <= 9;
    }
    char::from_u32(raw).is_some_and(|c| c.is_alphabetic() || c.is_ascii_digit())
}

/// Test whether the Unicode codepoint `cp` is Unicode punctuation.
///
/// "Punctuation" is the Unicode general category group `P*` — `Pc`, `Pd`,
/// `Ps`, `Pe`, `Pi`, `Pf`, and `Po` — as decided by the pinned Unicode tables
/// rather than by a hand-maintained range list. Returns `false` for invalid
/// codepoints (negative, surrogate, or above `U+10FFFF`).
///
/// # Safety
///
/// Called from compiled Hew programs via C ABI. No preconditions.
#[expect(
    clippy::cast_sign_loss,
    reason = "negative cp reinterprets as a high u32 value that char::from_u32 rejects — \
              the sign-loss is the intentional invalid-codepoint guard"
)]
#[no_mangle]
pub unsafe extern "C" fn hew_char_is_punctuation(cp: i32) -> bool {
    use finl_unicode::categories::CharacterCategories;
    let raw = cp as u32;
    if raw < 0x80 {
        let bit = if raw < 64 {
            (ASCII_UNICODE_PUNCT_LO >> raw) & 1
        } else {
            (ASCII_UNICODE_PUNCT_HI >> (raw - 64)) & 1
        };
        return bit != 0;
    }
    char::from_u32(raw).is_some_and(CharacterCategories::is_punctuation)
}

/// Convert the Unicode codepoint `cp` to its uppercase equivalent.
///
/// Returns the first codepoint in the Unicode to-uppercase mapping, which
/// covers the common case. Ligature decompositions (e.g. ß → SS) are not
/// represented; callers needing full title-case must use string-level
/// `to_uppercase()`.
///
/// Returns `cp` unchanged for codepoints with no uppercase mapping or for
/// invalid codepoints.
///
/// # Safety
///
/// Called from compiled Hew programs via C ABI. No preconditions.
#[expect(
    clippy::cast_sign_loss,
    reason = "negative cp reinterprets as a high u32 value that char::from_u32 rejects — \
              the sign-loss is the intentional invalid-codepoint guard"
)]
#[no_mangle]
pub unsafe extern "C" fn hew_char_to_upper(cp: i32) -> i32 {
    let raw = cp as u32;
    if raw < 0x80 {
        return if raw.wrapping_sub(u32::from(b'a')) <= 25 {
            cp - 32
        } else {
            cp
        };
    }
    let Some(ch) = char::from_u32(raw) else {
        return cp;
    };
    let mut mapping = ch.to_uppercase();
    match (mapping.next(), mapping.next()) {
        (Some(value), None) => value as i32,
        _ => cp,
    }
}

/// Convert the Unicode codepoint `cp` to its lowercase equivalent.
///
/// Returns the one-scalar mapping, or `cp` when the mapping expands.
/// Returns `cp` unchanged for codepoints with no lowercase mapping or for
/// invalid codepoints.
///
/// # Safety
///
/// Called from compiled Hew programs via C ABI. No preconditions.
#[expect(
    clippy::cast_sign_loss,
    reason = "negative cp reinterprets as a high u32 value that char::from_u32 rejects — \
              the sign-loss is the intentional invalid-codepoint guard"
)]
#[no_mangle]
pub unsafe extern "C" fn hew_char_to_lower(cp: i32) -> i32 {
    let raw = cp as u32;
    if raw < 0x80 {
        return if raw.wrapping_sub(u32::from(b'A')) <= 25 {
            cp + 32
        } else {
            cp
        };
    }
    let Some(ch) = char::from_u32(raw) else {
        return cp;
    };
    let mut mapping = ch.to_lowercase();
    match (mapping.next(), mapping.next()) {
        (Some(value), None) => value as i32,
        _ => cp,
    }
}

/// Test whether a Unicode scalar is an ASCII character.
#[no_mangle]
pub extern "C" fn hew_char_is_ascii(cp: u32) -> bool {
    cp <= 0x7f
}

/// Test whether a Unicode scalar is a control character.
#[no_mangle]
pub extern "C" fn hew_char_is_control(cp: u32) -> bool {
    if cp < 0x80 {
        return cp <= 0x1f || cp == 0x7f;
    }
    char::from_u32(cp).is_some_and(char::is_control)
}

/// Return the number of UTF-8 bytes encoding a Unicode scalar.
#[no_mangle]
pub extern "C" fn hew_char_len_utf8(cp: u32) -> i64 {
    if cp < 0x80 {
        return 1;
    }
    char::from_u32(cp).map_or(0, |value| i64::try_from(value.len_utf8()).unwrap_or(0))
}

/// Return an ASCII digit's value in radix 2 through 36, or -1.
#[no_mangle]
pub extern "C" fn hew_char_to_digit(cp: u32, radix: i64) -> i64 {
    let Ok(radix @ 2..=36) = u32::try_from(radix) else {
        return -1;
    };
    char::from_u32(cp)
        .and_then(|value| value.to_digit(radix))
        .map_or(-1, i64::from)
}

/// Validate an integer as a Unicode scalar, returning -1 on failure.
#[no_mangle]
pub extern "C" fn hew_char_from_i64(value: i64) -> i32 {
    u32::try_from(value)
        .ok()
        .and_then(char::from_u32)
        .map_or(-1, |value| value as i32)
}

/// Validate an unsigned integer as a Unicode scalar, returning -1 on failure.
#[no_mangle]
pub extern "C" fn hew_char_from_u64(value: u64) -> i32 {
    u32::try_from(value)
        .ok()
        .and_then(char::from_u32)
        .map_or(-1, |value| value as i32)
}

/// Convert a scalar to its one-scalar titlecase mapping.
///
/// # Safety
/// `cp` is a Unicode scalar value.
#[expect(
    clippy::cast_sign_loss,
    reason = "negative cp reinterprets as a high u32 value that fails the ASCII check \
              and falls through to hew_char_to_upper"
)]
#[no_mangle]
pub unsafe extern "C" fn hew_char_to_title(cp: i32) -> i32 {
    if (cp as u32) < 0x80 {
        return if (cp as u32).wrapping_sub(u32::from(b'a')) <= 25 {
            cp - 32
        } else {
            cp
        };
    }
    match cp {
        0x1c4..=0x1c6 => 0x1c5,
        0x1c7..=0x1c9 => 0x1c8,
        0x1ca..=0x1cc => 0x1cb,
        0x1f1..=0x1f3 => 0x1f2,
        0x10d0..=0x10fa | 0x10fd..=0x10ff => cp,
        0x1f80..=0x1f87 | 0x1f90..=0x1f97 | 0x1fa0..=0x1fa7 => cp + 8,
        0x1fb3 => 0x1fbc,
        0x1fc3 => 0x1fcc,
        0x1ff3 => 0x1ffc,
        _ => {
            // SAFETY: uppercase conversion accepts every codepoint.
            unsafe { hew_char_to_upper(cp) }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    struct ManagedString(*mut HewString);

    impl ManagedString {
        fn new(value: &str) -> Self {
            Self(string_from_str(value))
        }

        fn as_ptr(&self) -> *const HewString {
            self.0
        }
    }

    impl Drop for ManagedString {
        fn drop(&mut self) {
            // SAFETY: the fixture owns one managed string share.
            unsafe { string_release(self.0) };
        }
    }

    #[test]
    fn checked_repeat_refuses_an_unrepresentable_length() {
        let text = ManagedString::new("ab");
        let scalar = ManagedString::new("é✓");
        let empty = ManagedString::new("");
        let mut status = 0;
        // SAFETY: the fixtures stay live and `status` is writable.
        unsafe {
            for count in [i64::MAX, i64::MAX / 2 + 1] {
                let refused = hew_string_repeat_checked(text.as_ptr(), count, &raw mut status);
                assert!(refused.is_null());
                assert_eq!(status, hew_cabi::managed::HEAP_EXCEEDED, "{count}");
            }
            for (input, count, expected) in [
                (&text, 3, "ababab"),
                (&text, 0, ""),
                (&text, -1, ""),
                (&scalar, 2, "é✓é✓"),
                (&empty, i64::MAX, ""),
            ] {
                status = 7;
                let repeated = hew_string_repeat_checked(input.as_ptr(), count, &raw mut status);
                assert_eq!(status, 0);
                assert_eq!(string_scalar_len(repeated), expected.chars().count());
                assert_eq!(read_and_free(repeated), expected);
            }
        }
    }

    #[test]
    fn to_bytes_owned_output_survives_source_release() {
        let mut source = std::ptr::null_mut();
        let mut output = std::mem::MaybeUninit::<crate::bytes::BytesTriple>::uninit();
        // SAFETY: literal input is readable and both outputs are writable.
        unsafe {
            hew_string_literal_new(b"A\xc3\xa9".as_ptr(), 3, &raw mut source);
            hew_string_to_bytes_owned(source, output.as_mut_ptr());
            assert_eq!(string_as_bytes(source), b"A\xc3\xa9");
            hew_string_drop(source);
            let bytes = output.assume_init();
            assert_eq!(bytes.len, 3);
            assert_eq!(
                std::slice::from_raw_parts(bytes.ptr.add(bytes.offset as usize), 3),
                b"A\xc3\xa9"
            );
            crate::bytes::hew_bytes_drop(bytes.ptr);
        }
    }

    #[test]
    fn to_bytes_owned_empty_input_initializes_empty_output() {
        let mut output = std::mem::MaybeUninit::<crate::bytes::BytesTriple>::uninit();
        // SAFETY: null is canonical empty and output is writable.
        unsafe {
            hew_string_to_bytes_owned(core::ptr::null(), output.as_mut_ptr());
            let bytes = output.assume_init();
            assert_eq!(bytes.len, 0);
            assert_eq!(bytes.offset, 0);
            crate::bytes::hew_bytes_drop(bytes.ptr);
        }
    }

    #[test]
    fn literal_new_copies_exact_bytes_into_managed_owner() {
        let mut source = *b"hello!";
        let mut output = std::ptr::null_mut();
        // SAFETY: source has five readable bytes and output is writable.
        unsafe { hew_string_literal_new(source.as_ptr(), 5, &raw mut output) };
        assert!(!output.is_null());
        source[0] = b'j';
        // SAFETY: output is a live managed string; cloning retains an owner.
        unsafe {
            let copy = hew_string_clone(output);
            hew_string_drop(output);
            assert_eq!(string_as_bytes(copy), b"hello");
            hew_string_drop(copy);
        }
        assert_eq!(source, *b"jello!");
    }

    #[test]
    fn literal_new_empty_input_initializes_managed_empty_string() {
        let mut output = std::ptr::null_mut();
        // SAFETY: zero length permits null input; output is writable.
        unsafe { hew_string_literal_new(std::ptr::null(), 0, &raw mut output) };
        assert!(output.is_null());
    }

    unsafe fn read_and_free(ptr: *mut HewString) -> String {
        // SAFETY: ptr is a live managed string owner.
        let s = unsafe { string_as_str(ptr) }.to_owned();
        // SAFETY: release the sole result owner.
        unsafe { string_release(ptr) };
        s
    }

    #[test]
    fn string_slice_ascii_fresh_alloc() {
        // Drop-safety: the returned pointer must be a fresh allocation,
        // disjoint from the input. We free the input first, then read
        // the slice — if the slice borrowed from the input this would
        // be use-after-free.
        let input = string_from_str("hello");
        // SAFETY: input is a live managed string.
        let slice = unsafe { hew_string_slice_codepoints(input, 1, 4) };
        assert!(!slice.is_null());
        assert_ne!(slice as usize, input as usize);
        // SAFETY: release the input before proving the owned slice survives.
        unsafe { string_release(input) };
        // SAFETY: `slice` is the independent owner returned above.
        assert_eq!(unsafe { read_and_free(slice) }, "ell");
    }

    // Subprocess-spawning abort tests (mirrors the pattern in bytes.rs).
    // Each parent test spawns the in-process helper `string_abort_helper`
    // with the case name in HEW_STRING_ABORT_CASE; the helper triggers
    // the matching `libc::abort()`-on-OOB path. Parent asserts child
    // exited non-zero.

    #[cfg(not(target_arch = "wasm32"))]
    #[cfg_attr(
        miri,
        ignore = "spawns a subprocess to observe abort(); Miri cannot posix_spawn"
    )]
    #[test]
    fn string_index_oob_aborts() {
        run_aborting_subprocess("string_index_oob_aborts");
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[cfg_attr(
        miri,
        ignore = "spawns a subprocess to observe abort(); Miri cannot posix_spawn"
    )]
    #[test]
    fn string_index_negative_aborts() {
        run_aborting_subprocess("string_index_negative_aborts");
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[cfg_attr(
        miri,
        ignore = "spawns a subprocess to observe abort(); Miri cannot posix_spawn"
    )]
    #[test]
    fn string_index_null_aborts() {
        run_aborting_subprocess("string_index_null_aborts");
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[cfg_attr(
        miri,
        ignore = "spawns a subprocess to observe abort(); Miri cannot posix_spawn"
    )]
    #[test]
    fn string_slice_oob_aborts() {
        run_aborting_subprocess("string_slice_oob_aborts");
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[cfg_attr(
        miri,
        ignore = "spawns a subprocess to observe abort(); Miri cannot posix_spawn"
    )]
    #[test]
    fn string_slice_inverted_aborts() {
        run_aborting_subprocess("string_slice_inverted_aborts");
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[cfg_attr(
        miri,
        ignore = "spawns a subprocess to observe abort(); Miri cannot posix_spawn"
    )]
    #[test]
    fn string_slice_negative_aborts() {
        run_aborting_subprocess("string_slice_negative_aborts");
    }

    #[cfg(not(target_arch = "wasm32"))]
    fn run_aborting_subprocess(case: &str) {
        let exe = std::env::current_exe().expect("current_exe");
        let status = std::process::Command::new(exe)
            .args([
                "--quiet",
                "--exact",
                "--nocapture",
                "string::tests::string_abort_helper",
            ])
            .env("HEW_STRING_ABORT_CASE", case)
            .stderr(std::process::Stdio::null())
            .stdout(std::process::Stdio::null())
            .status()
            .expect("spawn");
        assert!(!status.success(), "child did not abort");
    }

    #[test]
    fn string_abort_helper() {
        let Ok(case) = std::env::var("HEW_STRING_ABORT_CASE") else {
            return;
        };
        let s = ManagedString::new("héllo");
        match case.as_str() {
            "string_index_oob_aborts" => {
                // SAFETY: s is a live managed string; intentional OOB triggers abort.
                let _ = unsafe { hew_string_index(s.as_ptr(), 5) };
            }
            "string_index_negative_aborts" => {
                // SAFETY: s is a live managed string; negative index triggers abort.
                let _ = unsafe { hew_string_index(s.as_ptr(), -1) };
            }
            "string_index_null_aborts" => {
                // SAFETY: null pointer triggers abort (by design).
                let _ = unsafe { hew_string_index(core::ptr::null(), 0) };
            }
            "string_slice_oob_aborts" => {
                // SAFETY: s is a live managed string; OOB end triggers abort.
                let _ = unsafe { hew_string_slice_codepoints(s.as_ptr(), 0, 6) };
            }
            "string_slice_inverted_aborts" => {
                // SAFETY: s is a live managed string; start>end triggers abort.
                let _ = unsafe { hew_string_slice_codepoints(s.as_ptr(), 3, 1) };
            }
            "string_slice_negative_aborts" => {
                // SAFETY: s is a live managed string; negative start triggers abort.
                let _ = unsafe { hew_string_slice_codepoints(s.as_ptr(), -1, 2) };
            }
            other => panic!("unknown abort case: {other}"),
        }
        unreachable!("abort case {case} should have terminated the process");
    }

    // ── Unicode codepoint classification ──────────────────────────────────────

    /// `hew_char_is_punctuation` must answer for the Unicode `P*` category group
    /// exactly, over every scalar value, not for a hand-maintained subset of
    /// ranges. The pinned Unicode 18 tables are the authority.
    #[test]
    #[cfg_attr(
        miri,
        ignore = "exhaustive 1.1M Unicode scalar sweep exceeds Miri time budget"
    )]
    fn unicode_is_punct_matches_every_p_category_scalar() {
        use finl_unicode::categories::{CharacterCategories, MinorCategory};

        let mut punct_count = 0_u32;
        let mut categories_seen: Vec<MinorCategory> = Vec::new();
        for cp in 0..=0x0010_ffff_u32 {
            let Some(c) = char::from_u32(cp) else {
                continue;
            };
            let minor = c.get_minor_category();
            let expected = matches!(
                minor,
                MinorCategory::Pc
                    | MinorCategory::Pd
                    | MinorCategory::Ps
                    | MinorCategory::Pe
                    | MinorCategory::Pi
                    | MinorCategory::Pf
                    | MinorCategory::Po
            );
            // SAFETY: hew_char_is_punctuation takes only an i32; no pointers.
            let actual = unsafe { hew_char_is_punctuation(cp.cast_signed()) };
            assert_eq!(
                actual, expected,
                "U+{cp:04X} punctuation classification disagrees with the Unicode tables"
            );
            if expected {
                punct_count += 1;
                if !categories_seen.contains(&minor) {
                    categories_seen.push(minor);
                }
            }
        }
        assert_eq!(
            categories_seen.len(),
            7,
            "every P* minor category (Pc, Pd, Ps, Pe, Pi, Pf, Po) must be represented \
             in the sweep, saw {categories_seen:?}"
        );
        assert_eq!(
            punct_count, 860,
            "Unicode 18 defines 860 P* scalars; a different count means the pinned tables moved"
        );
    }

    #[test]
    fn unicode_classification_and_single_scalar_mapping() {
        let invalid = [-1, i32::MIN, 0xD800, 0xDFFF, 0x0011_0000, i32::MAX];
        let sample = "AaÉé日0123456789٥ \t\n!";
        let predicates: [(unsafe extern "C" fn(i32) -> bool, &str); 7] = [
            (hew_char_is_upper, "AÉ"),
            (hew_char_is_lower, "aé"),
            (hew_char_is_letter, "AaÉé日"),
            (hew_char_is_digit, "0123456789"),
            (hew_char_is_alphanumeric, "AaÉé日0123456789"),
            (hew_char_is_whitespace, " \t\n"),
            (hew_char_is_punctuation, "!"),
        ];
        for (predicate, expected) in predicates {
            // SAFETY: the predicates accept every i32, including invalid scalars.
            unsafe {
                let matched: String = sample.chars().filter(|&c| predicate(c as i32)).collect();
                assert_eq!(matched, expected);
                for cp in invalid {
                    assert!(!predicate(cp), "{cp} matched {expected:?}");
                }
            }
        }
        // SAFETY: each conversion accepts every i32 and returns an owned string
        // or a scalar. read_and_free consumes the returned string.
        unsafe {
            for cp in invalid {
                assert_eq!(hew_char_to_upper(cp), cp);
                assert_eq!(hew_char_to_lower(cp), cp);
                assert_eq!(read_and_free(hew_char_to_string(cp)), "�");
            }
            // A mapping that expands to multiple scalars preserves its input.
            for (ch, upper, lower) in [
                ('a', 'A', 'a'),
                ('A', 'A', 'a'),
                ('é', 'É', 'é'),
                ('É', 'É', 'é'),
                ('ß', 'ß', 'ß'),
                ('İ', 'İ', 'İ'),
            ] {
                assert_eq!(hew_char_to_upper(ch as i32), upper as i32);
                assert_eq!(hew_char_to_lower(ch as i32), lower as i32);
            }
        }
    }

    #[test]
    fn wave3_null_guards_for_literals_and_checked_ops() {
        // SAFETY: verifies null handling across string literal and checked entry points.
        unsafe {
            let mut literal_out: *mut HewString = std::ptr::NonNull::dangling().as_ptr();
            hew_string_literal_new(std::ptr::null(), 5, &raw mut literal_out);
            assert_eq!(read_and_free(literal_out), "");
            hew_string_literal_new(std::ptr::null(), 0, std::ptr::null_mut());

            assert!(hew_string_append_checked(
                std::ptr::null_mut(),
                std::ptr::null(),
                std::ptr::null_mut()
            )
            .is_null());
            assert!(hew_string_push_checked(
                std::ptr::null_mut(),
                u32::from(b'a'),
                std::ptr::null_mut()
            )
            .is_null());
            assert!(
                hew_string_append_i64_checked(std::ptr::null_mut(), 42, std::ptr::null_mut())
                    .is_null()
            );
            assert!(
                hew_string_append_u64_checked(std::ptr::null_mut(), 42, std::ptr::null_mut())
                    .is_null()
            );
            assert!(
                hew_string_append_f64_checked(std::ptr::null_mut(), 1.5, std::ptr::null_mut())
                    .is_null()
            );
            assert!(
                hew_string_append_bool_checked(std::ptr::null_mut(), 1, std::ptr::null_mut())
                    .is_null()
            );

            let mut status = 99_i32;
            let s = hew_string_append_literal_checked(
                std::ptr::null_mut(),
                std::ptr::null(),
                7,
                &raw mut status,
            );
            assert_eq!(status, 0);
            assert_eq!(read_and_free(s), "");

            hew_string_to_bytes_owned(std::ptr::null(), std::ptr::null_mut());
        }
    }

    #[test]
    fn float_to_fixed_handles_normal_ties_bounds_and_non_finite() {
        let fixed = |value: f64, decimals: i64| -> String {
            // SAFETY: hew_float_to_fixed takes only scalar arguments and returns a fresh HewString.
            let s = unsafe { hew_float_to_fixed(value, decimals) };
            assert!(!s.is_null());
            // SAFETY: s is a valid freshly allocated HewString.
            unsafe { read_and_free(s) }
        };

        assert_eq!(fixed(std::f64::consts::PI, 2), "3.14");
        assert_eq!(fixed(std::f64::consts::PI, 0), "3");
        assert_eq!(fixed(std::f64::consts::PI, -5), "3");
        assert_eq!(fixed(2.5, 0), "2");
        assert_eq!(fixed(3.5, 0), "4");
        assert_eq!(fixed(0.25, 1), "0.2");
        assert_eq!(fixed(0.75, 1), "0.8");
        assert_eq!(fixed(1.005, 2), "1.00");
        assert_eq!(fixed(-0.0, 2), "-0.00");
        assert_eq!(fixed(-0.0, 0), "-0");
        assert_eq!(fixed(-1e-20, 2), "-0.00");
        assert_eq!(fixed(f64::NAN, 2), "NaN");
        assert_eq!(fixed(-f64::NAN, 2), "NaN");
        assert_eq!(fixed(f64::INFINITY, 2), "inf");
        assert_eq!(fixed(f64::NEG_INFINITY, 2), "-inf");
        assert_eq!(fixed(1e25, 2), "10000000000000000905969664.00");
        let capped = fixed(1.5, 1000);
        assert_eq!(capped.len(), 2 + usize::from(MAX_FIXED_DECIMALS));
        assert!(capped.starts_with("1.5000000000"));
        let min_subnormal = fixed(f64::from_bits(1), 325);
        assert!(min_subnormal.ends_with("00049"));
        assert_eq!(min_subnormal.len(), 2 + 325);
    }

    #[test]
    fn bool_to_string_returns_immortal_handles_and_respects_budget() {
        use crate::owned_value_budget::{with_value_owner, ValueOwner};

        // SAFETY: hew_bool_to_string returns static immortal handles.
        unsafe {
            let t1 = hew_bool_to_string(true);
            let t2 = hew_bool_to_string(true);
            let f1 = hew_bool_to_string(false);
            let f2 = hew_bool_to_string(false);
            assert_eq!(t1, t2);
            assert_eq!(f1, f2);
            assert_ne!(t1, f1);
            assert!(hew_cabi::string::string_is_immortal(t1));
            assert!(hew_cabi::string::string_is_immortal(f1));
            assert_eq!(hew_string_length(t1), 4);
            assert_eq!(hew_string_length(f1), 5);

            let heap_true = ManagedString::new("true");
            let heap_false = ManagedString::new("false");
            assert_eq!(hew_string_equals(t1, heap_true.as_ptr()), 1);
            assert_eq!(hew_string_equals(f1, heap_false.as_ptr()), 1);
            assert_eq!(hew_string_equals(t1, f1), 0);

            assert_eq!(hew_string_clone(t1), t1);
            assert_eq!(hew_string_clone(f1), f1);
            hew_string_drop(t1);
            hew_string_drop(t1);
            hew_string_drop(f1);
            hew_string_drop(f1);

            // Budget accounting skips immortal strings on publish and drop,
            // and charges a fresh buffer on append.
            let owner = ValueOwner::new(Some(16));
            let layout = &crate::layout_intrinsics::hew_layout_val_string;
            with_value_owner(&Some(owner.clone()), || {
                let mut cleanup = core::ptr::null_mut();
                assert_eq!(
                    crate::owned_value_budget::materialize::hew_budget_publish_value(
                        layout,
                        (&raw const t1).cast(),
                        &raw mut cleanup,
                    ),
                    0
                );
                assert!(cleanup.is_null());
                assert_eq!(owner.live_bytes(), 0);

                let suffix = ManagedString::new("!");
                let mut status = -1;
                let appended = hew_string_append_checked(t1, suffix.as_ptr(), &raw mut status);
                assert_eq!(status, 0);
                assert_ne!(appended, t1);
                assert!(!hew_cabi::string::string_is_immortal(appended));
                assert_eq!(string_as_str(appended), "true!");
                assert!(owner.live_bytes() > 0);
                hew_string_drop_managed(appended);
                assert_eq!(owner.live_bytes(), 0);

                hew_string_drop_managed(t1);
                assert_eq!(owner.live_bytes(), 0);
            });
        }
    }

    #[test]
    fn single_ascii_producers_are_immortal_and_respect_budget() {
        use crate::owned_value_budget::{with_value_owner, ValueOwner};

        let owner = ValueOwner::new(Some(32));
        let layout = &crate::layout_intrinsics::hew_layout_val_string;
        // SAFETY: all handles follow the managed string contract and are dropped below.
        unsafe {
            let split = hew_string_split(
                ManagedString::new("a,b").as_ptr(),
                ManagedString::new(",").as_ptr(),
            );
            let split_first = crate::vec::hew_vec_get_str(split, 0);
            crate::vec::hew_vec_free(split);

            with_value_owner(&Some(owner.clone()), || {
                let text = ManagedString::new("  a,b  ");
                let from_char = hew_char_to_string('a' as i32);
                let from_slice = hew_string_slice_range(text.as_ptr(), 2, 3, false, false);
                let from_trim = hew_string_trim(ManagedString::new("  a  ").as_ptr());
                let from_i64 = hew_i64_to_string(7);
                let mut status = -1;
                let from_append =
                    hew_string_append_checked(core::ptr::null_mut(), from_char, &raw mut status);
                assert_eq!(status, 0);
                let from_push =
                    hew_string_push_checked(core::ptr::null_mut(), 'a' as u32, &raw mut status);
                assert_eq!(status, 0);

                for h in [
                    from_char,
                    from_slice,
                    from_trim,
                    from_append,
                    from_push,
                    split_first,
                ] {
                    assert_eq!(h, from_char);
                    assert!(hew_cabi::string::string_is_immortal(h));
                }
                assert!(hew_cabi::string::string_is_immortal(from_i64));
                assert_eq!(string_as_str(from_i64), "7");
                assert_eq!(owner.live_bytes(), 0);

                // Publishing and dropping immortal handles charges zero bytes.
                let mut cleanup = core::ptr::null_mut();
                assert_eq!(
                    crate::owned_value_budget::materialize::hew_budget_publish_value(
                        layout,
                        (&raw const from_char).cast(),
                        &raw mut cleanup,
                    ),
                    0
                );
                assert!(cleanup.is_null());
                assert_eq!(owner.live_bytes(), 0);

                // Growing an immortal 1-ASCII handle allocates a fresh counted buffer.
                let grown = hew_string_append_checked(from_char, from_i64, &raw mut status);
                assert_eq!(status, 0);
                assert_ne!(grown, from_char);
                assert!(!hew_cabi::string::string_is_immortal(grown));
                assert_eq!(string_as_str(grown), "a7");
                assert_eq!(owner.live_bytes(), 16);
                hew_string_drop_managed(grown);
                assert_eq!(owner.live_bytes(), 0);

                // Non-ASCII single scalar still allocates and charges its UTF-8 bytes.
                let accented = hew_char_to_string('é' as i32);
                assert!(!hew_cabi::string::string_is_immortal(accented));
                assert_eq!(
                    crate::owned_value_budget::materialize::hew_budget_publish_value(
                        layout,
                        (&raw const accented).cast(),
                        &raw mut cleanup,
                    ),
                    0
                );
                assert_eq!(owner.live_bytes(), 2);
                hew_string_drop_managed(accented);
                assert_eq!(owner.live_bytes(), 0);

                hew_string_drop_managed(from_char);
                hew_string_drop_managed(from_slice);
                hew_string_drop_managed(from_trim);
                hew_string_drop_managed(from_i64);
                hew_string_drop_managed(from_append);
                hew_string_drop_managed(from_push);
                assert_eq!(owner.live_bytes(), 0);
            });
        }
    }

    #[test]
    fn vec_join_str_handles_empty_single_multi_and_utf8() {
        // SAFETY: all vecs and managed strings remain live until freed below.
        unsafe {
            let sep = ManagedString::new("·");
            assert!(hew_vec_join_str(core::ptr::null_mut(), sep.as_ptr()).is_null());

            let empty = crate::vec::hew_vec_new_str();
            assert!(hew_vec_join_str(empty, sep.as_ptr()).is_null());
            crate::vec::hew_vec_free(empty);

            // Single-element fast path retains the element without copying.
            let mut single = crate::vec::hew_vec_new_str();
            let elem = string_from_str("hello");
            crate::vec::hew_vec_push_str(&raw mut single, elem);
            let joined_single = hew_vec_join_str(single, sep.as_ptr());
            assert_eq!(joined_single, elem);
            string_release(elem);
            crate::vec::hew_vec_free(single);
            assert_eq!(read_and_free(joined_single), "hello");

            // Single empty element returns canonical null.
            let mut single_empty = crate::vec::hew_vec_new_str();
            crate::vec::hew_vec_push_str(&raw mut single_empty, core::ptr::null());
            assert!(hew_vec_join_str(single_empty, sep.as_ptr()).is_null());
            crate::vec::hew_vec_free(single_empty);

            // Multi-element UTF-8 and embedded NUL join.
            let mut multi = crate::vec::hew_vec_new_str();
            for item in ["café", "", "a\0b", "🦊"] {
                let s = ManagedString::new(item);
                crate::vec::hew_vec_push_str(&raw mut multi, s.as_ptr());
            }
            let joined = hew_vec_join_str(multi, sep.as_ptr());
            assert_eq!(string_as_str(joined), "café··a\0b·🦊");
            assert_eq!(hew_string_length(joined), 11);
            assert_eq!(hew_string_get(joined, 10), '🦊' as i32);
            hew_string_drop(joined);

            // Null separator joins directly with no delimiter.
            let joined_nosep = hew_vec_join_str(multi, core::ptr::null());
            assert_eq!(read_and_free(joined_nosep), "caféa\0b🦊");
            crate::vec::hew_vec_free(multi);
        }
    }

    #[test]
    fn string_builder_appends_scalars_and_identity_directly() {
        // SAFETY: builder is created by hew_string_builder_new and consumed by finish.
        unsafe {
            let b = hew_string_builder_new();
            hew_string_builder_append_i64(b, i64::MIN);
            hew_string_builder_append_literal(b, b",".as_ptr(), 1);
            hew_string_builder_append_i64(b, 0);
            hew_string_builder_append_literal(b, b",".as_ptr(), 1);
            hew_string_builder_append_i64(b, i64::MAX);
            hew_string_builder_append_literal(b, b"|".as_ptr(), 1);
            hew_string_builder_append_u64(b, 0);
            hew_string_builder_append_literal(b, b",".as_ptr(), 1);
            hew_string_builder_append_u64(b, u64::MAX);
            hew_string_builder_append_literal(b, b"|".as_ptr(), 1);
            hew_string_builder_append_f64(b, -3.5);
            for special in [
                f64::NAN,
                -0.0_f64,
                f64::INFINITY,
                f64::NEG_INFINITY,
                f64::from_bits(1),
            ] {
                hew_string_builder_append_literal(b, b",".as_ptr(), 1);
                hew_string_builder_append_f64(b, special);
            }
            hew_string_builder_append_literal(b, b"|".as_ptr(), 1);
            let marker = 0x1234_usize as *const c_void;
            hew_string_builder_append_identity(b, c"Actor".as_ptr(), marker);
            hew_string_builder_append_identity(b, core::ptr::null(), core::ptr::null());
            let out = hew_string_builder_finish(b);
            let subnormal = f64::from_bits(1);
            let expected = format!(
                "{},0,{}|0,{}|-3.5,{},{},{},{},{}|<Actor@{marker:p}><{opaque}@{null:p}>",
                i64::MIN,
                i64::MAX,
                u64::MAX,
                f64::NAN,
                -0.0_f64,
                f64::INFINITY,
                f64::NEG_INFINITY,
                subnormal,
                opaque = "<opaque>",
                null = core::ptr::null::<c_void>(),
            );
            assert_eq!(read_and_free(out), expected);
        }
    }

    #[test]
    fn noop_concat_trim_replace_share_pointer_and_budget_safely() {
        use crate::owned_value_budget::{with_value_owner, ValueOwner};

        // SAFETY: all managed handles are retained and released symmetrically.
        unsafe {
            let s = string_from_str("hello");
            let empty = core::ptr::null();
            let absent = ManagedString::new("xyz");
            let repl = ManagedString::new("ZZ");
            let same = ManagedString::new("ll");

            // Concat with empty operand retains input in O(1).
            let c1 = hew_string_concat(s, empty);
            let c2 = hew_string_concat(empty, s);
            assert_eq!(c1, s);
            assert_eq!(c2, s);

            // Trim when no whitespace surrounds input retains input in O(1).
            let t = hew_string_trim(s);
            assert_eq!(t, s);

            // Replace with empty needle, absent needle, or old == new retains input in O(1).
            let r1 = hew_string_replace(s, empty, repl.as_ptr());
            let r2 = hew_string_replace(s, absent.as_ptr(), repl.as_ptr());
            let r3 = hew_string_replace(s, same.as_ptr(), same.as_ptr());
            assert_eq!(r1, s);
            assert_eq!(r2, s);
            assert_eq!(r3, s);

            // Actual replace still allocates and replaces every occurrence.
            let changed = hew_string_replace(s, ManagedString::new("l").as_ptr(), repl.as_ptr());
            assert_ne!(changed, s);
            assert_eq!(read_and_free(changed), "heZZZZo");

            // Dropping the original owner leaves every retained handle valid.
            hew_string_drop(s);
            for handle in [c1, c2, t, r1, r2, r3] {
                assert_eq!(string_as_str(handle), "hello");
                hew_string_drop(handle);
            }

            // Budget accounting: publishing an alias of an already-charged string
            // adds 0 bytes even at the exact heap limit, and refunds cleanly.
            let owner = ValueOwner::new(Some(5));
            let layout = &crate::layout_intrinsics::hew_layout_val_string;
            let budgeted = string_from_str("hello");
            with_value_owner(&Some(owner.clone()), || {
                let mut cleanup = core::ptr::null_mut();
                assert_eq!(
                    crate::owned_value_budget::materialize::hew_budget_publish_value(
                        layout,
                        (&raw const budgeted).cast(),
                        &raw mut cleanup,
                    ),
                    0
                );
                assert_eq!(owner.live_bytes(), 5);

                let trimmed = hew_string_trim(budgeted);
                assert_eq!(trimmed, budgeted);
                assert_eq!(
                    crate::owned_value_budget::materialize::hew_budget_publish_value(
                        layout,
                        (&raw const trimmed).cast(),
                        &raw mut cleanup,
                    ),
                    0
                );
                assert!(cleanup.is_null());
                assert_eq!(owner.live_bytes(), 5);

                hew_string_drop_managed(trimmed);
                assert_eq!(owner.live_bytes(), 5);
                hew_string_drop_managed(budgeted);
                assert_eq!(owner.live_bytes(), 0);
            });
        }
    }

    #[test]
    fn cross_account_budget_retains_exact_and_compacts_excess_capacity() {
        use crate::owned_value_budget::ValueOwner;

        let layout = &crate::layout_intrinsics::hew_layout_val_string;
        // SAFETY: every managed string and vector is owned and released once.
        unsafe {
            let absent = ManagedString::new("z");
            let repl = ManagedString::new("Z");

            // Exact-capacity 2-byte string: all no-op ops share the pointer,
            // add 0 bytes to sender, and fit a tight 2-byte recipient.
            let exact = string_from_str("ab");
            let sender_exact = ValueOwner::new(Some(2));
            sender_exact
                .acquire_value(layout, (&raw const exact).cast())
                .unwrap()
                .commit();
            let mut single_exact = crate::vec::hew_vec_new_str();
            crate::vec::hew_vec_push_str(&raw mut single_exact, exact);
            let exact_results = [
                hew_string_concat(exact, core::ptr::null()),
                hew_string_trim(exact),
                hew_string_replace(exact, absent.as_ptr(), repl.as_ptr()),
                hew_vec_join_str(single_exact, core::ptr::null()),
            ];
            for res in exact_results {
                assert_eq!(res, exact);
                sender_exact
                    .acquire_value(layout, (&raw const res).cast())
                    .unwrap()
                    .commit();
                assert_eq!(sender_exact.live_bytes(), 2);
                let recipient = ValueOwner::new(Some(2));
                recipient
                    .acquire_value(layout, (&raw const res).cast())
                    .unwrap()
                    .commit();
                assert_eq!(recipient.live_bytes(), 2);
                recipient
                    .release_value(layout, (&raw const res).cast())
                    .unwrap();
                assert_eq!(recipient.live_bytes(), 0);
                sender_exact
                    .release_value(layout, (&raw const res).cast())
                    .unwrap();
                hew_string_drop(res);
            }
            sender_exact
                .release_value(layout, (&raw const exact).cast())
                .unwrap();
            assert_eq!(sender_exact.live_bytes(), 0);
            crate::vec::hew_vec_free(single_exact);
            hew_string_drop(exact);

            // Excess-capacity 2-byte string (16-byte append buffer): refused by
            // a 2-byte recipient directly, but compacted to 2 bytes by no-op ops
            // so the recipient admits every result cleanly.
            let slack = hew_cabi::string::string_append_str(string_from_str("a"), "b");
            assert_eq!(string_as_str(slack), "ab");
            assert!(hew_cabi::string::string_payload_capacity(slack) > 2);
            let tight_recipient = ValueOwner::new(Some(2));
            assert!(matches!(
                tight_recipient.acquire_value(layout, (&raw const slack).cast()),
                Err(hew_cabi::managed::HEAP_EXCEEDED)
            ));
            assert_eq!(tight_recipient.live_bytes(), 0);

            let mut single_slack = crate::vec::hew_vec_new_str();
            crate::vec::hew_vec_push_str(&raw mut single_slack, slack);
            let compacted_results = [
                hew_string_concat(slack, core::ptr::null()),
                hew_string_concat(core::ptr::null(), slack),
                hew_string_trim(slack),
                hew_string_replace(slack, absent.as_ptr(), repl.as_ptr()),
                hew_string_replace(slack, core::ptr::null(), repl.as_ptr()),
                hew_vec_join_str(single_slack, core::ptr::null()),
            ];
            for res in compacted_results {
                assert_ne!(res, slack);
                assert_eq!(string_as_str(res), "ab");
                assert_eq!(hew_cabi::string::string_payload_capacity(res), 2);
                tight_recipient
                    .acquire_value(layout, (&raw const res).cast())
                    .unwrap()
                    .commit();
                assert_eq!(tight_recipient.live_bytes(), 2);
                tight_recipient
                    .release_value(layout, (&raw const res).cast())
                    .unwrap();
                assert_eq!(tight_recipient.live_bytes(), 0);
                hew_string_drop(res);
            }
            crate::vec::hew_vec_free(single_slack);
            hew_string_drop(slack);
        }
    }

    #[test]
    fn split_and_lines_vectors_support_managed_budget_lifecycle() {
        use crate::owned_value_budget::{
            materialize::hew_budget_publish_value, with_value_owner, ValueOwner,
        };
        use hew_cabi::managed::HewManagedValueDescriptor;
        use hew_cabi::value::{HewTypeOwnershipKind, HewValueLayout};

        static VEC_MANAGED: HewManagedValueDescriptor = HewManagedValueDescriptor {
            slot_bytes: 8,
            visit: Some(crate::owned_value_budget::visit::hew_managed_visit_vector),
        };
        let vec_layout = HewValueLayout {
            size: size_of::<*mut crate::vec::HewVec>(),
            align: align_of::<*mut crate::vec::HewVec>(),
            ownership_kind: HewTypeOwnershipKind::LayoutManaged,
            release_flags: 0,
            clone_fn: None,
            drop_fn: None,
            release_start: None,
            code_owner: core::ptr::null(),
            managed: &raw const VEC_MANAGED,
        };

        // SAFETY: vectors and elements are created, published, detached, and
        // released under one active ValueOwner account.
        unsafe {
            let split_src = ManagedString::new("ab");
            let csv_src = ManagedString::new("ts,svc,GET,200,12,4096");
            let comma = ManagedString::new(",");
            let utf8_src = ManagedString::new("héllo,🌍");
            let lines_src = ManagedString::new("one\r\ntwo");
            let cases: [(*mut crate::vec::HewVec, &str, &str); 4] = [
                (
                    hew_string_split(split_src.as_ptr(), core::ptr::null()),
                    "a",
                    "b",
                ),
                (
                    hew_string_split(csv_src.as_ptr(), comma.as_ptr()),
                    "ts",
                    "svc",
                ),
                (
                    hew_string_split(utf8_src.as_ptr(), comma.as_ptr()),
                    "héllo",
                    "🌍",
                ),
                (hew_string_lines(lines_src.as_ptr()), "one", "two"),
            ];

            for (v, first_exp, second_exp) in cases {
                let owner = ValueOwner::new(Some(256));
                with_value_owner(&Some(owner.clone()), || {
                    let mut cleanup = core::ptr::null_mut();
                    let publish = |slot: *const *mut crate::vec::HewVec, c| {
                        hew_budget_publish_value(&raw const vec_layout, slot.cast(), c)
                    };
                    assert_eq!(publish(&raw const v, &raw mut cleanup), 0);
                    assert!(cleanup.is_null());
                    assert!(owner.live_bytes() > 0);

                    let mut out: *mut HewString = core::ptr::null_mut();
                    let mut status = -1;
                    assert!(crate::vec::hew_vec_get_clone_managed(
                        v,
                        0,
                        (&raw mut out).cast(),
                        core::ptr::null(),
                        &raw mut status,
                    ));
                    assert_eq!(status, 0);
                    assert_eq!(string_as_str(out), first_exp);
                    hew_string_drop_managed(out);

                    let mut shared = crate::vec::hew_vec_clone_owned(v);
                    assert_eq!(publish(&raw const shared, &raw mut cleanup), 0);
                    let live_before_detach = owner.live_bytes();
                    assert_eq!(
                        crate::vec::hew_vec_make_unique_managed(&raw mut shared, core::ptr::null()),
                        0
                    );
                    assert_ne!(shared, v);
                    assert!(owner.live_bytes() > live_before_detach);

                    let mut second: *mut HewString = core::ptr::null_mut();
                    assert!(crate::vec::hew_vec_get_clone_managed(
                        shared,
                        1,
                        (&raw mut second).cast(),
                        core::ptr::null(),
                        &raw mut status,
                    ));
                    assert_eq!(status, 0);
                    assert_eq!(string_as_str(second), second_exp);
                    hew_string_drop_managed(second);

                    crate::vec::hew_vec_free_owned(shared);
                    assert_eq!(owner.live_bytes(), live_before_detach);
                    crate::vec::hew_vec_free_owned(v);
                    assert_eq!(owner.live_bytes(), 0);
                });
            }
        }
    }

    #[test]
    fn find_matches_str_find_across_needle_lengths_and_utf8() {
        let int = |count: usize| i64::try_from(count).expect("short text");
        let haystacks = [
            "",
            "a",
            "ab",
            "POST /echo HTTP/1.1\r\nHost: 127.0.0.1\r\nContent-Length: 64\r\n\r\nbody",
            "aa\ra\r\r\na\r\n\r\r\n\r\nend",
            "héllo 🌍: world\r\nnext\r\n\r\nfin",
            "Host: one\r\nHost: two",
            "αβγδεζηθικλμνξοπρστυφχψω",
        ];
        let needles = [
            "",
            ":",
            " ",
            "\r",
            "\n",
            "z",
            "\r\n",
            "ab",
            "end",
            "1.1",
            "\r\n\r\n",
            "Host:",
            "Content-Length",
            "🌍",
            "🌍: ",
            "δ",
            "οπρσ",
            "missing",
        ];
        for hay in haystacks {
            let hs = string_from_str(hay);
            let char_len = hay.chars().count();
            for needle in needles {
                let ns = string_from_str(needle);
                // SAFETY: `hs` and `ns` are live managed handles (or null for empty).
                unsafe {
                    let expected_find = hay
                        .find(needle)
                        .map_or(-1, |byte_pos| int(hay[..byte_pos].chars().count()));
                    assert_eq!(hew_string_find(hs, ns), expected_find);

                    assert_eq!(hew_string_find_from(hs, ns, -1), -1);
                    assert_eq!(hew_string_find_from(hs, ns, int(char_len + 1)), -1);

                    for start in 0..=char_len {
                        let byte_start =
                            hay.char_indices().nth(start).map_or(hay.len(), |(b, _)| b);
                        let expected = hay[byte_start..]
                            .find(needle)
                            .map_or(-1, |rel| int(hay[..byte_start + rel].chars().count()));
                        assert_eq!(
                            hew_string_find_from(hs, ns, int(start)),
                            expected,
                            "hay={hay:?} needle={needle:?} start={start}"
                        );
                    }
                    hew_string_drop(ns);
                }
            }
            // SAFETY: `hs` is a live managed handle (or null for empty).
            unsafe { hew_string_drop(hs) };
        }
    }

    #[test]
    fn split_matches_str_split_for_single_byte_and_multibyte_delimiters() {
        let long_csv = format!(
            "{},{},héllo 🌍,{}",
            "a".repeat(96),
            "b".repeat(70),
            "c".repeat(128)
        );
        let haystacks = [
            "",
            ",",
            ",,",
            "a",
            ",a",
            "a,",
            ",a,,b,",
            "2026-01-01T00:00:00Z,api-1,GET,/items/42,200,1234,ok",
            "héllo,🌍,,αβγ,fin",
            "a::b:::c::",
            long_csv.as_str(),
        ];
        let delims = [",", ":", "a", "z", "::", "🌍", ""];
        for hay in haystacks {
            let hs = string_from_str(hay);
            for delim in delims {
                let ds = string_from_str(delim);
                // SAFETY: `hs` and `ds` are live managed handles (or null for empty).
                let v = unsafe { hew_string_split(hs, ds) };
                // SAFETY: `v` is a freshly allocated string `HewVec`.
                let len = unsafe { crate::vec::hew_vec_len(v) };
                let mut actual = Vec::with_capacity(usize::try_from(len).expect("non-negative"));
                for i in 0..len {
                    // SAFETY: `0 <= i < len` and elements are managed string handles.
                    let elem = unsafe { crate::vec::hew_vec_get_str(v, i) };
                    // SAFETY: `elem` is a live managed string handle (or null for empty).
                    actual.push(unsafe { string_as_str(elem) }.to_owned());
                    // SAFETY: the read gave this test one reference.
                    unsafe { hew_string_drop(elem.cast_mut()) };
                }
                let expected: Vec<String> = if delim.is_empty() {
                    hay.chars().map(|c| c.to_string()).collect()
                } else {
                    hay.split(delim).map(str::to_owned).collect()
                };
                assert_eq!(actual, expected, "hay={hay:?} delim={delim:?}");
                // SAFETY: `v` and `ds` are owned by this test.
                unsafe {
                    crate::vec::hew_vec_free(v);
                    hew_string_drop(ds);
                }
            }
            // SAFETY: `hs` is owned by this test.
            unsafe { hew_string_drop(hs) };
        }
    }

    #[test]
    fn split_handles_nul_bytes_overflow_and_utf8_indexing() {
        let many_ascii = (0..80)
            .map(|i| {
                if i % 7 == 0 {
                    String::new()
                } else {
                    format!("f{i}")
                }
            })
            .collect::<Vec<_>>()
            .join(",");
        let boundary_32 = (0..33)
            .map(|i| format!("c{i}"))
            .collect::<Vec<_>>()
            .join(",");
        let boundary_33 = (0..34)
            .map(|i| format!("c{i}"))
            .collect::<Vec<_>>()
            .join(",");
        let many_utf8 = (0..45)
            .map(|i| format!("é{i}🌍"))
            .collect::<Vec<_>>()
            .join(",");
        let cases: [(&str, &str); 9] = [
            ("a\0b,c\0d,\0,", ","),
            ("a\0b\0\0c", "\0"),
            ("a\0é", ""),
            ("a\0b", ""),
            (",,,,", ","),
            (boundary_32.as_str(), ","),
            (boundary_33.as_str(), ","),
            (many_ascii.as_str(), ","),
            (many_utf8.as_str(), ","),
        ];

        for (hay, delim) in cases {
            let hs = string_from_str(hay);
            let ds = string_from_str(delim);
            // SAFETY: `hs` and `ds` are live managed handles (or null for empty).
            let v = unsafe { hew_string_split(hs, ds) };
            // SAFETY: `v` is a freshly allocated string `HewVec`.
            let len = unsafe { crate::vec::hew_vec_len(v) };
            let expected: Vec<String> = if delim.is_empty() {
                hay.chars().map(|c| c.to_string()).collect()
            } else {
                hay.split(delim).map(str::to_owned).collect()
            };
            assert_eq!(
                usize::try_from(len).expect("non-negative"),
                expected.len(),
                "hay={hay:?} delim={delim:?}"
            );
            for (idx, exp) in expected.iter().enumerate() {
                // SAFETY: `idx < len` and elements are managed string handles.
                let elem = unsafe { crate::vec::hew_vec_get_str(v, i64::try_from(idx).unwrap()) };
                // SAFETY: `elem` is a live managed handle (or null for empty).
                unsafe {
                    assert_eq!(string_as_str(elem), exp.as_str());
                    assert_eq!(string_scalar_len(elem), exp.chars().count());
                    for (ci, ch) in exp.chars().enumerate() {
                        assert_eq!(string_scalar_at(elem, ci), Some(ch));
                    }
                    hew_string_drop(elem.cast_mut());
                }
            }
            // SAFETY: `v`, `hs`, and `ds` are owned by this test.
            unsafe {
                crate::vec::hew_vec_free(v);
                hew_string_drop(ds);
                hew_string_drop(hs);
            }
        }
    }

    #[test]
    fn integer_to_string_matches_core_fmt_across_widths_and_bounds() {
        for n in [
            i32::MIN,
            i32::MIN + 1,
            -1000,
            -100,
            -99,
            -10,
            -9,
            -1,
            0,
            1,
            9,
            10,
            99,
            100,
            1000,
            i32::MAX - 1,
            i32::MAX,
        ] {
            // SAFETY: `hew_int_to_string` returns an owned managed handle.
            unsafe {
                let s = hew_int_to_string(n);
                assert_eq!(string_as_str(s), n.to_string());
                hew_string_drop(s);
            }
        }
        for n in [0u8, 1, 9, 10, 99, 100, 254, u8::MAX] {
            // SAFETY: `hew_u8_to_string` returns an owned managed handle.
            unsafe {
                let s = hew_u8_to_string(n);
                assert_eq!(string_as_str(s), n.to_string());
                hew_string_drop(s);
            }
        }
        for n in [0u32, 1, 9, 10, 99, 100, 999_999, u32::MAX - 1, u32::MAX] {
            // SAFETY: `hew_uint_to_string` returns an owned managed handle.
            unsafe {
                let s = hew_uint_to_string(n);
                assert_eq!(string_as_str(s), n.to_string());
                hew_string_drop(s);
            }
        }
    }

    #[test]
    fn cursor_step_forward_and_back_cover_utf8_and_invalid_offsets() {
        let sample = "aé中🙂z";
        let hs = ManagedString::new(sample);
        let expected: Vec<char> = sample.chars().collect();
        // SAFETY: `hs` stays live throughout.
        unsafe {
            let mut forward = Vec::new();
            let mut off = 0_i64;
            let end = hew_string_byte_length(hs.as_ptr());
            while off < end {
                let step = hew_string_cursor_step(hs.as_ptr(), off);
                assert!(step.next_byte > off);
                forward.push(char::from_u32(step.scalar).unwrap());
                off = step.next_byte;
            }
            assert_eq!(forward, expected);

            let mut backward = Vec::new();
            let mut back = end;
            while back > 0 {
                let step = hew_string_cursor_step_back(hs.as_ptr(), back);
                assert!(step.next_byte >= 0 && step.next_byte < back);
                backward.push(char::from_u32(step.scalar).unwrap());
                back = step.next_byte;
            }
            backward.reverse();
            assert_eq!(backward, expected);

            // Invalid offsets and empty string return (0, -1).
            for bad in [-1_i64, 2, 4, 5, 7, 8, 9, end, end + 1] {
                let step = hew_string_cursor_step(hs.as_ptr(), bad);
                assert_eq!((step.scalar, step.next_byte), (0, -1), "forward {bad}");
            }
            for bad in [-1_i64, 0, 2, 4, 5, 7, 8, 9, end + 1] {
                let step = hew_string_cursor_step_back(hs.as_ptr(), bad);
                assert_eq!((step.scalar, step.next_byte), (0, -1), "back {bad}");
            }
            assert_eq!(
                (
                    hew_string_cursor_step(core::ptr::null(), 0).next_byte,
                    hew_string_cursor_step_back(core::ptr::null(), 0).next_byte,
                ),
                (-1, -1)
            );
        }
    }

    #[test]
    fn integer_append_checked_matches_core_fmt_across_bounds() {
        for n in [
            i64::MIN,
            i64::MIN + 1,
            -1_000_000_000_000_000_000,
            -100,
            -99,
            -10,
            -9,
            -1,
            0,
            1,
            9,
            10,
            99,
            100,
            999,
            1_000_000_000_000_000_000,
            i64::MAX - 1,
            i64::MAX,
        ] {
            // SAFETY: owned handles are released in this loop.
            unsafe {
                let s = hew_i64_to_string(n);
                assert_eq!(string_as_str(s), n.to_string());
                hew_string_drop(s);

                let mut status = -1;
                let from_empty =
                    hew_string_append_i64_checked(std::ptr::null_mut(), n, &raw mut status);
                assert_eq!(status, 0);
                assert_eq!(string_as_str(from_empty), n.to_string());
                hew_string_drop(from_empty);

                let base = string_from_str("café:");
                let appended = hew_string_append_i64_checked(base, n, &raw mut status);
                assert_eq!(status, 0);
                assert_eq!(string_as_str(appended), format!("café:{n}"));
                hew_string_drop(appended);
            }
        }
        for n in [
            0u64,
            1,
            9,
            10,
            99,
            100,
            999,
            1_000_000_000_000_000_000,
            9_999_999_999_999_999_999,
            u64::MAX - 1,
            u64::MAX,
        ] {
            // SAFETY: owned handles are released in this loop.
            unsafe {
                let s = hew_u64_to_string(n);
                assert_eq!(string_as_str(s), n.to_string());
                hew_string_drop(s);

                let mut status = -1;
                let from_empty =
                    hew_string_append_u64_checked(std::ptr::null_mut(), n, &raw mut status);
                assert_eq!(status, 0);
                assert_eq!(string_as_str(from_empty), n.to_string());
                hew_string_drop(from_empty);

                let base = string_from_str("key-");
                let appended = hew_string_append_u64_checked(base, n, &raw mut status);
                assert_eq!(status, 0);
                assert_eq!(string_as_str(appended), format!("key-{n}"));
                hew_string_drop(appended);
            }
        }
    }

    #[test]
    fn push_checked_fast_paths_preserve_index_cow_and_budget() {
        use crate::owned_value_budget::{with_value_owner, ValueOwner};

        let owner = ValueOwner::new(Some(256));
        // SAFETY: handles are owned and released symmetrically.
        unsafe {
            with_value_owner(&Some(owner.clone()), || {
                let mut status = -1;
                // Null + ASCII -> immortal, zero bytes charged.
                let mut s =
                    hew_string_push_checked(core::ptr::null_mut(), 'a' as u32, &raw mut status);
                assert_eq!(status, 0);
                assert!(hew_cabi::string::string_is_immortal(s));
                assert_eq!(owner.live_bytes(), 0);

                // Second push detaches immortal into a 16-byte heap buffer.
                s = hew_string_push_checked(s, 'b' as u32, &raw mut status);
                assert_eq!(status, 0);
                assert_eq!(owner.live_bytes(), 16);
                let addr = s;

                // Subsequent ASCII pushes stay in place with zero budget change.
                for ch in "cdefghijkl".chars() {
                    s = hew_string_push_checked(s, ch as u32, &raw mut status);
                    assert_eq!(status, 0);
                    assert_eq!(s, addr);
                    assert_eq!(owner.live_bytes(), 16);
                }
                assert_eq!(string_as_str(s), "abcdefghijkl");

                // Shared handle must copy on write and leave original intact.
                let alias = hew_string_clone(s);
                let layout = &crate::layout_intrinsics::hew_layout_val_string;
                let mut cleanup = core::ptr::null_mut();
                assert_eq!(
                    crate::owned_value_budget::materialize::hew_budget_publish_value(
                        layout,
                        (&raw const alias).cast(),
                        &raw mut cleanup,
                    ),
                    0
                );
                let detached = hew_string_push_checked(s, '!' as u32, &raw mut status);
                assert_eq!(status, 0);
                assert_ne!(detached, alias);
                assert_eq!(string_as_str(alias), "abcdefghijkl");
                assert_eq!(string_as_str(detached), "abcdefghijkl!");
                hew_string_drop_managed(alias);

                // ASCII -> non-ASCII transition reallocates with index table,
                // then pushing past INDEX_STRIDE updates the index accurately.
                let mut u = detached;
                let mut expected = String::from("abcdefghijkl!");
                u = hew_string_push_checked(u, 'é' as u32, &raw mut status);
                assert_eq!(status, 0);
                expected.push('é');
                for i in 0..80 {
                    let ch = if i % 5 == 0 { '🌍' } else { 'x' };
                    u = hew_string_push_checked(u, ch as u32, &raw mut status);
                    assert_eq!(status, 0);
                    expected.push(ch);
                }
                assert_eq!(string_as_str(u), expected.as_str());
                assert_eq!(string_scalar_len(u), expected.chars().count());
                for (idx, ch) in expected.chars().enumerate() {
                    assert_eq!(string_scalar_at(u, idx), Some(ch), "scalar {idx}");
                }
                hew_string_drop_managed(u);
                assert_eq!(owner.live_bytes(), 0);
            });
        }
    }

    #[test]
    fn char_ascii_fast_paths_match_unicode_and_multiscalar_cases() {
        use finl_unicode::categories::CharacterCategories;

        // SAFETY: char predicates and case converters accept any i32/u32.
        unsafe {
            for cp in 0..128_u32 {
                let ch = char::from_u32(cp).unwrap();
                let c = cp.cast_signed();
                assert!(hew_char_is_ascii(cp));
                assert_eq!(hew_char_is_digit(c), ch.is_ascii_digit(), "digit {cp}");
                assert_eq!(hew_char_is_upper(c), ch.is_uppercase(), "upper {cp}");
                assert_eq!(hew_char_is_lower(c), ch.is_lowercase(), "lower {cp}");
                assert_eq!(hew_char_is_letter(c), ch.is_alphabetic(), "letter {cp}");
                assert_eq!(
                    hew_char_is_alphanumeric(c),
                    ch.is_alphabetic() || ch.is_ascii_digit(),
                    "alnum {cp}"
                );
                assert_eq!(hew_char_is_whitespace(c), ch.is_whitespace(), "ws {cp}");
                assert_eq!(hew_char_is_control(cp), ch.is_control(), "ctrl {cp}");
                assert_eq!(
                    hew_char_is_punctuation(c),
                    ch.is_punctuation(),
                    "punct {cp} ({ch:?})"
                );
                assert_eq!(
                    hew_char_to_upper(c),
                    ch.to_ascii_uppercase() as i32,
                    "to_upper {cp}"
                );
                assert_eq!(
                    hew_char_to_lower(c),
                    ch.to_ascii_lowercase() as i32,
                    "to_lower {cp}"
                );
                assert_eq!(
                    hew_char_to_title(c),
                    ch.to_ascii_uppercase() as i32,
                    "to_title {cp}"
                );
                assert_eq!(hew_char_len_utf8(cp), 1, "len_utf8 {cp}");
            }

            // Multi-scalar case mappings stay unchanged (same as before).
            for ch in ['ß', 'İ', 'ﬀ', 'ﬃ', 'ŉ'] {
                let c = ch as i32;
                if ch == 'İ' {
                    assert_eq!(hew_char_to_lower(c), c);
                } else {
                    assert_eq!(hew_char_to_upper(c), c);
                }
            }
            // Invalid codepoints.
            for bad in [-1_i32, 0xD800, 0x11_0000] {
                assert!(!hew_char_is_upper(bad));
                assert!(!hew_char_is_lower(bad));
                assert!(!hew_char_is_digit(bad));
                assert!(!hew_char_is_letter(bad));
                assert!(!hew_char_is_alphanumeric(bad));
                assert!(!hew_char_is_whitespace(bad));
                assert!(!hew_char_is_punctuation(bad));
                assert_eq!(hew_char_to_upper(bad), bad);
                assert_eq!(hew_char_to_lower(bad), bad);
                assert_eq!(hew_char_to_title(bad), bad);
            }
        }
    }
}
