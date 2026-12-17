//! Hew runtime: `msgpack` module.
//!
//! Provides `MessagePack` encoding and decoding for compiled Hew programs.
//! Uses `rmp_serde` with `serde_json::Value` as the intermediate type for
//! JSON↔`MessagePack` conversion. The Hew-facing `_hew` entry points and
//! [`hew_msgpack_last_error`] exchange managed strings: the caller receives
//! one owner and releases it with `hew_string_drop`; null is the canonical
//! empty string. The raw byte-buffer codec functions below them are not part
//! of the Hew ABI surface and remain sized-block-allocator-based, freed with
//! [`hew_msgpack_free`] (which calls `buf_free`).
use hew_cabi::cabi::{cstr_to_str, malloc_bytes, str_to_malloc};
use hew_cabi::string::{string_as_str, string_from_str, HewString};
use hew_runtime::bytes::{hew_bytes_from_static, BytesTriple};
use std::ffi::{c_char, CStr};

/// The deepest nesting `to_json` converts, shared with `json.parse` and the wire codec.
const MAX_MSGPACK_DEPTH: usize = hew_codec::MAX_DEPTH;
const MALFORMED_MSGPACK_ERROR: &str = "msgpack: malformed input during depth pre-scan";

/// Last-error classification tags returned by [`hew_msgpack_last_error_kind`].
const MSGPACK_ERROR_OK: i32 = 0;
const MSGPACK_ERROR_INVALID_JSON: i32 = 1;
const MSGPACK_ERROR_UNSUPPORTED_VALUE: i32 = 2;
const MSGPACK_ERROR_INVALID_MSGPACK: i32 = 3;
const MSGPACK_ERROR_CODEC_FAILED: i32 = 4;

std::thread_local! {
    #[cfg(test)]
    static FAIL_NEXT_MSGPACK_OUTPUT_ALLOC: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

fn set_msgpack_last_error(kind: i32, msg: impl Into<String>) {
    hew_runtime::parse_error_slot::set_error_with_errno(
        hew_runtime::parse_error_slot::ErrorSlotKind::Msgpack,
        i64::from(kind),
        msg,
    );
}

fn clear_msgpack_last_error() {
    hew_runtime::parse_error_slot::clear_error(
        hew_runtime::parse_error_slot::ErrorSlotKind::Msgpack,
    );
}

fn get_msgpack_last_error() -> String {
    hew_runtime::parse_error_slot::get_error(hew_runtime::parse_error_slot::ErrorSlotKind::Msgpack)
        .unwrap_or_default()
}

fn get_msgpack_last_error_kind() -> i32 {
    match hew_runtime::parse_error_slot::get_errno(
        hew_runtime::parse_error_slot::ErrorSlotKind::Msgpack,
    ) {
        1 => MSGPACK_ERROR_INVALID_JSON,
        2 => MSGPACK_ERROR_UNSUPPORTED_VALUE,
        3 => MSGPACK_ERROR_INVALID_MSGPACK,
        0 => {
            if hew_runtime::parse_error_slot::get_error(
                hew_runtime::parse_error_slot::ErrorSlotKind::Msgpack,
            )
            .is_some()
            {
                MSGPACK_ERROR_CODEC_FAILED
            } else {
                MSGPACK_ERROR_OK
            }
        }
        _ => MSGPACK_ERROR_CODEC_FAILED,
    }
}

fn set_encode_error(err: &rmp_serde::encode::Error) {
    match err {
        rmp_serde::encode::Error::DepthLimitExceeded
        | rmp_serde::encode::Error::InvalidDataModel(_)
        | rmp_serde::encode::Error::UnknownLength
        | rmp_serde::encode::Error::Syntax(_) => {
            set_msgpack_last_error(
                MSGPACK_ERROR_UNSUPPORTED_VALUE,
                format!("msgpack: unsupported value for MessagePack: {err}"),
            );
        }
        rmp_serde::encode::Error::InvalidValueWrite(_) => {
            set_msgpack_last_error(
                MSGPACK_ERROR_CODEC_FAILED,
                format!("msgpack: failed to serialize to MessagePack: {err}"),
            );
        }
    }
}

fn set_decode_error(err: &rmp_serde::decode::Error) {
    match err {
        rmp_serde::decode::Error::InvalidMarkerRead(_)
        | rmp_serde::decode::Error::InvalidDataRead(_)
        | rmp_serde::decode::Error::Utf8Error(_)
        | rmp_serde::decode::Error::LengthMismatch(_)
        | rmp_serde::decode::Error::DepthLimitExceeded => {
            set_msgpack_last_error(
                MSGPACK_ERROR_INVALID_MSGPACK,
                format!("msgpack: invalid MessagePack input: {err}"),
            );
        }
        rmp_serde::decode::Error::TypeMismatch(_)
        | rmp_serde::decode::Error::OutOfRange
        | rmp_serde::decode::Error::Syntax(_)
        | rmp_serde::decode::Error::Uncategorized(_) => {
            set_msgpack_last_error(
                MSGPACK_ERROR_UNSUPPORTED_VALUE,
                format!("msgpack: unsupported value for JSON: {err}"),
            );
        }
    }
}

#[cfg(test)]
fn fail_next_msgpack_output_allocation() {
    FAIL_NEXT_MSGPACK_OUTPUT_ALLOC.with(|slot| slot.set(true));
}

fn take_msgpack_output_allocation_failure() -> bool {
    #[cfg(test)]
    {
        FAIL_NEXT_MSGPACK_OUTPUT_ALLOC.with(|slot| slot.replace(false))
    }
    #[cfg(not(test))]
    {
        false
    }
}

fn alloc_msgpack_bytes(bytes: &[u8]) -> *mut u8 {
    if take_msgpack_output_allocation_failure() {
        std::ptr::null_mut()
    } else {
        malloc_bytes(bytes)
    }
}

fn alloc_msgpack_string(text: &str) -> *mut c_char {
    if take_msgpack_output_allocation_failure() {
        std::ptr::null_mut()
    } else {
        str_to_malloc(text)
    }
}

fn depth_exceeded_error() -> String {
    format!("msgpack: maximum nesting depth ({MAX_MSGPACK_DEPTH}) exceeded")
}

fn malformed_msgpack_error() -> (i32, String) {
    (
        MSGPACK_ERROR_INVALID_MSGPACK,
        MALFORMED_MSGPACK_ERROR.to_owned(),
    )
}

fn read_u8(slice: &[u8], cursor: &mut usize) -> Result<u8, (i32, String)> {
    let value = *slice.get(*cursor).ok_or_else(malformed_msgpack_error)?;
    *cursor += 1;
    Ok(value)
}

fn read_u16_be(slice: &[u8], cursor: &mut usize) -> Result<u16, (i32, String)> {
    let end = cursor.checked_add(2).ok_or_else(malformed_msgpack_error)?;
    let bytes = slice
        .get(*cursor..end)
        .ok_or_else(malformed_msgpack_error)?;
    *cursor = end;
    Ok(u16::from_be_bytes([bytes[0], bytes[1]]))
}

fn read_u32_be(slice: &[u8], cursor: &mut usize) -> Result<u32, (i32, String)> {
    let end = cursor.checked_add(4).ok_or_else(malformed_msgpack_error)?;
    let bytes = slice
        .get(*cursor..end)
        .ok_or_else(malformed_msgpack_error)?;
    *cursor = end;
    Ok(u32::from_be_bytes([bytes[0], bytes[1], bytes[2], bytes[3]]))
}

fn read_f32_be(slice: &[u8], cursor: &mut usize) -> Result<f32, (i32, String)> {
    let end = cursor.checked_add(4).ok_or_else(malformed_msgpack_error)?;
    let bytes = slice
        .get(*cursor..end)
        .ok_or_else(malformed_msgpack_error)?;
    *cursor = end;
    Ok(f32::from_be_bytes([bytes[0], bytes[1], bytes[2], bytes[3]]))
}

fn read_f64_be(slice: &[u8], cursor: &mut usize) -> Result<f64, (i32, String)> {
    let end = cursor.checked_add(8).ok_or_else(malformed_msgpack_error)?;
    let bytes = slice
        .get(*cursor..end)
        .ok_or_else(malformed_msgpack_error)?;
    *cursor = end;
    Ok(f64::from_be_bytes([
        bytes[0], bytes[1], bytes[2], bytes[3], bytes[4], bytes[5], bytes[6], bytes[7],
    ]))
}

fn skip_bytes(slice: &[u8], cursor: &mut usize, len: usize) -> Result<(), (i32, String)> {
    let end = cursor
        .checked_add(len)
        .ok_or_else(malformed_msgpack_error)?;
    if end > slice.len() {
        return Err(malformed_msgpack_error());
    }
    *cursor = end;
    Ok(())
}

fn read_u32_len(slice: &[u8], cursor: &mut usize) -> Result<usize, (i32, String)> {
    let len = read_u32_be(slice, cursor)?;
    usize::try_from(len).map_err(|_| malformed_msgpack_error())
}

fn push_container(stack: &mut Vec<u64>, child_slots: u64) -> Result<(), (i32, String)> {
    stack.push(child_slots);
    if stack.len() - 1 > MAX_MSGPACK_DEPTH {
        return Err((MSGPACK_ERROR_INVALID_MSGPACK, depth_exceeded_error()));
    }
    Ok(())
}

fn check_depth(slice: &[u8]) -> Result<(), (i32, String)> {
    let mut cursor = 0usize;
    let mut stack = vec![1u64];
    let mut saw_non_finite_float = false;

    while let Some(remaining) = stack.last_mut() {
        if *remaining == 0 {
            stack.pop();
            continue;
        }
        *remaining -= 1;

        let opcode = read_u8(slice, &mut cursor)?;
        match opcode {
            0x00..=0x7f | 0xc0 | 0xc2 | 0xc3 | 0xe0..=0xff => {}
            0x80..=0x8f => push_container(&mut stack, u64::from(opcode & 0x0f) * 2)?,
            0x90..=0x9f => push_container(&mut stack, u64::from(opcode & 0x0f))?,
            0xa0..=0xbf => skip_bytes(slice, &mut cursor, usize::from(opcode & 0x1f))?,
            0xc1 => return Err(malformed_msgpack_error()),
            0xc4 | 0xd9 => {
                let len = usize::from(read_u8(slice, &mut cursor)?);
                skip_bytes(slice, &mut cursor, len)?;
            }
            0xc5 | 0xda => {
                let len = usize::from(read_u16_be(slice, &mut cursor)?);
                skip_bytes(slice, &mut cursor, len)?;
            }
            0xc6 | 0xdb => {
                let len = read_u32_len(slice, &mut cursor)?;
                skip_bytes(slice, &mut cursor, len)?;
            }
            0xc7 => {
                let len = usize::from(read_u8(slice, &mut cursor)?);
                skip_bytes(slice, &mut cursor, len + 1)?;
            }
            0xc8 => {
                let len = usize::from(read_u16_be(slice, &mut cursor)?);
                skip_bytes(slice, &mut cursor, len + 1)?;
            }
            0xc9 => {
                let len = usize::try_from(read_u32_be(slice, &mut cursor)?)
                    .map_err(|_| malformed_msgpack_error())?;
                let len = len.checked_add(1).ok_or_else(malformed_msgpack_error)?;
                skip_bytes(slice, &mut cursor, len)?;
            }
            0xca => {
                if !read_f32_be(slice, &mut cursor)?.is_finite() {
                    saw_non_finite_float = true;
                }
            }
            0xcb => {
                if !read_f64_be(slice, &mut cursor)?.is_finite() {
                    saw_non_finite_float = true;
                }
            }
            0xce | 0xd2 => skip_bytes(slice, &mut cursor, 4)?,
            0xcf | 0xd3 => skip_bytes(slice, &mut cursor, 8)?,
            0xcc | 0xd0 => skip_bytes(slice, &mut cursor, 1)?,
            0xcd | 0xd1 | 0xd4 => skip_bytes(slice, &mut cursor, 2)?,
            0xd5 => skip_bytes(slice, &mut cursor, 3)?,
            0xd6 => skip_bytes(slice, &mut cursor, 5)?,
            0xd7 => skip_bytes(slice, &mut cursor, 9)?,
            0xd8 => skip_bytes(slice, &mut cursor, 17)?,
            0xdc => push_container(&mut stack, u64::from(read_u16_be(slice, &mut cursor)?))?,
            0xdd => push_container(&mut stack, u64::from(read_u32_be(slice, &mut cursor)?))?,
            0xde => push_container(
                &mut stack,
                u64::from(read_u16_be(slice, &mut cursor)?)
                    .checked_mul(2)
                    .ok_or_else(malformed_msgpack_error)?,
            )?,
            0xdf => push_container(
                &mut stack,
                u64::from(read_u32_be(slice, &mut cursor)?)
                    .checked_mul(2)
                    .ok_or_else(malformed_msgpack_error)?,
            )?,
        }

        while matches!(stack.last(), Some(0)) {
            stack.pop();
        }
    }

    if cursor != slice.len() {
        return Err(malformed_msgpack_error());
    }

    if saw_non_finite_float {
        return Err((
            MSGPACK_ERROR_UNSUPPORTED_VALUE,
            "msgpack: non-finite float cannot be represented in JSON".to_owned(),
        ));
    }

    Ok(())
}

// ---------------------------------------------------------------------------
// C ABI exports
// ---------------------------------------------------------------------------

/// Convert a JSON string to `MessagePack` binary.
///
/// Parses the JSON string, serializes it as `MessagePack`, and returns a
/// `malloc`-allocated buffer. The length is written to `out_len`. Returns null
/// on parse error or serialization failure.
///
/// Call [`hew_msgpack_last_error`] to retrieve this actor's failure reason.
///
/// # Safety
///
/// `json_str` must be a valid NUL-terminated C string.
/// `out_len` must be a valid pointer to a `usize`.
pub unsafe extern "C" fn hew_msgpack_from_json(
    json_str: *const c_char,
    out_len: *mut usize,
) -> *mut u8 {
    if json_str.is_null() || out_len.is_null() {
        set_msgpack_last_error(MSGPACK_ERROR_CODEC_FAILED, "msgpack: null JSON input");
        return std::ptr::null_mut();
    }
    // SAFETY: json_str is a valid NUL-terminated C string per caller contract.
    let Some(s) = (unsafe { cstr_to_str(json_str) }) else {
        set_msgpack_last_error(
            MSGPACK_ERROR_INVALID_JSON,
            "msgpack: JSON input was not valid UTF-8",
        );
        return std::ptr::null_mut();
    };
    let value = match serde_json::from_str::<serde_json::Value>(s) {
        Ok(value) => value,
        Err(err) => {
            set_msgpack_last_error(
                MSGPACK_ERROR_INVALID_JSON,
                format!("msgpack: failed to parse JSON input: {err}"),
            );
            return std::ptr::null_mut();
        }
    };
    let bytes = match rmp_serde::to_vec(&value) {
        Ok(bytes) => bytes,
        Err(err) => {
            set_encode_error(&err);
            return std::ptr::null_mut();
        }
    };
    let ptr = alloc_msgpack_bytes(&bytes);
    if ptr.is_null() {
        set_msgpack_last_error(
            MSGPACK_ERROR_CODEC_FAILED,
            "msgpack: allocation failed while returning encoded bytes",
        );
        // SAFETY: out_len is a valid pointer per caller contract.
        unsafe { *out_len = 0 };
        return std::ptr::null_mut();
    }
    // SAFETY: out_len is a valid pointer per caller contract.
    unsafe { *out_len = bytes.len() };
    clear_msgpack_last_error();
    ptr
}

/// Convert `MessagePack` binary to a JSON string.
///
/// Deserializes the `MessagePack` data into `serde_json::Value`, then serializes
/// it as JSON. Returns a `malloc`-allocated, NUL-terminated C string. Returns
/// null on deserialization or serialization failure.
///
/// Call [`hew_msgpack_last_error`] to retrieve this actor's parse failure.
///
/// # Safety
///
/// `data` must point to at least `len` readable bytes.
#[must_use]
pub unsafe extern "C" fn hew_msgpack_to_json(data: *const u8, len: usize) -> *mut c_char {
    if data.is_null() || len == 0 {
        set_msgpack_last_error(MSGPACK_ERROR_CODEC_FAILED, "msgpack: invalid input buffer");
        return std::ptr::null_mut();
    }
    // SAFETY: data is valid for len bytes per caller contract.
    let slice = unsafe { std::slice::from_raw_parts(data, len) };
    if let Err((kind, err)) = check_depth(slice) {
        set_msgpack_last_error(kind, err);
        return std::ptr::null_mut();
    }
    let value = match rmp_serde::from_slice::<serde_json::Value>(slice) {
        Ok(value) => value,
        Err(err) => {
            set_decode_error(&err);
            return std::ptr::null_mut();
        }
    };
    let json = match serde_json::to_string(&value) {
        Ok(json) => json,
        Err(err) => {
            set_msgpack_last_error(
                MSGPACK_ERROR_UNSUPPORTED_VALUE,
                format!("msgpack: failed to serialize JSON output: {err}"),
            );
            return std::ptr::null_mut();
        }
    };
    let ptr = alloc_msgpack_string(&json);
    if ptr.is_null() {
        set_msgpack_last_error(
            MSGPACK_ERROR_CODEC_FAILED,
            "msgpack: allocation failed while returning JSON",
        );
        return std::ptr::null_mut();
    }
    clear_msgpack_last_error();
    ptr
}

/// Return this actor's last `MessagePack` error.
///
/// Returns an owned managed string; release it with `hew_string_drop`.
/// Returns canonical empty (null) when the most recent codec call succeeded.
/// Reading does not consume the detail; a later successful codec call clears it.
#[no_mangle]
#[must_use]
pub extern "C" fn hew_msgpack_last_error() -> *mut HewString {
    string_from_str(&get_msgpack_last_error())
}

/// Return the structured error kind for this actor's last `MessagePack` error.
///
/// Discriminants:
/// - `0`: ok (no error)
/// - `1`: invalid JSON input (`InvalidJson`)
/// - `2`: valid value that cannot be represented in the target format (`UnsupportedValue`)
/// - `3`: malformed, truncated, or too-deep `MessagePack` input (`InvalidMsgpack`)
/// - `4`: other codec, empty/null buffer, or allocation failure (`CodecFailed`)
#[no_mangle]
#[must_use]
pub extern "C" fn hew_msgpack_last_error_kind() -> i32 {
    get_msgpack_last_error_kind()
}

/// Free a `malloc_bytes` buffer previously returned by a `hew_msgpack_*`
/// **encode** function (e.g. [`hew_msgpack_encode`]) — i.e. an opaque `*mut u8`
/// byte buffer.
///
/// This does **not** cover `to_json` results: those are header-aware Hew
/// strings and are released through `hew_string_drop` / `free_cstring`, never
/// here. Passing a `to_json` string (or any header-aware C string) to this
/// function would free `data` instead of the allocation base and corrupt the
/// heap.
///
/// # Safety
///
/// `ptr` must be a pointer previously returned by a `hew_msgpack_*` byte-buffer
/// (encode) function, and must not have been freed already.
pub unsafe extern "C" fn hew_msgpack_free(ptr: *mut u8) {
    if ptr.is_null() {
        return;
    }
    // SAFETY: ptr is a malloc_bytes buffer and has not been freed.
    unsafe { hew_cabi::mem::buf_free(ptr.cast()) }; // CSTRING-FREE: sized-block (hew_msgpack_free: opaque *mut u8 encode buffers = malloc_bytes; to_json strings drop via hew_string_drop, NOT here)
}

// ---------------------------------------------------------------------------
// BytesTriple-ABI wrappers (used by std/encoding/msgpack/msgpack.hew)
//
// All `_hew` entry points follow the v0.5 BytesTriple ABI (mirrors
// std/encoding/compress):
//   - `bytes` input args are passed as `*const BytesTriple` (by-pointer consumer).
//   - `bytes` return values are returned as `BytesTriple` by value, with a
//     matching `_raw` sibling that writes through a caller-supplied
//     `*mut BytesTriple` for the compiler's call-site out-pointer path.
//
// The previous HewVec-returning shape silently misread as a `BytesTriple` at
// the codegen boundary (a `*mut HewVec` pointer reinterpreted as
// `{ptr, offset, len}`), so `bytes.len()` on a from_json result read garbage —
// passing the `len() > 0` round-trip assertions but failing the `len() == 0`
// invalid-input assertion. Codegen now classifies every `-> bytes` return and
// passes every `bytes` argument by pointer unconditionally — no per-symbol
// allowlist — so these symbols are handled by that uniform rule.
// ---------------------------------------------------------------------------

/// Extract a byte slice from a `BytesTriple` by-pointer consumer argument.
///
/// Returns an empty slice for a null pointer or a zero-length triple.
///
/// # Safety
///
/// If non-null, `triple` must point to a live `BytesTriple` whose payload
/// is valid for at least `offset + len` bytes.
unsafe fn bytes_slice_from_triple<'a>(triple: *const BytesTriple) -> &'a [u8] {
    if triple.is_null() {
        return &[];
    }
    // SAFETY: caller guarantees triple is non-null and valid.
    let t = unsafe { &*triple };
    if t.len == 0 || t.ptr.is_null() {
        return &[];
    }
    let offset = t.offset as usize;
    let len = t.len as usize;
    // SAFETY: t.ptr + offset is valid for len bytes per BytesTriple invariant.
    unsafe { std::slice::from_raw_parts(t.ptr.add(offset), len) }
}

/// Allocate a `BytesTriple` from a byte slice via the runtime allocator.
fn bytes_triple_from_slice(data: &[u8]) -> BytesTriple {
    if data.is_empty() {
        return BytesTriple {
            ptr: std::ptr::null_mut(),
            offset: 0,
            len: 0,
        };
    }
    let Ok(len) = u32::try_from(data.len()) else {
        // Saturating here would hand back a silently truncated buffer that
        // reports success, so refuse the conversion instead.
        set_msgpack_last_error(
            MSGPACK_ERROR_CODEC_FAILED,
            format!(
                "msgpack: encoded output of {} bytes exceeds the maximum a bytes value can hold",
                data.len()
            ),
        );
        return BytesTriple {
            ptr: std::ptr::null_mut(),
            offset: 0,
            len: 0,
        };
    };
    // SAFETY: data is valid for len bytes; hew_bytes_from_static copies the slice.
    unsafe { hew_bytes_from_static(data.as_ptr(), len) }
}

/// Encode a JSON string to `MessagePack` bytes, returning a `BytesTriple`.
///
/// Returns an empty `BytesTriple` ({null, 0, 0}) on invalid JSON or null input.
///
/// # Safety
///
/// `json` must be null (canonical empty) or a live managed string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_msgpack_from_json_hew(json: *const HewString) -> BytesTriple {
    // SAFETY: the caller borrows a live managed string or canonical empty handle.
    let s = unsafe { string_as_str(json) };
    let value = match serde_json::from_str::<serde_json::Value>(s) {
        Ok(value) => value,
        Err(err) => {
            set_msgpack_last_error(
                MSGPACK_ERROR_INVALID_JSON,
                format!("msgpack: failed to parse JSON input: {err}"),
            );
            return BytesTriple {
                ptr: std::ptr::null_mut(),
                offset: 0,
                len: 0,
            };
        }
    };
    let bytes = match rmp_serde::to_vec(&value) {
        Ok(bytes) => bytes,
        Err(err) => {
            set_encode_error(&err);
            return BytesTriple {
                ptr: std::ptr::null_mut(),
                offset: 0,
                len: 0,
            };
        }
    };
    clear_msgpack_last_error();
    bytes_triple_from_slice(&bytes)
}

/// Decode a `bytes` `BytesTriple` of `MessagePack` data to a JSON string.
///
/// Returns an owned managed string; release it with `hew_string_drop`.
/// Returns null on error or null/empty input.
///
/// # Safety
///
/// `v` must be null or a valid `*const BytesTriple`.
#[no_mangle]
pub unsafe extern "C" fn hew_msgpack_to_json_hew(v: *const BytesTriple) -> *mut HewString {
    // SAFETY: v is null-or-valid per caller contract.
    let bytes = unsafe { bytes_slice_from_triple(v) };
    if bytes.is_empty() {
        set_msgpack_last_error(MSGPACK_ERROR_CODEC_FAILED, "msgpack: invalid input buffer");
        return std::ptr::null_mut();
    }
    // SAFETY: bytes slice is valid for its length.
    let json_ptr = unsafe { hew_msgpack_to_json(bytes.as_ptr(), bytes.len()) };
    if json_ptr.is_null() {
        return std::ptr::null_mut();
    }
    // SAFETY: json_ptr is a valid NUL-terminated C string from hew_msgpack_to_json,
    // which serializes through serde_json and therefore always produces valid UTF-8.
    let json = unsafe { CStr::from_ptr(json_ptr) }
        .to_str()
        .unwrap_or_default()
        .to_owned();
    // SAFETY: json_ptr came from hew_msgpack_to_json's header-aware C-string allocation.
    unsafe { hew_cabi::cabi::free_cstring(json_ptr) }; // CSTRING-FREE: str-open (bridges hew_msgpack_to_json's header-aware C-string output into a managed string)
    string_from_str(&json)
}

// ---------------------------------------------------------------------------
// Tests
// ---------------------------------------------------------------------------

#[cfg(test)]
mod tests {
    use super::*;
    use hew_cabi::string::string_release;
    use std::ffi::CString;

    /// Read and release a managed string returned by `hew_msgpack_last_error`.
    unsafe fn read_and_free_managed(ptr: *mut HewString) -> String {
        // SAFETY: ptr is null or a live managed string owner per caller.
        let s = unsafe { string_as_str(ptr) }.to_owned();
        // SAFETY: null is a documented no-op release; otherwise this test holds
        // the only owner of `ptr`.
        unsafe { string_release(ptr) };
        s
    }

    #[test]
    fn json_output_allocation_failure_preserves_failure_reason() {
        let encoded = [0x81, 0xa1, b'x', 0x01];
        clear_msgpack_last_error();
        fail_next_msgpack_output_allocation();
        // SAFETY: encoded is a valid readable MessagePack buffer.
        let ptr = unsafe { hew_msgpack_to_json(encoded.as_ptr(), encoded.len()) };
        assert!(ptr.is_null());
        assert_eq!(hew_msgpack_last_error_kind(), MSGPACK_ERROR_CODEC_FAILED);
        assert_eq!(
            get_msgpack_last_error(),
            "msgpack: allocation failed while returning JSON"
        );
    }

    #[cfg(not(target_arch = "wasm32"))]
    mod properties {
        use super::*;
        use crate::json::tests::{build_json, read_json, value_tree};
        use crate::json::{hew_json_free, hew_json_parse, hew_json_stringify};
        use proptest::prelude::*;

        proptest! {
            #![proptest_config(ProptestConfig::with_cases(64))]

            #[test]
            fn msgpack_roundtrip_agrees_with_json(tree in value_tree(), depth in 0..=8) {
                let model = (0..depth).fold(tree, |child, level| {
                    if level % 2 == 0 { serde_json::json!([child]) } else { serde_json::json!({"child": child}) }
                });
                let value = build_json(&model);
                // SAFETY: the builders and codec calls return owned values. The input
                // strings and byte buffers stay live through their last read.
                unsafe {
                    let input = hew_json_stringify(value);
                    hew_json_free(value);
                    let c_input = CString::new(string_as_str(input)).unwrap();
                    let mut len = 0;
                    let buf = hew_msgpack_from_json(c_input.as_ptr(), &raw mut len);
                    assert!(!buf.is_null() && len > 0);
                    let wire = rmp_serde::from_slice::<serde_json::Value>(
                        std::slice::from_raw_parts(buf, len)
                    );
                    set_msgpack_last_error(MSGPACK_ERROR_INVALID_MSGPACK, "previous decode failed");
                    let output = hew_msgpack_to_json(buf, len);
                    hew_msgpack_free(buf);
                    assert!(!output.is_null());
                    let raw = serde_json::from_slice::<serde_json::Value>(
                        CStr::from_ptr(output).to_bytes()
                    );
                    hew_cabi::cabi::free_cstring(output); // CSTRING-FREE: str-open (decoded JSON)
                    prop_assert_eq!(hew_msgpack_last_error_kind(), MSGPACK_ERROR_OK);
                    prop_assert_eq!(read_and_free_managed(hew_msgpack_last_error()), "");

                    let encoded = hew_msgpack_from_json_hew(input);
                    string_release(input);
                    set_msgpack_last_error(MSGPACK_ERROR_INVALID_MSGPACK, "previous decode failed");
                    let decoded = hew_msgpack_to_json_hew(&raw const encoded);
                    hew_runtime::bytes::hew_bytes_drop(encoded.ptr);
                    assert!(!decoded.is_null());
                    let parsed = hew_json_parse(decoded);
                    string_release(decoded);
                    assert!(!parsed.is_null());
                    prop_assert_eq!(&read_json(parsed), &model);
                    prop_assert_eq!(&wire.unwrap(), &model);
                    prop_assert_eq!(raw.unwrap(), model);
                    prop_assert_eq!(hew_msgpack_last_error_kind(), MSGPACK_ERROR_OK);
                    prop_assert_eq!(read_and_free_managed(hew_msgpack_last_error()), "");
                }
            }
        }
    }

    #[test]
    fn null_inputs_return_null() {
        let mut len: usize = 0;

        // SAFETY: Testing null-safety of all functions.
        unsafe {
            assert!(hew_msgpack_from_json(std::ptr::null(), &raw mut len).is_null());
            assert!(hew_msgpack_to_json(std::ptr::null(), 10).is_null());
            assert!(hew_msgpack_to_json([0u8].as_ptr(), 0).is_null());
        }
    }

    // ----- Null-pointer safety (per-function) -----

    #[test]
    fn from_json_null_out_len_returns_null() {
        let json = CString::new("42").unwrap();
        // SAFETY: testing null out_len.
        unsafe {
            assert!(hew_msgpack_from_json(json.as_ptr(), std::ptr::null_mut()).is_null());
        }
    }

    #[test]
    fn free_null_is_noop() {
        // SAFETY: freeing null must be a safe no-op.
        unsafe { hew_msgpack_free(std::ptr::null_mut()) };
    }

    // ----- Malformed / invalid input -----

    #[test]
    fn from_json_invalid_json_returns_null() {
        let bad = CString::new("{not valid json}").unwrap();
        let mut len: usize = 0;
        // SAFETY: bad is a valid C string; len is a valid pointer.
        unsafe {
            assert!(hew_msgpack_from_json(bad.as_ptr(), &raw mut len).is_null());
        }
    }

    #[test]
    fn to_json_malformed_msgpack_returns_null() {
        // bin32 header (0xC6) claiming 256 bytes, but only 2 bytes follow.
        let garbage: &[u8] = &[0xC6, 0x00, 0x00, 0x01, 0x00, 0xAA, 0xBB];
        // SAFETY: garbage is a valid buffer.
        unsafe {
            assert!(hew_msgpack_to_json(garbage.as_ptr(), garbage.len()).is_null());
        }
    }

    #[test]
    fn to_json_truncated_msgpack_returns_null() {
        // Encode a valid value, then truncate it.
        let full = rmp_serde::to_vec(&serde_json::json!({"key": "value"})).unwrap();
        let truncated = &full[..full.len() / 2];
        // SAFETY: truncated is a valid buffer.
        unsafe {
            assert!(hew_msgpack_to_json(truncated.as_ptr(), truncated.len()).is_null());
        }
    }

    #[test]
    fn to_json_rejects_deeply_nested_arrays_before_deserializing() {
        let mut nested = vec![0x91; 10_000];
        nested.push(0xc0);

        // SAFETY: nested is a valid buffer.
        unsafe {
            assert!(hew_msgpack_to_json(nested.as_ptr(), nested.len()).is_null());
            assert_eq!(
                read_and_free_managed(hew_msgpack_last_error()),
                depth_exceeded_error()
            );
        }
    }

    #[test]
    fn to_json_rejects_deeply_nested_maps_before_deserializing() {
        let mut nested = vec![0x81; 200];
        nested.push(0xc0);

        // SAFETY: nested is a valid buffer.
        unsafe {
            assert!(hew_msgpack_to_json(nested.as_ptr(), nested.len()).is_null());
            assert_eq!(
                read_and_free_managed(hew_msgpack_last_error()),
                depth_exceeded_error()
            );
        }
    }

    #[test]
    fn to_json_output_always_parses_as_json() {
        for depth in 1..=200 {
            let mut nested = vec![0x91; depth];
            nested.push(0xc0);
            // SAFETY: nested is a valid buffer; each result is released once.
            unsafe {
                let out = hew_msgpack_to_json(nested.as_ptr(), nested.len());
                if out.is_null() {
                    assert!(depth > MAX_MSGPACK_DEPTH, "depth {depth} refused");
                    continue;
                }
                let text = CStr::from_ptr(out).to_str().unwrap().to_owned();
                hew_cabi::cabi::free_cstring(out);
                let doc = crate::test_string::ManagedString::new(&text);
                let value = crate::json::hew_json_parse(doc.as_ptr());
                assert!(!value.is_null(), "json.parse refuses depth {depth}");
                crate::json::hew_json_free(value);
            }
        }
    }

    #[test]
    fn nesting_cap_is_one_constant_across_json_msgpack_and_codec() {
        use hew_codec::{Format, Source, MAX_DEPTH};

        assert_eq!(MAX_MSGPACK_DEPTH, MAX_DEPTH);
        for depth in [MAX_DEPTH, MAX_DEPTH + 1] {
            let accepted = depth == MAX_DEPTH;
            let json = format!("{}1{}", "[".repeat(depth), "]".repeat(depth));
            let mut msgpack = vec![0x91; depth];
            msgpack.push(0x01);

            let doc = crate::test_string::ManagedString::new(&json);
            // SAFETY: doc is a live managed string; the result is released once.
            let parsed = unsafe { crate::json::hew_json_parse(doc.as_ptr()) };
            assert_eq!(!parsed.is_null(), accepted, "json.parse at depth {depth}");
            if !parsed.is_null() {
                // SAFETY: parsed came from hew_json_parse.
                unsafe { crate::json::hew_json_free(parsed) };
            }

            // SAFETY: msgpack is a valid buffer; the result is released once.
            unsafe {
                let out = hew_msgpack_to_json(msgpack.as_ptr(), msgpack.len());
                assert_eq!(!out.is_null(), accepted, "msgpack.to_json at depth {depth}");
                if !out.is_null() {
                    hew_cabi::cabi::free_cstring(out);
                }
            }

            assert_eq!(
                Source::new(Format::Json, json.as_bytes()).is_ok(),
                accepted,
                "codec json at depth {depth}"
            );
            assert_eq!(
                Source::new(Format::Msgpack, &msgpack).is_ok(),
                accepted,
                "codec msgpack at depth {depth}"
            );
        }
    }

    #[test]
    fn to_json_never_writes_a_number_json_parse_refuses() {
        // float64 infinity and NaN have no JSON number form and are refused as UnsupportedValue.
        for bits in [f64::INFINITY, f64::NEG_INFINITY, f64::NAN] {
            let mut msgpack = vec![0x91, 0xcb];
            msgpack.extend_from_slice(&bits.to_be_bytes());
            // SAFETY: msgpack is a valid buffer.
            unsafe {
                let out = hew_msgpack_to_json(msgpack.as_ptr(), msgpack.len());
                assert!(out.is_null(), "{bits} must be refused for JSON output");
                assert_eq!(
                    hew_msgpack_last_error_kind(),
                    MSGPACK_ERROR_UNSUPPORTED_VALUE
                );
                assert!(read_and_free_managed(hew_msgpack_last_error()).contains("non-finite"));
            }
        }
        // float32 infinity and NaN are refused the same way.
        for bits in [f32::INFINITY, f32::NEG_INFINITY, f32::NAN] {
            let mut msgpack = vec![0x91, 0xca];
            msgpack.extend_from_slice(&bits.to_be_bytes());
            // SAFETY: msgpack is a valid buffer.
            unsafe {
                let out = hew_msgpack_to_json(msgpack.as_ptr(), msgpack.len());
                assert!(out.is_null(), "{bits} must be refused for JSON output");
                assert_eq!(
                    hew_msgpack_last_error_kind(),
                    MSGPACK_ERROR_UNSUPPORTED_VALUE
                );
            }
        }
    }

    #[test]
    fn error_kind_classifies_json_unsupported_malformed_and_codec_failures() {
        let mut len: usize = 0;

        // 1. InvalidJson
        let bad_json = CString::new("{not valid json").unwrap();
        // SAFETY: bad_json is a valid C string; len is writable.
        unsafe {
            assert!(hew_msgpack_from_json(bad_json.as_ptr(), &raw mut len).is_null());
            assert_eq!(hew_msgpack_last_error_kind(), MSGPACK_ERROR_INVALID_JSON);
            assert!(read_and_free_managed(hew_msgpack_last_error()).contains("parse JSON"));
        }

        // 2. UnsupportedValue (MessagePack binary buffer and non-string map key)
        let bin_payload: &[u8] = &[0xc4, 0x02, 0xde, 0xad];
        // SAFETY: bin_payload is a valid buffer.
        unsafe {
            assert!(hew_msgpack_to_json(bin_payload.as_ptr(), bin_payload.len()).is_null());
            assert_eq!(
                hew_msgpack_last_error_kind(),
                MSGPACK_ERROR_UNSUPPORTED_VALUE
            );
        }
        let int_key_map: &[u8] = &[0x81, 0x01, 0x02];
        // SAFETY: int_key_map is a valid buffer.
        unsafe {
            assert!(hew_msgpack_to_json(int_key_map.as_ptr(), int_key_map.len()).is_null());
            assert_eq!(
                hew_msgpack_last_error_kind(),
                MSGPACK_ERROR_UNSUPPORTED_VALUE
            );
        }

        // 3. InvalidMsgpack (reserved 0xc1 and truncated array)
        let reserved: &[u8] = &[0xc1];
        let truncated: &[u8] = &[0x92, 0x01];
        // SAFETY: reserved and truncated are valid buffers.
        unsafe {
            assert!(hew_msgpack_to_json(reserved.as_ptr(), reserved.len()).is_null());
            assert_eq!(hew_msgpack_last_error_kind(), MSGPACK_ERROR_INVALID_MSGPACK);
            assert!(hew_msgpack_to_json(truncated.as_ptr(), truncated.len()).is_null());
            assert_eq!(hew_msgpack_last_error_kind(), MSGPACK_ERROR_INVALID_MSGPACK);
        }

        // 4. CodecFailed (null triple preserves exact message and kind=4)
        // SAFETY: null triple is an accepted empty input.
        unsafe {
            assert!(hew_msgpack_to_json_hew(std::ptr::null()).is_null());
            assert_eq!(hew_msgpack_last_error_kind(), MSGPACK_ERROR_CODEC_FAILED);
            assert_eq!(
                read_and_free_managed(hew_msgpack_last_error()),
                "msgpack: invalid input buffer"
            );
        }

        // 5. Success clears kind back to 0.
        let valid = [0x90_u8];
        // SAFETY: valid is a valid buffer.
        unsafe {
            let out = hew_msgpack_to_json(valid.as_ptr(), valid.len());
            assert!(!out.is_null());
            assert_eq!(hew_msgpack_last_error_kind(), MSGPACK_ERROR_OK);
            assert_eq!(read_and_free_managed(hew_msgpack_last_error()), "");
            hew_cabi::cabi::free_cstring(out);
        }
    }

    #[test]
    fn to_json_allows_empty_array() {
        let empty_array = [0x90u8];

        // SAFETY: empty_array is a valid buffer.
        unsafe {
            let json = hew_msgpack_to_json(empty_array.as_ptr(), empty_array.len());
            assert!(!json.is_null());
            assert_eq!(CStr::from_ptr(json).to_str().unwrap(), "[]");
            assert_eq!(read_and_free_managed(hew_msgpack_last_error()), "");
            hew_cabi::cabi::free_cstring(json); // CSTRING-FREE: str-open (to_json json)
        }
    }

    // ----- malloc_bytes migration: sentinel and large-buffer coverage -----
    // These tests confirm that malloc_bytes (from hew-cabi) is used correctly
    // at the four migrated call sites. The canonical helper always returns a
    // non-null sentinel even when the encoded byte slice is empty; in practice
    // rmp_serde never produces a zero-length encoding, so these tests focus on
    // the smallest-possible (single-byte) encoding and a 4 KiB payload.

    #[test]
    fn from_json_large_payload_produces_nonnull_buffer() {
        // Build a JSON array of 1024 integers (≈4 KiB encoded).
        let entries: Vec<String> = (0..1024).map(|i| i.to_string()).collect();
        let json = format!("[{}]", entries.join(","));
        let c_json = CString::new(json).unwrap();
        let mut len: usize = 0;
        // SAFETY: c_json is a valid C string; len is a valid pointer.
        unsafe {
            let buf = hew_msgpack_from_json(c_json.as_ptr(), &raw mut len);
            assert!(
                !buf.is_null(),
                "from_json must return non-null for large payload"
            );
            assert!(len > 0);
            // Decode and spot-check the first element.
            let slice = std::slice::from_raw_parts(buf, len);
            let value: serde_json::Value = rmp_serde::from_slice(slice).unwrap();
            assert!(value.is_array());
            assert_eq!(value.as_array().unwrap().len(), 1024);
            hew_msgpack_free(buf);
        }
    }
}
