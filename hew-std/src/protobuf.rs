//! Hew runtime: Protocol Buffers wire-format encode/decode (schema-less).
//!
//! Provides dynamic protobuf message construction, serialization, and field
//! access for compiled Hew programs without requiring `.proto` schemas at
//! compile time. Each message is a bag of `(field_number, wire_type, value)`
//! tuples. String fields borrow managed [`HewString`] handles and text
//! results transfer an independent managed owner; null is the canonical
//! empty string. All returned [`HewProtoMsg`] pointers are heap-allocated via
//! `Box` and must be freed with [`hew_proto_msg_free`].
use hew_cabi::cabi::malloc_bytes;
use hew_cabi::string::{string_as_str, string_from_str, HewString};

use hew_codec::protobuf::Message;

/// A message handle: its fields and the heap-budget charge for them.
#[derive(Debug, Default)]
pub struct HewProtoMsg {
    message: Message,
    /// The fields' size, charged to the actor that last grew them.
    charge: hew_runtime::owned_value_budget::ForeignCharge,
}

impl HewProtoMsg {
    /// Charge the message's size with `value` set, then set it. A refusal
    /// leaves the message unchanged.
    fn set_checked(&mut self, field_number: u32, value: ProtoValue) -> i32 {
        let bytes = self.message.retained_bytes_with(field_number, &value);
        let identity = core::ptr::from_ref(self) as usize;
        if self.charge.resize(identity, bytes).is_err() {
            return hew_cabi::managed::HEAP_EXCEEDED;
        }
        self.message.set_field(field_number, value);
        0
    }
}
use hew_codec::protobuf::Value as ProtoValue;

// ---------------------------------------------------------------------------
// C ABI exports
// ---------------------------------------------------------------------------

/// Create a new, empty protobuf message.
#[no_mangle]
pub extern "C" fn hew_proto_msg_new() -> *mut HewProtoMsg {
    Box::into_raw(Box::<HewProtoMsg>::default())
}

/// Set a varint field (int32/int64/uint32/uint64/bool/enum).
///
/// Every setter charges the message's new size to the running actor's
/// budget first and returns `HEAP_EXCEEDED`, leaving the message
/// unchanged, when the actor cannot hold it.
///
/// # Safety
///
/// `msg` must be a valid pointer returned by [`hew_proto_msg_new`] or
/// [`hew_proto_msg_decode`].
#[no_mangle]
pub unsafe extern "C" fn hew_proto_msg_set_varint_checked(
    msg: *mut HewProtoMsg,
    field_number: u32,
    value: u64,
) -> i32 {
    if msg.is_null() {
        return 0;
    }
    // SAFETY: msg is a valid HewProtoMsg pointer per caller contract.
    let m = unsafe { &mut *msg };
    m.set_checked(field_number, ProtoValue::Varint(value))
}

/// Set a fixed64 field (fixed64/sfixed64/double).
///
/// # Safety
///
/// `msg` must be a valid pointer returned by [`hew_proto_msg_new`] or
/// [`hew_proto_msg_decode`].
pub unsafe extern "C" fn hew_proto_msg_set_fixed64(
    msg: *mut HewProtoMsg,
    field_number: u32,
    value: u64,
) -> i32 {
    if msg.is_null() {
        return 0;
    }
    // SAFETY: msg is a valid HewProtoMsg pointer per caller contract.
    let m = unsafe { &mut *msg };
    m.set_checked(field_number, ProtoValue::Fixed64(value))
}

/// Set a fixed32 field (fixed32/sfixed32/float).
///
/// # Safety
///
/// `msg` must be a valid pointer returned by [`hew_proto_msg_new`] or
/// [`hew_proto_msg_decode`].
pub unsafe extern "C" fn hew_proto_msg_set_fixed32(
    msg: *mut HewProtoMsg,
    field_number: u32,
    value: u32,
) -> i32 {
    if msg.is_null() {
        return 0;
    }
    // SAFETY: msg is a valid HewProtoMsg pointer per caller contract.
    let m = unsafe { &mut *msg };
    m.set_checked(field_number, ProtoValue::Fixed32(value))
}

/// Set a length-delimited field (bytes/string/nested message).
///
/// # Safety
///
/// `msg` must be a valid pointer returned by [`hew_proto_msg_new`] or
/// [`hew_proto_msg_decode`]. If `len > 0`, `data` must point to at least
/// `len` readable bytes.
pub unsafe extern "C" fn hew_proto_msg_set_bytes(
    msg: *mut HewProtoMsg,
    field_number: u32,
    data: *const u8,
    len: usize,
) -> i32 {
    if msg.is_null() {
        return 0;
    }
    let bytes = if data.is_null() || len == 0 {
        Vec::new()
    } else {
        // SAFETY: data is valid for len bytes per caller contract.
        unsafe { std::slice::from_raw_parts(data, len) }.to_vec()
    };
    // SAFETY: msg is a valid HewProtoMsg pointer per caller contract.
    let m = unsafe { &mut *msg };
    m.set_checked(field_number, ProtoValue::Bytes(bytes))
}

/// Set a string field (convenience wrapper around [`hew_proto_msg_set_bytes`]).
///
/// # Safety
///
/// `msg` must be a valid pointer returned by [`hew_proto_msg_new`] or
/// [`hew_proto_msg_decode`]. `s` must be null (canonical empty) or a live
/// managed string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_proto_msg_set_string_checked(
    msg: *mut HewProtoMsg,
    field_number: u32,
    s: *const HewString,
) -> i32 {
    if msg.is_null() {
        return 0;
    }
    // SAFETY: s is null (canonical empty) or a live managed string handle.
    let bytes = unsafe { string_as_str(s) }.as_bytes().to_vec();
    // SAFETY: msg is a valid HewProtoMsg pointer per caller contract.
    let m = unsafe { &mut *msg };
    m.set_checked(field_number, ProtoValue::Bytes(bytes))
}

/// Encode the message to protobuf wire format.
///
/// Returns a buffer from the sized-block allocator. The caller must free it
/// with `buf_free`. Writes the buffer length to `*out_len`. Returns null on
/// allocation failure or if `msg` is null.
///
/// # Safety
///
/// `msg` must be a valid pointer to a [`HewProtoMsg`].
/// `out_len` must be a valid pointer to a `usize`.
pub unsafe extern "C" fn hew_proto_msg_encode(
    msg: *const HewProtoMsg,
    out_len: *mut usize,
) -> *mut u8 {
    if msg.is_null() || out_len.is_null() {
        return std::ptr::null_mut();
    }
    // SAFETY: msg is a valid HewProtoMsg pointer per caller contract.
    let m = unsafe { &(*msg).message };
    let encoded = m.encode();
    let len = encoded.len();
    let ptr = malloc_bytes(&encoded);
    if ptr.is_null() {
        return std::ptr::null_mut();
    }
    // SAFETY: out_len is a valid pointer per caller contract.
    unsafe { *out_len = len };
    ptr
}

/// Decode a protobuf wire-format buffer into a [`HewProtoMsg`].
///
/// Returns null on malformed input or if `data` is null.
///
/// # Safety
///
/// If `len > 0`, `data` must point to at least `len` readable bytes.
#[must_use]
pub unsafe extern "C" fn hew_proto_msg_decode(data: *const u8, len: usize) -> *mut HewProtoMsg {
    if data.is_null() || len == 0 {
        return std::ptr::null_mut();
    }
    // SAFETY: data is valid for len bytes per caller contract.
    let slice = unsafe { std::slice::from_raw_parts(data, len) };
    match Message::decode(slice) {
        Ok(message) => Box::into_raw(Box::new(HewProtoMsg {
            message,
            ..HewProtoMsg::default()
        })),
        Err(_) => std::ptr::null_mut(),
    }
}

/// Get a varint field value. Returns `default` if the field is missing or
/// has a different wire type.
///
/// # Safety
///
/// `msg` must be a valid pointer to a [`HewProtoMsg`], or null.
#[no_mangle]
pub unsafe extern "C" fn hew_proto_msg_get_varint(
    msg: *const HewProtoMsg,
    field_number: u32,
    default: u64,
) -> u64 {
    if msg.is_null() {
        return default;
    }
    // SAFETY: msg is a valid HewProtoMsg pointer per caller contract.
    let m = unsafe { &(*msg).message };
    m.varint(field_number, default)
}

/// Get a fixed64 field value. Returns `default` if the field is missing or
/// has a different wire type.
///
/// # Safety
///
/// `msg` must be a valid pointer to a [`HewProtoMsg`], or null.
#[must_use]
pub unsafe extern "C" fn hew_proto_msg_get_fixed64(
    msg: *const HewProtoMsg,
    field_number: u32,
    default: u64,
) -> u64 {
    if msg.is_null() {
        return default;
    }
    // SAFETY: msg is a valid HewProtoMsg pointer per caller contract.
    let m = unsafe { &(*msg).message };
    match m.field(field_number) {
        Some(ProtoValue::Fixed64(v)) => *v,
        _ => default,
    }
}

/// Get a fixed32 field value. Returns `default` if the field is missing or
/// has a different wire type.
///
/// # Safety
///
/// `msg` must be a valid pointer to a [`HewProtoMsg`], or null.
#[must_use]
pub unsafe extern "C" fn hew_proto_msg_get_fixed32(
    msg: *const HewProtoMsg,
    field_number: u32,
    default: u32,
) -> u32 {
    if msg.is_null() {
        return default;
    }
    // SAFETY: msg is a valid HewProtoMsg pointer per caller contract.
    let m = unsafe { &(*msg).message };
    match m.field(field_number) {
        Some(ProtoValue::Fixed32(v)) => *v,
        _ => default,
    }
}

/// Get a bytes field. Returns a pointer into the message's internal buffer
/// (NOT `malloc`-allocated — do NOT free). Writes the length to `*out_len`.
/// Returns null if the field is missing or has a different wire type.
///
/// # Safety
///
/// `msg` must be a valid pointer to a [`HewProtoMsg`], or null.
/// `out_len` must be a valid pointer to a `usize`.
pub unsafe extern "C" fn hew_proto_msg_get_bytes(
    msg: *const HewProtoMsg,
    field_number: u32,
    out_len: *mut usize,
) -> *const u8 {
    if msg.is_null() || out_len.is_null() {
        return std::ptr::null();
    }
    // SAFETY: msg is a valid HewProtoMsg pointer per caller contract.
    let m = unsafe { &(*msg).message };
    if let Some(ProtoValue::Bytes(b)) = m.field(field_number) {
        // SAFETY: out_len is a valid pointer per caller contract.
        unsafe { *out_len = b.len() };
        b.as_ptr()
    } else {
        // SAFETY: out_len is a valid pointer per caller contract.
        unsafe { *out_len = 0 };
        std::ptr::null()
    }
}

/// Return whether a field with the given number exists as a valid UTF-8
/// string field in the message.
///
/// # Safety
///
/// `msg` must be a valid pointer to a [`HewProtoMsg`], or null.
#[no_mangle]
pub unsafe extern "C" fn hew_proto_msg_has_string(
    msg: *const HewProtoMsg,
    field_number: u32,
) -> bool {
    if msg.is_null() {
        return false;
    }
    // SAFETY: msg is a valid HewProtoMsg pointer per caller contract.
    let m = unsafe { &(*msg).message };
    m.string(field_number).is_some()
}

/// Get a string field as an owned managed string.
/// The caller must release the returned pointer with `hew_string_drop`.
/// Returns canonical empty (null) if the field is missing, has a different
/// wire type, or is set to the empty string.
///
/// # Safety
///
/// `msg` must be a valid pointer to a [`HewProtoMsg`], or null.
#[no_mangle]
pub unsafe extern "C" fn hew_proto_msg_get_string(
    msg: *const HewProtoMsg,
    field_number: u32,
) -> *mut HewString {
    if msg.is_null() {
        return std::ptr::null_mut();
    }
    // SAFETY: msg is a valid HewProtoMsg pointer per caller contract.
    let m = unsafe { &(*msg).message };
    m.string(field_number)
        .map_or(std::ptr::null_mut(), string_from_str)
}

/// Check whether a field with the given number exists in the message.
/// Returns 1 if present, 0 otherwise.
///
/// # Safety
///
/// `msg` must be a valid pointer to a [`HewProtoMsg`], or null.
#[no_mangle]
pub unsafe extern "C" fn hew_proto_msg_has_field(
    msg: *const HewProtoMsg,
    field_number: u32,
) -> i32 {
    if msg.is_null() {
        return 0;
    }
    // SAFETY: msg is a valid HewProtoMsg pointer per caller contract.
    let m = unsafe { &(*msg).message };
    i32::from(m.field(field_number).is_some())
}

/// Free a [`HewProtoMsg`] previously returned by [`hew_proto_msg_new`] or
/// [`hew_proto_msg_decode`].
///
/// # Safety
///
/// `msg` must be a pointer previously returned by a `hew_proto_msg_*`
/// constructor, and must not have been freed already.
#[no_mangle]
pub unsafe extern "C" fn hew_proto_msg_free(msg: *mut HewProtoMsg) {
    if msg.is_null() {
        return;
    }
    // SAFETY: msg was allocated with Box::into_raw and has not been freed.
    let mut message = unsafe { Box::from_raw(msg) };
    message.charge.release(msg as usize);
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_string::ManagedString;
    use hew_cabi::string::string_release;
    use hew_codec::protobuf::{DecodeError, MAX_FIELD_NUMBER, MAX_FRAME_SIZE};

    /// Helper: read a managed string result and release it.
    unsafe fn read_and_free_string(ptr: *mut HewString) -> String {
        assert!(!ptr.is_null());
        // SAFETY: ptr is a live managed owner per caller contract.
        let s = unsafe { string_as_str(ptr) }.to_owned();
        // SAFETY: ptr is an owned managed result.
        unsafe { string_release(ptr) };
        s
    }

    fn assert_decode_error(data: &[u8], expected: &DecodeError, expected_message: &str) {
        let error = Message::decode(data).expect_err("decode should fail");
        assert_eq!(&error, expected);
        assert_eq!(error.to_string(), expected_message);
    }

    #[test]
    fn string_field_roundtrip() {
        let msg = hew_proto_msg_new();

        // SAFETY: msg is a valid HewProtoMsg from hew_proto_msg_new.
        unsafe {
            let name = ManagedString::new("Hew language");
            hew_proto_msg_set_string_checked(msg, 1, name.as_ptr());

            // A field explicitly set to the empty string round-trips through
            // the wire format, but reads back through the canonical-empty
            // (null) representation — indistinguishable from an unset field.
            hew_proto_msg_set_string_checked(msg, 2, std::ptr::null());

            let mut out_len: usize = 0;
            let encoded = hew_proto_msg_encode(msg, &raw mut out_len);
            let decoded = hew_proto_msg_decode(encoded, out_len);
            assert!(!decoded.is_null());

            assert!(hew_proto_msg_has_string(decoded, 1));
            let s1 = read_and_free_string(hew_proto_msg_get_string(decoded, 1));
            assert_eq!(s1, "Hew language");

            assert!(hew_proto_msg_has_field(decoded, 2) == 1);
            assert!(hew_proto_msg_has_string(decoded, 2));
            assert!(hew_proto_msg_get_string(decoded, 2).is_null());

            // Missing string returns null and has_string returns false.
            assert!(!hew_proto_msg_has_string(decoded, 99));
            assert!(hew_proto_msg_get_string(decoded, 99).is_null());

            // Varint field is present but is not a string.
            hew_proto_msg_set_varint_checked(decoded, 3, 7);
            assert!(hew_proto_msg_has_field(decoded, 3) == 1);
            assert!(!hew_proto_msg_has_string(decoded, 3));

            hew_cabi::mem::buf_free(encoded.cast()); // CSTRING-FREE: sized-block (encoded)
            hew_proto_msg_free(decoded);
            hew_proto_msg_free(msg);
        }
    }

    #[test]
    fn nested_message_roundtrip() {
        // Encode an inner message, then embed it as bytes in an outer message.
        let inner = hew_proto_msg_new();

        // SAFETY: inner and outer are valid HewProtoMsg pointers.
        unsafe {
            hew_proto_msg_set_varint_checked(inner, 1, 100);
            let tag = ManagedString::new("nested");
            hew_proto_msg_set_string_checked(inner, 2, tag.as_ptr());

            // Encode inner.
            let mut inner_len: usize = 0;
            let inner_buf = hew_proto_msg_encode(inner, &raw mut inner_len);
            assert!(!inner_buf.is_null());

            // Embed inner as bytes field in outer.
            let outer = hew_proto_msg_new();
            hew_proto_msg_set_varint_checked(outer, 1, 999);
            hew_proto_msg_set_bytes(outer, 2, inner_buf, inner_len);

            // Encode outer.
            let mut outer_len: usize = 0;
            let outer_buf = hew_proto_msg_encode(outer, &raw mut outer_len);
            assert!(!outer_buf.is_null());

            // Decode outer.
            let decoded_outer = hew_proto_msg_decode(outer_buf, outer_len);
            assert!(!decoded_outer.is_null());
            assert_eq!(hew_proto_msg_get_varint(decoded_outer, 1, 0), 999);

            // Extract and decode inner.
            let mut nested_len: usize = 0;
            let nested_ptr = hew_proto_msg_get_bytes(decoded_outer, 2, &raw mut nested_len);
            assert!(!nested_ptr.is_null());
            let decoded_inner = hew_proto_msg_decode(nested_ptr, nested_len);
            assert!(!decoded_inner.is_null());
            assert_eq!(hew_proto_msg_get_varint(decoded_inner, 1, 0), 100);

            let s = read_and_free_string(hew_proto_msg_get_string(decoded_inner, 2));
            assert_eq!(s, "nested");

            hew_proto_msg_free(decoded_inner);
            hew_proto_msg_free(decoded_outer);
            hew_cabi::mem::buf_free(outer_buf.cast()); // CSTRING-FREE: sized-block (outer_buf)
            hew_proto_msg_free(outer);
            hew_cabi::mem::buf_free(inner_buf.cast()); // CSTRING-FREE: sized-block (inner_buf)
            hew_proto_msg_free(inner);
        }
    }

    #[test]
    fn has_field_check() {
        let msg = hew_proto_msg_new();

        // SAFETY: msg is a valid HewProtoMsg from hew_proto_msg_new.
        unsafe {
            assert_eq!(hew_proto_msg_has_field(msg, 1), 0);
            hew_proto_msg_set_varint_checked(msg, 1, 42);
            assert_eq!(hew_proto_msg_has_field(msg, 1), 1);
            assert_eq!(hew_proto_msg_has_field(msg, 2), 0);

            // Null message returns 0.
            assert_eq!(hew_proto_msg_has_field(std::ptr::null(), 1), 0);

            hew_proto_msg_free(msg);
        }
    }

    #[test]
    fn decode_malformed_returns_null() {
        // SAFETY: testing with known invalid data.
        unsafe {
            // Truncated varint (high bit set, no continuation).
            let bad: &[u8] = &[0x80];
            assert!(hew_proto_msg_decode(bad.as_ptr(), bad.len()).is_null());

            // Null data.
            assert!(hew_proto_msg_decode(std::ptr::null(), 0).is_null());

            // Empty data.
            assert!(hew_proto_msg_decode([0u8; 0].as_ptr(), 0).is_null());
        }
    }

    // ----- Null-pointer safety for every setter/getter -----

    #[test]
    fn set_varint_null_msg_is_noop() {
        // SAFETY: testing null-safety — no valid pointer needed.
        unsafe { hew_proto_msg_set_varint_checked(std::ptr::null_mut(), 1, 42) };
    }

    #[test]
    fn set_fixed64_null_msg_is_noop() {
        // SAFETY: testing null-safety.
        unsafe { hew_proto_msg_set_fixed64(std::ptr::null_mut(), 1, 42) };
    }

    #[test]
    fn set_fixed32_null_msg_is_noop() {
        // SAFETY: testing null-safety.
        unsafe { hew_proto_msg_set_fixed32(std::ptr::null_mut(), 1, 42) };
    }

    #[test]
    fn set_bytes_null_msg_is_noop() {
        let data = [0xABu8];
        // SAFETY: testing null-safety.
        unsafe { hew_proto_msg_set_bytes(std::ptr::null_mut(), 1, data.as_ptr(), data.len()) };
    }

    #[test]
    fn set_string_null_msg_is_noop() {
        let s = ManagedString::new("test");
        // SAFETY: testing null-safety.
        unsafe { hew_proto_msg_set_string_checked(std::ptr::null_mut(), 1, s.as_ptr()) };
    }

    #[test]
    fn set_string_null_sets_the_field_to_the_empty_string() {
        // Null is the canonical empty managed string, not a distinguished
        // "no value" sentinel: setting a string field with it sets the field.
        let msg = hew_proto_msg_new();
        // SAFETY: msg is valid; null is the canonical empty string.
        unsafe {
            hew_proto_msg_set_string_checked(msg, 1, std::ptr::null());
            assert_eq!(hew_proto_msg_has_field(msg, 1), 1);
            assert!(hew_proto_msg_get_string(msg, 1).is_null());
            hew_proto_msg_free(msg);
        }
    }

    #[test]
    fn encode_null_msg_returns_null() {
        let mut len: usize = 0;
        // SAFETY: testing null-safety.
        unsafe {
            assert!(hew_proto_msg_encode(std::ptr::null(), &raw mut len).is_null());
        }
    }

    #[test]
    fn encode_null_out_len_returns_null() {
        let msg = hew_proto_msg_new();
        // SAFETY: msg is valid; null out_len should return null.
        unsafe {
            assert!(hew_proto_msg_encode(msg, std::ptr::null_mut()).is_null());
            hew_proto_msg_free(msg);
        }
    }

    #[test]
    fn get_varint_null_msg_returns_default() {
        // SAFETY: testing null-safety.
        unsafe {
            assert_eq!(hew_proto_msg_get_varint(std::ptr::null(), 1, 999), 999);
        }
    }

    #[test]
    fn get_fixed64_null_msg_returns_default() {
        // SAFETY: testing null-safety.
        unsafe {
            assert_eq!(hew_proto_msg_get_fixed64(std::ptr::null(), 1, 777), 777);
        }
    }

    #[test]
    fn get_fixed32_null_msg_returns_default() {
        // SAFETY: testing null-safety.
        unsafe {
            assert_eq!(hew_proto_msg_get_fixed32(std::ptr::null(), 1, 333), 333);
        }
    }

    #[test]
    fn get_bytes_null_msg_returns_null() {
        let mut len: usize = 99;
        // SAFETY: testing null-safety.
        unsafe {
            assert!(hew_proto_msg_get_bytes(std::ptr::null(), 1, &raw mut len).is_null());
        }
    }

    #[test]
    fn get_bytes_null_out_len_returns_null() {
        let msg = hew_proto_msg_new();
        // SAFETY: msg is valid; null out_len should return null.
        unsafe {
            assert!(hew_proto_msg_get_bytes(msg, 1, std::ptr::null_mut()).is_null());
            hew_proto_msg_free(msg);
        }
    }

    #[test]
    fn get_string_null_msg_returns_null() {
        // SAFETY: testing null-safety.
        unsafe {
            assert!(hew_proto_msg_get_string(std::ptr::null(), 1).is_null());
        }
    }

    #[test]
    fn free_null_is_noop() {
        // SAFETY: freeing null must be a safe no-op.
        unsafe { hew_proto_msg_free(std::ptr::null_mut()) };
    }

    // ----- Wire-type mismatch on getters -----

    #[test]
    fn get_varint_on_bytes_field_returns_default() {
        let msg = hew_proto_msg_new();
        // SAFETY: msg is valid.
        unsafe {
            let data = [1u8, 2, 3];
            hew_proto_msg_set_bytes(msg, 1, data.as_ptr(), data.len());
            assert_eq!(hew_proto_msg_get_varint(msg, 1, 55), 55);
            hew_proto_msg_free(msg);
        }
    }

    #[test]
    fn get_fixed64_on_varint_field_returns_default() {
        let msg = hew_proto_msg_new();
        // SAFETY: msg is valid.
        unsafe {
            hew_proto_msg_set_varint_checked(msg, 1, 42);
            assert_eq!(hew_proto_msg_get_fixed64(msg, 1, 88), 88);
            hew_proto_msg_free(msg);
        }
    }

    #[test]
    fn get_fixed32_on_fixed64_field_returns_default() {
        let msg = hew_proto_msg_new();
        // SAFETY: msg is valid.
        unsafe {
            hew_proto_msg_set_fixed64(msg, 1, 42);
            assert_eq!(hew_proto_msg_get_fixed32(msg, 1, 77), 77);
            hew_proto_msg_free(msg);
        }
    }

    #[test]
    fn get_string_on_varint_field_returns_null() {
        let msg = hew_proto_msg_new();
        // SAFETY: msg is valid.
        unsafe {
            hew_proto_msg_set_varint_checked(msg, 1, 42);
            assert!(hew_proto_msg_get_string(msg, 1).is_null());
            hew_proto_msg_free(msg);
        }
    }

    #[test]
    fn get_bytes_on_varint_field_returns_null() {
        let msg = hew_proto_msg_new();
        let mut len: usize = 99;
        // SAFETY: msg is valid.
        unsafe {
            hew_proto_msg_set_varint_checked(msg, 1, 42);
            assert!(hew_proto_msg_get_bytes(msg, 1, &raw mut len).is_null());
            assert_eq!(len, 0);
            hew_proto_msg_free(msg);
        }
    }

    // ----- Malformed wire data -----

    #[test]
    fn decode_truncated_fixed64_returns_null() {
        // Tag for field 1, wire type FIXED64: (1 << 3) | 1 = 0x09
        // Then only 4 bytes instead of 8.
        let data: &[u8] = &[0x09, 0x01, 0x02, 0x03, 0x04];
        // SAFETY: testing with known malformed data.
        unsafe {
            assert!(hew_proto_msg_decode(data.as_ptr(), data.len()).is_null());
        }
        assert_decode_error(
            data,
            &DecodeError::FixedWidthExceedsRemaining {
                width: 8,
                remaining: 4,
            },
            "8-byte fixed-width field exceeds remaining buffer 4",
        );
    }

    #[test]
    fn decode_truncated_fixed32_returns_null() {
        // Tag for field 1, wire type FIXED32: (1 << 3) | 5 = 0x0D
        // Then only 2 bytes instead of 4.
        let data: &[u8] = &[0x0D, 0x01, 0x02];
        // SAFETY: testing with known malformed data.
        unsafe {
            assert!(hew_proto_msg_decode(data.as_ptr(), data.len()).is_null());
        }
        assert_decode_error(
            data,
            &DecodeError::FixedWidthExceedsRemaining {
                width: 4,
                remaining: 2,
            },
            "4-byte fixed-width field exceeds remaining buffer 2",
        );
    }

    #[test]
    fn decode_truncated_length_delimited_returns_null() {
        // Tag for field 1, wire type LEN: (1 << 3) | 2 = 0x0A
        // Length varint says 10 bytes, but only 3 follow.
        let data: &[u8] = &[0x0A, 0x0A, 0x01, 0x02, 0x03];
        // SAFETY: testing with known malformed data.
        unsafe {
            assert!(hew_proto_msg_decode(data.as_ptr(), data.len()).is_null());
        }
        assert_decode_error(
            data,
            &DecodeError::LengthExceedsRemaining {
                length: 10,
                remaining: 3,
            },
            "length field 10 exceeds remaining buffer 3",
        );
    }

    #[test]
    fn decode_unknown_wire_type_returns_null() {
        // Wire types 3, 4, 6, 7 are unknown/deprecated.
        // Tag for field 1, wire type 3: (1 << 3) | 3 = 0x0B
        let data: &[u8] = &[0x0B, 0x00];
        // SAFETY: testing with known malformed data.
        unsafe {
            assert!(hew_proto_msg_decode(data.as_ptr(), data.len()).is_null());
        }
        assert_decode_error(
            data,
            &DecodeError::InvalidWireType {
                field_number: 1,
                wire_type: 3,
            },
            "field 1 uses unsupported wire type 3",
        );
    }

    #[test]
    fn decode_varint_overflow_returns_null() {
        // A varint that overflows u64: 10 continuation bytes + a trailing byte with
        // upper bits set. The 10th byte (index 9) has 0x7E bits set, triggering overflow.
        let data: &[u8] = &[
            0x08, // tag: field 1, varint
            0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0x7E,
        ];
        // SAFETY: testing with known malformed data.
        unsafe {
            assert!(hew_proto_msg_decode(data.as_ptr(), data.len()).is_null());
        }
        assert_decode_error(
            data,
            &DecodeError::VarintOverflow { offset: 1 },
            "varint at byte offset 1 exceeds u64 range",
        );
    }

    #[test]
    fn decode_length_usize_max_returns_typed_overflow() {
        let data: &[u8] = &[
            0x0A, // field 1, length-delimited
            0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0x01,
        ];

        // SAFETY: testing with known malformed data.
        unsafe {
            assert!(hew_proto_msg_decode(data.as_ptr(), data.len()).is_null());
        }
        assert_decode_error(
            data,
            &DecodeError::FrameTooLarge {
                value: u64::MAX,
                max: MAX_FRAME_SIZE,
            },
            "varint length 18446744073709551615 exceeds MAX_FRAME_SIZE 1073741824",
        );
    }

    #[test]
    fn decode_tag_varint_overflow_returns_typed_error() {
        let data: &[u8] = &[0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0x7E];

        // SAFETY: testing with known malformed data.
        unsafe {
            assert!(hew_proto_msg_decode(data.as_ptr(), data.len()).is_null());
        }
        assert_decode_error(
            data,
            &DecodeError::VarintOverflow { offset: 0 },
            "varint at byte offset 0 exceeds u64 range",
        );
    }

    #[test]
    fn decode_field_number_out_of_range_returns_typed_error() {
        // The first unrepresentable field number has tag 2^32.
        let data = [0x80, 0x80, 0x80, 0x80, 0x10, 0x00];

        // SAFETY: testing with known malformed data.
        unsafe {
            assert!(hew_proto_msg_decode(data.as_ptr(), data.len()).is_null());
        }
        assert_decode_error(
            &data,
            &DecodeError::InvalidFieldNumber {
                field_number: MAX_FIELD_NUMBER + 1,
            },
            "tag field number 536870912 exceeds protobuf maximum 536870911",
        );
    }

    #[test]
    fn decode_nested_length_exceeds_outer_buffer_returns_typed_error() {
        let data: &[u8] = &[0x0A, 0x05, 0x08, 0x2A];

        // SAFETY: testing with known malformed data.
        unsafe {
            assert!(hew_proto_msg_decode(data.as_ptr(), data.len()).is_null());
        }
        assert_decode_error(
            data,
            &DecodeError::LengthExceedsRemaining {
                length: 5,
                remaining: 2,
            },
            "length field 5 exceeds remaining buffer 2",
        );
    }

    // ----- Empty / boundary conditions -----

    #[test]
    fn empty_message_encode_decode() {
        let msg = hew_proto_msg_new();
        // SAFETY: msg is valid.
        unsafe {
            let mut out_len: usize = 0;
            let encoded = hew_proto_msg_encode(msg, &raw mut out_len);
            // Empty message encodes to zero bytes, but encode allocates at least 1.
            assert!(!encoded.is_null());
            assert_eq!(out_len, 0);

            // Decoding zero-length data returns null (no fields to parse).
            assert!(hew_proto_msg_decode(encoded, 0).is_null());

            hew_cabi::mem::buf_free(encoded.cast()); // CSTRING-FREE: sized-block (encoded)
            hew_proto_msg_free(msg);
        }
    }

    #[test]
    fn set_bytes_null_data_stores_empty() {
        let msg = hew_proto_msg_new();
        // SAFETY: msg is valid.
        unsafe {
            hew_proto_msg_set_bytes(msg, 1, std::ptr::null(), 0);
            assert_eq!(hew_proto_msg_has_field(msg, 1), 1);

            let mut len: usize = 99;
            let ptr = hew_proto_msg_get_bytes(msg, 1, &raw mut len);
            // Empty bytes field: pointer is non-null (Vec::as_ptr) but length is 0.
            assert_eq!(len, 0);
            // Vec::as_ptr() on an empty vec is non-null but dangling — just check len.
            let _ = ptr;

            hew_proto_msg_free(msg);
        }
    }

    #[test]
    fn set_bytes_zero_len_stores_empty() {
        let msg = hew_proto_msg_new();
        let data = [0xFFu8; 4];
        // SAFETY: msg is valid; len=0 means the data pointer shouldn't be read.
        unsafe {
            hew_proto_msg_set_bytes(msg, 1, data.as_ptr(), 0);
            assert_eq!(hew_proto_msg_has_field(msg, 1), 1);

            let mut len: usize = 99;
            let _ptr = hew_proto_msg_get_bytes(msg, 1, &raw mut len);
            assert_eq!(len, 0);

            hew_proto_msg_free(msg);
        }
    }

    #[test]
    fn large_field_number_roundtrip() {
        let msg = hew_proto_msg_new();
        // SAFETY: msg is valid.
        unsafe {
            // Protobuf allows field numbers up to 2^29 - 1.
            let big_field: u32 = (1 << 29) - 1;
            hew_proto_msg_set_varint_checked(msg, big_field, 12345);

            let mut out_len: usize = 0;
            let encoded = hew_proto_msg_encode(msg, &raw mut out_len);
            assert!(!encoded.is_null());

            let decoded = hew_proto_msg_decode(encoded, out_len);
            assert!(!decoded.is_null());
            assert_eq!(hew_proto_msg_get_varint(decoded, big_field, 0), 12345);

            hew_cabi::mem::buf_free(encoded.cast()); // CSTRING-FREE: sized-block (encoded)
            hew_proto_msg_free(decoded);
            hew_proto_msg_free(msg);
        }
    }

    #[cfg(not(target_arch = "wasm32"))]
    mod properties {
        use super::*;
        use proptest::prelude::*;
        use std::collections::BTreeMap;

        #[derive(Debug, Clone, PartialEq, Eq)]
        enum Value {
            Varint(u64),
            Fixed64(u64),
            Bytes(Vec<u8>),
            Fixed32(u32),
        }

        fn field() -> impl Strategy<Value = (u32, Value)> {
            let number = prop_oneof![1..=8u32, 1..(1u32 << 29), Just((1 << 29) - 1)];
            let wide = prop_oneof![any::<u64>(), Just(0), Just(u64::MAX)];
            let narrow = prop_oneof![any::<u32>(), Just(0), Just(u32::MAX)];
            let bytes = prop_oneof![
                prop::collection::vec(any::<u8>(), 0..32),
                ".{0,16}".prop_map(String::into_bytes),
            ];
            let value = prop_oneof![
                prop_oneof![wide.clone(), 0u64..512].prop_map(Value::Varint),
                wide.prop_map(Value::Fixed64),
                bytes.prop_map(Value::Bytes),
                narrow.prop_map(Value::Fixed32),
            ];
            (number, value)
        }

        // Decode the supported protobuf wire types using an independent LEB128
        // reader and checked slice operations. Keep repeated fields in wire order.
        fn wire_fields(data: &[u8]) -> Option<Vec<(u32, Value)>> {
            fn varint(bytes: &mut &[u8]) -> Option<u64> {
                let mut used = 0;
                let value = leb128fmt::decode_uint_slice::<u64, 64>(bytes, &mut used).ok()?;
                *bytes = &bytes[used..];
                Some(value)
            }

            let mut data = data;
            let mut fields = Vec::new();
            while !data.is_empty() {
                let tag = u32::try_from(varint(&mut data)?).ok()?;
                let number = tag >> 3;
                if number == 0 {
                    return None;
                }
                let value = match tag & 7 {
                    0 => Value::Varint(varint(&mut data)?),
                    1 => Value::Fixed64(u64::from_le_bytes(data.split_off(..8)?.try_into().ok()?)),
                    2 => {
                        let len = usize::try_from(varint(&mut data)?).ok()?;
                        Value::Bytes(data.split_off(..len)?.to_vec())
                    }
                    5 => Value::Fixed32(u32::from_le_bytes(data.split_off(..4)?.try_into().ok()?)),
                    _ => return None,
                };
                fields.push((number, value));
            }
            Some(fields)
        }

        fn set(msg: &mut HewProtoMsg, number: u32, value: &Value) {
            // SAFETY: msg, borrowed bytes and managed text live throughout each call.
            let status = unsafe {
                match value {
                    Value::Varint(v) => hew_proto_msg_set_varint_checked(msg, number, *v),
                    Value::Fixed64(v) => hew_proto_msg_set_fixed64(msg, number, *v),
                    Value::Fixed32(v) => hew_proto_msg_set_fixed32(msg, number, *v),
                    Value::Bytes(v) => match std::str::from_utf8(v) {
                        Ok(text) => hew_proto_msg_set_string_checked(
                            msg,
                            number,
                            ManagedString::new(text).as_ptr(),
                        ),
                        Err(_) => hew_proto_msg_set_bytes(msg, number, v.as_ptr(), v.len()),
                    },
                }
            };
            assert_eq!(status, 0, "an unbounded message accepts every field");
        }

        fn check_field(msg: &HewProtoMsg, number: u32, value: &Value) {
            // SAFETY: msg owns the borrowed byte result and len is writable.
            unsafe {
                assert_eq!(hew_proto_msg_has_field(msg, number), 1);
                match value {
                    Value::Varint(v) => assert_eq!(hew_proto_msg_get_varint(msg, number, !v), *v),
                    Value::Fixed64(v) => assert_eq!(hew_proto_msg_get_fixed64(msg, number, !v), *v),
                    Value::Fixed32(v) => assert_eq!(hew_proto_msg_get_fixed32(msg, number, !v), *v),
                    Value::Bytes(v) => {
                        let mut len = usize::MAX;
                        let ptr = hew_proto_msg_get_bytes(msg, number, &raw mut len);
                        assert!(!ptr.is_null());
                        assert_eq!(len, v.len());
                        assert_eq!(std::slice::from_raw_parts(ptr, len), v);
                        if let Ok(text) = std::str::from_utf8(v) {
                            let ptr = hew_proto_msg_get_string(msg, number);
                            if text.is_empty() {
                                assert!(ptr.is_null());
                            } else {
                                assert_eq!(read_and_free_string(ptr), text);
                            }
                        }
                    }
                }
            }
        }

        proptest! {
            #![proptest_config(ProptestConfig::with_cases(96))]

            #[test]
            fn field_lists_roundtrip(fields in prop::collection::vec(field(), 1..18)) {
                // SAFETY: each constructor/decoder returns a distinct Box allocation.
                // The encoded block stays live until the decoder and wire reader finish.
                unsafe {
                    let msg = hew_proto_msg_new();
                    assert!(!msg.is_null());
                    let mut msg = Box::from_raw(msg);
                    let mut last = BTreeMap::new();
                    for (i, (number, value)) in fields.iter().enumerate() {
                        set(&mut msg, *number, value);
                        check_field(&msg, *number, value);
                        last.insert(*number, i);
                    }
                    let expected: Vec<_> = fields.into_iter().enumerate()
                        .filter(|(i, (n, _))| last[n] == *i)
                        .map(|(_, field)| field)
                        .collect();
                    let mut len = 0;
                    let encoded = hew_proto_msg_encode(&raw const *msg, &raw mut len);
                    assert!(!encoded.is_null());
                    let wire = wire_fields(std::slice::from_raw_parts(encoded, len));
                    let decoded = hew_proto_msg_decode(encoded, len);
                    hew_cabi::mem::buf_free(encoded.cast()); // CSTRING-FREE: sized-block (encoded)
                    assert!(!decoded.is_null());
                    let decoded = Box::from_raw(decoded);
                    prop_assert_eq!(wire.as_ref(), Some(&expected));
                    for (number, value) in &expected {
                        check_field(&decoded, *number, value);
                    }
                    let missing = (1..=u32::try_from(last.len() + 1).unwrap()).find(|n| !last.contains_key(n)).unwrap();
                    prop_assert_eq!(hew_proto_msg_get_varint(&raw const *decoded, missing, 777), 777);
                    let mut missing_len = usize::MAX;
                    let bytes = hew_proto_msg_get_bytes(&raw const *decoded, missing, &raw mut missing_len);
                    prop_assert!(bytes.is_null());
                    prop_assert_eq!(missing_len, 0);
                }
            }

            #[test]
            fn arbitrary_bytes_match_wire_reader(
                prefix in prop::collection::vec((1u8..16, 0u8..128), 0..8),
                tail in prop_oneof![Just(Vec::new()), prop::collection::vec(any::<u8>(), 0..96)],
            ) {
                // A valid prefix also probes failures beyond the first field, and
                // repeated field numbers exercise last-wins lookup in wire messages.
                let mut data: Vec<_> = prefix.into_iter().flat_map(|(n, v)| [n << 3, v]).collect();
                data.extend(tail);
                let expected = wire_fields(&data);
                let decoded = Message::decode(&data);
                prop_assert_eq!(decoded.is_ok(), expected.is_some());
                if let (Ok(message), Some(fields)) = (decoded, expected) {
                    prop_assert_eq!(wire_fields(&message.encode()), Some(fields.clone()));
                    let msg = HewProtoMsg { message, ..HewProtoMsg::default() };
                    for (number, value) in fields.into_iter().collect::<BTreeMap<_, _>>() {
                        check_field(&msg, number, &value);
                    }
                }
            }
        }
    }
}
