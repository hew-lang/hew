//! `std.encoding.msgpack`: MessagePack to JSON and back.
//!
//! Properties: decoding never panics, whatever declared lengths and nesting
//! say; within the nesting limit the pre-scan refuses only documents holding a
//! non-finite float, which JSON cannot represent, and it admits nothing
//! `rmp_serde` refuses (both read exactly one document); a decoded document
//! re-encodes and decodes to the same JSON.
#![no_main]

use std::ffi::{c_char, CStr, CString};

use hew_cabi::cabi::free_cstring;
use hew_std::msgpack::{hew_msgpack_free, hew_msgpack_from_json, hew_msgpack_to_json};
use libfuzzer_sys::fuzz_target;
use serde::de::{MapAccess, SeqAccess, Visitor};
use serde::{Deserialize, Deserializer};

/// Decode through the C ABI; `None` when the codec refuses the input.
fn to_json(data: &[u8]) -> Option<String> {
    // SAFETY: `data` is a live slice for the call.
    let out = unsafe { hew_msgpack_to_json(data.as_ptr(), data.len()) };
    if out.is_null() {
        return None;
    }
    // SAFETY: a non-null result is an owned NUL-terminated header-aware string.
    let text = unsafe { CStr::from_ptr(out) }.to_str().ok()?.to_owned();
    // SAFETY: released once, through its documented allocator.
    unsafe { free_cstring(out.cast::<c_char>()) };
    Some(text)
}

/// Encode JSON text through the C ABI.
fn from_json(text: &str) -> Option<Vec<u8>> {
    let input = CString::new(text).ok()?;
    let mut len = 0usize;
    // SAFETY: `input` is NUL-terminated and `len` is writable.
    let out = unsafe { hew_msgpack_from_json(input.as_ptr(), &raw mut len) };
    if out.is_null() {
        return None;
    }
    // SAFETY: `out` holds `len` bytes until it is freed below.
    let bytes = unsafe { std::slice::from_raw_parts(out, len) }.to_vec();
    // SAFETY: an encode buffer, released once.
    unsafe { hew_msgpack_free(out) };
    Some(bytes)
}

/// `rmp_serde` read as the codec reads: one whole document, no trailing
/// bytes (`from_slice` alone ignores them).
fn reference(data: &[u8]) -> Option<serde_json::Value> {
    let mut cursor = std::io::Cursor::new(data);
    let mut de = rmp_serde::Deserializer::new(&mut cursor);
    let value = serde_json::Value::deserialize(&mut de).ok()?;
    (usize::try_from(cursor.position()).ok()? == data.len()).then_some(value)
}

/// Whether a document holds a NaN or an infinity at any depth. Read apart
/// from `reference`, whose JSON value turns one into null and drops the
/// earlier of two entries with the same key.
struct NonFinite(bool);

impl<'de> Deserialize<'de> for NonFinite {
    fn deserialize<D: Deserializer<'de>>(de: D) -> Result<Self, D::Error> {
        struct Scan;
        impl<'de> Visitor<'de> for Scan {
            type Value = NonFinite;
            fn expecting(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
                f.write_str("a value JSON can hold")
            }
            fn visit_unit<E>(self) -> Result<NonFinite, E> {
                Ok(NonFinite(false))
            }
            fn visit_bool<E>(self, _: bool) -> Result<NonFinite, E> {
                Ok(NonFinite(false))
            }
            fn visit_i64<E>(self, _: i64) -> Result<NonFinite, E> {
                Ok(NonFinite(false))
            }
            fn visit_u64<E>(self, _: u64) -> Result<NonFinite, E> {
                Ok(NonFinite(false))
            }
            fn visit_f64<E>(self, value: f64) -> Result<NonFinite, E> {
                Ok(NonFinite(!value.is_finite()))
            }
            fn visit_str<E>(self, _: &str) -> Result<NonFinite, E> {
                Ok(NonFinite(false))
            }
            /// A binary map key: `rmp_serde` reads one as a string.
            fn visit_bytes<E>(self, _: &[u8]) -> Result<NonFinite, E> {
                Ok(NonFinite(false))
            }
            fn visit_seq<A: SeqAccess<'de>>(self, mut seq: A) -> Result<NonFinite, A::Error> {
                let mut found = false;
                while let Some(NonFinite(item)) = seq.next_element()? {
                    found |= item;
                }
                Ok(NonFinite(found))
            }
            fn visit_map<A: MapAccess<'de>>(self, mut map: A) -> Result<NonFinite, A::Error> {
                let mut found = false;
                while let Some((NonFinite(key), NonFinite(value))) = map.next_entry()? {
                    found |= key | value;
                }
                Ok(NonFinite(found))
            }
        }
        de.deserialize_any(Scan)
    }
}

fuzz_target!(|data: &[u8]| {
    let ours = to_json(data);
    let reference = reference(data);
    match (&ours, &reference) {
        (Some(ours), Some(reference)) => {
            let ours: serde_json::Value = serde_json::from_str(ours).expect("codec emits JSON");
            assert_eq!(&ours, reference, "decoders disagree");
        }
        (Some(ours), None) => panic!("decoded what rmp_serde refuses: {ours}"),
        // A refusal the reference accepts must be a documented one.
        (None, Some(_)) => {
            let error = support_last_error();
            assert!(
                error.contains("maximum nesting depth")
                    || (error.contains("non-finite float")
                        && rmp_serde::from_slice(data).is_ok_and(|NonFinite(found)| found)),
                "refused a document rmp_serde reads: {error}"
            );
            return;
        }
        (None, None) => return,
    }
    let json = ours.expect("decoded above");
    let encoded = from_json(&json).expect("decoded JSON re-encodes");
    let again = to_json(&encoded).expect("its own encoding decodes");
    let first: serde_json::Value = serde_json::from_str(&json).expect("JSON");
    let second: serde_json::Value = serde_json::from_str(&again).expect("JSON");
    assert_eq!(first, second, "MessagePack round trip changed the value");
});

fn support_last_error() -> String {
    let error = hew_std::msgpack::hew_msgpack_last_error();
    // SAFETY: an owned managed string, read then released once.
    unsafe {
        let text = hew_cabi::string::string_as_str(error).to_owned();
        hew_cabi::string::string_release(error);
        text
    }
}
