//! Hew runtime: `crypto` module.
//!
//! Provides cryptographic hashing (SHA-256/384/512), HMAC-SHA256,
//! cryptographically secure random bytes, and constant-time comparison
//! for compiled Hew programs.
use hew_runtime::parse_error_slot::{self, ErrorMetadata, ErrorSlotKind};
use hmac::{Hmac, KeyInit, Mac};
use sha2::{Digest, Sha256, Sha384, Sha512};
#[cfg(test)]
use std::cell::Cell;
use subtle::ConstantTimeEq;
use zeroize::Zeroize;

type BytesTriple = hew_runtime::bytes::BytesTriple;

/// Status codes reported by [`hew_random_last_error_code`].
///
/// A random-byte request that cannot be served must be reported, not answered
/// with an empty buffer (which reads as a successful zero-length draw) and not
/// answered by terminating the process.
pub const HEW_RANDOM_OK: i32 = 0;
/// The requested length was negative.
pub const HEW_RANDOM_NEGATIVE_LEN: i32 = 1;
/// The requested length exceeds what a `bytes` value can represent.
pub const HEW_RANDOM_LEN_TOO_LARGE: i32 = 2;
/// The system entropy source refused to fill the buffer.
pub const HEW_RANDOM_RNG_FAILURE: i32 = 3;
/// Largest random draw accepted by the public API (16 MiB).
///
/// This is deliberately below the representational `u32` ceiling so an
/// attacker-controlled length cannot drive an infallible multi-gigabyte
/// allocation before the entropy source is consulted.
pub const HEW_RANDOM_MAX_LEN: usize = 16 * 1024 * 1024;

fn set_last_random_error(code: i32) {
    if code == HEW_RANDOM_OK {
        parse_error_slot::clear_error(ErrorSlotKind::CryptoRandom);
    } else {
        parse_error_slot::set_error_with_metadata(
            ErrorSlotKind::CryptoRandom,
            ErrorMetadata {
                kind: code,
                ..ErrorMetadata::default()
            },
            String::new(),
        );
    }
}

/// Return and clear the status of the most recent random-byte request in this
/// actor (or non-actor thread).
///
/// Reading is the clear, so a status is consumed exactly once and a later
/// successful draw can never be read as the earlier failure.
#[no_mangle]
pub extern "C" fn hew_random_last_error_code() -> i32 {
    let code = parse_error_slot::get_metadata(ErrorSlotKind::CryptoRandom).kind;
    if code != HEW_RANDOM_OK {
        parse_error_slot::clear_error(ErrorSlotKind::CryptoRandom);
    }
    code
}

// Test-only injection of an entropy-source failure. The RNG-failure branch is
// otherwise unreachable in a test, and an unreachable branch cannot be proven
// to report rather than abort.
#[cfg(test)]
thread_local! {
    static FORCE_RNG_FAILURE: Cell<bool> = const { Cell::new(false) };
}

#[cfg(test)]
fn take_forced_rng_failure() -> bool {
    FORCE_RNG_FAILURE.with(|slot| slot.replace(false))
}

#[cfg(not(test))]
const fn take_forced_rng_failure() -> bool {
    false
}

fn abort_crypto_failure() -> ! {
    std::process::abort()
}

fn fill_system_random(buf: &mut [u8]) -> Result<(), ()> {
    if buf.is_empty() {
        return Ok(());
    }
    if take_forced_rng_failure() {
        return Err(());
    }
    getrandom::fill(buf).map_err(|_| ())
}

/// Copy a Hew `bytes` value's active region out of a caller-provided
/// [`BytesTriple`] pointer (the uniform by-pointer bytes-param convention).
///
/// A null triple pointer, or a triple whose `ptr` is null with a non-zero
/// `len`, is rejected (`None`); an empty triple yields an empty `Vec`. The
/// active region is `ptr[offset .. offset + len]`, so the copy is offset-aware.
///
/// # Safety
///
/// `triple` must be null or point to a valid [`BytesTriple`] whose active
/// region `[offset, offset + len)` is in bounds for reading.
unsafe fn bytes_triple_to_vec(triple: *const BytesTriple) -> Option<Vec<u8>> {
    if triple.is_null() {
        return None;
    }
    // SAFETY: `triple` is non-null and points to the caller's valid triple slot.
    let triple = unsafe { &*triple };
    let len = usize::try_from(triple.len).ok()?;
    if len == 0 {
        return Some(Vec::new());
    }
    if triple.ptr.is_null() {
        return None;
    }
    let offset = usize::try_from(triple.offset).ok()?;
    // SAFETY: caller guarantees the triple's active region is a valid `bytes` value.
    let ptr = unsafe { triple.ptr.add(offset) };
    // SAFETY: caller guarantees the active `bytes` region is valid for `len` bytes.
    Some(unsafe { std::slice::from_raw_parts(ptr, len) }.to_vec())
}

fn bytes_from_slice(bytes: &[u8]) -> BytesTriple {
    let len = u32::try_from(bytes.len()).unwrap_or_else(|_| abort_crypto_failure());
    // SAFETY: `bytes` is valid for `len` bytes; `hew_bytes_from_static` copies it
    // into a fresh, refcount-1 bytes allocation owned by the Hew caller.
    unsafe { hew_runtime::bytes::hew_bytes_from_static(bytes.as_ptr(), len) }
}

/// Compute digest `D` over `data` and copy its output bytes into `out`.
///
/// # Safety
///
/// - `data` must be valid for reading `len` bytes (may be null only if `len == 0`).
/// - `out` must be valid for writing `D::output_size()` bytes when non-null.
unsafe fn hash_into<D: Digest>(data: *const u8, len: usize, out: *mut u8) {
    if out.is_null() {
        return;
    }
    // SAFETY: data is valid for len bytes per caller contract (or len == 0).
    let input = if data.is_null() || len == 0 {
        &[]
    } else {
        // SAFETY: data is non-null and valid for len bytes per caller contract.
        unsafe { std::slice::from_raw_parts(data, len) }
    };
    let digest = D::digest(input);
    // SAFETY: out is valid for `digest.len()` bytes per caller contract.
    unsafe { std::ptr::copy_nonoverlapping(digest.as_ptr(), out, digest.len()) };
}

/// Compute the SHA-256 hash of `data` and write the 32-byte digest to `out`.
///
/// # Safety
///
/// - `data` must be valid for reading `len` bytes (may be null only if `len == 0`).
/// - `out` must be valid for writing 32 bytes.
pub unsafe extern "C" fn hew_sha256(data: *const u8, len: usize, out: *mut u8) {
    // SAFETY: caller satisfies `data`/`len`/`out` requirements for 32-byte SHA-256.
    unsafe { hash_into::<Sha256>(data, len, out) };
}

/// Compute the SHA-384 hash of `data` and write the 48-byte digest to `out`.
///
/// # Safety
///
/// - `data` must be valid for reading `len` bytes (may be null only if `len == 0`).
/// - `out` must be valid for writing 48 bytes.
pub unsafe extern "C" fn hew_sha384(data: *const u8, len: usize, out: *mut u8) {
    // SAFETY: caller satisfies `data`/`len`/`out` requirements for 48-byte SHA-384.
    unsafe { hash_into::<Sha384>(data, len, out) };
}

/// Compute the SHA-512 hash of `data` and write the 64-byte digest to `out`.
///
/// # Safety
///
/// - `data` must be valid for reading `len` bytes (may be null only if `len == 0`).
/// - `out` must be valid for writing 64 bytes.
pub unsafe extern "C" fn hew_sha512(data: *const u8, len: usize, out: *mut u8) {
    // SAFETY: caller satisfies `data`/`len`/`out` requirements for 64-byte SHA-512.
    unsafe { hash_into::<Sha512>(data, len, out) };
}

/// Compute HMAC-SHA256 over `data` using `key` and write the 32-byte tag to
/// `out`.
///
/// # Safety
///
/// - `key` must be valid for reading `key_len` bytes.
/// - `data` must be valid for reading `data_len` bytes (may be null only if `data_len == 0`).
/// - `out` must be valid for writing 32 bytes.
pub unsafe extern "C" fn hew_hmac_sha256(
    key: *const u8,
    key_len: usize,
    data: *const u8,
    data_len: usize,
    out: *mut u8,
) {
    if key.is_null() || out.is_null() {
        return;
    }
    // SAFETY: key is valid for key_len bytes per caller contract.
    let key_bytes = unsafe { std::slice::from_raw_parts(key, key_len) };
    // SAFETY: data is valid for data_len bytes per caller contract (or data_len == 0).
    let data_bytes = if data.is_null() || data_len == 0 {
        &[]
    } else {
        // SAFETY: data is non-null and valid for data_len bytes per caller contract.
        unsafe { std::slice::from_raw_parts(data, data_len) }
    };
    let Ok(mut mac) = Hmac::<Sha256>::new_from_slice(key_bytes) else {
        abort_crypto_failure();
    };
    mac.update(data_bytes);
    let tag = mac.finalize().into_bytes();
    // SAFETY: out is valid for 32 bytes per caller contract; HMAC-SHA256 produces 32 bytes.
    unsafe { std::ptr::copy_nonoverlapping(tag.as_ptr(), out, 32) };
}

/// Fill `buf` with `len` cryptographically secure random bytes.
///
/// # Safety
///
/// `buf` must be valid for writing `len` bytes.
#[no_mangle]
pub unsafe extern "C" fn hew_random_bytes(buf: *mut u8, len: usize) {
    if buf.is_null() || len == 0 {
        return;
    }
    // SAFETY: buf is valid for writing len bytes per caller contract.
    let slice = unsafe { std::slice::from_raw_parts_mut(buf, len) };
    if fill_system_random(slice).is_err() {
        slice.zeroize();
        abort_crypto_failure();
    }
}

/// Perform a constant-time comparison of two byte buffers.
///
/// Returns `1` if the buffers are equal, `0` otherwise. The comparison always
/// examines all `len` bytes to avoid timing side-channels.
///
/// # Safety
///
/// Both `a` and `b` must be valid for reading `len` bytes.
#[must_use]
pub unsafe extern "C" fn hew_constant_time_eq(a: *const u8, b: *const u8, len: usize) -> i32 {
    if a.is_null() || b.is_null() {
        return 0;
    }
    // SAFETY: a and b are valid for len bytes per caller contract.
    let a_slice = unsafe { std::slice::from_raw_parts(a, len) };
    // SAFETY: b is valid for len bytes per caller contract.
    let b_slice = unsafe { std::slice::from_raw_parts(b, len) };
    i32::from(bool::from(a_slice.ct_eq(b_slice)))
}

// ---------------------------------------------------------------------------
// BytesTriple-ABI wrappers (used by std/crypto/hash/hash.hew)
// ---------------------------------------------------------------------------

/// Compute SHA-256 of a `bytes` value, returning a 32-byte `bytes` value.
///
/// # Safety
///
/// `data` must point to a valid Hew `bytes` value (`BytesTriple`).
#[no_mangle]
pub unsafe extern "C" fn hew_sha256_hew(data: *const BytesTriple) -> BytesTriple {
    // SAFETY: caller guarantees a valid Hew `bytes` value.
    let input = unsafe { bytes_triple_to_vec(data) }.unwrap_or_else(|| abort_crypto_failure());
    let mut out = [0u8; 32];
    // SAFETY: input slice is valid; out is a 32-byte writable buffer.
    unsafe { hew_sha256(input.as_ptr(), input.len(), out.as_mut_ptr()) };
    bytes_from_slice(&out)
}

/// Compute SHA-384 of a `bytes` value, returning a 48-byte `bytes` value.
///
/// # Safety
///
/// `data` must point to a valid Hew `bytes` value (`BytesTriple`).
#[no_mangle]
pub unsafe extern "C" fn hew_sha384_hew(data: *const BytesTriple) -> BytesTriple {
    // SAFETY: caller guarantees a valid Hew `bytes` value.
    let input = unsafe { bytes_triple_to_vec(data) }.unwrap_or_else(|| abort_crypto_failure());
    let mut out = [0u8; 48];
    // SAFETY: input slice is valid; out is a 48-byte writable buffer.
    unsafe { hew_sha384(input.as_ptr(), input.len(), out.as_mut_ptr()) };
    bytes_from_slice(&out)
}

/// Compute SHA-512 of a `bytes` value, returning a 64-byte `bytes` value.
///
/// # Safety
///
/// `data` must point to a valid Hew `bytes` value (`BytesTriple`).
#[no_mangle]
pub unsafe extern "C" fn hew_sha512_hew(data: *const BytesTriple) -> BytesTriple {
    // SAFETY: caller guarantees a valid Hew `bytes` value.
    let input = unsafe { bytes_triple_to_vec(data) }.unwrap_or_else(|| abort_crypto_failure());
    let mut out = [0u8; 64];
    // SAFETY: input slice is valid; out is a 64-byte writable buffer.
    unsafe { hew_sha512(input.as_ptr(), input.len(), out.as_mut_ptr()) };
    bytes_from_slice(&out)
}

/// Compute HMAC-SHA-256 with key/data `bytes`, returning a 32-byte `bytes` value.
///
/// # Safety
///
/// Both `key` and `data` must point to valid Hew `bytes` values (`BytesTriple`).
#[no_mangle]
pub unsafe extern "C" fn hew_hmac_sha256_hew(
    key: *const BytesTriple,
    data: *const BytesTriple,
) -> BytesTriple {
    // SAFETY: caller guarantees valid Hew `bytes` values.
    let mut key_bytes =
        unsafe { bytes_triple_to_vec(key) }.unwrap_or_else(|| abort_crypto_failure());
    // SAFETY: caller guarantees valid Hew `bytes` values.
    let data_bytes = unsafe { bytes_triple_to_vec(data) }.unwrap_or_else(|| {
        key_bytes.zeroize();
        abort_crypto_failure()
    });
    let mut out = [0u8; 32];
    // SAFETY: key_bytes and data_bytes slices are valid; out is a 32-byte buffer.
    unsafe {
        hew_hmac_sha256(
            key_bytes.as_ptr(),
            key_bytes.len(),
            data_bytes.as_ptr(),
            data_bytes.len(),
            out.as_mut_ptr(),
        );
    };
    key_bytes.zeroize();
    let result = bytes_from_slice(&out);
    out.zeroize();
    result
}

/// Fill and return a `bytes` value of `len` cryptographically random bytes.
///
/// On failure an empty triple is returned and the reason is recorded for
/// [`hew_random_last_error_code`], which `crypto.random_bytes` consumes
/// immediately. A negative length, a length no `bytes` value can hold, and an
/// entropy-source failure are all reported: none of them is answered with an
/// empty buffer presented as a successful draw, and none terminates the
/// process. `len == 0` is a valid empty draw and reports success.
///
/// # Safety
///
/// None — all memory is managed by the runtime allocator.
#[no_mangle]
pub unsafe extern "C" fn hew_random_bytes_hew(len: i64) -> BytesTriple {
    let empty = BytesTriple {
        ptr: std::ptr::null_mut(),
        offset: 0,
        len: 0,
    };
    if len < 0 {
        set_last_random_error(HEW_RANDOM_NEGATIVE_LEN);
        return empty;
    }
    let Ok(n) = usize::try_from(len) else {
        set_last_random_error(HEW_RANDOM_LEN_TOO_LARGE);
        return empty;
    };
    if n > HEW_RANDOM_MAX_LEN {
        set_last_random_error(HEW_RANDOM_LEN_TOO_LARGE);
        return empty;
    }
    let mut buf = vec![0u8; n];
    if n > 0 && fill_system_random(&mut buf).is_err() {
        buf.zeroize();
        set_last_random_error(HEW_RANDOM_RNG_FAILURE);
        return empty;
    }
    set_last_random_error(HEW_RANDOM_OK);
    let out = bytes_from_slice(&buf);
    buf.zeroize();
    out
}

/// Compare two `bytes` values in constant time.
///
/// Returns 1 if equal, 0 if different or different lengths.
///
/// # Safety
///
/// Both `a` and `b` must point to valid Hew `bytes` values (`BytesTriple`).
#[no_mangle]
pub unsafe extern "C" fn hew_constant_time_eq_hew(
    a: *const BytesTriple,
    b: *const BytesTriple,
) -> i32 {
    // SAFETY: caller guarantees valid Hew `bytes` values.
    let mut a_bytes = unsafe { bytes_triple_to_vec(a) }.unwrap_or_else(|| abort_crypto_failure());
    // SAFETY: caller guarantees valid Hew `bytes` values.
    let mut b_bytes = unsafe { bytes_triple_to_vec(b) }.unwrap_or_else(|| {
        a_bytes.zeroize();
        abort_crypto_failure()
    });
    let eq = if a_bytes.len() == b_bytes.len() {
        // SAFETY: both slices are valid and same length.
        unsafe { hew_constant_time_eq(a_bytes.as_ptr(), b_bytes.as_ptr(), a_bytes.len()) }
    } else {
        0
    };
    a_bytes.zeroize();
    b_bytes.zeroize();
    eq
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Known SHA-256 test vector: SHA-256("") = e3b0c44298fc1c149afbf4c8996fb924
    ///                                          27ae41e4649b934ca495991b7852b855
    #[test]
    fn test_sha256_empty() {
        let expected = [
            0xe3, 0xb0, 0xc4, 0x42, 0x98, 0xfc, 0x1c, 0x14, 0x9a, 0xfb, 0xf4, 0xc8, 0x99, 0x6f,
            0xb9, 0x24, 0x27, 0xae, 0x41, 0xe4, 0x64, 0x9b, 0x93, 0x4c, 0xa4, 0x95, 0x99, 0x1b,
            0x78, 0x52, 0xb8, 0x55,
        ];
        let mut out = [0u8; 32];
        // SAFETY: empty input and out is a valid 32-byte buffer.
        unsafe { hew_sha256(std::ptr::null(), 0, out.as_mut_ptr()) };
        assert_eq!(out, expected);
    }

    /// Known SHA-256 test vector: SHA-256("abc") = ba7816bf8f01cfea414140de5dae2223
    ///                                             b00361a396177a9cb410ff61f20015ad
    #[test]
    fn test_sha256_abc() {
        let expected = [
            0xba, 0x78, 0x16, 0xbf, 0x8f, 0x01, 0xcf, 0xea, 0x41, 0x41, 0x40, 0xde, 0x5d, 0xae,
            0x22, 0x23, 0xb0, 0x03, 0x61, 0xa3, 0x96, 0x17, 0x7a, 0x9c, 0xb4, 0x10, 0xff, 0x61,
            0xf2, 0x00, 0x15, 0xad,
        ];
        let data = b"abc";
        let mut out = [0u8; 32];
        // SAFETY: data and out are valid buffers.
        unsafe { hew_sha256(data.as_ptr(), data.len(), out.as_mut_ptr()) };
        assert_eq!(out, expected);
    }

    /// HMAC-SHA256 test vector from RFC 4231 Test Case 2:
    /// Key = "Jefe", Data = "what do ya want for nothing?"
    #[test]
    fn test_hmac_sha256_rfc4231() {
        let expected = [
            0x5b, 0xdc, 0xc1, 0x46, 0xbf, 0x60, 0x75, 0x4e, 0x6a, 0x04, 0x24, 0x26, 0x08, 0x95,
            0x75, 0xc7, 0x5a, 0x00, 0x3f, 0x08, 0x9d, 0x27, 0x39, 0x83, 0x9d, 0xec, 0x58, 0xb9,
            0x64, 0xec, 0x38, 0x43,
        ];
        let key = b"Jefe";
        let data = b"what do ya want for nothing?";
        let mut out = [0u8; 32];
        // SAFETY: key, data, and out are valid buffers.
        unsafe {
            hew_hmac_sha256(
                key.as_ptr(),
                key.len(),
                data.as_ptr(),
                data.len(),
                out.as_mut_ptr(),
            );
        }
        assert_eq!(out, expected);
    }

    #[test]
    fn test_random_bytes_fills_buffer() {
        let mut buf = [0u8; 64];
        // SAFETY: buf is a valid 64-byte buffer.
        unsafe { hew_random_bytes(buf.as_mut_ptr(), buf.len()) };
        // Extremely unlikely that 64 random bytes are all zero.
        assert_ne!(buf, [0u8; 64]);
    }

    #[test]
    fn test_constant_time_eq() {
        let a = [1u8, 2, 3, 4];
        let b = [1u8, 2, 3, 4];
        let c = [1u8, 2, 3, 5];
        assert_eq!(
            // SAFETY: all slices are valid for 4 bytes.
            unsafe { hew_constant_time_eq(a.as_ptr(), b.as_ptr(), 4) },
            1
        );
        assert_eq!(
            // SAFETY: all slices are valid for 4 bytes.
            unsafe { hew_constant_time_eq(a.as_ptr(), c.as_ptr(), 4) },
            0
        );
    }

    #[test]
    fn test_sha512_empty() {
        // Known SHA-512("") full vector
        let expected = [
            0xcf, 0x83, 0xe1, 0x35, 0x7e, 0xef, 0xb8, 0xbd, 0xf1, 0x54, 0x28, 0x50, 0xd6, 0x6d,
            0x80, 0x07, 0xd6, 0x20, 0xe4, 0x05, 0x0b, 0x57, 0x15, 0xdc, 0x83, 0xf4, 0xa9, 0x21,
            0xd3, 0x6c, 0xe9, 0xce, 0x47, 0xd0, 0xd1, 0x3c, 0x5d, 0x85, 0xf2, 0xb0, 0xff, 0x83,
            0x18, 0xd2, 0x87, 0x7e, 0xec, 0x2f, 0x63, 0xb9, 0x31, 0xbd, 0x47, 0x41, 0x7a, 0x81,
            0xa5, 0x38, 0x32, 0x7a, 0xf9, 0x27, 0xda, 0x3e,
        ];
        let mut out = [0u8; 64];
        // SAFETY: empty input and out is a valid 64-byte buffer.
        unsafe { hew_sha512(std::ptr::null(), 0, out.as_mut_ptr()) };
        assert_eq!(out, expected);
    }

    /// SHA-512("abc") — NIST test vector
    #[test]
    fn sha512_known_data() {
        let expected = [
            0xdd, 0xaf, 0x35, 0xa1, 0x93, 0x61, 0x7a, 0xba, 0xcc, 0x41, 0x73, 0x49, 0xae, 0x20,
            0x41, 0x31, 0x12, 0xe6, 0xfa, 0x4e, 0x89, 0xa9, 0x7e, 0xa2, 0x0a, 0x9e, 0xee, 0xe6,
            0x4b, 0x55, 0xd3, 0x9a, 0x21, 0x92, 0x99, 0x2a, 0x27, 0x4f, 0xc1, 0xa8, 0x36, 0xba,
            0x3c, 0x23, 0xa3, 0xfe, 0xeb, 0xbd, 0x45, 0x4d, 0x44, 0x23, 0x64, 0x3c, 0xe8, 0x0e,
            0x2a, 0x9a, 0xc9, 0x4f, 0xa5, 0x4c, 0xa4, 0x9f,
        ];
        let data = b"abc";
        let mut out = [0u8; 64];
        // SAFETY: data and out are valid buffers.
        unsafe { hew_sha512(data.as_ptr(), data.len(), out.as_mut_ptr()) };
        assert_eq!(out, expected);
    }

    /// SHA-384("") — NIST test vector
    #[test]
    fn sha384_empty() {
        let expected = [
            0x38, 0xb0, 0x60, 0xa7, 0x51, 0xac, 0x96, 0x38, 0x4c, 0xd9, 0x32, 0x7e, 0xb1, 0xb1,
            0xe3, 0x6a, 0x21, 0xfd, 0xb7, 0x11, 0x14, 0xbe, 0x07, 0x43, 0x4c, 0x0c, 0xc7, 0xbf,
            0x63, 0xf6, 0xe1, 0xda, 0x27, 0x4e, 0xde, 0xbf, 0xe7, 0x6f, 0x65, 0xfb, 0xd5, 0x1a,
            0xd2, 0xf1, 0x48, 0x98, 0xb9, 0x5b,
        ];
        let mut out = [0u8; 48];
        // SAFETY: empty input and out is a valid 48-byte buffer.
        unsafe { hew_sha384(std::ptr::null(), 0, out.as_mut_ptr()) };
        assert_eq!(out, expected);
    }

    /// SHA-384("abc") — NIST test vector
    #[test]
    fn sha384_known_data() {
        let expected = [
            0xcb, 0x00, 0x75, 0x3f, 0x45, 0xa3, 0x5e, 0x8b, 0xb5, 0xa0, 0x3d, 0x69, 0x9a, 0xc6,
            0x50, 0x07, 0x27, 0x2c, 0x32, 0xab, 0x0e, 0xde, 0xd1, 0x63, 0x1a, 0x8b, 0x60, 0x5a,
            0x43, 0xff, 0x5b, 0xed, 0x80, 0x86, 0x07, 0x2b, 0xa1, 0xe7, 0xcc, 0x23, 0x58, 0xba,
            0xec, 0xa1, 0x34, 0xc8, 0x25, 0xa7,
        ];
        let data = b"abc";
        let mut out = [0u8; 48];
        // SAFETY: data and out are valid buffers.
        unsafe { hew_sha384(data.as_ptr(), data.len(), out.as_mut_ptr()) };
        assert_eq!(out, expected);
    }

    /// Same input always produces the same SHA-256 digest.
    #[test]
    fn sha256_deterministic() {
        let data = b"deterministic test input";
        let mut out1 = [0u8; 32];
        let mut out2 = [0u8; 32];
        // SAFETY: data and out buffers are valid.
        unsafe {
            hew_sha256(data.as_ptr(), data.len(), out1.as_mut_ptr());
            hew_sha256(data.as_ptr(), data.len(), out2.as_mut_ptr());
        }
        assert_eq!(out1, out2);
    }

    /// Null out pointer is a no-op (doesn't crash).
    #[test]
    fn sha256_null_out_is_noop() {
        let data = b"test";
        // SAFETY: null out is explicitly handled by returning early.
        unsafe { hew_sha256(data.as_ptr(), data.len(), std::ptr::null_mut()) };
    }

    /// Null out pointer is a no-op for SHA-384.
    #[test]
    fn sha384_null_out_is_noop() {
        let data = b"test";
        // SAFETY: null out is explicitly handled by returning early.
        unsafe { hew_sha384(data.as_ptr(), data.len(), std::ptr::null_mut()) };
    }

    /// Null out pointer is a no-op for SHA-512.
    #[test]
    fn sha512_null_out_is_noop() {
        let data = b"test";
        // SAFETY: null out is explicitly handled by returning early.
        unsafe { hew_sha512(data.as_ptr(), data.len(), std::ptr::null_mut()) };
    }

    /// HMAC-SHA256 with null key returns early without writing.
    #[test]
    fn hmac_null_key_is_noop() {
        let data = b"test";
        let mut out = [0xffu8; 32];
        // SAFETY: null key is explicitly handled.
        unsafe {
            hew_hmac_sha256(
                std::ptr::null(),
                0,
                data.as_ptr(),
                data.len(),
                out.as_mut_ptr(),
            );
        }
        // Buffer should be untouched.
        assert_eq!(out, [0xffu8; 32]);
    }

    /// HMAC-SHA256 with null out returns early.
    #[test]
    fn hmac_null_out_is_noop() {
        let key = b"key";
        let data = b"data";
        // SAFETY: null out is explicitly handled.
        unsafe {
            hew_hmac_sha256(
                key.as_ptr(),
                key.len(),
                data.as_ptr(),
                data.len(),
                std::ptr::null_mut(),
            );
        }
    }

    /// HMAC-SHA256 with null data pointer (`data_len=0`) treats data as empty.
    #[test]
    fn hmac_null_data_uses_empty_slice() {
        let key = b"key";
        let mut out_null = [0u8; 32];
        let mut out_empty = [0u8; 32];
        // SAFETY: null data with len=0 is explicitly handled; empty slice equivalent.
        unsafe {
            hew_hmac_sha256(
                key.as_ptr(),
                key.len(),
                std::ptr::null(),
                0,
                out_null.as_mut_ptr(),
            );
            hew_hmac_sha256(
                key.as_ptr(),
                key.len(),
                b"".as_ptr(),
                0,
                out_empty.as_mut_ptr(),
            );
        }
        assert_eq!(out_null, out_empty);
    }

    /// Random bytes: null buffer is a no-op.
    #[test]
    fn random_bytes_null_buf_is_noop() {
        // SAFETY: null buf is explicitly handled.
        unsafe { hew_random_bytes(std::ptr::null_mut(), 32) };
    }

    /// Random bytes: zero length is a no-op.
    #[test]
    fn random_bytes_zero_len_is_noop() {
        let mut buf = [0xffu8; 4];
        // SAFETY: buf is valid; len=0 means no bytes written.
        unsafe { hew_random_bytes(buf.as_mut_ptr(), 0) };
        assert_eq!(buf, [0xffu8; 4], "buffer should be untouched");
    }

    /// An entropy-source failure is reported, not answered with an empty
    /// buffer and not answered by terminating the process.
    #[test]
    fn random_bytes_hew_rng_failure_is_reported_not_aborted() {
        let _ = hew_random_last_error_code();
        FORCE_RNG_FAILURE.with(|slot| slot.set(true));

        // SAFETY: no pointers are involved; the runtime owns the allocation.
        let drawn = unsafe { hew_random_bytes_hew(32) };

        assert_eq!(drawn.len, 0, "a failed draw yields no bytes");
        assert_eq!(
            hew_random_last_error_code(),
            HEW_RANDOM_RNG_FAILURE,
            "an entropy failure must be reported, not returned as an empty draw"
        );
    }

    /// A negative length is a rejection, not a zero-length draw.
    #[test]
    fn random_bytes_hew_negative_length_is_reported() {
        let _ = hew_random_last_error_code();

        // SAFETY: no pointers are involved.
        let drawn = unsafe { hew_random_bytes_hew(-1) };

        assert_eq!(drawn.len, 0);
        assert_eq!(hew_random_last_error_code(), HEW_RANDOM_NEGATIVE_LEN);
    }

    /// A length no `bytes` value can hold is a rejection, not an abort.
    #[test]
    fn random_bytes_hew_oversized_length_is_reported_not_aborted() {
        let _ = hew_random_last_error_code();

        // SAFETY: no pointers are involved.
        let drawn = unsafe { hew_random_bytes_hew(4_294_967_296) };

        assert_eq!(drawn.len, 0);
        assert_eq!(hew_random_last_error_code(), HEW_RANDOM_LEN_TOO_LARGE);
    }

    #[test]
    fn random_bytes_public_limit_has_exact_accept_reject_boundary() {
        let _ = hew_random_last_error_code();
        let max = i64::try_from(HEW_RANDOM_MAX_LEN).unwrap();

        // SAFETY: no pointer arguments; runtime owns the output allocation.
        let drawn = unsafe { hew_random_bytes_hew(max) };
        assert_eq!(drawn.len, u32::try_from(HEW_RANDOM_MAX_LEN).unwrap());
        assert_eq!(hew_random_last_error_code(), HEW_RANDOM_OK);
        // SAFETY: drawn.ptr is the owned bytes allocation returned above.
        unsafe { hew_runtime::bytes::hew_bytes_drop(drawn.ptr) };

        // SAFETY: no pointer arguments.
        let refused = unsafe { hew_random_bytes_hew(max + 1) };
        assert_eq!(refused.len, 0);
        assert_eq!(hew_random_last_error_code(), HEW_RANDOM_LEN_TOO_LARGE);
    }

    /// A zero-length draw is a valid empty success, distinct from a failure.
    #[test]
    fn random_bytes_hew_zero_length_is_a_valid_empty_draw() {
        let _ = hew_random_last_error_code();

        // SAFETY: no pointers are involved.
        let drawn = unsafe { hew_random_bytes_hew(0) };

        assert_eq!(drawn.len, 0);
        assert_eq!(hew_random_last_error_code(), HEW_RANDOM_OK);
    }

    /// Two random byte calls should produce different output.
    #[test]
    fn random_bytes_non_deterministic() {
        let mut buf1 = [0u8; 32];
        let mut buf2 = [0u8; 32];
        // SAFETY: both buffers are valid.
        unsafe {
            hew_random_bytes(buf1.as_mut_ptr(), 32);
            hew_random_bytes(buf2.as_mut_ptr(), 32);
        }
        assert_ne!(buf1, buf2, "two random fills should differ");
    }

    /// Constant-time eq: null a returns 0.
    #[test]
    fn constant_time_eq_null_a_returns_zero() {
        let b = [1u8; 4];
        assert_eq!(
            // SAFETY: null a is explicitly handled.
            unsafe { hew_constant_time_eq(std::ptr::null(), b.as_ptr(), 4) },
            0
        );
    }

    /// Constant-time eq: null b returns 0.
    #[test]
    fn constant_time_eq_null_b_returns_zero() {
        let a = [1u8; 4];
        assert_eq!(
            // SAFETY: null b is explicitly handled.
            unsafe { hew_constant_time_eq(a.as_ptr(), std::ptr::null(), 4) },
            0
        );
    }

    /// Constant-time eq: zero-length buffers are equal.
    #[test]
    fn constant_time_eq_zero_length_is_equal() {
        let a = [1u8; 1];
        let b = [2u8; 1];
        assert_eq!(
            // SAFETY: len=0 means no bytes read; pointers are valid.
            unsafe { hew_constant_time_eq(a.as_ptr(), b.as_ptr(), 0) },
            1
        );
    }

    /// Single-byte difference is detected.
    #[test]
    fn constant_time_eq_single_byte_diff() {
        let a = [0u8];
        let b = [1u8];
        assert_eq!(
            // SAFETY: both are valid for 1 byte.
            unsafe { hew_constant_time_eq(a.as_ptr(), b.as_ptr(), 1) },
            0
        );
    }

    /// HMAC-SHA256 RFC 4231 Test Case 1 (20-byte key) and Test Case 6 (131-byte key > block size).
    #[test]
    fn hmac_sha256_rfc4231_additional_vectors() {
        let tc1_key = [0x0bu8; 20];
        let tc1_data = b"Hi There";
        let tc1_expected = [
            0xb0, 0x34, 0x4c, 0x61, 0xd8, 0xdb, 0x38, 0x53, 0x5c, 0xa8, 0xaf, 0xce, 0xaf, 0x0b,
            0xf1, 0x2b, 0x88, 0x1d, 0xc2, 0x00, 0xc9, 0x83, 0x3d, 0xa7, 0x26, 0xe9, 0x37, 0x6c,
            0x2e, 0x32, 0xcf, 0xf7,
        ];
        let mut out = [0u8; 32];
        // SAFETY: key, data, and out are valid buffers.
        unsafe {
            hew_hmac_sha256(
                tc1_key.as_ptr(),
                tc1_key.len(),
                tc1_data.as_ptr(),
                tc1_data.len(),
                out.as_mut_ptr(),
            );
        }
        assert_eq!(out, tc1_expected);

        let tc6_key = [0xaau8; 131];
        let tc6_data = b"Test Using Larger Than Block-Size Key - Hash Key First";
        let tc6_expected = [
            0x60, 0xe4, 0x31, 0x59, 0x1e, 0xe0, 0xb6, 0x7f, 0x0d, 0x8a, 0x26, 0xaa, 0xcb, 0xf5,
            0xb7, 0x7f, 0x8e, 0x0b, 0xc6, 0x21, 0x37, 0x28, 0xc5, 0x14, 0x05, 0x46, 0x04, 0x0f,
            0x0e, 0xe3, 0x7f, 0x54,
        ];
        // SAFETY: key, data, and out are valid buffers.
        unsafe {
            hew_hmac_sha256(
                tc6_key.as_ptr(),
                tc6_key.len(),
                tc6_data.as_ptr(),
                tc6_data.len(),
                out.as_mut_ptr(),
            );
        }
        assert_eq!(out, tc6_expected);
    }

    #[test]
    fn bytes_triple_wrappers_respect_offset_and_return_expected_digests() {
        let mut buf = b"XXabcYY".to_vec();
        let slice_triple = BytesTriple {
            ptr: buf.as_mut_ptr(),
            offset: 2,
            len: 3,
        };
        // SAFETY: `slice_triple` points to "abc" inside `buf`.
        let digest = unsafe { hew_sha256_hew(&raw const slice_triple) };
        let mut raw = [0u8; 32];
        // SAFETY: "abc" and `raw` are valid buffers.
        unsafe { hew_sha256(b"abc".as_ptr(), 3, raw.as_mut_ptr()) };
        assert_eq!(digest.len, 32);
        // SAFETY: `digest` owns a 32-byte allocation from `hew_sha256_hew`.
        assert_eq!(unsafe { std::slice::from_raw_parts(digest.ptr, 32) }, &raw);
        // SAFETY: `digest.ptr` is released once after inspection.
        unsafe { hew_runtime::bytes::hew_bytes_drop(digest.ptr) };

        let mut other = b"Zabc".to_vec();
        let other_triple = BytesTriple {
            ptr: other.as_mut_ptr(),
            offset: 1,
            len: 3,
        };
        assert_eq!(
            // SAFETY: both triples point to live "abc" slices.
            unsafe { hew_constant_time_eq_hew(&raw const slice_triple, &raw const other_triple) },
            1
        );
    }
}
