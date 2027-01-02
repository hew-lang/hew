//! Hew runtime: `crypto` module.
//!
//! Provides cryptographic hashing and HMAC with SHA-256, SHA-384 and SHA-512,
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

/// The SHA-2 function that `std.crypto.hash.Algorithm` selects.
///
/// `hash.hew` maps each variant to one of the three codes, so any other code
/// is a broken caller.
#[derive(Clone, Copy)]
enum Algorithm {
    Sha256,
    Sha384,
    Sha512,
}

impl Algorithm {
    fn from_code(code: i32) -> Self {
        match code {
            0 => Self::Sha256,
            1 => Self::Sha384,
            2 => Self::Sha512,
            _ => abort_crypto_failure(),
        }
    }

    fn digest(self, data: &[u8]) -> Vec<u8> {
        match self {
            Self::Sha256 => Sha256::digest(data).to_vec(),
            Self::Sha384 => Sha384::digest(data).to_vec(),
            Self::Sha512 => Sha512::digest(data).to_vec(),
        }
    }

    fn hmac(self, key: &[u8], data: &[u8]) -> Vec<u8> {
        match self {
            Self::Sha256 => hmac_tag::<Hmac<Sha256>>(key, data),
            Self::Sha384 => hmac_tag::<Hmac<Sha384>>(key, data),
            Self::Sha512 => hmac_tag::<Hmac<Sha512>>(key, data),
        }
    }
}

fn hmac_tag<M: Mac + KeyInit>(key: &[u8], data: &[u8]) -> Vec<u8> {
    let Ok(mut mac) = <M as KeyInit>::new_from_slice(key) else {
        abort_crypto_failure();
    };
    mac.update(data);
    mac.finalize().into_bytes().to_vec()
}

/// Fill `buf` with `len` cryptographically secure random bytes.
///
/// # Safety
///
/// `buf` must be valid for writing `len` bytes.
#[no_mangle]
pub unsafe extern "C" fn hew_random_bytes(buf: *mut u8, len: usize) {
    hew_runtime::generator::refuse("draw unseeded random values");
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

/// Hash a `bytes` value with the SHA-2 function `algorithm` (0 = SHA-256,
/// 1 = SHA-384, 2 = SHA-512).
///
/// # Safety
///
/// `data` must point to a valid Hew `bytes` value (`BytesTriple`).
#[no_mangle]
pub unsafe extern "C" fn hew_hash_digest(algorithm: i32, data: *const BytesTriple) -> BytesTriple {
    // SAFETY: caller guarantees a valid Hew `bytes` value.
    let input = unsafe { bytes_triple_to_vec(data) }.unwrap_or_else(|| abort_crypto_failure());
    bytes_from_slice(&Algorithm::from_code(algorithm).digest(&input))
}

/// Compute the HMAC of `data` under `key`, with the codes of [`hew_hash_digest`].
///
/// # Safety
///
/// Both `key` and `data` must point to valid Hew `bytes` values (`BytesTriple`).
#[no_mangle]
pub unsafe extern "C" fn hew_hash_hmac(
    algorithm: i32,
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
    let mut tag = Algorithm::from_code(algorithm).hmac(&key_bytes, &data_bytes);
    key_bytes.zeroize();
    let result = bytes_from_slice(&tag);
    tag.zeroize();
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
    hew_runtime::generator::refuse("draw unseeded random values");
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

    fn hex(bytes: &[u8]) -> String {
        use std::fmt::Write;
        bytes.iter().fold(String::new(), |mut out, byte| {
            write!(out, "{byte:02x}").expect("writing to a string");
            out
        })
    }

    const ALGORITHMS: [Algorithm; 3] = [Algorithm::Sha256, Algorithm::Sha384, Algorithm::Sha512];

    #[test]
    fn digests_match_the_nist_vectors() {
        let vectors = [
            (
                "",
                [
                    "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855",
                    "38b060a751ac96384cd9327eb1b1e36a21fdb71114be07434c0cc7bf63f6e1da\
                     274edebfe76f65fbd51ad2f14898b95b",
                    "cf83e1357eefb8bdf1542850d66d8007d620e4050b5715dc83f4a921d36ce9ce\
                     47d0d13c5d85f2b0ff8318d2877eec2f63b931bd47417a81a538327af927da3e",
                ],
            ),
            (
                "abc",
                [
                    "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad",
                    "cb00753f45a35e8bb5a03d699ac65007272c32ab0eded1631a8b605a43ff5bed\
                     8086072ba1e7cc2358baeca134c825a7",
                    "ddaf35a193617abacc417349ae20413112e6fa4e89a97ea20a9eeee64b55d39a\
                     2192992a274fc1a836ba3c23a3feebbd454d4423643ce80e2a9ac94fa54ca49f",
                ],
            ),
        ];
        for (input, expected) in vectors {
            for (algorithm, digest) in ALGORITHMS.into_iter().zip(expected) {
                assert_eq!(hex(&algorithm.digest(input.as_bytes())), digest);
            }
        }
    }

    #[test]
    fn hmacs_match_the_rfc4231_vectors() {
        let vectors: [(&[u8], &str, [&str; 3]); 2] = [
            (
                b"Jefe",
                "what do ya want for nothing?",
                [
                    "5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843",
                    "af45d2e376484031617f78d2b58a6b1b9c7ef464f5a01b47e42ec3736322445e\
                     8e2240ca5e69e2c78b3239ecfab21649",
                    "164b7a7bfcf819e2e395fbe73b56e0a387bd64222e831fd610270cd7ea250554\
                     9758bf75c05a994a6d034f65f8f0e6fdcaeab1a34d4a6b4b636e070a38bce737",
                ],
            ),
            // A key longer than either block size is hashed first.
            (
                &[0xaa; 131],
                "Test Using Larger Than Block-Size Key - Hash Key First",
                [
                    "60e431591ee0b67f0d8a26aacbf5b77f8e0bc6213728c5140546040f0ee37f54",
                    "4ece084485813e9088d2c63a041bc5b44f9ef1012a2b588f3cd11f05033ac4c6\
                     0c2ef6ab4030fe8296248df163f44952",
                    "80b24263c7c1a3ebb71493c1dd7be8b49b46d1f41b4aeec1121b013783f8f352\
                     6b56d037e05f2598bd0fd2215d6a1e5295e64f73f63f0aec8b915a985d786598",
                ],
            ),
        ];
        for (key, data, expected) in vectors {
            for (algorithm, tag) in ALGORITHMS.into_iter().zip(expected) {
                assert_eq!(hex(&algorithm.hmac(key, data.as_bytes())), tag);
            }
        }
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
        let digest = unsafe { hew_hash_digest(0, &raw const slice_triple) };
        assert_eq!(digest.len, 32);
        // SAFETY: `digest` owns a 32-byte allocation from `hew_hash_digest`.
        let digest_bytes = unsafe { std::slice::from_raw_parts(digest.ptr, 32) };
        assert_eq!(digest_bytes, Algorithm::Sha256.digest(b"abc"));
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
