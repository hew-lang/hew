//! Hew runtime: `sign` module.
//!
//! Signing keys, signatures and verification for compiled Hew programs, with
//! the algorithm chosen at run time. A signing key is a runtime-owned
//! [`SignKey`] that Hew holds as an opaque handle and that signs with one
//! algorithm for its whole life. Public keys and signatures cross the boundary
//! as `bytes`, and the caller always names the algorithm it expects them to
//! use: nothing here infers an algorithm from a public key or a signature.
//!
//! `bytes` inputs arrive as `*const BytesTriple` and stay owned by the
//! caller; `bytes` results are fresh. Secret bytes are never written to
//! messages, and a key's memory is zeroed when it is freed.

mod ed25519;

use hew_signature::{PublicKey, PublicKeyError, SigningKey, SECRET_KEY_LEN};

type BytesTriple = hew_runtime::bytes::BytesTriple;

/// Hew programs sign without a context: nothing else signs with their keys.
const CONTEXT: &[u8] = b"";

/// The algorithm codes `std/crypto/sign/sign.hew` passes.
const MLDSA65_ED25519: i32 = 0;
const ED25519: i32 = 1;

/// Why key material was refused. `KeyError` in `std/crypto/sign/sign.hew`
/// mirrors these codes; 0 means usable.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
#[repr(i32)]
enum Refusal {
    Length = 1,
    Encoding = 2,
    NotClamped = 3,
    SeedAndPublic = 4,
}

/// A checked signing key.
pub struct SignKey(Kind);

enum Kind {
    MlDsa65Ed25519(SigningKey),
    Ed25519(ed25519::Key),
}

impl std::fmt::Debug for SignKey {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        // Never prints secret material.
        formatter.write_str(match self.0 {
            Kind::MlDsa65Ed25519(_) => "SignKey(MlDsa65Ed25519)",
            Kind::Ed25519(_) => "SignKey(Ed25519)",
        })
    }
}

fn load(algorithm: i32, secret: &[u8]) -> Result<Kind, Refusal> {
    match algorithm {
        MLDSA65_ED25519 => {
            let secret = <&[u8; SECRET_KEY_LEN]>::try_from(secret).map_err(|_| Refusal::Length)?;
            // An Ed25519 key file of this length would make a key whose
            // Ed25519 half everyone knows.
            if ed25519::is_seed_and_public(secret) {
                return Err(Refusal::SeedAndPublic);
            }
            Ok(Kind::MlDsa65Ed25519(SigningKey::from_secret(secret)))
        }
        ED25519 => ed25519::Key::from_secret(secret).map(Kind::Ed25519),
        _ => Err(Refusal::Encoding),
    }
}

/// The PKCS#8 v1 header RFC 10073 gives a 64-byte composite private key:
/// version 0, `id-MLDSA65-Ed25519-SHA512`, then the key as an octet string.
const MLDSA65_ED25519_PKCS8: [u8; 19] = [
    0x30, 0x51, 0x02, 0x01, 0x00, 0x30, 0x0a, 0x06, 0x08, 0x2b, 0x06, 0x01, 0x05, 0x05, 0x07, 0x06,
    0x30, 0x04, 0x40,
];

fn load_pkcs8(document: &[u8]) -> Option<Kind> {
    match document.strip_prefix(&MLDSA65_ED25519_PKCS8) {
        Some(secret) => load(MLDSA65_ED25519, secret).ok(),
        None => ed25519::Key::from_pkcs8(document).map(Kind::Ed25519),
    }
}

fn into_handle(kind: Option<Kind>) -> *mut SignKey {
    kind.map_or(std::ptr::null_mut(), |kind| {
        Box::into_raw(Box::new(SignKey(kind)))
    })
}

/// A fresh caller-owned `bytes` value holding `bytes`.
fn bytes_from_slice(bytes: &[u8]) -> BytesTriple {
    let len = u32::try_from(bytes.len()).expect("key material and signatures are short");
    // SAFETY: `bytes` is valid for `len` bytes; `hew_bytes_from_static` copies it
    // into a fresh, refcount-1 bytes allocation owned by the Hew caller.
    unsafe { hew_runtime::bytes::hew_bytes_from_static(bytes.as_ptr(), len) }
}

/// Borrow the active region of a by-pointer `BytesTriple`.
///
/// # Safety
///
/// `triple` is null or a live `BytesTriple` that outlives the slice.
unsafe fn view<'a>(triple: *const BytesTriple) -> &'a [u8] {
    // SAFETY: the caller passes null or a live triple.
    let Some(t) = (unsafe { triple.as_ref() }) else {
        return &[];
    };
    if t.len == 0 || t.ptr.is_null() {
        return &[];
    }
    // SAFETY: BytesTriple invariant: ptr+offset is valid for len bytes.
    unsafe { std::slice::from_raw_parts(t.ptr.add(t.offset as usize), t.len as usize) }
}

/// A fresh key, or null when the system random source is unavailable.
#[no_mangle]
pub extern "C" fn hew_sign_key_generate(algorithm: i32) -> *mut SignKey {
    hew_runtime::generator::refuse("draw unseeded random values");
    into_handle(match algorithm {
        MLDSA65_ED25519 => SigningKey::generate().ok().map(Kind::MlDsa65Ed25519),
        ED25519 => ed25519::Key::generate().map(Kind::Ed25519),
        _ => None,
    })
}

/// Classify secret bytes: 0 usable, 1 wrong length, 3 an expanded Ed25519
/// scalar that is not clamped, 4 an Ed25519 seed followed by its public key.
///
/// # Safety
///
/// `secret` is null or a live `BytesTriple`.
#[no_mangle]
pub unsafe extern "C" fn hew_sign_secret_check(algorithm: i32, secret: *const BytesTriple) -> i32 {
    // SAFETY: forwarded caller contract.
    match load(algorithm, unsafe { view(secret) }) {
        Ok(_) => 0,
        Err(refusal) => refusal as i32,
    }
}

/// A key from secret bytes that [`hew_sign_secret_check`] accepts; null
/// otherwise.
///
/// # Safety
///
/// `secret` is null or a live `BytesTriple`.
#[no_mangle]
pub unsafe extern "C" fn hew_sign_key_from_secret(
    algorithm: i32,
    secret: *const BytesTriple,
) -> *mut SignKey {
    // SAFETY: forwarded caller contract.
    into_handle(load(algorithm, unsafe { view(secret) }).ok())
}

/// A key from a PKCS#8 document, whose algorithm identifier says which kind
/// it is; null when the document does not hold a supported key.
///
/// # Safety
///
/// `document` is null or a live `BytesTriple`.
#[no_mangle]
pub unsafe extern "C" fn hew_sign_key_from_pkcs8(document: *const BytesTriple) -> *mut SignKey {
    // SAFETY: forwarded caller contract.
    into_handle(load_pkcs8(unsafe { view(document) }))
}

/// Whether a constructor produced a key.
#[no_mangle]
pub extern "C" fn hew_sign_key_is_valid(key: *const SignKey) -> bool {
    !key.is_null()
}

/// The code of the algorithm this key signs with.
///
/// # Safety
///
/// `key` is a live key from a constructor.
#[no_mangle]
pub unsafe extern "C" fn hew_sign_key_algorithm(key: *const SignKey) -> i32 {
    // SAFETY: forwarded caller contract.
    match unsafe { &(*key).0 } {
        Kind::MlDsa65Ed25519(_) => MLDSA65_ED25519,
        Kind::Ed25519(_) => ED25519,
    }
}

/// Sign `message`. The result is empty when the system random source is
/// unavailable.
///
/// # Safety
///
/// `key` is a live key from a constructor; `message` is null or a live
/// `BytesTriple`.
#[no_mangle]
pub unsafe extern "C" fn hew_sign_key_sign(
    key: *const SignKey,
    message: *const BytesTriple,
) -> BytesTriple {
    // SAFETY: forwarded caller contract.
    let (key, message) = unsafe { (&(*key).0, view(message)) };
    match key {
        Kind::MlDsa65Ed25519(key) => match key.sign(CONTEXT, message) {
            Ok(signature) => bytes_from_slice(&signature),
            Err(_) => BytesTriple {
                ptr: std::ptr::null_mut(),
                offset: 0,
                len: 0,
            },
        },
        Kind::Ed25519(key) => bytes_from_slice(&key.sign(message)),
    }
}

/// The key's encoded public key.
///
/// # Safety
///
/// `key` is a live key from a constructor.
#[no_mangle]
pub unsafe extern "C" fn hew_sign_key_public(key: *const SignKey) -> BytesTriple {
    // SAFETY: forwarded caller contract.
    bytes_from_slice(match unsafe { &(*key).0 } {
        Kind::MlDsa65Ed25519(key) => key.public().as_bytes(),
        Kind::Ed25519(key) => key.public(),
    })
}

/// The key's secret bytes, for storing it.
///
/// # Safety
///
/// `key` is a live key from a constructor.
#[no_mangle]
pub unsafe extern "C" fn hew_sign_key_secret(key: *const SignKey) -> BytesTriple {
    // SAFETY: forwarded caller contract.
    bytes_from_slice(match unsafe { &(*key).0 } {
        Kind::MlDsa65Ed25519(key) => key.secret(),
        Kind::Ed25519(key) => key.secret(),
    })
}

/// Free a key, zeroing its secret material. Null is a no-op.
///
/// # Safety
///
/// `key` is null or a key from a constructor that is not used again.
#[no_mangle]
pub unsafe extern "C" fn hew_sign_key_free(key: *mut SignKey) {
    if !key.is_null() {
        // SAFETY: a constructor produced this Box and the caller gives it up.
        drop(unsafe { Box::from_raw(key) });
    }
}

/// Classify bytes offered as a public key for `algorithm`: 0 usable, 1 wrong
/// length, 2 not a valid key.
///
/// # Safety
///
/// `public` is null or a live `BytesTriple`.
#[no_mangle]
pub unsafe extern "C" fn hew_sign_public_check(algorithm: i32, public: *const BytesTriple) -> i32 {
    // SAFETY: forwarded caller contract.
    let public = unsafe { view(public) };
    let checked = match algorithm {
        MLDSA65_ED25519 => PublicKey::try_from(public)
            .map(drop)
            .map_err(|error| match error {
                PublicKeyError::Length(_) => Refusal::Length,
                PublicKeyError::Ed25519 => Refusal::Encoding,
            }),
        ED25519 => ed25519::public_key(public).map(drop),
        _ => Err(Refusal::Encoding),
    };
    checked.map_or_else(|refusal| refusal as i32, |()| 0)
}

/// `1` when `signature` is valid under `algorithm`, `0` for anything else.
///
/// # Safety
///
/// Each pointer is null or a live `BytesTriple`.
#[no_mangle]
pub unsafe extern "C" fn hew_sign_verify(
    algorithm: i32,
    message: *const BytesTriple,
    signature: *const BytesTriple,
    public: *const BytesTriple,
) -> i32 {
    // SAFETY: forwarded caller contract for all three views.
    let (message, signature, public) = unsafe { (view(message), view(signature), view(public)) };
    i32::from(match algorithm {
        MLDSA65_ED25519 => PublicKey::try_from(public)
            .is_ok_and(|public| public.verify(CONTEXT, message, signature)),
        ED25519 => ed25519::verify(public, message, signature),
        _ => false,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_pkcs8_document_names_its_own_algorithm() {
        // Any 64 bytes are a composite secret.
        let secret = [7; SECRET_KEY_LEN];
        let document = [&MLDSA65_ED25519_PKCS8[..], &secret].concat();
        let Some(Kind::MlDsa65Ed25519(key)) = load_pkcs8(&document) else {
            panic!("an RFC 10073 document holds a composite key");
        };
        assert_eq!(key.secret(), &secret);
        assert!(load_pkcs8(&document[..document.len() - 1]).is_none());
        assert!(load_pkcs8(&[&document[..], &[0]].concat()).is_none());
    }

    #[test]
    fn an_ed25519_seed_and_public_key_is_not_a_composite_secret() {
        let key = ed25519::Key::from_seed(&[7; 32]);
        let stored = [key.secret(), key.public()].concat();
        for algorithm in [MLDSA65_ED25519, ED25519] {
            assert_eq!(load(algorithm, &stored).err(), Some(Refusal::SeedAndPublic));
        }
    }

    #[test]
    fn unknown_algorithm_codes_are_refused() {
        assert!(hew_sign_key_generate(2).is_null());
        assert_eq!(load(2, &[7; 64]).err(), Some(Refusal::Encoding));
    }
}
