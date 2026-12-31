//! Hew's signatures: ML-DSA-65 and Ed25519 over the same message.
//!
//! This is `id-MLDSA65-Ed25519-SHA512` from RFC 10073. A signature is valid
//! only when both halves verify, so forging one means breaking a lattice
//! scheme and an elliptic curve. Both halves sign a message representative
//! that names the pair of algorithms:
//!
//! ```text
//! M' = "CompositeAlgorithmSignatures2025" || Label || len(context) || context || SHA-512(M)
//! ```
//!
//! ML-DSA also takes `Label` as its own context string. A half cut out of a
//! composite signature is therefore not a signature of `M` under that
//! algorithm alone, and nothing in the encoding selects a weaker check.
//!
//! The `context` separates uses of one key: a signature made for one context
//! does not verify in another.

#[cfg(not(target_family = "wasm"))]
#[path = "mldsa_aws_lc.rs"]
mod mldsa;
#[cfg(target_family = "wasm")]
#[path = "mldsa_rust.rs"]
mod mldsa;
#[cfg(all(test, not(target_family = "wasm")))]
mod mldsa_rust;
#[cfg(test)]
mod tests;

use std::fmt;
use std::sync::Arc;

use ed25519_dalek::Signer as _;
use sha2::{Digest, Sha512};
use zeroize::Zeroizing;

const MLDSA_PUBLIC_LEN: usize = 1952;
const MLDSA_SIGNATURE_LEN: usize = 3309;
const SEED_LEN: usize = 32;
const PREFIX: &[u8] = b"CompositeAlgorithmSignatures2025";
const LABEL: &[u8] = b"COMPSIG-MLDSA65-Ed25519-SHA512";

/// Length of an encoded public key: ML-DSA-65, then Ed25519.
pub const PUBLIC_KEY_LEN: usize = MLDSA_PUBLIC_LEN + ed25519_dalek::PUBLIC_KEY_LENGTH;
/// Length of an encoded secret key: the ML-DSA-65 seed, then the Ed25519 seed.
pub const SECRET_KEY_LEN: usize = SEED_LEN + ed25519_dalek::SECRET_KEY_LENGTH;
/// Length of a signature: ML-DSA-65, then Ed25519.
pub const SIGNATURE_LEN: usize = MLDSA_SIGNATURE_LEN + ed25519_dalek::SIGNATURE_LENGTH;

/// Signing failed because the system could not supply randomness.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct SignError;

impl fmt::Display for SignError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str("the system random source is unavailable")
    }
}

impl std::error::Error for SignError {}

/// Why bytes were refused as a public key.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum PublicKeyError {
    /// The key is not [`PUBLIC_KEY_LEN`] bytes long.
    Length(usize),
    /// The Ed25519 half is not a point of large order on the curve.
    Ed25519,
}

impl fmt::Display for PublicKeyError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Length(ed25519_dalek::PUBLIC_KEY_LENGTH) => write!(
                formatter,
                "32 bytes is an Ed25519 key, not an ML-DSA-65 and Ed25519 key of {PUBLIC_KEY_LEN} bytes"
            ),
            Self::Length(length) => write!(
                formatter,
                "an ML-DSA-65 and Ed25519 public key has {PUBLIC_KEY_LEN} bytes, not {length}"
            ),
            Self::Ed25519 => formatter.write_str("the Ed25519 half of the public key is invalid"),
        }
    }
}

impl std::error::Error for PublicKeyError {}

/// The message representative both halves sign.
fn representative(context: &[u8], message: &[u8]) -> Option<Vec<u8>> {
    let length = u8::try_from(context.len()).ok()?;
    let digest = Sha512::digest(message);
    Some([PREFIX, LABEL, &[length], context, &digest].concat())
}

/// A checked public key. Clones share one allocation.
#[derive(Clone, Eq, Hash, PartialEq)]
pub struct PublicKey(Arc<[u8; PUBLIC_KEY_LEN]>);

impl PublicKey {
    /// The encoded key: ML-DSA-65, then Ed25519.
    #[must_use]
    pub fn as_bytes(&self) -> &[u8; PUBLIC_KEY_LEN] {
        &self.0
    }

    /// Whether both halves of `signature` are valid for `message` in
    /// `context`. Any malformed input is an invalid signature.
    #[must_use]
    pub fn verify(&self, context: &[u8], message: &[u8], signature: &[u8]) -> bool {
        let Ok(signature) = <&[u8; SIGNATURE_LEN]>::try_from(signature) else {
            return false;
        };
        let Some(representative) = representative(context, message) else {
            return false;
        };
        let (mldsa_key, ed25519_key) = split::<MLDSA_PUBLIC_LEN, 32>(self.0.as_slice());
        let (mldsa_half, ed25519_half) = split::<MLDSA_SIGNATURE_LEN, 64>(signature);
        ed25519_dalek::VerifyingKey::from_bytes(ed25519_key).is_ok_and(|key| {
            key.verify_strict(
                &representative,
                &ed25519_dalek::Signature::from_bytes(ed25519_half),
            )
            .is_ok()
        }) && mldsa::verify(mldsa_key, &representative, LABEL, mldsa_half)
    }
}

/// The two fixed-length halves of `bytes`, whose length is `A + B`.
fn split<const A: usize, const B: usize>(bytes: &[u8]) -> (&[u8; A], &[u8; B]) {
    let (left, right) = bytes.split_at(A);
    (
        left.try_into().expect("split at A"),
        right.try_into().expect("callers pass A + B bytes"),
    )
}

impl TryFrom<&[u8]> for PublicKey {
    type Error = PublicKeyError;

    fn try_from(bytes: &[u8]) -> Result<Self, Self::Error> {
        let bytes: [u8; PUBLIC_KEY_LEN] = bytes
            .try_into()
            .map_err(|_| PublicKeyError::Length(bytes.len()))?;
        // Every string of the right length encodes an ML-DSA-65 key.
        let (_, ed25519) = split::<MLDSA_PUBLIC_LEN, 32>(&bytes);
        match ed25519_dalek::VerifyingKey::from_bytes(ed25519) {
            Ok(key) if !key.is_weak() => Ok(Self(Arc::new(bytes))),
            _ => Err(PublicKeyError::Ed25519),
        }
    }
}

impl fmt::Debug for PublicKey {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str("PublicKey(")?;
        for byte in &Sha512::digest(self.as_bytes())[..8] {
            write!(formatter, "{byte:02x}")?;
        }
        formatter.write_str("..)")
    }
}

/// A signing key. Its secret material is zeroed when it is dropped.
pub struct SigningKey {
    secret: Zeroizing<[u8; SECRET_KEY_LEN]>,
    mldsa: mldsa::SecretKey,
    ed25519: ed25519_dalek::SigningKey,
    public: PublicKey,
}

impl fmt::Debug for SigningKey {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter
            .debug_struct("SigningKey")
            .field("public", &self.public)
            .finish_non_exhaustive()
    }
}

impl SigningKey {
    /// Draw both halves from the system random source.
    ///
    /// # Errors
    /// Returns an error when the system cannot supply randomness.
    pub fn generate() -> Result<Self, SignError> {
        let mut secret = Zeroizing::new([0; SECRET_KEY_LEN]);
        getrandom::fill(&mut *secret).map_err(|_| SignError)?;
        Ok(Self::from_secret(&secret))
    }

    /// Load a key from [`Self::secret`]. Every value is a key, so storage has
    /// to detect corruption itself.
    #[must_use]
    pub fn from_secret(secret: &[u8; SECRET_KEY_LEN]) -> Self {
        let (mldsa_seed, ed25519_seed) = split::<SEED_LEN, 32>(secret);
        let mldsa = mldsa::SecretKey::from_seed(mldsa_seed);
        let ed25519 = ed25519_dalek::SigningKey::from_bytes(ed25519_seed);
        let mut public = [0; PUBLIC_KEY_LEN];
        public[..MLDSA_PUBLIC_LEN].copy_from_slice(&mldsa.public());
        public[MLDSA_PUBLIC_LEN..].copy_from_slice(ed25519.verifying_key().as_bytes());
        Self {
            secret: Zeroizing::new(*secret),
            mldsa,
            ed25519,
            public: PublicKey(Arc::new(public)),
        }
    }

    /// The secret key, for storing it.
    #[must_use]
    pub fn secret(&self) -> &[u8; SECRET_KEY_LEN] {
        &self.secret
    }

    /// The public key that verifies this key's signatures.
    #[must_use]
    pub fn public(&self) -> &PublicKey {
        &self.public
    }

    /// Sign `message` for `context`. Signing one message twice gives two
    /// different, equally valid signatures.
    ///
    /// # Errors
    /// Returns an error when the system cannot supply randomness.
    ///
    /// # Panics
    /// Panics when `context` is longer than 255 bytes.
    pub fn sign(&self, context: &[u8], message: &[u8]) -> Result<[u8; SIGNATURE_LEN], SignError> {
        let representative =
            representative(context, message).expect("a signing context has at most 255 bytes");
        let mut signature = [0; SIGNATURE_LEN];
        signature[..MLDSA_SIGNATURE_LEN].copy_from_slice(&self.mldsa.sign(&representative, LABEL)?);
        signature[MLDSA_SIGNATURE_LEN..]
            .copy_from_slice(&self.ed25519.sign(&representative).to_bytes());
        Ok(signature)
    }
}
