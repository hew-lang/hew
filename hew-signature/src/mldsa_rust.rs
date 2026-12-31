//! ML-DSA-65 in pure Rust, for targets AWS-LC does not build for.

use ml_dsa::{EncodedVerifyingKey, KeyInit, MlDsa65, Signature, SigningKey, VerifyingKey};

use crate::{SignError, MLDSA_PUBLIC_LEN, MLDSA_SIGNATURE_LEN, SEED_LEN};

pub(crate) struct SecretKey(SigningKey<MlDsa65>);

impl SecretKey {
    pub(crate) fn from_seed(seed: &[u8; SEED_LEN]) -> Self {
        Self(SigningKey::new(seed.into()))
    }

    pub(crate) fn public(&self) -> [u8; MLDSA_PUBLIC_LEN] {
        self.0.as_ref().encode().into()
    }

    /// Hedged signing, FIPS 204's default: fresh randomness protects the key
    /// against faults and side channels that repeat a deterministic run.
    pub(crate) fn sign(
        &self,
        message: &[u8],
        context: &[u8],
    ) -> Result<[u8; MLDSA_SIGNATURE_LEN], SignError> {
        self.0
            .expanded_key()
            .sign_randomized(message, context, &mut getrandom::SysRng)
            .map(|signature| signature.encode().into())
            .map_err(|_| SignError)
    }
}

pub(crate) fn verify(
    public: &[u8; MLDSA_PUBLIC_LEN],
    message: &[u8],
    context: &[u8],
    signature: &[u8; MLDSA_SIGNATURE_LEN],
) -> bool {
    let key = VerifyingKey::<MlDsa65>::decode(&EncodedVerifyingKey::<MlDsa65>::from(*public));
    Signature::<MlDsa65>::decode(&(*signature).into())
        .is_some_and(|signature| key.verify_with_context(message, context, &signature))
}
