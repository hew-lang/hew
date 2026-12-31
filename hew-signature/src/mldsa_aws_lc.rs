//! ML-DSA-65 from AWS-LC, for every native target.

use aws_lc_rs::signature::{
    KeyPair, ParsedPublicKey, PqdsaKeyPair, PqdsaVerifier, ML_DSA_65, ML_DSA_65_SIGNING,
};

use crate::{SignError, MLDSA_PUBLIC_LEN, MLDSA_SIGNATURE_LEN, SEED_LEN};

pub(crate) struct SecretKey(PqdsaKeyPair);

impl SecretKey {
    pub(crate) fn from_seed(seed: &[u8; SEED_LEN]) -> Self {
        Self(
            PqdsaKeyPair::from_seed(&ML_DSA_65_SIGNING, seed)
                .expect("every 32-byte seed is an ML-DSA-65 key"),
        )
    }

    pub(crate) fn public(&self) -> [u8; MLDSA_PUBLIC_LEN] {
        self.0
            .public_key()
            .as_ref()
            .try_into()
            .expect("an ML-DSA-65 public key has a fixed length")
    }

    pub(crate) fn sign(
        &self,
        message: &[u8],
        context: &[u8],
    ) -> Result<[u8; MLDSA_SIGNATURE_LEN], SignError> {
        let mut signature = [0; MLDSA_SIGNATURE_LEN];
        match self.0.sign_with_context(message, context, &mut signature) {
            Ok(MLDSA_SIGNATURE_LEN) => Ok(signature),
            _ => Err(SignError),
        }
    }
}

pub(crate) fn verify(
    public: &[u8; MLDSA_PUBLIC_LEN],
    message: &[u8],
    context: &[u8],
    signature: &[u8; MLDSA_SIGNATURE_LEN],
) -> bool {
    ParsedPublicKey::new(&ML_DSA_65, public)
        .and_then(|key| PqdsaVerifier::new(&key))
        .is_ok_and(|key| key.verify_with_context(message, context, signature).is_ok())
}
