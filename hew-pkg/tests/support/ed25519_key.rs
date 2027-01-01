//! Included by the tests of `hew-pkg` and `hew-cli` that act as a registry.

use base64::Engine as _;
use ed25519_dalek::Signer as _;

use super::compute_fingerprint;

/// A key as publishers and registries had before Hew 0.16.
pub struct Ed25519Key(ed25519_dalek::SigningKey);

impl Ed25519Key {
    pub fn new(seed: u8) -> Self {
        Self(ed25519_dalek::SigningKey::from_bytes(&[seed; 32]))
    }

    pub fn sign(&self, message: &[u8]) -> String {
        format!("ed25519:{:x}", self.0.sign(message))
    }

    pub fn fingerprint(&self) -> String {
        compute_fingerprint(self.0.verifying_key().as_bytes())
    }

    pub fn public_key_base64(&self) -> String {
        base64::engine::general_purpose::STANDARD.encode(self.0.verifying_key())
    }
}
