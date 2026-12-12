//! ML-KEM-768 provider for Snow's Noise hybrid forward secrecy modifier.

use aws_lc_rs::kem::{DecapsulationKey, EncapsulationKey, ML_KEM_768};
use snow::params::{CipherChoice, DHChoice, HashChoice, KemChoice, NoiseParams};
use snow::resolvers::{CryptoResolver, DefaultResolver};
use snow::types::{Cipher, Dh, Hash, Kem, Random};
use snow::{Builder, Error};

const PUBLIC_KEY_LEN: usize = 1184;
const CIPHERTEXT_LEN: usize = 1088;
const SHARED_SECRET_LEN: usize = 32;
const KEM_NAME: &str = "MLKEM768";

pub(super) fn hybrid_builder(initiator: bool) -> Builder<'static> {
    // Snow 0.10.3 exposes only the Kyber1024 selector for the HFS extension.
    // The resolver supplies ML-KEM-768 and the name hashed on the wire names
    // the actual algorithm. Snow still controls token ordering and key mixing.
    let mut pattern: NoiseParams = "Noise_XXhfs_25519+Kyber1024_ChaChaPoly_BLAKE2s"
        .parse()
        .expect("valid Snow HFS pattern");
    pattern.name = format!("Noise_XXhfs_25519+{KEM_NAME}_ChaChaPoly_BLAKE2s");
    Builder::with_resolver(pattern, Box::new(HybridResolver { initiator }))
}

struct HybridResolver {
    initiator: bool,
}

impl CryptoResolver for HybridResolver {
    fn resolve_rng(&self) -> Option<Box<dyn Random>> {
        DefaultResolver.resolve_rng()
    }

    fn resolve_dh(&self, choice: &DHChoice) -> Option<Box<dyn Dh>> {
        DefaultResolver.resolve_dh(choice)
    }

    fn resolve_hash(&self, choice: &HashChoice) -> Option<Box<dyn Hash>> {
        DefaultResolver.resolve_hash(choice)
    }

    fn resolve_cipher(&self, choice: &CipherChoice) -> Option<Box<dyn Cipher>> {
        DefaultResolver.resolve_cipher(choice)
    }

    fn resolve_kem(&self, choice: &KemChoice) -> Option<Box<dyn Kem>> {
        if *choice != KemChoice::Kyber1024 {
            return None;
        }
        // Each handshake gets its own KEM. Only the initiator sends an
        // encapsulation key. Generate it here so failure propagates through
        // the builder, since Snow's Kem::generate hook cannot return an error.
        let (private, public) = if self.initiator {
            let key = DecapsulationKey::generate(&ML_KEM_768).ok()?;
            let bytes = key.encapsulation_key().ok()?.key_bytes().ok()?;
            (Some(key), bytes.as_ref().try_into().ok()?)
        } else {
            (None, [0; PUBLIC_KEY_LEN])
        };
        Some(Box::new(MlKem768 { private, public }))
    }
}

struct MlKem768 {
    private: Option<DecapsulationKey>,
    public: [u8; PUBLIC_KEY_LEN],
}

impl Kem for MlKem768 {
    fn name(&self) -> &'static str {
        KEM_NAME
    }

    fn pub_len(&self) -> usize {
        PUBLIC_KEY_LEN
    }

    fn ciphertext_len(&self) -> usize {
        CIPHERTEXT_LEN
    }

    fn shared_secret_len(&self) -> usize {
        SHARED_SECRET_LEN
    }

    fn generate(&mut self, _rng: &mut dyn Random) {
        // The resolver already generated the initiator's ephemeral key.
    }

    fn pubkey(&self) -> &[u8] {
        &self.public
    }

    fn encapsulate(
        &self,
        public: &[u8],
        secret_out: &mut [u8],
        ciphertext_out: &mut [u8],
    ) -> Result<(usize, usize), Error> {
        let key = EncapsulationKey::new(&ML_KEM_768, public).map_err(|_| Error::Kem)?;
        let (ciphertext, secret) = key.encapsulate().map_err(|_| Error::Kem)?;
        secret_out[..SHARED_SECRET_LEN].copy_from_slice(secret.as_ref());
        ciphertext_out[..CIPHERTEXT_LEN].copy_from_slice(ciphertext.as_ref());
        Ok((SHARED_SECRET_LEN, CIPHERTEXT_LEN))
    }

    fn decapsulate(&self, ciphertext: &[u8], secret_out: &mut [u8]) -> Result<usize, Error> {
        let key = self.private.as_ref().ok_or(Error::Kem)?;
        let secret = key.decapsulate(ciphertext.into()).map_err(|_| Error::Kem)?;
        secret_out[..SHARED_SECRET_LEN].copy_from_slice(secret.as_ref());
        Ok(SHARED_SECRET_LEN)
    }
}
