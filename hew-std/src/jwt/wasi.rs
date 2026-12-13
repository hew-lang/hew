//! JWT uses the HMAC primitives already built into the WASI library.
//! jsonwebtoken keeps the same token format, claim checks and clock as native.

use std::sync::LazyLock;

use hmac::{Hmac, KeyInit, Mac};
use jsonwebtoken::{
    crypto::{CryptoProvider, JwtSigner, JwtVerifier, KeyUtils},
    errors::{Error, ErrorKind},
    signature::{Error as SignatureError, Signer, Verifier},
    Algorithm,
};
use sha2::{Sha256, Sha384, Sha512};

use super::HewJwtError;

enum Key {
    Hs256(Hmac<Sha256>),
    Hs384(Hmac<Sha384>),
    Hs512(Hmac<Sha512>),
}

impl Key {
    fn new(algorithm: Algorithm, bytes: &[u8]) -> Result<Self, Error> {
        match algorithm {
            Algorithm::HS256 => Hmac::new_from_slice(bytes).map(Self::Hs256),
            Algorithm::HS384 => Hmac::new_from_slice(bytes).map(Self::Hs384),
            Algorithm::HS512 => Hmac::new_from_slice(bytes).map(Self::Hs512),
            _ => return Err(ErrorKind::InvalidAlgorithm.into()),
        }
        .map_err(|_| ErrorKind::InvalidKeyFormat.into())
    }

    fn algorithm(&self) -> Algorithm {
        match self {
            Self::Hs256(_) => Algorithm::HS256,
            Self::Hs384(_) => Algorithm::HS384,
            Self::Hs512(_) => Algorithm::HS512,
        }
    }
}

impl JwtSigner for Key {
    fn algorithm(&self) -> Algorithm {
        self.algorithm()
    }
}

impl JwtVerifier for Key {
    fn algorithm(&self) -> Algorithm {
        self.algorithm()
    }
}

impl Signer<Vec<u8>> for Key {
    fn try_sign(&self, message: &[u8]) -> Result<Vec<u8>, SignatureError> {
        fn sign(mut mac: impl Mac, message: &[u8]) -> Vec<u8> {
            mac.update(message);
            mac.finalize().into_bytes().to_vec()
        }

        Ok(match self {
            Self::Hs256(key) => sign(key.clone(), message),
            Self::Hs384(key) => sign(key.clone(), message),
            Self::Hs512(key) => sign(key.clone(), message),
        })
    }
}

impl Verifier<Vec<u8>> for Key {
    fn verify(&self, message: &[u8], signature: &Vec<u8>) -> Result<(), SignatureError> {
        fn verify(mut mac: impl Mac, message: &[u8], tag: &[u8]) -> Result<(), SignatureError> {
            mac.update(message);
            mac.verify_slice(tag).map_err(|_| SignatureError::new())
        }

        match self {
            Self::Hs256(key) => verify(key.clone(), message, signature),
            Self::Hs384(key) => verify(key.clone(), message, signature),
            Self::Hs512(key) => verify(key.clone(), message, signature),
        }
    }
}

pub(super) fn install() -> Result<(), HewJwtError> {
    static PROVIDER: CryptoProvider = CryptoProvider {
        signer_factory: |alg, key| Ok(Box::new(Key::new(*alg, key.as_bytes())?)),
        verifier_factory: |alg, key| Ok(Box::new(Key::new(*alg, key.try_get_as_bytes()?)?)),
        // The Hew API takes a shared secret. It never imports JWKs.
        key_utils: KeyUtils {
            rsa_pub_components_from_private_key: |_| Err(ErrorKind::InvalidAlgorithm.into()),
            rsa_pub_components_from_public_key: |_| Err(ErrorKind::InvalidAlgorithm.into()),
            ec_pub_components_from_private_key: |_, _| Err(ErrorKind::InvalidAlgorithm.into()),
            ed_pub_components_from_private_key: |_, _| Err(ErrorKind::InvalidAlgorithm.into()),
            compute_digest: |_, _| Err(ErrorKind::InvalidAlgorithm.into()),
        },
    };
    static INSTALLED: LazyLock<Result<(), HewJwtError>> = LazyLock::new(|| {
        PROVIDER
            .install_default()
            .map_err(|_| HewJwtError::InvalidKey)
    });
    *INSTALLED
}
