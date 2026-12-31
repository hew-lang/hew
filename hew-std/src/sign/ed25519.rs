//! Plain Ed25519 (RFC 8032) keys.
//!
//! A key keeps the expanded form, the 32-byte clamped scalar followed by the
//! 32-byte nonce prefix (`SHA-512(seed)` with the scalar clamped), and the
//! public key derived from it. A seed, an expanded key and a PKCS#8 document
//! all normalize to that form, so signing has one path. The public key is
//! never taken from the caller; signing one key under two public keys leaks
//! it.

use ed25519_dalek::hazmat::{raw_sign, ExpandedSecretKey};
use ed25519_dalek::pkcs8::DecodePrivateKey;
use ed25519_dalek::{Digest, Sha512, Signature, SigningKey, VerifyingKey};
use zeroize::Zeroizing;

use super::Refusal;

pub(super) const SEED_LEN: usize = 32;
/// Length of an expanded secret key (scalar ‖ prefix).
const EXPANDED_LEN: usize = 64;

/// A checked signing key.
pub(super) struct Key {
    /// The seed, unless the key was loaded from its expanded form.
    seed: Option<Zeroizing<[u8; SEED_LEN]>>,
    expanded: Zeroizing<[u8; EXPANDED_LEN]>,
    secret: ExpandedSecretKey,
    public: VerifyingKey,
}

impl Key {
    pub(super) fn generate() -> Option<Self> {
        let mut seed = Zeroizing::new([0; SEED_LEN]);
        getrandom::fill(&mut *seed).ok()?;
        Some(Self::from_seed(&seed))
    }

    pub(super) fn from_seed(seed: &[u8; SEED_LEN]) -> Self {
        let mut expanded = Zeroizing::new([0; EXPANDED_LEN]);
        expanded.copy_from_slice(&Sha512::digest(seed));
        expanded[0] &= 0b1111_1000;
        expanded[31] &= 0b0111_1111;
        expanded[31] |= 0b0100_0000;
        Self {
            seed: Some(Zeroizing::new(*seed)),
            ..Self::from_clamped(expanded)
        }
    }

    /// Load a 32-byte seed or a 64-byte expanded key. A seed followed by its
    /// own public key is reported apart from an unclamped scalar so it is
    /// never read as a different key.
    pub(super) fn from_secret(material: &[u8]) -> Result<Self, Refusal> {
        if let Ok(seed) = material.try_into() {
            return Ok(Self::from_seed(seed));
        }
        let Ok(bytes) = <&[u8; EXPANDED_LEN]>::try_from(material) else {
            return Err(Refusal::Length);
        };
        if is_seed_and_public(bytes) {
            return Err(Refusal::SeedAndPublic);
        }
        if !is_clamped(bytes) {
            return Err(Refusal::NotClamped);
        }
        Ok(Self::from_clamped(Zeroizing::new(*bytes)))
    }

    /// A PKCS#8 v1 or v2 document. Its embedded public key has to match.
    pub(super) fn from_pkcs8(document: &[u8]) -> Option<Self> {
        let key = SigningKey::from_pkcs8_der(document).ok()?;
        Some(Self::from_seed(key.as_bytes()))
    }

    fn from_clamped(expanded: Zeroizing<[u8; EXPANDED_LEN]>) -> Self {
        let secret = ExpandedSecretKey::from_bytes(&expanded);
        let public = VerifyingKey::from(&secret);
        Self {
            seed: None,
            expanded,
            secret,
            public,
        }
    }

    pub(super) fn sign(&self, message: &[u8]) -> [u8; 64] {
        raw_sign::<Sha512>(&self.secret, message, &self.public).to_bytes()
    }

    pub(super) fn public(&self) -> &[u8; 32] {
        self.public.as_bytes()
    }

    /// The seed, or the expanded form when the key was loaded from that.
    pub(super) fn secret(&self) -> &[u8] {
        match &self.seed {
            Some(seed) => &seed[..],
            None => &self.expanded[..],
        }
    }
}

/// Whether `material` is a seed followed by its own public key, the 64-byte
/// private key Go and libsodium store.
pub(super) fn is_seed_and_public(material: &[u8; 64]) -> bool {
    let (seed, public) = material.split_at(SEED_LEN);
    let seed = seed.try_into().expect("32-byte half");
    SigningKey::from_bytes(seed).verifying_key().as_bytes() == public
}

/// Whether the scalar of `expanded` is RFC 8032 clamped: low three bits clear,
/// bit 255 clear and bit 254 set.
fn is_clamped(expanded: &[u8; EXPANDED_LEN]) -> bool {
    expanded[0].trailing_zeros() >= 3 && expanded[31] & 0b1100_0000 == 0b0100_0000
}

/// A public key: a point of large order on the curve.
pub(super) fn public_key(public: &[u8]) -> Result<VerifyingKey, Refusal> {
    let bytes = public.try_into().map_err(|_| Refusal::Length)?;
    VerifyingKey::from_bytes(bytes)
        .ok()
        .filter(|key| !key.is_weak())
        .ok_or(Refusal::Encoding)
}

/// Whether `signature` is valid. Any malformed input, including a
/// non-canonical `S`, is not.
pub(super) fn verify(public: &[u8], message: &[u8], signature: &[u8]) -> bool {
    let (Ok(key), Ok(signature)) = (public_key(public), Signature::from_slice(signature)) else {
        return false;
    };
    key.verify_strict(message, &signature).is_ok()
}

#[cfg(test)]
mod tests {
    use super::*;

    fn hex(text: &str) -> Vec<u8> {
        (0..text.len())
            .step_by(2)
            .map(|at| u8::from_str_radix(&text[at..at + 2], 16).unwrap())
            .collect()
    }

    fn key(seed: &str) -> Key {
        Key::from_secret(&hex(seed)).ok().unwrap()
    }

    fn refusal(material: &[u8]) -> Option<Refusal> {
        Key::from_secret(material).err()
    }

    /// RFC 8032 §7.1 tests 1–3: secret key, public key, message, signature.
    const RFC8032: [(&str, &str, &str, &str); 3] = [
        (
            "9d61b19deffd5a60ba844af492ec2cc44449c5697b326919703bac031cae7f60",
            "d75a980182b10ab7d54bfed3c964073a0ee172f3daa62325af021a68f707511a",
            "",
            "e5564300c360ac729086e2cc806e828a84877f1eb8e5d974d873e065224901555fb8821590a33bacc61e39701cf9b46bd25bf5f0595bbe24655141438e7a100b",
        ),
        (
            "4ccd089b28ff96da9db6c346ec114e0f5b8a319f35aba624da8cf6ed4fb8a6fb",
            "3d4017c3e843895a92b70aa74d1b7ebc9c982ccf2ec4968cc0cd55f12af4660c",
            "72",
            "92a009a9f0d4cab8720e820b5f642540a2b27b5416503f8fb3762223ebdb69da085ac1e43e15996e458f3613d0f11d8c387b2eaeb4302aeeb00d291612bb0c00",
        ),
        (
            "c5aa8df43f9f837bedb7442f31dcb7b166d38535076f094b85ce3a2e0b4458f7",
            "fc51cd8e6218a1a38da47ed00230f0580816ed13ba3303ac5deb911548908025",
            "af82",
            "6291d657deec24024827e69c3abe01a30ce548a284743a445e3680d7db5ac3ac18ff9b538d16f290ae67f760984dc6594a7c15e9716ed28dc027beceea1ec40a",
        ),
    ];

    #[test]
    fn rfc8032_vectors_sign_and_verify_from_the_seed() {
        for (seed, public_key, message, signature) in RFC8032 {
            let key = key(seed);
            assert_eq!(key.secret(), hex(seed));
            assert_eq!(key.public()[..], hex(public_key));
            assert_eq!(key.sign(&hex(message))[..], hex(signature));
            assert!(verify(&hex(public_key), &hex(message), &hex(signature)));
        }
    }

    #[test]
    fn expanded_key_from_another_implementation_signs_identically() {
        let (seed, public_key, message, signature) = RFC8032[2];
        // The SHA-512 form another library stores, clamped by its owner.
        let mut foreign = Sha512::digest(hex(seed)).to_vec();
        foreign[0] &= 0b1111_1000;
        foreign[31] = (foreign[31] & 0b0111_1111) | 0b0100_0000;
        let key = Key::from_secret(&foreign).ok().unwrap();
        assert_eq!(key.secret(), foreign);
        assert_eq!(key.public()[..], hex(public_key));
        assert_eq!(key.sign(&hex(message))[..], hex(signature));
    }

    #[test]
    fn unclamped_or_short_secrets_are_refused() {
        let mut expanded = *key(RFC8032[0].0).expanded;
        assert_eq!(refusal(&expanded), None);
        assert_eq!(refusal(&expanded[..63]), Some(Refusal::Length));
        assert_eq!(refusal(&[0; 31]), Some(Refusal::Length));
        expanded[0] |= 1;
        assert_eq!(refusal(&expanded), Some(Refusal::NotClamped));
    }

    #[test]
    fn seed_followed_by_its_public_key_is_not_an_expanded_key() {
        // Find a seed that also passes the clamping test, as one in 32 do,
        // so only the seed-and-public check can tell the forms apart.
        let seed = (0u8..=255)
            .map(|fill| [fill; SEED_LEN])
            .find(|seed| is_clamped(&[*seed, *seed].concat().try_into().unwrap()))
            .unwrap();
        let mut stored = seed.to_vec();
        stored.extend(Key::from_seed(&seed).public());
        assert_eq!(refusal(&stored), Some(Refusal::SeedAndPublic));
        // The same seed with any other second half is still an expanded key.
        stored[63] ^= 1;
        assert_eq!(refusal(&stored), None);
    }

    #[cfg(not(target_family = "wasm"))]
    #[test]
    fn aws_lc_pkcs8_document_loads_and_signs_verifiably() {
        use aws_lc_rs::signature::{Ed25519KeyPair, KeyPair};
        let rng = aws_lc_rs::rand::SystemRandom::new();
        let document = Ed25519KeyPair::generate_pkcs8(&rng).unwrap();
        let aws_lc_key = Ed25519KeyPair::from_pkcs8(document.as_ref()).unwrap();
        let key = Key::from_pkcs8(document.as_ref()).unwrap();
        assert_eq!(key.public(), aws_lc_key.public_key().as_ref());
        assert_eq!(key.sign(b"hew"), aws_lc_key.sign(b"hew").as_ref());
    }

    #[test]
    fn pkcs8_v1_and_v2_documents_load_and_sign_verifiably() {
        // RFC 8410 §10.3 PKCS#8 v1 and v2 DER encodings for the same key.
        let expected_seed = hex("d4ee72dbf913584ad5b6d8f1f769f8ad3afe7c28cbf1d4fbe097a88f44755842");
        let expected_pub = hex("19bf44096984cdfe8541bac167dc3b96c85086aa30b6b6cb0c5c38ad703166e1");
        let pkcs8_v1 = hex(
            "302e020100300506032b657004220420d4ee72dbf913584ad5b6d8f1f769f8ad3afe7c28cbf1d4fbe097a88f44755842",
        );
        let mut pkcs8_v2 = hex(
            "3072020101300506032b657004220420d4ee72dbf913584ad5b6d8f1f769f8ad3afe7c28cbf1d4fbe097a88f44755842a01f301d060a2a864886f70d01090914310f0c0d437572646c652043686169727381210019bf44096984cdfe8541bac167dc3b96c85086aa30b6b6cb0c5c38ad703166e1",
        );

        let seed_key = Key::from_secret(&expected_seed).ok().unwrap();
        for document in [&pkcs8_v1, &pkcs8_v2] {
            let key = Key::from_pkcs8(document).unwrap();
            assert_eq!(key.public()[..], expected_pub);
            assert_eq!(key.secret(), expected_seed);
            assert_eq!(key.sign(b"hew"), seed_key.sign(b"hew"));
        }

        // Flip a bit in the embedded public key of the v2 document; it must be refused.
        let last = pkcs8_v2.len() - 1;
        pkcs8_v2[last] ^= 0x01;
        assert!(Key::from_pkcs8(&pkcs8_v2).is_none());
        assert!(Key::from_pkcs8(b"not a document").is_none());
    }

    #[test]
    fn verify_rejects_non_canonical_s_and_tampering() {
        let (seed, public_key, message, _) = RFC8032[1];
        let mut signed = key(seed).sign(&hex(message));
        assert!(verify(&hex(public_key), &hex(message), &signed));
        assert!(!verify(&hex(public_key), b"other", &signed));
        // S + L encodes the same scalar non-canonically; verification must
        // refuse it (signature malleability).
        let order = hex("edd3f55c1a631258d69cf7a2def9de1400000000000000000000000000000010");
        let mut carry = 0u16;
        for (byte, add) in signed[32..].iter_mut().zip(order) {
            let sum = u16::from(*byte) + u16::from(add) + carry;
            *byte = (sum & 0xff) as u8;
            carry = sum >> 8;
        }
        assert!(!verify(&hex(public_key), &hex(message), &signed));
        assert!(!verify(&hex(public_key), &hex(message), &signed[..63]));
    }

    #[test]
    fn verify_rejects_small_order_keys_and_points() {
        // Identity point (order 1): [1, 0, ..., 0]. With A = O, R = O, S = 0,
        // the unstrict verification equation [0]B = O + [k]O holds trivially;
        // strict verification must refuse it.
        let mut identity_point = [0u8; 32];
        identity_point[0] = 1;
        let mut forged_sig = [0u8; 64];
        forged_sig[..32].copy_from_slice(&identity_point);
        assert!(!verify(&identity_point, b"hew", &forged_sig));

        // Non-canonical zero-filled public key/signature must also be refused.
        assert!(!verify(&[0; 32], b"hew", &[0; 64]));
    }
}
