use base64::Engine as _;
use wycheproof::TestResult;

use super::*;

fn rfc10073(field: &str) -> Vec<u8> {
    let vectors: serde_json::Value =
        serde_json::from_str(include_str!("../tests/data/rfc10073.json")).unwrap();
    base64::engine::general_purpose::STANDARD
        .decode(vectors[field].as_str().unwrap())
        .unwrap()
}

fn key(byte: u8) -> SigningKey {
    SigningKey::from_secret(&[byte; SECRET_KEY_LEN])
}

#[test]
fn rfc10073_vectors_verify_and_derive_the_same_key() {
    let secret = SigningKey::from_secret(&rfc10073("sk").try_into().unwrap());
    let public = PublicKey::try_from(rfc10073("pk").as_slice()).unwrap();
    assert_eq!(secret.public(), &public);

    let (message, context) = (rfc10073("m"), rfc10073("ctx"));
    let (plain, bound) = (rfc10073("s"), rfc10073("sWithContext"));
    assert!(public.verify(b"", &message, &plain));
    assert!(public.verify(&context, &message, &bound));
    assert!(!public.verify(&context, &message, &plain));
    assert!(!public.verify(b"", &message, &bound));

    let signed = secret.sign(&context, &message).unwrap();
    assert!(public.verify(&context, &message, &signed));
    // The Ed25519 half is deterministic, so it matches the published one.
    assert_eq!(signed[MLDSA_SIGNATURE_LEN..], bound[MLDSA_SIGNATURE_LEN..]);
}

#[test]
fn both_halves_must_be_valid_signatures_by_the_same_key() {
    let (a, b) = (key(1), key(2));
    let signed = a.sign(b"use", b"message").unwrap();
    let other = b.sign(b"use", b"message").unwrap();
    assert!(a.public().verify(b"use", b"message", &signed));

    let accepts = |signature: &[u8]| a.public().verify(b"use", b"message", signature);
    let join = |mldsa: &[u8], ed25519: &[u8]| {
        [
            &mldsa[..MLDSA_SIGNATURE_LEN],
            &ed25519[MLDSA_SIGNATURE_LEN..],
        ]
        .concat()
    };
    let zero = [0; SIGNATURE_LEN];
    let older = a.sign(b"use", b"earlier message").unwrap();
    for mixed in [
        join(&signed, &zero),
        join(&zero, &signed),
        join(&signed, &other),
        join(&other, &signed),
        join(&signed, &older),
        join(&older, &signed),
    ] {
        assert!(!accepts(&mixed));
    }
    // A missing, truncated or reordered half.
    let (mldsa, ed25519) = signed.split_at(MLDSA_SIGNATURE_LEN);
    for cut in [
        b"",
        mldsa,
        ed25519,
        &signed[..SIGNATURE_LEN - 1],
        &signed[1..],
    ] {
        assert!(!accepts(cut));
    }
    assert!(!accepts(&[ed25519, mldsa].concat()));
    assert!(!accepts(&[&signed[..], &[0]].concat()));
    // A key that shares only one half with the signer.
    let mut spliced = *a.public().as_bytes();
    spliced[MLDSA_PUBLIC_LEN..].copy_from_slice(&b.public().as_bytes()[MLDSA_PUBLIC_LEN..]);
    let spliced = PublicKey::try_from(&spliced[..]).unwrap();
    assert!(!spliced.verify(b"use", b"message", &signed));
    assert!(!spliced.verify(b"use", b"message", &other));

    assert!(!a.public().verify(b"other", b"message", &signed));
    assert!(!a.public().verify(b"use", b"massage", &signed));
    assert!(!a.public().verify(&[0; 256], b"message", &signed));
}

#[test]
fn a_half_is_not_a_signature_under_its_own_algorithm() {
    let key = key(3);
    let signed = key.sign(b"", b"message").unwrap();
    let (mldsa_key, ed25519_key) = split::<MLDSA_PUBLIC_LEN, 32>(key.public().as_bytes());
    let (mldsa_half, ed25519_half) = split::<MLDSA_SIGNATURE_LEN, 64>(&signed);
    assert!(!mldsa::verify(mldsa_key, b"message", b"", mldsa_half));
    let representative = representative(b"", b"message").unwrap();
    assert!(!mldsa::verify(mldsa_key, &representative, b"", mldsa_half));
    assert!(ed25519_dalek::VerifyingKey::from_bytes(ed25519_key)
        .unwrap()
        .verify_strict(
            b"message",
            &ed25519_dalek::Signature::from_bytes(ed25519_half)
        )
        .is_err());
}

#[test]
fn malformed_public_keys_are_refused() {
    let public = *key(4).public().as_bytes();
    assert_eq!(
        PublicKey::try_from(&public[MLDSA_PUBLIC_LEN..]),
        Err(PublicKeyError::Length(32))
    );
    assert_eq!(
        PublicKey::try_from(&public[..PUBLIC_KEY_LEN - 1]),
        Err(PublicKeyError::Length(PUBLIC_KEY_LEN - 1))
    );
    // The identity is a point of small order: it verifies forged signatures.
    let mut weak = public;
    weak[MLDSA_PUBLIC_LEN..].fill(0);
    weak[MLDSA_PUBLIC_LEN] = 1;
    assert_eq!(PublicKey::try_from(&weak[..]), Err(PublicKeyError::Ed25519));
}

#[test]
fn secrets_round_trip_and_never_print() {
    let key = SigningKey::generate().unwrap();
    assert_eq!(SigningKey::from_secret(key.secret()).public(), key.public());
    assert_ne!(SigningKey::generate().unwrap().public(), key.public());
    let printed = format!("{:?}", self::key(0xAB));
    assert!(!printed.contains("171") && !printed.contains("abab"));
}

type Verify = fn(&[u8; MLDSA_PUBLIC_LEN], &[u8], &[u8], &[u8; MLDSA_SIGNATURE_LEN]) -> bool;
type Sign = fn(&[u8; SEED_LEN], &[u8], &[u8]) -> Result<[u8; MLDSA_SIGNATURE_LEN], SignError>;

/// One implementation of ML-DSA-65, as the published vectors exercise it.
struct Backend {
    name: &'static str,
    verify: Verify,
    public: fn(&[u8; SEED_LEN]) -> [u8; MLDSA_PUBLIC_LEN],
    sign: Sign,
}

/// The implementation programs use on this target, and on native targets the
/// one WASI programs use as well.
fn backends() -> Vec<Backend> {
    let mut backends = vec![Backend {
        name: "this target",
        verify: mldsa::verify,
        public: |seed| mldsa::SecretKey::from_seed(seed).public(),
        sign: |seed, message, context| mldsa::SecretKey::from_seed(seed).sign(message, context),
    }];
    #[cfg(not(target_family = "wasm"))]
    backends.push(Backend {
        name: "ml-dsa",
        verify: mldsa_rust::verify,
        public: |seed| mldsa_rust::SecretKey::from_seed(seed).public(),
        sign: |seed, message, context| {
            mldsa_rust::SecretKey::from_seed(seed).sign(message, context)
        },
    });
    backends
}

#[test]
fn wycheproof_verification_vectors_agree() {
    use wycheproof::mldsa_verify::{TestName, TestSet};
    let set = TestSet::load(TestName::MlDsa65Verify).unwrap();
    let mut checked = 0;
    for group in &set.test_groups {
        for test in &group.tests {
            // The encodings are fixed-length arrays here, so a vector of
            // another length is refused before an implementation sees it.
            let (Ok(public), Ok(signature)) = (
                <&[u8; MLDSA_PUBLIC_LEN]>::try_from(&group.pubkey[..]),
                <&[u8; MLDSA_SIGNATURE_LEN]>::try_from(&test.sig[..]),
            ) else {
                assert_eq!(test.result, TestResult::Invalid, "tcId {}", test.tc_id);
                continue;
            };
            let context = test.ctx.as_ref().map_or(&[][..], |context| &context[..]);
            for backend in backends() {
                assert_eq!(
                    (backend.verify)(public, &test.msg, context, signature),
                    test.result == TestResult::Valid,
                    "{}: tcId {} {}",
                    backend.name,
                    test.tc_id,
                    test.comment
                );
            }
            checked += 1;
        }
    }
    assert!(checked > 100, "only {checked} vectors were checked");
}

#[test]
fn wycheproof_seeds_give_the_published_keys() {
    use wycheproof::mldsa_sign::{TestName, TestSet};
    let set = TestSet::load(TestName::MlDsa65SignSeed).unwrap();
    let mut checked = 0;
    for group in &set.test_groups {
        let (Some(seed), Some(public)) = (&group.privseed, &group.pubkey) else {
            continue;
        };
        let Ok(seed) = <&[u8; SEED_LEN]>::try_from(&seed[..]) else {
            continue;
        };
        for backend in backends() {
            assert_eq!((backend.public)(seed)[..], public[..], "{}", backend.name);
        }
        checked += 1;
    }
    assert!(checked > 0);
}

#[cfg(not(target_family = "wasm"))]
#[test]
fn each_implementation_verifies_the_others_signatures() {
    for byte in 0..16 {
        let seed = [byte; SEED_LEN];
        for signer in backends() {
            let message = vec![byte; usize::from(byte) * 40];
            let signature = (signer.sign)(&seed, &message, LABEL).unwrap();
            for verifier in backends() {
                let public = (verifier.public)(&seed);
                assert!(
                    (verifier.verify)(&public, &message, LABEL, &signature),
                    "{} refused {}",
                    verifier.name,
                    signer.name
                );
                assert!(!(verifier.verify)(&public, &message, b"", &signature));
            }
        }
    }
}
