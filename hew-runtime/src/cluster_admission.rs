//! Cluster authority enrolment of node signing identities.
//!
//! The installed bundle supplies the trust root. An incoming bundle can only
//! demonstrate membership under that root; it cannot select a different root.

use std::io;
use std::path::Path;

use ed25519_dalek::{Signature, Signer, SigningKey, VerifyingKey};
use hew_codec::Format;
use rand::{rngs::SysRng, TryRng};
use zeroize::Zeroizing;

use crate::node_protocol_generated::{ClusterEnrollment, ClusterMember, RegionalClusterMember};

pub(crate) const MAX_ENROLLMENT_BYTES: usize = 4096;
const AUTHORITY_MAGIC: &[u8; 8] = b"HEW-CA01";
const SIGNATURE_DOMAIN: &[u8] = b"hew-cluster-enrollment-v2\0";

fn invalid(message: &str) -> io::Error {
    io::Error::new(io::ErrorKind::InvalidData, message)
}

fn authority_key(path: &Path, create: bool) -> io::Result<SigningKey> {
    fn check(bytes: &[u8]) -> io::Result<()> {
        if bytes.len() != AUTHORITY_MAGIC.len() + 32 || !bytes.starts_with(AUTHORITY_MAGIC) {
            return Err(invalid("invalid cluster authority key"));
        }
        Ok(())
    }
    let bytes = if create {
        crate::identity_file::load_or_create(
            path,
            AUTHORITY_MAGIC.len() + 32,
            || {
                let mut bytes = Zeroizing::new(Vec::with_capacity(AUTHORITY_MAGIC.len() + 32));
                bytes.extend_from_slice(AUTHORITY_MAGIC);
                let mut secret = Zeroizing::new([0_u8; 32]);
                SysRng
                    .try_fill_bytes(&mut *secret)
                    .map_err(io::Error::other)?;
                bytes.extend_from_slice(&*secret);
                Ok(bytes)
            },
            check,
        )?
    } else {
        let bytes = crate::identity_file::load(path, AUTHORITY_MAGIC.len() + 32)?;
        check(&bytes)?;
        bytes
    };
    let mut secret = Zeroizing::new([0_u8; 32]);
    secret.copy_from_slice(&bytes[AUTHORITY_MAGIC.len()..]);
    Ok(SigningKey::from_bytes(&secret))
}

/// Load or create the private cluster authority and return its public key.
///
/// # Errors
/// Returns an error for invalid or insecure identity storage.
pub fn authority_identity(path: &Path) -> io::Result<String> {
    Ok(crate::peer_binding::hex_lower(
        authority_key(path, true)?.verifying_key().as_bytes(),
    ))
}

fn member(signer: &[u8; 32]) -> ClusterMember {
    ClusterMember {
        signer: signer.to_vec(),
    }
}

fn encoded_member(credential: &[u8; 32], region: Option<&str>) -> Vec<u8> {
    match region {
        None => member(credential).encode(Format::Cbor),
        Some(region) => RegionalClusterMember {
            signer: credential.to_vec(),
            region: region.into(),
        }
        .encode(Format::Cbor),
    }
}

fn signed_bytes(encoded: &[u8]) -> Vec<u8> {
    let mut bytes = Vec::with_capacity(SIGNATURE_DOMAIN.len() + encoded.len());
    bytes.extend_from_slice(SIGNATURE_DOMAIN);
    bytes.extend_from_slice(encoded);
    bytes
}

fn decode(bytes: &[u8]) -> io::Result<(ClusterEnrollment, ClusterMember, String)> {
    if bytes.len() > MAX_ENROLLMENT_BYTES {
        return Err(invalid("cluster enrollment exceeds its size limit"));
    }
    let enrollment = ClusterEnrollment::decode(Format::Cbor, bytes)
        .map_err(|_| invalid("invalid cluster enrollment structure"))?;
    // Signer-only enrolments retain their exact canonical encoding. Both
    // records reject unknown fields and both sign the complete member bytes.
    let (member, region) =
        if let Ok(member) = ClusterMember::decode(Format::Cbor, &enrollment.member) {
            if enrollment.member != member.encode(Format::Cbor) {
                return Err(invalid("noncanonical cluster member"));
            }
            (member, String::new())
        } else {
            let regional = RegionalClusterMember::decode(Format::Cbor, &enrollment.member)
                .map_err(|_| invalid("invalid cluster member structure"))?;
            if regional.region.is_empty()
                || regional.region.contains('\0')
                || enrollment.member != regional.encode(Format::Cbor)
            {
                return Err(invalid("invalid or noncanonical regional member"));
            }
            (
                ClusterMember {
                    signer: regional.signer,
                },
                regional.region,
            )
        };
    let public = VerifyingKey::from_bytes(
        member
            .signer
            .as_slice()
            .try_into()
            .map_err(|_| invalid("invalid node signer length"))?,
    )
    .map_err(|_| invalid("invalid node signer"))?;
    if public.is_weak() {
        return Err(invalid("weak key or noncanonical member"));
    }
    Ok((enrollment, member, region))
}

fn verify(enrollment: &ClusterEnrollment, authority: &VerifyingKey) -> io::Result<()> {
    if enrollment.authority != authority.as_bytes() {
        return Err(invalid("cluster enrollment belongs to another authority"));
    }
    let signature = Signature::from_slice(&enrollment.signature)
        .map_err(|_| invalid("invalid cluster enrollment signature length"))?;
    authority
        .verify_strict(&signed_bytes(&enrollment.member), &signature)
        .map_err(|_| invalid("cluster enrollment signature refused"))
}

/// Issue an enrollment bundle for one existing node signing key.
///
/// # Errors
/// Returns an error for invalid credential bytes or authority storage.
pub fn issue(path: &Path, credential: &[u8; 32]) -> io::Result<Vec<u8>> {
    issue_with_region(path, credential, None)
}

/// Sign a node enrolment and the region available to publication filters.
///
/// # Errors
/// Refuses an empty or NUL-containing region, an oversized enrolment, or
/// invalid credential bytes or authority storage.
pub fn issue_with_region(
    path: &Path,
    credential: &[u8; 32],
    region: Option<&str>,
) -> io::Result<Vec<u8>> {
    let signing = authority_key(path, false)?;
    let member = encoded_member(credential, region);
    let signature = signing.sign(&signed_bytes(&member)).to_bytes().to_vec();
    let bytes = ClusterEnrollment {
        authority: signing.verifying_key().to_bytes().to_vec(),
        member,
        signature,
    }
    .encode(Format::Cbor);
    decode(&bytes)?;
    Ok(bytes)
}

/// Publish an enrollment bundle without replacing a different existing bundle.
///
/// # Errors
/// Returns an error for invalid enrollment or filesystem publication failure.
pub fn write_bundle(path: &Path, bytes: &[u8]) -> io::Result<()> {
    let checked = Admission::from_bytes(bytes)?;
    let persisted = crate::identity_file::load_or_create(
        path,
        MAX_ENROLLMENT_BYTES,
        || Ok(Zeroizing::new(bytes.to_vec())),
        |bytes| {
            Admission::from_bytes(bytes)?;
            Ok(())
        },
    )?;
    if checked.bundle != *persisted {
        return Err(invalid("enrollment output already contains another bundle"));
    }
    Ok(())
}

/// Frozen cluster-root authority and the local node's enrollment.
#[derive(Clone, Debug)]
pub struct Admission {
    authority: VerifyingKey,
    credential: [u8; 32],
    region: String,
    bundle: Vec<u8>,
}

impl Admission {
    /// Read the operator-installed trust root and enrollment.
    ///
    /// # Errors
    /// Returns an error for invalid, oversized or insecure enrollment storage.
    pub fn load(path: &Path) -> io::Result<Self> {
        Self::from_bytes(&crate::identity_file::load(path, MAX_ENROLLMENT_BYTES)?)
    }

    fn from_bytes(bytes: &[u8]) -> io::Result<Self> {
        let (enrollment, member, region) = decode(bytes)?;
        let authority_bytes: [u8; 32] = enrollment
            .authority
            .as_slice()
            .try_into()
            .map_err(|_| invalid("invalid cluster authority public key length"))?;
        let authority = VerifyingKey::from_bytes(&authority_bytes)
            .map_err(|_| invalid("invalid cluster authority public key"))?;
        verify(&enrollment, &authority)?;
        let credential = member
            .signer
            .try_into()
            .map_err(|_| invalid("invalid node signer length"))?;
        Ok(Self {
            authority,
            credential,
            region,
            bundle: bytes.to_vec(),
        })
    }

    /// The locally installed enrollment, sent before route publication.
    #[must_use]
    pub fn bundle(&self) -> &[u8] {
        &self.bundle
    }

    /// The local region verified against the same root as peer enrolments.
    pub(crate) fn region(&self) -> &str {
        &self.region
    }

    /// The credential enrolled by the operator for this node.
    #[must_use]
    pub fn signer(&self) -> &[u8; 32] {
        &self.credential
    }

    /// Verify membership under the installed root and bind key possession.
    ///
    /// # Errors
    /// Returns an error for another root, forged enrollment or wrong credential.
    pub fn verify_peer(&self, bytes: &[u8], credential: &[u8; 32]) -> io::Result<()> {
        self.verify_peer_region(bytes, credential).map(drop)
    }

    /// Verify the member and return its authority-assigned region. Existing
    /// enrolments without a region yield the empty string.
    ///
    /// # Errors
    /// Refuses an invalid enrolment, untrusted authority or wrong credential.
    pub fn verify_peer_region(&self, bytes: &[u8], credential: &[u8; 32]) -> io::Result<String> {
        let (enrollment, enrolled_member, region) = decode(bytes)?;
        verify(&enrollment, &self.authority)?;
        if enrolled_member != member(credential) {
            return Err(invalid(
                "enrollment does not bind the authenticated credential",
            ));
        }
        Ok(region)
    }
}

#[cfg(any(test, feature = "fuzzing"))]
fn test_public(byte: u8) -> [u8; 32] {
    SigningKey::from_bytes(&[byte; 32])
        .verifying_key()
        .to_bytes()
}

/// A peer-enrollment check for `fuzz_wire_frames`: one cluster authority and
/// one enrolled credential, both fixed.
#[cfg(any(test, feature = "fuzzing"))]
pub(crate) mod fuzzing {
    use super::{encoded_member, signed_bytes, test_public, Admission, ClusterEnrollment};
    use ed25519_dalek::{Signer, SigningKey};
    use hew_codec::Format;

    fn authority() -> SigningKey {
        SigningKey::from_bytes(&[7; 32])
    }

    fn enrolled(credential: &[u8; 32], region: Option<&str>) -> Vec<u8> {
        let signing = authority();
        let member = encoded_member(credential, region);
        let signature = signing.sign(&signed_bytes(&member)).to_bytes().to_vec();
        ClusterEnrollment {
            authority: signing.verifying_key().to_bytes().to_vec(),
            member,
            signature,
        }
        .encode(Format::Cbor)
    }

    fn local() -> Admission {
        Admission::from_bytes(&enrolled(&test_public(1), None))
            .expect("fixture enrollment is valid")
    }

    fn peer() -> [u8; 32] {
        test_public(2)
    }

    /// A peer's enrollment is accepted only when the authority signed exactly
    /// the authenticated credential's member record.
    pub(crate) fn check_peer_enrollment(bytes: &[u8]) {
        let Ok(region) = local().verify_peer_region(bytes, &peer()) else {
            return;
        };
        let accepted =
            ClusterEnrollment::decode(Format::Cbor, bytes).expect("accepted enrollment decodes");
        assert_eq!(
            accepted.member,
            encoded_member(&peer(), (!region.is_empty()).then_some(region.as_str())),
            "an enrollment the authority never signed was accepted"
        );
    }

    pub(crate) fn peer_enrollment_seeds() -> Vec<Vec<u8>> {
        vec![
            enrolled(&peer(), None),
            enrolled(&peer(), Some("eu")),
            enrolled(&test_public(3), None),
        ]
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn fuzz_enrollment_check_holds_on_its_seeds_and_truncations() {
        for seed in fuzzing::peer_enrollment_seeds() {
            for end in 0..=seed.len() {
                fuzzing::check_peer_enrollment(&seed[..end]);
            }
        }
    }

    #[test]
    fn common_root_admits_existing_credentials_and_rejects_substitution_or_forgery() {
        let directory = tempfile::tempdir().expect("authority directory");
        let authority = directory.path().join("authority.key");
        authority_identity(&authority).expect("create authority");
        let a = test_public(1);
        let b = test_public(2);
        let local =
            Admission::from_bytes(&issue(&authority, &a).expect("enroll a")).expect("local");
        let remote = issue(&authority, &b).expect("enroll b");
        local.verify_peer(&remote, &b).expect("same root");
        assert!(local.verify_peer(&remote, &a).is_err());
        let other_path = directory.path().join("other.key");
        authority_identity(&other_path).expect("create other authority");
        let other = issue(&other_path, &b).expect("other issuer");
        assert!(local.verify_peer(&other, &b).is_err());
        let (mut forged, mut forged_member, _) = decode(&remote).expect("record");
        forged_member.signer[0] ^= 1;
        forged.member = forged_member.encode(Format::Cbor);
        assert!(local.verify_peer(&forged.encode(Format::Cbor), &b).is_err());
        let mut trailing = remote;
        trailing.push(0);
        assert!(local.verify_peer(&trailing, &b).is_err());
    }

    #[test]
    fn only_the_enrolling_authority_can_set_a_lookup_region() {
        let directory = tempfile::tempdir().unwrap();
        let authority = directory.path().join("authority.key");
        authority_identity(&authority).unwrap();
        let legacy = issue(&authority, &test_public(1)).unwrap();
        let local = Admission::from_bytes(&legacy).unwrap();
        assert_eq!(
            local.verify_peer_region(&legacy, &test_public(1)).unwrap(),
            ""
        );
        let peer = test_public(2);
        let regional = issue_with_region(&authority, &peer, Some("eu")).unwrap();
        assert_eq!(local.verify_peer_region(&regional, &peer).unwrap(), "eu");
        assert_eq!(Admission::from_bytes(&regional).unwrap().region(), "eu");
        let (mut envelope, _, _) = decode(&regional).unwrap();
        let mut changed = RegionalClusterMember::decode(Format::Cbor, &envelope.member).unwrap();
        "ca".clone_into(&mut changed.region);
        envelope.member = changed.encode(Format::Cbor);
        assert!(local
            .verify_peer_region(&envelope.encode(Format::Cbor), &peer)
            .is_err());
    }

    #[test]
    fn enrollment_rejects_oversized_and_malformed_signed_bodies() {
        let directory = tempfile::tempdir().expect("authority directory");
        let authority = directory.path().join("authority.key");
        let credential = test_public(7);
        assert!(issue(&authority, &credential).is_err());
        assert!(
            !authority.exists(),
            "issuing cannot create a missing authority"
        );
        authority_identity(&authority).expect("authority");
        let bytes = issue(&authority, &credential).expect("issue");
        let (mut wire, _, _) = decode(&bytes).expect("decode");
        assert!(Admission::from_bytes(&vec![0; MAX_ENROLLMENT_BYTES + 1]).is_err());
        let original = wire.member.clone();
        // Add an unknown field to the generated single-field record.
        assert_eq!(wire.member[0], 0xa1);
        wire.member[0] = 0xa2;
        wire.member.extend_from_slice(&[0x18, 99, 0]);
        assert!(decode(&wire.encode(Format::Cbor)).is_err());
        wire.member = original;
        wire.member.push(0);
        assert!(decode(&wire.encode(Format::Cbor)).is_err());
    }

    #[test]
    fn hardened_authority_and_enrollment_files_preserve_identity() {
        let directory = tempfile::tempdir().expect("authority directory");
        let authority = directory.path().join("authority.key");
        let public = authority_identity(&authority).expect("create authority");
        assert_eq!(
            public,
            authority_identity(&authority).expect("reload authority")
        );
        let credential = test_public(3);
        let bytes = issue(&authority, &credential).expect("issue");
        let bundle = directory.path().join("member.enrollment");
        write_bundle(&bundle, &bytes).expect("write");
        write_bundle(&bundle, &bytes).expect("idempotent");
        let loaded = Admission::load(&bundle).expect("load");
        assert_eq!(loaded.signer(), &credential);
        assert!(issue(&authority, &[0; 32]).is_err());
        let other = issue(&authority, &test_public(4)).expect("other member");
        assert!(write_bundle(&bundle, &other).is_err());
        assert_eq!(
            Admission::load(&bundle).expect("preserved").signer(),
            &credential
        );
    }
}
