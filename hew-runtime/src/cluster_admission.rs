//! Cluster authority enrolment of node signing identities.
//!
//! The installed bundle supplies the trust root. An incoming bundle can only
//! demonstrate membership under that root; it cannot select a different root.

use std::io;
use std::path::Path;

use hew_codec::Format;
use hew_signature::{PublicKey, SigningKey};
use zeroize::Zeroizing;

use crate::node_protocol_generated::{ClusterEnrollment, ClusterMember, RegionalClusterMember};
use crate::node_signer::AUTHORITY_KEY;

/// Room for two public keys, a signature and a region name.
pub(crate) const MAX_ENROLLMENT_BYTES: usize = 10 * 1024;
const SIGNING_CONTEXT: &[u8] = b"hew-cluster-enrollment-v3";

fn invalid(message: impl Into<String>) -> io::Error {
    io::Error::new(io::ErrorKind::InvalidData, message.into())
}

fn sign_enrollment(authority: &SigningKey, member: Vec<u8>) -> io::Result<Vec<u8>> {
    let signature = authority
        .sign(SIGNING_CONTEXT, &member)
        .map_err(io::Error::other)?
        .to_vec();
    Ok(ClusterEnrollment {
        authority: authority.public().as_bytes().to_vec(),
        member,
        signature,
    }
    .encode(Format::Cbor))
}

/// Load or create the private cluster authority and return its public key.
///
/// # Errors
/// Returns an error for invalid or insecure identity storage.
pub fn authority_identity(path: &Path) -> io::Result<String> {
    Ok(crate::peer_binding::hex_lower(
        AUTHORITY_KEY.load_or_create(path)?.public().as_bytes(),
    ))
}

fn member(signer: &PublicKey) -> ClusterMember {
    ClusterMember {
        signer: signer.as_bytes().to_vec(),
    }
}

fn encoded_member(credential: &PublicKey, region: Option<&str>) -> Vec<u8> {
    match region {
        None => member(credential).encode(Format::Cbor),
        Some(region) => RegionalClusterMember {
            signer: credential.as_bytes().to_vec(),
            region: region.into(),
        }
        .encode(Format::Cbor),
    }
}

/// One enrolment whose authority has signed it.
struct Enrolled {
    authority: PublicKey,
    member: PublicKey,
    region: String,
}

/// Decode an enrolment and check that the authority it names signed it. With
/// `trusted`, any other authority is refused before its signature is checked.
fn open(bytes: &[u8], trusted: Option<&PublicKey>) -> io::Result<Enrolled> {
    if bytes.len() > MAX_ENROLLMENT_BYTES {
        return Err(invalid("cluster enrollment exceeds its size limit"));
    }
    let enrollment = ClusterEnrollment::decode(Format::Cbor, bytes)
        .map_err(|_| invalid("invalid cluster enrollment structure"))?;
    if enrollment.authority.len() == 32 {
        return Err(invalid(
            "this cluster enrollment holds only Ed25519 and Hew now signs with ML-DSA-65 as \
             well: create a new authority with `hew node authority`, then enrol every node \
             again with `hew node admit`",
        ));
    }
    if trusted.is_some_and(|trusted| enrollment.authority != trusted.as_bytes()) {
        return Err(invalid("cluster enrollment belongs to another authority"));
    }
    // Both records reject unknown fields and both sign the complete member
    // bytes, so a region cannot be added to or removed from a signed member.
    let (signer, region) =
        if let Ok(member) = ClusterMember::decode(Format::Cbor, &enrollment.member) {
            if enrollment.member != member.encode(Format::Cbor) {
                return Err(invalid("noncanonical cluster member"));
            }
            (member.signer, String::new())
        } else {
            let regional = RegionalClusterMember::decode(Format::Cbor, &enrollment.member)
                .map_err(|_| invalid("invalid cluster member structure"))?;
            if regional.region.is_empty()
                || regional.region.contains('\0')
                || enrollment.member != regional.encode(Format::Cbor)
            {
                return Err(invalid("invalid or noncanonical regional member"));
            }
            (regional.signer, regional.region)
        };
    let member = PublicKey::try_from(signer.as_slice())
        .map_err(|error| invalid(format!("invalid node signer: {error}")))?;
    let authority = PublicKey::try_from(enrollment.authority.as_slice())
        .map_err(|error| invalid(format!("invalid cluster authority: {error}")))?;
    if !authority.verify(SIGNING_CONTEXT, &enrollment.member, &enrollment.signature) {
        return Err(invalid("cluster enrollment signature refused"));
    }
    Ok(Enrolled {
        authority,
        member,
        region,
    })
}

/// Issue an enrollment bundle for one existing node signing key.
///
/// # Errors
/// Returns an error for invalid credential bytes or authority storage.
pub fn issue(path: &Path, credential: &PublicKey) -> io::Result<Vec<u8>> {
    issue_with_region(path, credential, None)
}

/// Sign a node enrolment and the region available to publication filters.
///
/// # Errors
/// Refuses an empty or NUL-containing region, an oversized enrolment, or
/// invalid credential bytes or authority storage.
pub fn issue_with_region(
    path: &Path,
    credential: &PublicKey,
    region: Option<&str>,
) -> io::Result<Vec<u8>> {
    let bytes = sign_enrollment(
        &AUTHORITY_KEY.load(path)?,
        encoded_member(credential, region),
    )?;
    open(&bytes, None)?;
    Ok(bytes)
}

/// Check that this authority can enrol a node in `region`, before the node gets a key.
///
/// # Errors
/// Returns the error that [`issue_with_region`] would.
pub fn check_authority(path: &Path, region: Option<&str>) -> io::Result<()> {
    let key = AUTHORITY_KEY.load(path)?;
    issue_with_region(path, key.public(), region).map(drop)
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
    // Two signatures of one member differ, so compare what they enrol.
    let persisted = Admission::from_bytes(&persisted)?;
    if (&checked.authority, &checked.credential, &checked.region)
        != (
            &persisted.authority,
            &persisted.credential,
            &persisted.region,
        )
    {
        return Err(invalid("enrollment output already contains another bundle"));
    }
    Ok(())
}

/// Frozen cluster-root authority and the local node's enrollment.
#[derive(Clone, Debug)]
pub struct Admission {
    authority: PublicKey,
    credential: PublicKey,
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
        let enrolled = open(bytes, None)?;
        Ok(Self {
            authority: enrolled.authority,
            credential: enrolled.member,
            region: enrolled.region,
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
    pub fn signer(&self) -> &PublicKey {
        &self.credential
    }

    /// Verify membership under the installed root and bind key possession.
    ///
    /// # Errors
    /// Returns an error for another root, forged enrollment or wrong credential.
    pub fn verify_peer(&self, bytes: &[u8], credential: &PublicKey) -> io::Result<()> {
        self.verify_peer_region(bytes, credential).map(drop)
    }

    /// Verify the member and return its authority-assigned region. Existing
    /// enrolments without a region yield the empty string.
    ///
    /// # Errors
    /// Refuses an invalid enrolment, untrusted authority or wrong credential.
    pub fn verify_peer_region(&self, bytes: &[u8], credential: &PublicKey) -> io::Result<String> {
        let enrolled = open(bytes, Some(&self.authority))?;
        if enrolled.member != *credential {
            return Err(invalid(
                "enrollment does not bind the authenticated credential",
            ));
        }
        Ok(enrolled.region)
    }
}

/// A peer-enrollment check for `fuzz_wire_frames`: one cluster authority and
/// one enrolled credential, both fixed.
#[cfg(any(test, feature = "fuzzing"))]
pub(crate) mod fuzzing {
    use std::sync::LazyLock;

    use hew_codec::Format;
    use hew_signature::PublicKey;

    use super::{encoded_member, Admission, ClusterEnrollment};
    use crate::node_signer::test_public;

    static LOCAL: LazyLock<Admission> = LazyLock::new(|| Admission {
        authority: test_public(7),
        credential: test_public(1),
        region: String::new(),
        bundle: Vec::new(),
    });
    static PEER: LazyLock<PublicKey> = LazyLock::new(|| test_public(2));

    /// Enrolments by the fixture authority. They are stored because signing
    /// is randomized and seeds must not change from run to run.
    pub(super) const FIXTURES: [(&str, u8, Option<&str>, &[u8]); 3] = [
        (
            "peer.cbor",
            2,
            None,
            include_bytes!("../tests/fixtures/enrollment/peer.cbor"),
        ),
        (
            "peer-region.cbor",
            2,
            Some("eu"),
            include_bytes!("../tests/fixtures/enrollment/peer-region.cbor"),
        ),
        (
            "other-member.cbor",
            3,
            None,
            include_bytes!("../tests/fixtures/enrollment/other-member.cbor"),
        ),
    ];

    /// A peer's enrollment is accepted only when the authority signed exactly
    /// the authenticated credential's member record.
    pub(crate) fn check_peer_enrollment(bytes: &[u8]) {
        let Ok(region) = LOCAL.verify_peer_region(bytes, &PEER) else {
            return;
        };
        let accepted =
            ClusterEnrollment::decode(Format::Cbor, bytes).expect("accepted enrollment decodes");
        assert_eq!(
            accepted.member,
            encoded_member(&PEER, (!region.is_empty()).then_some(region.as_str())),
            "an enrollment the authority never signed was accepted"
        );
    }

    pub(crate) fn peer_enrollment_seeds() -> Vec<Vec<u8>> {
        FIXTURES.iter().map(|fixture| fixture.3.to_vec()).collect()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::node_signer::test_public;

    /// `HEW_FUZZ_WRITE_SEEDS=1` rewrites the stored enrolments.
    #[test]
    fn stored_enrollments_are_valid_for_the_fixture_authority() {
        let authority = SigningKey::from_secret(&[7; hew_signature::SECRET_KEY_LEN]);
        let write = std::env::var_os("HEW_FUZZ_WRITE_SEEDS").is_some();
        for (name, member, region, stored) in fuzzing::FIXTURES {
            let expected = encoded_member(&test_public(member), region);
            if write {
                let path = Path::new(env!("CARGO_MANIFEST_DIR"))
                    .join("tests/fixtures/enrollment")
                    .join(name);
                std::fs::write(path, sign_enrollment(&authority, expected).unwrap()).unwrap();
                continue;
            }
            let enrolled = open(stored, Some(authority.public())).expect(name);
            assert_eq!(enrolled.member, test_public(member));
            assert_eq!(enrolled.region, region.unwrap_or_default());
        }
    }

    #[test]
    fn fuzz_enrollment_check_holds_on_its_seeds_and_truncations() {
        for seed in fuzzing::peer_enrollment_seeds() {
            // Every cut in the structure, then a sample across the long values.
            for end in (0..64)
                .chain((64..seed.len()).step_by(97))
                .chain([seed.len()])
            {
                fuzzing::check_peer_enrollment(&seed[..end]);
            }
        }
    }

    /// Two signatures protect an enrolment; neither can be left out,
    /// shortened or taken from another enrolment.
    #[test]
    fn an_enrollment_needs_both_halves_of_its_own_signature() {
        let stored = fuzzing::peer_enrollment_seeds();
        let decode = |bytes: &[u8]| ClusterEnrollment::decode(Format::Cbor, bytes).unwrap();
        let (peer, regional) = (decode(&stored[0]), decode(&stored[1]));
        let ed25519 = hew_signature::SIGNATURE_LEN - 64;
        let swap = |range: std::ops::Range<usize>| {
            let mut mixed = peer.clone();
            mixed.signature[range.clone()].copy_from_slice(&regional.signature[range]);
            mixed
        };
        let cut = |length: usize| {
            let mut short = peer.clone();
            short.signature.truncate(length);
            short
        };
        for forged in [
            swap(0..ed25519),
            swap(ed25519..hew_signature::SIGNATURE_LEN),
            cut(0),
            cut(64),
            cut(ed25519),
            cut(hew_signature::SIGNATURE_LEN - 1),
        ] {
            assert!(open(&forged.encode(Format::Cbor), None).is_err());
        }
    }

    #[test]
    fn ed25519_only_enrollments_are_refused_with_the_way_to_replace_them() {
        let old = ClusterEnrollment {
            authority: vec![7; 32],
            member: ClusterMember {
                signer: vec![8; 32],
            }
            .encode(Format::Cbor),
            signature: vec![9; 64],
        }
        .encode(Format::Cbor);
        let error = Admission::from_bytes(&old).unwrap_err().to_string();
        assert!(error.contains("hew node admit"), "{error}");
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
        let mut forged = ClusterEnrollment::decode(Format::Cbor, &remote).expect("record");
        let mut forged_member =
            ClusterMember::decode(Format::Cbor, &forged.member).expect("member");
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
        let mut envelope = ClusterEnrollment::decode(Format::Cbor, &regional).unwrap();
        let mut changed = RegionalClusterMember::decode(Format::Cbor, &envelope.member).unwrap();
        "ca".clone_into(&mut changed.region);
        envelope.member = changed.encode(Format::Cbor);
        assert!(local
            .verify_peer_region(&envelope.encode(Format::Cbor), &peer)
            .is_err());
    }

    /// A region too long to send is refused when the enrolment is issued, not
    /// when the node connects.
    #[test]
    fn the_longest_region_fills_the_enrollment_limit() {
        let directory = tempfile::tempdir().expect("authority directory");
        let authority = directory.path().join("authority.key");
        authority_identity(&authority).expect("authority");
        let member = test_public(7);
        let issued = |length| issue_with_region(&authority, &member, Some(&"r".repeat(length)));
        let room = MAX_ENROLLMENT_BYTES - issued(1000).unwrap().len();
        let longest = 1000 + room;
        assert_eq!(issued(longest).unwrap().len(), MAX_ENROLLMENT_BYTES);
        let error = issued(longest + 1).unwrap_err().to_string();
        assert_eq!(error, "cluster enrollment exceeds its size limit");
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
        let mut wire = ClusterEnrollment::decode(Format::Cbor, &bytes).expect("decode");
        assert!(Admission::from_bytes(&vec![0; MAX_ENROLLMENT_BYTES + 1]).is_err());
        let original = wire.member.clone();
        // Add an unknown field to the generated single-field record.
        assert_eq!(wire.member[0], 0xa1);
        wire.member[0] = 0xa2;
        wire.member.extend_from_slice(&[0x18, 99, 0]);
        assert!(open(&wire.encode(Format::Cbor), None).is_err());
        wire.member = original;
        wire.member.push(0);
        assert!(open(&wire.encode(Format::Cbor), None).is_err());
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
        // Enrolling the same node again signs afresh and keeps the file.
        let again = issue(&authority, &credential).expect("issue again");
        assert_ne!(bytes, again);
        write_bundle(&bundle, &again).expect("idempotent");
        let loaded = Admission::load(&bundle).expect("load");
        assert_eq!(loaded.signer(), &credential);
        let other = issue(&authority, &test_public(4)).expect("other member");
        assert!(write_bundle(&bundle, &other).is_err());
        assert_eq!(
            Admission::load(&bundle).expect("preserved").signer(),
            &credential
        );
    }
}
