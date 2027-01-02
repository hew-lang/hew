//! Which registry keys Hew trusts, and checking packages against them.
//!
//! For every version it accepts, a registry signs a [`Proof`]. It names the
//! version, its archive, the publisher's key and signature, and the date, so
//! it holds no matter which server or mirror hands it over. What makes it
//! trustworthy is the registry key, and that is never taken from the proof:
//! Hew carries the official registry's fingerprints, and `signing-keys` in
//! `~/.hew/config.toml` names those of any other registry.
//!
//! For a registry whose keys Hew does not know, signatures are checked against
//! the keys that the registry serves.

use base64::engine::general_purpose::STANDARD as BASE64;
use base64::Engine as _;
use serde::Deserialize;

use crate::client::{ApiError, RegistryClient};
use crate::native_prebuilt::{NativeIdentity, NativeRecord};
use crate::resolver::ResolvedEntry;
use crate::signing;

/// Fingerprints of the official registry's proof keys: the one in use, and a
/// spare that is kept offline and replaces it if it is lost or stolen.
pub const OFFICIAL_REGISTRY_KEYS: &[&str] = &[
    "SHA256:QbPz34HmljiO9u86kzU6O4t/ty5gPzc6p8ARmAY298c",
    "SHA256:3TvLJpt6dcaKQYypOFBL6SoZeGQrKOcbys82lOh+FPw",
];

const ED25519_KEY_LEN: usize = 32;

/// One published archive, as the caller asked for it. Everything signed about
/// a package is built from this, never from what a registry says it is.
#[derive(Debug, Clone, Copy)]
pub struct Subject<'a> {
    /// The dotted package name.
    pub name: &'a str,
    pub version: &'a str,
    /// The archive's `sha256:` checksum.
    pub checksum: &'a str,
    /// Set for a native archive, unset for a source archive.
    pub native: Option<NativeSubject<'a>>,
}

/// What a native archive was built for and from.
#[derive(Debug, Clone, Copy)]
pub struct NativeSubject<'a> {
    pub identity: &'a NativeIdentity,
    pub source_checksum: &'a str,
}

impl Subject<'_> {
    /// The signing context for the publisher's signature.
    #[must_use]
    pub fn publisher_context(&self) -> &'static str {
        if self.native.is_some() {
            "hew.publish.native.v1"
        } else {
            "hew.publish.source.v1"
        }
    }

    /// The message that the publisher signs.
    #[must_use]
    pub fn publisher_message(&self) -> String {
        let Self {
            name,
            version,
            checksum,
            native,
        } = self;
        match native {
            Some(NativeSubject {
                identity,
                source_checksum,
            }) => format!(
                "{name}@{version}\n{}\n{}\n{}\n{}\n{source_checksum}\n{checksum}",
                identity.target, identity.hew, identity.rustc_release, identity.rustc_host
            ),
            None => format!("{name}@{version}\n{checksum}"),
        }
    }

    fn registry_context(&self) -> &'static str {
        if self.native.is_some() {
            "hew.registry.native.v1"
        } else {
            "hew.registry.source.v1"
        }
    }
}

/// A registry's signed statement that it accepted a version from a publisher.
#[derive(Debug, Clone, Deserialize)]
pub struct Proof {
    /// The publisher's public key, base64.
    pub publisher_key: String,
    pub publisher_sig: String,
    pub published_at: String,
    /// The registry's public key, base64.
    pub registry_key: String,
    pub registry_sig: String,
}

impl Proof {
    /// Check that the proof is about `subject` and both signatures hold.
    ///
    /// The registry's key must be one of `trusted`. `None` accepts any key,
    /// for a registry whose keys are not known. Returns the fingerprint of the
    /// registry's key.
    ///
    /// # Errors
    ///
    /// Returns what does not hold.
    pub fn verify(&self, subject: &Subject, trusted: Option<&[String]>) -> Result<String, String> {
        let registry_key = decode_key("registry", &self.registry_key)?;
        let fingerprint = signing::compute_fingerprint(&registry_key);
        if trusted.is_some_and(|trusted| !trusted.contains(&fingerprint)) {
            return Err(format!(
                "the registry signed with key {fingerprint}, which is not one of the keys trusted \
                 for this registry"
            ));
        }
        let publisher_key = decode_key("publisher", &self.publisher_key)?;
        let message = subject.publisher_message();
        signing::verify(
            subject.registry_context(),
            &format!(
                "{message}\n{}\n{}\n{}",
                signing::compute_fingerprint(&publisher_key),
                self.publisher_sig,
                self.published_at
            ),
            &self.registry_sig,
            &registry_key,
        )
        .map_err(|e| format!("registry signature invalid: {e}"))?;
        match <&[u8; ED25519_KEY_LEN]>::try_from(publisher_key.as_slice()) {
            Ok(key) => {
                signing::verify_ed25519(subject.checksum.as_bytes(), &self.publisher_sig, key)
            }
            Err(_) => signing::verify(
                subject.publisher_context(),
                &message,
                &self.publisher_sig,
                &publisher_key,
            ),
        }
        .map_err(|e| format!("publisher signature invalid: {e}"))?;
        Ok(fingerprint)
    }
}

fn decode_key(whose: &str, key: &str) -> Result<Vec<u8>, String> {
    BASE64
        .decode(key)
        .map_err(|e| format!("invalid {whose} public key encoding: {e}"))
}

/// The keys that must have signed the proof of any package from `registry`, an
/// identity, or `None` when they are not known.
pub(crate) fn known_keys(registry: &str) -> Result<Option<Vec<String>>, String> {
    let config = crate::config::load_config().map_err(|error| error.to_string())?;
    Ok(config.signing_keys(registry))
}

/// Check the signatures on a source archive's registry entry, and return the
/// fingerprint of the registry key when a proof was checked.
///
/// `allow_unsigned` accepts missing signatures, never wrong ones, and nothing
/// from a registry whose keys are known.
pub(crate) fn verify_source(
    client: &RegistryClient,
    name: &str,
    entry: &ResolvedEntry,
    allow_unsigned: bool,
) -> Result<Option<String>, String> {
    let version = &entry.version;
    let subject = Subject {
        name,
        version,
        checksum: &entry.checksum,
        native: None,
    };
    // An Ed25519 publisher signature stands in the entry itself. Any other is
    // in the proof, and only a proof counts for a registry with known keys.
    if client.signing_keys().is_some() || (entry.sig.is_empty() && entry.key_fp.is_empty()) {
        match client.get_proof(name, version) {
            Ok(proof) => {
                return proof
                    .verify(&subject, client.signing_keys())
                    .map(Some)
                    .map_err(|e| format!("{name}@{version}: {e}"))
            }
            // A registry without proofs may read the route as a package name.
            Err(ApiError::Server {
                status: 400 | 404, ..
            }) if client.signing_keys().is_none() => {
                accept_unsigned(allow_unsigned, name, version, "is unsigned")?;
            }
            Err(error) => {
                return Err(format!(
                    "cannot get the registry's proof for {name}@{version}: {error}"
                ))
            }
        }
    } else if entry.sig.is_empty() || entry.key_fp.is_empty() {
        return Err(format!(
            "incomplete publisher signature for {name}@{version}"
        ));
    } else {
        verify_served_publisher_key(client, &entry.checksum, &entry.sig, &entry.key_fp)?;
    }
    match (&entry.registry_sig, &entry.published_at) {
        (None, None) => accept_unsigned(
            allow_unsigned,
            name,
            version,
            "has no registry counter-signature",
        )
        .map(|()| None),
        (Some(signature), Some(published_at)) => verify_served_registry_key(
            client,
            &format!(
                "registry:v1:{}@{version}:{}:{}:{published_at}",
                entry.registry_name, entry.checksum, entry.sig
            ),
            signature,
            entry.registry_key_fp.as_deref(),
        )
        .map(|()| None),
        _ => Err(format!(
            "incomplete registry signature for {name}@{version}"
        )),
    }
}

fn accept_unsigned(allowed: bool, name: &str, version: &str, lack: &str) -> Result<(), String> {
    if !allowed {
        return Err(format!(
            "package {name}@{version} {lack}; pass `--allow-unsigned` to `hew pkg \
             install`, `hew update` or `hew pkg publish` to accept unsigned packages"
        ));
    }
    hew_compile::errln!("warning: package {name}@{version} {lack} (--allow-unsigned)");
    Ok(())
}

/// Check the signatures on a native archive's registry record, and return the
/// fingerprint of the registry key when a proof was checked.
pub(crate) fn verify_native(
    client: &RegistryClient,
    subject: &Subject,
    native: &NativeSubject,
    record: &NativeRecord,
) -> Result<Option<String>, String> {
    if record.source_checksum != native.source_checksum {
        return Err("native registry source checksum mismatch".to_string());
    }
    if let Some(proof) = &record.proof {
        return proof.verify(subject, client.signing_keys()).map(Some);
    }
    if client.signing_keys().is_some() {
        return Err("the registry has no proof for this native artifact".to_string());
    }
    if record.sig.is_empty() || record.key_fp.is_empty() {
        return Err("native artifact requires a publisher signature".to_string());
    }
    verify_served_publisher_key(client, &record.cksum, &record.sig, &record.key_fp)?;
    if record.registry_sig.is_empty()
        || record.registry_key_fp.is_empty()
        || record.published_at.is_empty()
    {
        return Err("native artifact requires a complete registry countersignature".to_string());
    }
    let NativeIdentity {
        target,
        hew,
        rustc_release,
        rustc_host,
    } = native.identity;
    verify_served_registry_key(
        client,
        &format!(
            "registry:native:v1:{}@{}:{target}:{hew}:{rustc_release}:{rustc_host}:{}:{}:{}:{}",
            client.wire_name(subject.name)?,
            subject.version,
            native.source_checksum,
            record.cksum,
            record.sig,
            record.published_at,
        ),
        &record.registry_sig,
        Some(&record.registry_key_fp),
    )
    .map(|()| None)
}

/// Check an Ed25519 checksum signature against the key that the registry
/// serves for it.
fn verify_served_publisher_key(
    client: &RegistryClient,
    checksum: &str,
    signature: &str,
    fingerprint: &str,
) -> Result<(), String> {
    let record = client
        .get_public_key(fingerprint)
        .map_err(|e| format!("could not fetch signing key {fingerprint}: {e}"))?;
    if record.key_type != "ed25519" {
        return Err(format!(
            "unsupported signing key type `{}` for {fingerprint}",
            record.key_type
        ));
    }
    let key = decode_key("publisher", &record.public_key)?;
    if record.fingerprint != fingerprint || signing::compute_fingerprint(&key) != fingerprint {
        return Err(format!(
            "the registry served another key for signing key {fingerprint}"
        ));
    }
    let key: [u8; ED25519_KEY_LEN] = key
        .try_into()
        .map_err(|_| "public key is not 32 bytes".to_string())?;
    signing::verify_ed25519(checksum.as_bytes(), signature, &key)
        .map_err(|e| format!("signature invalid: {e}"))
}

/// Check an Ed25519 counter-signature against the key that the registry serves
/// as its own.
fn verify_served_registry_key(
    client: &RegistryClient,
    message: &str,
    signature: &str,
    fingerprint: Option<&str>,
) -> Result<(), String> {
    let record = client
        .get_registry_key()
        .map_err(|e| format!("could not fetch registry key: {e}"))?;
    if record.algorithm != "ed25519" {
        return Err(format!(
            "unsupported registry signing key algorithm `{}`",
            record.algorithm
        ));
    }
    let key = decode_key("registry", &record.public_key)?;
    // A `SHA256:` name is the key's own fingerprint. Another registry may give
    // its key any other name.
    let computed = signing::compute_fingerprint(&key);
    let names_key = |id: &str| !id.starts_with("SHA256:") || id == computed;
    if !names_key(&record.key_id)
        || fingerprint
            .is_some_and(|id| !names_key(id) || (!id.starts_with("SHA256:") && id != record.key_id))
    {
        return Err("registry signing key fingerprint mismatch".to_string());
    }
    let key: [u8; ED25519_KEY_LEN] = key
        .try_into()
        .map_err(|_| "registry public key is not 32 bytes".to_string())?;
    signing::verify_ed25519(message.as_bytes(), signature, &key)
        .map_err(|e| format!("registry signature invalid: {e}"))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::signing::ed25519_key::Ed25519Key;

    const CHECKSUM: &str =
        "sha256:abababababababababababababababababababababababababababababababab";
    const SOURCE_CHECKSUM: &str =
        "sha256:cdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcd";

    /// Proofs that the registry's own code made.
    #[derive(Deserialize)]
    struct Proofs {
        registry_key: String,
        source: Proof,
        native: Proof,
        ed25519: Proof,
    }

    fn proofs() -> Proofs {
        serde_json::from_str(include_str!("../tests/data/registry-proofs.json")).unwrap()
    }

    fn identity() -> NativeIdentity {
        NativeIdentity {
            target: "x86_64-unknown-linux-gnu".to_string(),
            hew: "0.16.0".to_string(),
            rustc_release: "1.92.0".to_string(),
            rustc_host: "aarch64-apple-darwin".to_string(),
        }
    }

    const SOURCE: Subject = Subject {
        name: "alice.router",
        version: "1.2.3-rc.1",
        checksum: CHECKSUM,
        native: None,
    };

    #[test]
    fn proofs_from_the_registry_hold_for_their_package_only() {
        let proofs = proofs();
        let trusted = [proofs.registry_key.clone()];
        let trusted = Some(trusted.as_slice());
        let identity = identity();
        let native = NativeSubject {
            identity: &identity,
            source_checksum: SOURCE_CHECKSUM,
        };
        let native_subject = Subject {
            native: Some(native),
            ..SOURCE
        };
        proofs.source.verify(&SOURCE, trusted).unwrap();
        proofs.ed25519.verify(&SOURCE, trusted).unwrap();
        proofs.native.verify(&native_subject, trusted).unwrap();

        let mut moved = identity.clone();
        moved.target = "aarch64-apple-darwin".to_string();
        for (proof, subject) in [
            (&proofs.source, native_subject),
            (&proofs.native, SOURCE),
            (
                &proofs.source,
                Subject {
                    name: "alice.route",
                    ..SOURCE
                },
            ),
            (
                &proofs.source,
                Subject {
                    version: "1.2.3",
                    ..SOURCE
                },
            ),
            (
                &proofs.ed25519,
                Subject {
                    version: "1.2.3",
                    ..SOURCE
                },
            ),
            (
                &proofs.source,
                Subject {
                    checksum: SOURCE_CHECKSUM,
                    ..SOURCE
                },
            ),
            (
                &proofs.native,
                Subject {
                    native: Some(NativeSubject {
                        identity: &moved,
                        ..native
                    }),
                    ..SOURCE
                },
            ),
            (
                &proofs.native,
                Subject {
                    native: Some(NativeSubject {
                        source_checksum: CHECKSUM,
                        ..native
                    }),
                    ..SOURCE
                },
            ),
        ] {
            let error = proof.verify(&subject, trusted).unwrap_err();
            assert!(error.starts_with("registry signature invalid"), "{error}");
        }
    }

    #[test]
    fn only_a_trusted_registry_key_counts() {
        let proofs = proofs();
        proofs.source.verify(&SOURCE, None).unwrap();
        for trusted in [vec![], vec!["SHA256:another".to_string()]] {
            let error = proofs.source.verify(&SOURCE, Some(&trusted)).unwrap_err();
            assert!(error.contains("not one of the keys trusted"), "{error}");
        }
    }

    #[test]
    fn every_field_of_a_proof_is_signed() {
        let proofs = proofs();
        for change in [
            |proof: &mut Proof, other: &Proof| proof.publisher_key.clone_from(&other.publisher_key),
            |proof: &mut Proof, other: &Proof| proof.publisher_sig.clone_from(&other.publisher_sig),
            |proof: &mut Proof, other: &Proof| {
                proof.publisher_key.clone_from(&other.publisher_key);
                proof.publisher_sig.clone_from(&other.publisher_sig);
            },
            |proof: &mut Proof, _: &Proof| proof.published_at.push('Z'),
            |proof: &mut Proof, other: &Proof| proof.registry_key.clone_from(&other.publisher_key),
            |proof: &mut Proof, _: &Proof| proof.registry_sig.clear(),
            |proof: &mut Proof, _: &Proof| proof.registry_key = "?".to_string(),
        ] {
            let mut proof = proofs.source.clone();
            change(&mut proof, &proofs.ed25519);
            assert!(proof.verify(&SOURCE, None).is_err());
        }
    }

    /// A registry that signed a bad publisher signature does not make it good.
    #[test]
    fn the_publisher_signature_is_checked_too() {
        let registry = signing::KeyPair::generate().unwrap();
        let publisher = signing::KeyPair::generate().unwrap();
        let publisher_sig = publisher
            .sign("hew.publish.native.v1", &SOURCE.publisher_message())
            .unwrap();
        let message = format!(
            "{}\n{}\n{publisher_sig}\nnow",
            SOURCE.publisher_message(),
            publisher.fingerprint()
        );
        let proof = Proof {
            publisher_key: publisher.public_key_base64(),
            publisher_sig,
            published_at: "now".to_string(),
            registry_key: registry.public_key_base64(),
            registry_sig: registry.sign("hew.registry.source.v1", &message).unwrap(),
        };
        let error = proof.verify(&SOURCE, None).unwrap_err();
        assert!(error.starts_with("publisher signature invalid"), "{error}");
    }

    #[test]
    fn built_in_keys_are_fingerprints() {
        for key in OFFICIAL_REGISTRY_KEYS {
            let digest = key.strip_prefix("SHA256:").unwrap();
            let digest = base64::engine::general_purpose::STANDARD_NO_PAD.decode(digest);
            assert_eq!(digest.unwrap().len(), 32, "{key}");
        }
    }

    fn spawn_json_server(
        responses: Vec<(String, String)>,
    ) -> (String, std::thread::JoinHandle<()>) {
        let server = tiny_http::Server::http("127.0.0.1:0").unwrap();
        let origin = format!("http://{}", server.server_addr());
        let handle = std::thread::spawn(move || {
            for request in server.incoming_requests().take(responses.len()) {
                let url = request.url().to_string();
                let body = responses
                    .iter()
                    .find(|(path, _)| *path == url)
                    .map_or_else(|| "{}".to_string(), |(_, b)| b.clone());
                let response = tiny_http::Response::from_string(body).with_header(
                    tiny_http::Header::from_bytes("Content-Type", "application/json").unwrap(),
                );
                let _ = request.respond(response);
            }
        });
        (origin, handle)
    }

    #[test]
    fn a_served_publisher_key_binds_key_type_and_fingerprint() {
        let kp = Ed25519Key::new(1);
        let other = Ed25519Key::new(2);
        let checksum = "sha256:abc";
        let sig = kp.sign(checksum.as_bytes());
        let fp = kp.fingerprint();
        let encoded_fp = crate::client::percent_encode(&fp);
        let key_path = format!("/api/v1/keys/{encoded_fp}");

        // Wrong key_type
        let (origin, handle) = spawn_json_server(vec![(
            key_path.clone(),
            serde_json::json!({
                "fingerprint": fp,
                "public_key": kp.public_key_base64(),
                "key_type": "rsa",
                "github_user": "alice",
                "github_id": 1
            })
            .to_string(),
        )]);
        let api = RegistryClient::with_url(format!("{origin}/api/v1"));
        let err = verify_served_publisher_key(&api, checksum, &sig, &fp).unwrap_err();
        assert!(err.contains("unsupported signing key type"), "{err}");
        handle.join().unwrap();

        // Server returns a different fingerprint record
        let (origin, handle) = spawn_json_server(vec![(
            key_path.clone(),
            serde_json::json!({
                "fingerprint": other.fingerprint(),
                "public_key": kp.public_key_base64(),
                "key_type": "ed25519",
                "github_user": "alice",
                "github_id": 1
            })
            .to_string(),
        )]);
        let api = RegistryClient::with_url(format!("{origin}/api/v1"));
        let err = verify_served_publisher_key(&api, checksum, &sig, &fp).unwrap_err();
        assert!(err.contains("served another key"), "{err}");
        handle.join().unwrap();

        // Server lies about fingerprint and serves a different public key
        let forged_sig = other.sign(checksum.as_bytes());
        let (origin, handle) = spawn_json_server(vec![(
            key_path,
            serde_json::json!({
                "fingerprint": fp,
                "public_key": other.public_key_base64(),
                "key_type": "ed25519",
                "github_user": "alice",
                "github_id": 1
            })
            .to_string(),
        )]);
        let api = RegistryClient::with_url(format!("{origin}/api/v1"));
        let err = verify_served_publisher_key(&api, checksum, &forged_sig, &fp).unwrap_err();
        assert!(err.contains("served another key"), "{err}");
        handle.join().unwrap();
    }

    #[test]
    fn a_served_registry_key_checks_algorithm_and_computed_fingerprint() {
        let kp = Ed25519Key::new(1);
        let other = Ed25519Key::new(2);
        let msg = "registry:v1:pkg@1.0.0:sha256:abc:ed25519:def:2026-01-01T00:00:00Z";
        let sig = other.sign(msg.as_bytes());

        // Unsupported algorithm
        let (origin, handle) = spawn_json_server(vec![(
            "/api/v1/registry-key".to_string(),
            serde_json::json!({
                "key_id": kp.fingerprint(),
                "public_key": other.public_key_base64(),
                "algorithm": "ecdsa"
            })
            .to_string(),
        )]);
        let api = RegistryClient::with_url(format!("{origin}/api/v1"));
        let err = verify_served_registry_key(&api, msg, &sig, Some(&kp.fingerprint())).unwrap_err();
        assert!(
            err.contains("unsupported registry signing key algorithm"),
            "{err}"
        );
        handle.join().unwrap();

        // Spoofed key_id matching requested SHA256 fingerprint while key material differs
        let (origin, handle) = spawn_json_server(vec![(
            "/api/v1/registry-key".to_string(),
            serde_json::json!({
                "key_id": kp.fingerprint(),
                "public_key": other.public_key_base64(),
                "algorithm": "ed25519"
            })
            .to_string(),
        )]);
        let api = RegistryClient::with_url(format!("{origin}/api/v1"));
        let err = verify_served_registry_key(&api, msg, &sig, Some(&kp.fingerprint())).unwrap_err();
        assert!(err.contains("fingerprint mismatch"), "{err}");
        handle.join().unwrap();
    }

    #[test]
    fn an_incomplete_signature_is_refused_even_when_unsigned_is_allowed() {
        let api = RegistryClient::with_url("http://127.0.0.1:9/api/v1");
        let entry = ResolvedEntry {
            registry_name: "acme.pkg".to_string(),
            version: "1.0.0".to_string(),
            checksum: "sha256:abc".to_string(),
            dl: None,
            sig: "ed25519:00".to_string(),
            key_fp: String::new(),
            registry_sig: None,
            registry_key_fp: None,
            published_at: None,
        };
        let err = verify_source(&api, "acme.pkg", &entry, true).unwrap_err();
        assert!(err.contains("incomplete publisher signature"), "{err}");
    }
}
