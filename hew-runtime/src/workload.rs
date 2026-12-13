//! SPIFFE workload identity for native node connections.
//!
//! The agent authenticates the local process. A single Workload API stream
//! publishes a coherent key, certificate chain, trust bundle and CRL set.
//! Peer authorization is the exact allowlist in the local deployment policy.
//! A workload can have many replicas with distinct `NodeId` values.

use std::collections::HashSet;
use std::io::{self, Read};
use std::path::Path;
use std::sync::Arc;
use std::time::Duration;

use rustls::crypto::aws_lc_rs;
use rustls::sign::CertifiedKey;
use rustls_pki_types::{CertificateDer, PrivatePkcs8KeyDer, UnixTime};
use sha2::{Digest, Sha256};
use spiffe::transport::Endpoint;
use spiffe::{SpiffeId, X509Bundle, X509Svid};
use tokio::sync::watch;
use x509_parser::prelude::{parse_x509_certificate, parse_x509_crl};

mod stream;
mod tls;

#[cfg(test)]
mod tests;
#[cfg(test)]
pub(crate) use tests::revocable_lease;

#[derive(serde::Deserialize)]
#[serde(deny_unknown_fields)]
struct Policy {
    endpoint: String,
    local_id: String,
    peers: Vec<String>,
}

fn invalid(message: &'static str) -> io::Error {
    io::Error::new(io::ErrorKind::InvalidData, message)
}

fn workload_id(value: &str) -> io::Result<SpiffeId> {
    let id = SpiffeId::new(value).map_err(|_| invalid("invalid SPIFFE ID"))?;
    if id.path().is_empty() || id.to_string() != value {
        return Err(invalid(
            "expected a canonical SPIFFE ID with a workload path",
        ));
    }
    Ok(id)
}

/// Read the single workload ID of a leaf that already passed mTLS verification.
///
/// # Errors
/// Invalid certificates and ambiguous, root-only or missing URI SANs fail closed.
pub fn peer_id(leaf_der: &[u8]) -> io::Result<String> {
    let id = spiffe::cert::spiffe_id_from_der(leaf_der)
        .map_err(|_| invalid("invalid SPIFFE URI SAN"))?;
    if id.path().is_empty() {
        return Err(invalid("SPIFFE leaf requires a workload path"));
    }
    Ok(id.to_string())
}

/// A live, explicitly authorized workload identity shared by all transports.
#[derive(Clone)]
pub struct Workload {
    local_id: Arc<str>,
    peers: Arc<HashSet<String>>,
    revisions: watch::Receiver<Option<Arc<Material>>>,
}

/// Keep the expiry and a continuous trust revision for an admitted peer.
/// A superseded private key need not stay alive for the session.
pub(crate) struct PeerLease {
    source: Workload,
    trust: Arc<[u8; 32]>,
    expires: u64,
}

impl PeerLease {
    pub(crate) fn valid(&self) -> bool {
        let now = UnixTime::now().as_secs();
        now < self.expires
            && self.source.revisions.has_changed().is_ok()
            && self
                .source
                .revisions
                .borrow()
                .as_ref()
                .is_some_and(|current| {
                    now < current.expires && Arc::ptr_eq(&self.trust, &current.trust)
                })
    }
}

impl std::fmt::Debug for Workload {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Workload")
            .field("local_id", &self.local_id)
            .finish_non_exhaustive()
    }
}

impl Workload {
    /// Load a strictly typed local policy and connect to the workload agent.
    ///
    /// # Errors
    /// Rejects relative paths, invalid or oversized policies, and unavailable credentials.
    pub fn load(path: &Path) -> io::Result<Self> {
        const LIMIT: usize = 64 * 1024;
        if !path.is_absolute() {
            return Err(invalid("SPIFFE policy path must be absolute"));
        }
        let mut bytes = Vec::new();
        std::fs::File::open(path)?
            .take(LIMIT as u64 + 1)
            .read_to_end(&mut bytes)?;
        if bytes.len() > LIMIT {
            return Err(invalid("SPIFFE policy exceeds 64 KiB"));
        }
        let policy: Policy = serde_json::from_slice(&bytes)
            .map_err(|_| invalid("invalid SPIFFE workload policy"))?;
        Self::connect(&policy.endpoint, &policy.local_id, &policy.peers)
    }

    /// Require an explicitly configured Unix endpoint and exact same-domain peers.
    ///
    /// # Errors
    /// Rejects an ambiguous policy or a failed initial synchronization.
    pub fn connect(endpoint: &str, local_id: &str, peers: &[String]) -> io::Result<Self> {
        let id = workload_id(local_id)?;
        let mut allowed = HashSet::new();
        for peer in peers {
            if workload_id(peer)?.trust_domain() != id.trust_domain()
                || !allowed.insert(peer.clone())
            {
                return Err(invalid(
                    "SPIFFE peers must be unique and in the local trust domain",
                ));
            }
        }
        if allowed.is_empty() {
            return Err(invalid("SPIFFE peer allowlist must not be empty"));
        }
        if !cfg!(unix) {
            return Err(io::Error::new(
                io::ErrorKind::Unsupported,
                "SPIFFE requires a Unix socket",
            ));
        }
        let endpoint = Endpoint::parse(endpoint).map_err(|_| invalid("invalid SPIFFE endpoint"))?;
        if !matches!(&endpoint, Endpoint::Unix(path) if path.is_absolute()) {
            return Err(invalid("SPIFFE requires an absolute Unix socket path"));
        }
        let revisions = stream::subscribe(endpoint, id)?;
        let result = Self {
            local_id: local_id.into(),
            peers: Arc::new(allowed),
            revisions,
        };
        result.current()?;
        Ok(result)
    }

    /// The selected workload name, independent of the node's signing identity.
    #[must_use]
    pub fn local_id(&self) -> &str {
        &self.local_id
    }

    fn current(&self) -> io::Result<Arc<Material>> {
        self.revisions
            .has_changed()
            .map_err(|_| invalid("SPIFFE watcher closed"))?;
        let material = self
            .revisions
            .borrow()
            .clone()
            .ok_or_else(|| invalid("SPIFFE credentials withdrawn"))?;
        if UnixTime::now().as_secs() >= material.expires {
            return Err(invalid("SPIFFE credentials expired"));
        }
        Ok(material)
    }

    /// Verify the negotiated chain against a single revision before admission.
    pub(crate) fn admit_peer(
        &self,
        chain: &[CertificateDer<'_>],
        usage: webpki::KeyUsage,
    ) -> io::Result<(String, PeerLease)> {
        let (leaf, intermediates) = chain
            .split_first()
            .ok_or_else(|| invalid("missing peer leaf"))?;
        self.verify(leaf, intermediates, UnixTime::now(), usage)
    }

    fn verify(
        &self,
        leaf: &CertificateDer<'_>,
        intermediates: &[CertificateDer<'_>],
        now: UnixTime,
        usage: webpki::KeyUsage,
    ) -> io::Result<(String, PeerLease)> {
        let current = self.current()?;
        let expires = current.verify_chain(leaf, intermediates, now, usage)?;
        let id = peer_id(leaf)?;
        if !self.peers.contains(&id) {
            return Err(invalid("SPIFFE peer is outside the local policy"));
        }
        Ok((
            id,
            PeerLease {
                source: self.clone(),
                trust: current.trust.clone(),
                expires: expires.min(current.expires),
            },
        ))
    }
}

struct Material {
    signing: Arc<CertifiedKey>,
    roots: rustls::RootCertStore,
    crls: Vec<webpki::CertRevocationList<'static>>,
    // A new allocation marks a trust change, including restoration after a gap.
    trust: Arc<[u8; 32]>,
    expires: u64,
}

fn certificate_expiry(der: &[u8], issuer: bool) -> io::Result<u64> {
    let malformed = || invalid("invalid SPIFFE certificate");
    let (remaining, cert) = parse_x509_certificate(der).map_err(|_| malformed())?;
    let constraints = cert.basic_constraints().map_err(|_| malformed())?;
    let usage = cert
        .key_usage()
        .map_err(|_| malformed())?
        .ok_or_else(malformed)?;
    if !remaining.is_empty()
        || !usage.critical
        || constraints.is_none_or(|bc| bc.value.ca != issuer)
    {
        return Err(malformed());
    }
    if issuer {
        if !usage.value.key_cert_sign() {
            return Err(malformed());
        }
    } else {
        if !usage.value.digital_signature() || usage.value.key_cert_sign() || usage.value.crl_sign()
        {
            return Err(malformed());
        }
        if cert
            .extended_key_usage()
            .map_err(|_| malformed())?
            .is_some_and(|eku| !eku.value.server_auth || !eku.value.client_auth)
        {
            return Err(malformed());
        }
        if cert.subject().as_raw() == [0x30, 0x00]
            && !cert
                .subject_alternative_name()
                .map_err(|_| malformed())?
                .is_some_and(|san| san.critical)
        {
            return Err(malformed());
        }
    }
    u64::try_from(cert.validity().not_after.timestamp()).map_err(|_| malformed())
}

impl Material {
    fn new(id: &SpiffeId, response: &stream::Update) -> io::Result<Self> {
        let expected = id.to_string();
        let mut matches = response.svids.iter().filter(|s| s.spiffe_id == expected);
        let entry = matches
            .next()
            .ok_or_else(|| invalid("local SPIFFE ID withdrawn"))?;
        if matches.next().is_some() {
            return Err(invalid("ambiguous local SPIFFE ID"));
        }
        let svid = X509Svid::parse_from_der(&entry.chain, &entry.key)
            .map_err(|_| invalid("malformed X.509-SVID"))?;
        if svid.spiffe_id() != id {
            return Err(invalid("SVID does not match local SPIFFE ID"));
        }
        let bundle = X509Bundle::parse_from_der(id.trust_domain().clone(), &entry.bundle)
            .map_err(|_| invalid("invalid SPIFFE bundle"))?;
        let mut roots = rustls::RootCertStore::empty();
        for authority in bundle.authorities() {
            certificate_expiry(authority.as_bytes(), true)?;
            roots
                .add(CertificateDer::from(authority.as_bytes()))
                .map_err(|_| invalid("invalid SPIFFE authority"))?;
        }
        let now = UnixTime::now();
        let mut expires = u64::MAX;
        let mut trust = Sha256::new();
        trust.update(Sha256::digest(&entry.bundle));
        let crls = response
            .crls
            .iter()
            .map(|der| {
                let malformed = || invalid("invalid SPIFFE revocation interval");
                let (rest, crl) = parse_x509_crl(der).map_err(|_| malformed())?;
                let start =
                    u64::try_from(crl.last_update().timestamp()).map_err(|_| malformed())?;
                let end = u64::try_from(crl.next_update().ok_or_else(malformed)?.timestamp())
                    .map_err(|_| malformed())?;
                if !rest.is_empty() || !(start..end).contains(&now.as_secs()) {
                    return Err(malformed());
                }
                expires = expires.min(end);
                trust.update(Sha256::digest(der));
                webpki::OwnedCertRevocationList::from_der(der)
                    .map(Into::into)
                    .map_err(|_| invalid("invalid SPIFFE revocation list"))
            })
            .collect::<io::Result<Vec<_>>>()?;
        let chain = svid
            .cert_chain()
            .iter()
            .map(|c| CertificateDer::from(c.as_bytes().to_vec()))
            .collect();
        let key = PrivatePkcs8KeyDer::from(svid.private_key().as_bytes().to_vec()).into();
        let signing = CertifiedKey::from_der(chain, key, &aws_lc_rs::default_provider())
            .map_err(|_| invalid("invalid SPIFFE signing key"))?;
        signing
            .keys_match()
            .map_err(|_| invalid("SPIFFE key mismatch"))?;
        let mut material = Self {
            signing: Arc::new(signing),
            roots,
            crls,
            trust: Arc::new(trust.finalize().into()),
            expires,
        };
        let (leaf, intermediates) = material
            .signing
            .cert
            .split_first()
            .ok_or_else(|| invalid("empty SVID"))?;
        material.expires = material.expires.min(material.verify_chain(
            leaf,
            intermediates,
            now,
            webpki::KeyUsage::client_auth(),
        )?);
        Ok(material)
    }

    fn verify_chain(
        &self,
        leaf: &CertificateDer<'_>,
        intermediates: &[CertificateDer<'_>],
        now: UnixTime,
        usage: webpki::KeyUsage,
    ) -> io::Result<u64> {
        let reject = || invalid("untrusted SPIFFE certificate chain");
        let cert = webpki::EndEntityCert::try_from(leaf).map_err(|_| reject())?;
        let crls = self.crls.iter().collect::<Vec<_>>();
        let revocation = if crls.is_empty() {
            None
        } else {
            Some(
                webpki::RevocationOptionsBuilder::new(&crls)
                    .map_err(|_| reject())?
                    .with_expiration_policy(webpki::ExpirationPolicy::Enforce)
                    .build(),
            )
        };
        let path = cert
            .verify_for_usage(
                aws_lc_rs::default_provider()
                    .signature_verification_algorithms
                    .all,
                &self.roots.roots,
                intermediates,
                now,
                usage,
                revocation,
                None,
            )
            .map_err(|_| reject())?;
        let mut expires = certificate_expiry(leaf, false)?;
        for issuer in path.intermediate_certificates() {
            expires = expires.min(certificate_expiry(&issuer.der(), true)?);
        }
        if expires <= now.as_secs() {
            return Err(reject());
        }
        Ok(expires)
    }
}
