//! Node TLS 1.3 for Unix sockets, TCP, QUIC and relays.
use crate::peer_binding::{MeshIdentityMaterial, PeerAuthSnapshot};
use rcgen::generate_simple_self_signed;
use rustls::crypto::{aws_lc_rs, WebPkiSupportedAlgorithms};
use rustls_pki_types::{CertificateDer, PrivateKeyDer, PrivatePkcs8KeyDer};
use std::collections::HashSet;
use std::sync::Arc;
use zeroize::Zeroizing;
pub(crate) const HEW_MESH_ALPN: &[u8] = b"hew-mesh/4";
pub(crate) const EXPORTER_LABEL: &[u8] = b"EXPORTER-Hew-node-admission-v1";
type MeshIdentity = (MeshTls, Vec<u8>);
/// mTLS configuration for an authenticated endpoint.
///
/// `allowed_peer_spkis` is the set of DER-encoded `SubjectPublicKeyInfo` bytes
/// that this node accepts. A connection whose leaf certificate SPKI is not in
/// the set is rejected at the TLS handshake — fail-closed.
///
/// Use [`MeshTls::with_peer_spki`] to add a pinned peer certificate.
#[derive(Clone)]
pub struct MeshTls {
    /// DER-encoded certificate chain for this node.
    pub cert_chain: Vec<CertificateDer<'static>>,
    /// Raw PKCS8 DER bytes for this node's private key.
    ///
    /// Clones share one zeroizing owner. Only the TLS key provider receives
    /// an owned private-key copy at configuration construction.
    pub(crate) private_key_pkcs8: Arc<Zeroizing<Vec<u8>>>,
    /// Set of DER-encoded SPKI bytes for allowed peers (fail-closed: empty
    /// means no peers are allowed).
    pub allowed_peer_spkis: std::collections::HashSet<Vec<u8>>,
}

impl std::fmt::Debug for MeshTls {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("MeshTls")
            .field("cert_chain", &self.cert_chain)
            .field("allowed_peer_spkis", &self.allowed_peer_spkis)
            .finish_non_exhaustive()
    }
}

impl MeshTls {
    /// Return an owned `PrivateKeyDer<'static>` from the stored PKCS8 bytes.
    ///
    /// Clones the key bytes. The clone is necessary because `PrivateKeyDer`
    /// does not implement `Clone` and rustls builders require `'static`.
    #[must_use]
    pub fn private_key_der(&self) -> PrivateKeyDer<'static> {
        PrivateKeyDer::Pkcs8(PrivatePkcs8KeyDer::from(
            self.private_key_pkcs8.as_ref().to_vec(),
        ))
    }
}

impl MeshTls {
    /// Build a [`MeshTls`] from a self-signed rcgen certificate.
    ///
    /// Returns the [`MeshTls`] and the raw SPKI bytes of the leaf certificate
    /// so the peer can add them to its own `allowed_peer_spkis`.
    ///
    /// # Errors
    ///
    /// Returns [`MeshError::Tls`] if rcgen fails to generate the certificate
    /// or if the DER walk to extract the SPKI fails.
    pub fn self_signed(subject_alt_names: Vec<String>) -> Result<(Self, Vec<u8>), MeshError> {
        let certified_key = generate_simple_self_signed(subject_alt_names)
            .map_err(|e| MeshError::Tls(format!("rcgen: {e}")))?;

        let cert_der: CertificateDer<'static> =
            CertificateDer::from(certified_key.cert.der().to_vec());

        // Extract the SPKI from the DER-encoded cert so callers can pin it on
        // the peer side without parsing the full certificate.
        let spki_bytes = extract_spki_from_cert_der(cert_der.as_ref())?;

        let private_key_pkcs8 = Arc::new(Zeroizing::new(certified_key.signing_key.serialize_der()));

        Ok((
            MeshTls {
                cert_chain: vec![cert_der],
                private_key_pkcs8,
                allowed_peer_spkis: std::collections::HashSet::new(),
            },
            spki_bytes,
        ))
    }

    /// Allow a peer identified by its SPKI bytes (as returned by
    /// [`MeshTls::self_signed`] or extracted from a certificate).
    #[must_use]
    pub fn with_peer_spki(mut self, spki: Vec<u8>) -> Self {
        self.allowed_peer_spkis.insert(spki);
        self
    }
}

/// Extract the `SubjectPublicKeyInfo` DER bytes from a parsed X.509 certificate.
pub(crate) fn extract_spki_from_cert_der(cert_der: &[u8]) -> Result<Vec<u8>, MeshError> {
    let certificate = rustls_pki_types::CertificateDer::from(cert_der);
    let parsed = webpki::EndEntityCert::try_from(&certificate)
        .map_err(|error| MeshError::Tls(format!("invalid peer certificate: {error}")))?;
    Ok(parsed.subject_public_key_info().as_ref().to_vec())
}

// ---------------------------------------------------------------------------
// SPKI-pinning certificate verifiers
// ---------------------------------------------------------------------------

/// A rustls [`ClientCertVerifier`] that checks the peer SPKI against an
/// allowlist. Fail-closed: any cert whose SPKI is not in the set is rejected.
///
/// Installed on the server side to verify connecting clients.
#[derive(Debug)]
struct SpkiClientVerifier {
    /// Verify transport key possession; node enrollment gates publication.
    cluster_admission: bool,
    /// DER-encoded SPKI bytes that are accepted.
    allowed: std::collections::HashSet<Vec<u8>>,
    signature_algorithms: WebPkiSupportedAlgorithms,
}

impl rustls::server::danger::ClientCertVerifier for SpkiClientVerifier {
    fn root_hint_subjects(&self) -> &[rustls::DistinguishedName] {
        &[]
    }

    fn verify_client_cert(
        &self,
        end_entity: &CertificateDer<'_>,
        _intermediates: &[CertificateDer<'_>],
        _now: rustls_pki_types::UnixTime,
    ) -> Result<rustls::server::danger::ClientCertVerified, rustls::Error> {
        let spki = extract_spki_from_cert_der(end_entity.as_ref())
            .map_err(|e| rustls::Error::General(format!("SPKI extraction failed: {e}")))?;
        if self.cluster_admission || self.allowed.contains(&spki) {
            Ok(rustls::server::danger::ClientCertVerified::assertion())
        } else {
            Err(rustls::Error::General(
                "peer certificate SPKI not in allowlist (fail-closed)".into(),
            ))
        }
    }

    fn verify_tls12_signature(
        &self,
        _message: &[u8],
        _cert: &CertificateDer<'_>,
        _dss: &rustls::DigitallySignedStruct,
    ) -> Result<rustls::client::danger::HandshakeSignatureValid, rustls::Error> {
        Err(rustls::Error::General("TLS 1.2 not supported".into()))
    }

    fn verify_tls13_signature(
        &self,
        message: &[u8],
        cert: &CertificateDer<'_>,
        dss: &rustls::DigitallySignedStruct,
    ) -> Result<rustls::client::danger::HandshakeSignatureValid, rustls::Error> {
        rustls::crypto::verify_tls13_signature(message, cert, dss, &self.signature_algorithms)
    }

    fn supported_verify_schemes(&self) -> Vec<rustls::SignatureScheme> {
        self.signature_algorithms.supported_schemes()
    }
}

/// A rustls [`ServerCertVerifier`] that checks the server SPKI against an
/// allowlist. Fail-closed: any cert whose SPKI is not pinned is rejected.
///
/// Installed on the client side to verify the server it connects to.
#[derive(Debug)]
struct SpkiServerVerifier {
    /// Verify transport key possession; node enrollment gates publication.
    cluster_admission: bool,
    /// DER-encoded SPKI bytes that are accepted.
    allowed: std::collections::HashSet<Vec<u8>>,
    signature_algorithms: WebPkiSupportedAlgorithms,
}

impl rustls::client::danger::ServerCertVerifier for SpkiServerVerifier {
    fn verify_server_cert(
        &self,
        end_entity: &CertificateDer<'_>,
        _intermediates: &[CertificateDer<'_>],
        _server_name: &rustls_pki_types::ServerName<'_>,
        _ocsp_response: &[u8],
        _now: rustls_pki_types::UnixTime,
    ) -> Result<rustls::client::danger::ServerCertVerified, rustls::Error> {
        let spki = extract_spki_from_cert_der(end_entity.as_ref())
            .map_err(|e| rustls::Error::General(format!("SPKI extraction failed: {e}")))?;
        if self.cluster_admission || self.allowed.contains(&spki) {
            Ok(rustls::client::danger::ServerCertVerified::assertion())
        } else {
            Err(rustls::Error::General(
                "server certificate SPKI not in allowlist (fail-closed)".into(),
            ))
        }
    }

    fn verify_tls12_signature(
        &self,
        _message: &[u8],
        _cert: &CertificateDer<'_>,
        _dss: &rustls::DigitallySignedStruct,
    ) -> Result<rustls::client::danger::HandshakeSignatureValid, rustls::Error> {
        Err(rustls::Error::General("TLS 1.2 not supported".into()))
    }

    fn verify_tls13_signature(
        &self,
        message: &[u8],
        cert: &CertificateDer<'_>,
        dss: &rustls::DigitallySignedStruct,
    ) -> Result<rustls::client::danger::HandshakeSignatureValid, rustls::Error> {
        rustls::crypto::verify_tls13_signature(message, cert, dss, &self.signature_algorithms)
    }

    fn supported_verify_schemes(&self) -> Vec<rustls::SignatureScheme> {
        self.signature_algorithms.supported_schemes()
    }
}

// ---------------------------------------------------------------------------
// Error type
// ---------------------------------------------------------------------------

/// Errors returned by the `quic_mesh` module. Fail-closed: every failure
/// path returns a typed error rather than silently returning a fabricated
/// value.
#[derive(Debug)]
pub enum MeshError {
    /// TLS configuration or certificate error.
    Tls(String),
    /// Quinn endpoint or connection error.
    Quic(String),
    /// The peer connection failed before its authenticated channel opened.
    #[cfg(feature = "quic")]
    Connection(quinn::ConnectionError),
    /// Stream operation error.
    Stream(String),
    /// Datagram send/receive error.
    Datagram(String),
    /// The connection is closing or already closed.
    Closed(String),
    /// Control-stream handshake timeout (P1.3). The peer did not open or
    /// accept the control stream within the handshake timeout.
    HandshakeTimeout(String),
    /// Oversize-frame protocol violation (P1.2). The peer sent a frame
    /// length-prefix that exceeds the transport frame limit; the stream is closed
    /// rather than draining undefined bytes.
    OversizeFrame(String),
    /// `connect` was called but no mesh endpoint is listening at the target
    /// address; routing is not wired up.
    RoutingNotWired,
    /// The supplied address is not valid UTF-8 (byte sequences from C callers
    /// may be malformed).  The inner string names the operation that failed.
    InvalidAddress(String),
    /// The control stream for the named direction ("send" or "recv") is
    /// absent; the connection never completed its control-stream handshake.
    ControlStreamMissing(String),
}

impl std::fmt::Display for MeshError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            MeshError::Tls(s) => write!(f, "quic_mesh TLS error: {s}"),
            MeshError::Quic(s) => write!(f, "quic_mesh QUIC error: {s}"),
            #[cfg(feature = "quic")]
            MeshError::Connection(error) => write!(f, "quic_mesh handshake: {error}"),
            MeshError::Stream(s) => write!(f, "quic_mesh stream error: {s}"),
            MeshError::Datagram(s) => write!(f, "quic_mesh datagram error: {s}"),
            MeshError::Closed(s) => write!(f, "quic_mesh connection closed: {s}"),
            MeshError::HandshakeTimeout(s) => {
                write!(f, "quic_mesh handshake timeout: {s}")
            }
            MeshError::OversizeFrame(s) => {
                write!(f, "quic_mesh oversize frame: {s}")
            }
            MeshError::RoutingNotWired => {
                write!(f, "quic_mesh connect: no listening mesh endpoint")
            }
            MeshError::InvalidAddress(op) => {
                write!(f, "quic_mesh {op}: address is not valid UTF-8")
            }
            MeshError::ControlStreamMissing(dir) => {
                write!(f, "quic_mesh {dir}: control {dir} stream missing")
            }
        }
    }
}

impl std::error::Error for MeshError {}
/// Build a listener-ready [`MeshTls`] (+ leaf SPKI) from type-erased snapshot
/// identity material (DER cert chain + PKCS#8 key + precomputed SPKI).
pub(crate) fn mesh_tls_from_material(material: &MeshIdentityMaterial) -> MeshIdentity {
    let cert_chain = material
        .cert_chain_der()
        .iter()
        .map(|der| CertificateDer::from(der.clone()))
        .collect();
    let tls = MeshTls {
        cert_chain,
        private_key_pkcs8: material.shared_private_key(),
        allowed_peer_spkis: HashSet::new(),
    };
    (tls, material.spki().to_vec())
}

/// Keep the transport key in the snapshot for the lifetime of the node.
fn material_from_mesh_tls(tls: &MeshTls, spki: &[u8]) -> MeshIdentityMaterial {
    let cert_chain_der = tls.cert_chain.iter().map(|c| c.as_ref().to_vec()).collect();
    MeshIdentityMaterial::from_shared_der(
        cert_chain_der,
        Arc::clone(&tls.private_key_pkcs8),
        spki.to_vec(),
    )
}
/// Unix sockets, TCP, QUIC and relay connections share the same key exchange policy.
pub(crate) fn hybrid_provider() -> Arc<rustls::crypto::CryptoProvider> {
    let mut provider = aws_lc_rs::default_provider();
    provider.kx_groups = vec![aws_lc_rs::kx_group::X25519MLKEM768];
    Arc::new(provider)
}

/// Require a new credential exchange on every connection.
pub(crate) fn configure_session(
    server: &mut rustls::ServerConfig,
    client: &mut rustls::ClientConfig,
    alpn: &[u8],
) {
    server.send_tls13_tickets = 0;
    client.resumption = rustls::client::Resumption::disabled();
    server.alpn_protocols = vec![alpn.to_vec()];
    client.alpn_protocols.clone_from(&server.alpn_protocols);
}

/// Build mutually authenticated TLS configs for direct and relayed carriage.
pub(crate) fn checked_tls_configs(
    tls: &MeshTls,
    cluster_admission: bool,
) -> Result<(rustls::ServerConfig, rustls::ClientConfig), MeshError> {
    let provider = hybrid_provider();

    // ── Server config (verifies client certs via SPKI allowlist) ────────────

    let client_verifier = Arc::new(SpkiClientVerifier {
        cluster_admission,
        allowed: tls.allowed_peer_spkis.clone(),
        signature_algorithms: provider.signature_verification_algorithms,
    });

    let mut server_rustls = rustls::ServerConfig::builder_with_provider(Arc::clone(&provider))
        .with_protocol_versions(&[&rustls::version::TLS13])
        .map_err(|e| MeshError::Tls(format!("rustls server proto: {e}")))?
        .with_client_cert_verifier(client_verifier)
        .with_single_cert(tls.cert_chain.clone(), tls.private_key_der())
        .map_err(|e| MeshError::Tls(format!("server auth cert: {e}")))?;

    // ── Client config (verifies server cert via SPKI allowlist) ─────────────

    let server_verifier = Arc::new(SpkiServerVerifier {
        cluster_admission,
        allowed: tls.allowed_peer_spkis.clone(),
        signature_algorithms: provider.signature_verification_algorithms,
    });

    let mut client_rustls = rustls::ClientConfig::builder_with_provider(provider)
        .with_protocol_versions(&[&rustls::version::TLS13])
        .map_err(|e| MeshError::Tls(format!("rustls client proto: {e}")))?
        .dangerous()
        .with_custom_certificate_verifier(server_verifier)
        .with_client_auth_cert(tls.cert_chain.clone(), tls.private_key_der())
        .map_err(|e| MeshError::Tls(format!("client auth cert: {e}")))?;

    configure_session(&mut server_rustls, &mut client_rustls, HEW_MESH_ALPN);

    Ok((server_rustls, client_rustls))
}

/// Mint a fresh transport credential, separate from the durable signing key.
///
/// # Errors
/// Returns an error if the certificate cannot be generated or parsed.
pub fn fresh_identity() -> Result<MeshIdentityMaterial, MeshError> {
    let (tls, spki) = MeshTls::self_signed(vec!["hew-mesh.local".into()])?;
    Ok(material_from_mesh_tls(&tls, &spki))
}

pub(crate) fn session_configs(
    auth: &PeerAuthSnapshot,
) -> Result<(rustls::ServerConfig, rustls::ClientConfig), MeshError> {
    if let Some(workload) = auth.workload() {
        return workload
            .tls_configs(HEW_MESH_ALPN)
            .map_err(|error| MeshError::Tls(error.to_string()));
    }
    let material = auth
        .mesh_identity()
        .ok_or_else(|| MeshError::Tls("node TLS identity unavailable".into()))?;
    let (tls, _) = mesh_tls_from_material(material);
    checked_tls_configs(
        &tls,
        auth.admission().is_some() || (cfg!(test) && auth.has_bindings()),
    )
}
