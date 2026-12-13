//! The Workload API owns certificate rotation. Every handshake acquires the
//! current revision, including verification on each side of mutual TLS.

use super::{aws_lc_rs, io, Arc, CertificateDer, CertifiedKey, UnixTime, Workload};
use rustls::client::danger::{HandshakeSignatureValid, ServerCertVerified, ServerCertVerifier};
use rustls::server::danger::{ClientCertVerified, ClientCertVerifier};
use rustls::{DigitallySignedStruct, Error, SignatureScheme};

impl Workload {
    /// Construct a hybrid-only TLS 1.3 client/server pair. Resumption would
    /// bypass current credential and policy checks, so each connection
    /// performs a new certificate exchange.
    ///
    /// # Errors
    /// Rejects unusable credentials and an unsupported provider.
    pub fn tls_configs(
        &self,
        alpn: &[u8],
    ) -> io::Result<(rustls::ServerConfig, rustls::ClientConfig)> {
        self.current()?;
        let mut provider = aws_lc_rs::default_provider();
        provider.kx_groups = vec![aws_lc_rs::kx_group::X25519MLKEM768];
        let provider = Arc::new(provider);
        let live = Arc::new(self.clone());
        let mut server = rustls::ServerConfig::builder_with_provider(provider.clone())
            .with_protocol_versions(&[&rustls::version::TLS13])
            .map_err(io::Error::other)?
            .with_client_cert_verifier(live.clone())
            .with_cert_resolver(live.clone());
        let mut client = rustls::ClientConfig::builder_with_provider(provider)
            .with_protocol_versions(&[&rustls::version::TLS13])
            .map_err(io::Error::other)?
            .dangerous()
            .with_custom_certificate_verifier(live.clone())
            .with_client_cert_resolver(live);
        server.send_tls13_tickets = 0;
        client.resumption = rustls::client::Resumption::disabled();
        server.alpn_protocols = vec![alpn.to_vec()];
        client.alpn_protocols.clone_from(&server.alpn_protocols);
        Ok((server, client))
    }
}

impl rustls::client::ResolvesClientCert for Workload {
    fn resolve(&self, _: &[&[u8]], _: &[SignatureScheme]) -> Option<Arc<CertifiedKey>> {
        Some(self.current().ok()?.signing.clone())
    }

    fn has_certs(&self) -> bool {
        self.current().is_ok()
    }
}

impl rustls::server::ResolvesServerCert for Workload {
    fn resolve(&self, _: rustls::server::ClientHello<'_>) -> Option<Arc<CertifiedKey>> {
        Some(self.current().ok()?.signing.clone())
    }
}

macro_rules! verify_signatures {
    () => {
        fn verify_tls12_signature(
            &self,
            _: &[u8],
            _: &CertificateDer<'_>,
            _: &DigitallySignedStruct,
        ) -> Result<HandshakeSignatureValid, Error> {
            Err(Error::General("TLS 1.3 required".into()))
        }
        fn verify_tls13_signature(
            &self,
            message: &[u8],
            cert: &CertificateDer<'_>,
            dss: &DigitallySignedStruct,
        ) -> Result<HandshakeSignatureValid, Error> {
            rustls::crypto::verify_tls13_signature(
                message,
                cert,
                dss,
                &aws_lc_rs::default_provider().signature_verification_algorithms,
            )
        }
        fn supported_verify_schemes(&self) -> Vec<SignatureScheme> {
            aws_lc_rs::default_provider()
                .signature_verification_algorithms
                .supported_schemes()
        }
    };
}

impl ClientCertVerifier for Workload {
    fn root_hint_subjects(&self) -> &[rustls::DistinguishedName] {
        &[]
    }

    fn verify_client_cert(
        &self,
        leaf: &CertificateDer<'_>,
        intermediates: &[CertificateDer<'_>],
        now: UnixTime,
    ) -> Result<ClientCertVerified, Error> {
        self.verify(leaf, intermediates, now, webpki::KeyUsage::client_auth())
            .map_err(|e| Error::General(e.to_string()))?;
        Ok(ClientCertVerified::assertion())
    }
    verify_signatures!();
}

impl ServerCertVerifier for Workload {
    fn verify_server_cert(
        &self,
        leaf: &CertificateDer<'_>,
        intermediates: &[CertificateDer<'_>],
        _: &rustls_pki_types::ServerName<'_>,
        _: &[u8],
        now: UnixTime,
    ) -> Result<ServerCertVerified, Error> {
        self.verify(leaf, intermediates, now, webpki::KeyUsage::server_auth())
            .map_err(|e| Error::General(e.to_string()))?;
        Ok(ServerCertVerified::assertion())
    }
    verify_signatures!();
}
