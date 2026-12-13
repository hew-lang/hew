use super::stream::{Svid, Update};
use super::*;
use rcgen::{
    date_time_ymd, BasicConstraints, CertificateParams, CertifiedIssuer, IsCa, KeyPair,
    KeyUsagePurpose, SanType,
};

const LOCAL: &str = "spiffe://prod.test/processor";
const PEER: &str = "spiffe://prod.test/worker";

fn authority() -> CertifiedIssuer<'static, KeyPair> {
    let mut params = CertificateParams::default();
    params.is_ca = IsCa::Ca(BasicConstraints::Unconstrained);
    params.key_usages = vec![KeyUsagePurpose::KeyCertSign, KeyUsagePurpose::CrlSign];
    CertifiedIssuer::self_signed(params, KeyPair::generate().unwrap()).unwrap()
}

fn issue(ca: &CertifiedIssuer<'_, KeyPair>, id: &str, serial: u64) -> Update {
    let mut params = CertificateParams::default();
    params.serial_number = Some(serial.into());
    params.is_ca = IsCa::ExplicitNoCa;
    params.key_usages = vec![KeyUsagePurpose::DigitalSignature];
    params.subject_alt_names = vec![SanType::URI(id.try_into().unwrap())];
    let key = KeyPair::generate().unwrap();
    let cert = params.signed_by(&key, ca).unwrap();
    Update {
        svids: vec![Svid {
            spiffe_id: id.to_owned(),
            chain: cert.der().to_vec(),
            key: key.serialize_der(),
            bundle: ca.der().to_vec(),
        }],
        crls: vec![],
    }
}

fn material(update: &Update) -> Arc<Material> {
    let id = workload_id(&update.svids[0].spiffe_id).unwrap();
    Arc::new(Material::new(&id, update).unwrap())
}

fn fixture(
    id: &str,
    peer: &str,
    update: &Update,
) -> (Workload, watch::Sender<Option<Arc<Material>>>) {
    let (sender, revisions) = watch::channel(Some(material(update)));
    let workload = Workload {
        local_id: id.into(),
        peers: Arc::new([peer.to_owned()].into()),
        revisions,
    };
    (workload, sender)
}

pub(crate) fn revocable_lease() -> (PeerLease, impl FnOnce()) {
    let ca = authority();
    let (client, tx) = fixture(LOCAL, PEER, &issue(&ca, LOCAL, 1));
    let peer = issue(&ca, PEER, 2);
    let chain = [CertificateDer::from(peer.svids[0].chain.as_slice())];
    let (_, lease) = client
        .admit_peer(&chain, webpki::KeyUsage::server_auth())
        .unwrap();
    (lease, move || stream::publish(&tx, None))
}

fn handshake(
    client: &rustls::ClientConfig,
    server: &rustls::ServerConfig,
) -> Result<Vec<u8>, rustls::Error> {
    let mut a = rustls::Connection::Client(rustls::ClientConnection::new(
        Arc::new(client.clone()),
        "localhost".try_into().unwrap(),
    )?);
    let mut b =
        rustls::Connection::Server(rustls::ServerConnection::new(Arc::new(server.clone()))?);
    for _ in 0..8 {
        let mut wire = Vec::new();
        while a.wants_write() {
            a.write_tls(&mut wire).unwrap();
        }
        let mut input = wire.as_slice();
        while !input.is_empty() {
            assert_ne!(b.read_tls(&mut input).unwrap(), 0);
            b.process_new_packets()?;
        }
        if !a.is_handshaking() && !b.is_handshaking() {
            for peer in [&a, &b] {
                assert_eq!(
                    peer.negotiated_key_exchange_group().unwrap().name(),
                    rustls::NamedGroup::X25519MLKEM768
                );
                assert_eq!(peer.handshake_kind(), Some(rustls::HandshakeKind::Full));
            }
            return Ok(a.peer_certificates().unwrap()[0].to_vec());
        }
        std::mem::swap(&mut a, &mut b);
    }
    panic!("handshake stalled");
}

#[test]
fn m_tls_requires_explicit_peers_and_rotates_a_live_config() {
    let ca = authority();
    let (client, _client_tx) = fixture(LOCAL, PEER, &issue(&ca, LOCAL, 1));
    let first = issue(&ca, PEER, 2);
    let (server, server_tx) = fixture(PEER, LOCAL, &first);
    let (_, client_cfg) = client.tls_configs(b"test").unwrap();
    let (server_cfg, _) = server.tls_configs(b"test").unwrap();
    assert_eq!(
        handshake(&client_cfg, &server_cfg).unwrap(),
        first.svids[0].chain
    );
    let renewed = issue(&ca, PEER, 3);
    server_tx.send_replace(Some(material(&renewed)));
    assert_eq!(
        handshake(&client_cfg, &server_cfg).unwrap(),
        renewed.svids[0].chain
    );
    server_tx.send_replace(None);
    assert!(handshake(&client_cfg, &server_cfg).is_err());
    server_tx.send_replace(Some(material(&issue(&ca, "spiffe://prod.test/other", 4))));
    assert!(handshake(&client_cfg, &server_cfg).is_err());
    server_tx.send_replace(Some(material(&issue(&authority(), PEER, 5))));
    assert!(handshake(&client_cfg, &server_cfg).is_err());
}

#[test]
fn reject_untrusted_update_expiry_and_revocation() {
    let ca = authority();
    let id = workload_id(LOCAL).unwrap();
    let mut update = issue(&ca, LOCAL, 1);
    let peer = issue(&ca, PEER, 2);
    let chain = [CertificateDer::from(peer.svids[0].chain.as_slice())];
    let (client, tx) = fixture(LOCAL, PEER, &update);
    let (name, lease) = client
        .admit_peer(&chain, webpki::KeyUsage::server_auth())
        .unwrap();
    assert_eq!(name, PEER);
    assert!(lease.valid());
    let mut expired = Material::new(&id, &update).unwrap();
    expired.expires = UnixTime::now().as_secs();
    tx.send_replace(Some(Arc::new(expired)));
    assert!(client
        .admit_peer(&chain, webpki::KeyUsage::server_auth())
        .is_err());
    assert!(!lease.valid());
    let crl = rcgen::CertificateRevocationListParams {
        this_update: date_time_ymd(2020, 1, 1),
        next_update: date_time_ymd(2099, 1, 1),
        crl_number: 1_u64.into(),
        issuing_distribution_point: None,
        revoked_certs: vec![rcgen::RevokedCertParams {
            serial_number: 2_u64.into(),
            revocation_time: date_time_ymd(2020, 1, 1),
            reason_code: None,
            invalidity_date: None,
        }],
        key_identifier_method: rcgen::KeyIdMethod::Sha256,
    }
    .signed_by(&ca)
    .unwrap();
    update.crls.push(crl.der().to_vec());
    tx.send_replace(Some(material(&update)));
    assert!(client
        .admit_peer(&chain, webpki::KeyUsage::server_auth())
        .is_err());
    update.crls.clear();
    update.svids[0].key.clone_from(&peer.svids[0].key);
    assert!(Material::new(&id, &update).is_err());
    assert!(Material::new(&id, &peer).is_err());
    drop(tx);
    assert!(client.current().is_err());
}

#[test]
fn agent_requires_an_absolute_local_socket_uri() {
    for uri in [
        "unix:relative.sock",
        "unix://host/agent.sock",
        "unix:////host/share/agent.sock",
        "unix:///agent.sock?target=remote",
        "unix:///agent.sock#remote",
        "tcp://127.0.0.1:9000",
    ] {
        assert!(agent::socket_path(uri).is_err(), "{uri}");
    }
    #[cfg(windows)]
    {
        for uri in [
            "unix:///agent.sock",
            "unix:///C:agent.sock",
            r"unix:///\\server\share\agent.sock",
            r"unix:///\\?\C:\agent.sock",
        ] {
            assert!(agent::socket_path(uri).is_err(), "{uri}");
        }
        assert_eq!(
            agent::socket_path("unix:///C:/Hew/agent.sock").unwrap(),
            Path::new(r"C:\Hew\agent.sock")
        );
    }
    #[cfg(unix)]
    for uri in ["unix:///run/agent.sock", "unix:/run/agent.sock"] {
        assert_eq!(
            agent::socket_path(uri).unwrap(),
            Path::new("/run/agent.sock")
        );
    }
}

#[test]
fn renewal_preserves_authority_but_a_missed_withdrawal_requires_readmission() {
    let ca = authority();
    let id = workload_id(LOCAL).unwrap();
    let (client, tx) = fixture(LOCAL, PEER, &issue(&ca, LOCAL, 1));
    let peer = issue(&ca, PEER, 2);
    let chain = [CertificateDer::from(peer.svids[0].chain.as_slice())];
    let (_, lease) = client
        .admit_peer(&chain, webpki::KeyUsage::server_auth())
        .unwrap();
    let renewal = || Material::new(&id, &issue(&ca, LOCAL, 3)).unwrap();
    stream::publish(&tx, Some(renewal()));
    assert!(lease.valid());
    stream::publish(&tx, None);
    stream::publish(&tx, Some(renewal()));
    assert!(!lease.valid());
    let (_, replacement) = client
        .admit_peer(&chain, webpki::KeyUsage::server_auth())
        .unwrap();
    assert!(replacement.valid());
    stream::publish(
        &tx,
        Some(Material::new(&id, &issue(&authority(), LOCAL, 4)).unwrap()),
    );
    stream::publish(&tx, Some(renewal()));
    assert!(!replacement.valid());
}

#[test]
fn refuse_remote_agents_ambiguous_policy_and_wrong_domains() {
    let endpoint = "unix:///agent.sock";
    assert!(Workload::connect("tcp://127.0.0.1:9000", LOCAL, &[PEER.into()]).is_err());
    assert!(Workload::connect(endpoint, LOCAL, &[]).is_err());
    assert!(Workload::connect(endpoint, LOCAL, &[PEER.into(), PEER.into()]).is_err());
    assert!(Workload::connect(endpoint, LOCAL, &["spiffe://lab.test/worker".into()]).is_err());
    assert!(Workload::connect(endpoint, "spiffe://prod.test", &[PEER.into()]).is_err());
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn workload_api_unix_stream_replaces_and_withdraws_credentials() {
    use prost::Message;
    use tonic::codegen::{http, Bytes};

    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("agent.sock");
    let socket = socket2::Socket::new(socket2::Domain::UNIX, socket2::Type::STREAM, None).unwrap();
    socket
        .bind(&socket2::SockAddr::unix(&path).unwrap())
        .unwrap();
    socket.listen(1).unwrap();
    socket.set_nonblocking(true).unwrap();
    let policy_path = dir.path().join("workload.json");
    #[cfg(unix)]
    let endpoint = format!("unix://{}", path.display());
    #[cfg(windows)]
    let endpoint = format!("unix:///{}", path.to_string_lossy().replace('\\', "/"));
    let policy = serde_json::json!({"endpoint": endpoint, "local_id": LOCAL, "peers": [PEER]});
    std::fs::write(&policy_path, policy.to_string()).unwrap();
    let (send, mut receive) = tokio::sync::mpsc::channel::<Update>(4);
    let agent = tokio::spawn(async move {
        let (connection, _) = loop {
            match socket.accept() {
                Ok(connection) => break connection,
                Err(e) if e.kind() == io::ErrorKind::WouldBlock => {
                    tokio::time::sleep(Duration::from_millis(5)).await;
                }
                Err(e) => panic!("agent accept failed: {e}"),
            }
        };
        #[cfg(windows)]
        let connection = agent::register(connection).unwrap();
        #[cfg(unix)]
        let connection = {
            connection.set_nonblocking(true).unwrap();
            tokio::net::UnixStream::from_std(connection.into()).unwrap()
        };
        let mut http2 = h2::server::handshake(connection).await.unwrap();
        let (request, mut response) = http2.accept().await.unwrap().unwrap();
        assert_eq!(request.uri().path(), "/SpiffeWorkloadAPI/FetchX509SVID");
        assert_eq!(request.headers()["workload.spiffe.io"], "true");
        let headers = http::Response::builder()
            .header("content-type", "application/grpc")
            .body(())
            .unwrap();
        let mut stream = response.send_response(headers, false).unwrap();
        loop {
            tokio::select! {
                _ = http2.accept() => break,
                update = receive.recv() => {
                    let Some(update) = update else { break };
                    let mut message = vec![0];
                    message.extend_from_slice(&u32::try_from(update.encoded_len()).unwrap().to_be_bytes());
                    update.encode(&mut message).unwrap();
                    stream.send_data(Bytes::from(message), false).unwrap();
                }
            }
        }
    });
    let ca = authority();
    let initial = issue(&ca, LOCAL, 1);
    let original_cert = initial.svids[0].chain.clone();
    send.send(initial).await.unwrap();
    let mut work = tokio::task::spawn_blocking(move || Workload::load(&policy_path))
        .await
        .unwrap()
        .unwrap();
    assert_eq!(work.local_id(), LOCAL);
    let (peer, _peer_tx) = fixture(PEER, LOCAL, &issue(&ca, PEER, 4));
    let (_, client) = peer.tls_configs(b"test").unwrap();
    let (server, _) = work.tls_configs(b"test").unwrap();
    assert_eq!(handshake(&client, &server).unwrap(), original_cert);
    work.revisions.borrow_and_update();
    let renewed = issue(&ca, LOCAL, 2);
    let cert = renewed.svids[0].chain.clone();
    send.send(renewed).await.unwrap();
    tokio::time::timeout(Duration::from_secs(2), work.revisions.changed())
        .await
        .unwrap()
        .unwrap();
    assert_eq!(handshake(&client, &server).unwrap(), cert);
    send.send(issue(&ca, PEER, 3)).await.unwrap();
    tokio::time::timeout(Duration::from_secs(2), work.revisions.changed())
        .await
        .unwrap()
        .unwrap();
    assert!(handshake(&client, &server).is_err());
    drop(send);
    agent.await.unwrap();
}

mod nodes;
