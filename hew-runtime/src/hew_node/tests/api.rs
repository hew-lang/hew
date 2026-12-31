//! Public node configuration, ownership and identity.

use super::*;
use crate::node_identity::HewNodeId;
use crate::node_signer::NodeSigner;
use hew_cabi::node::NodeFailure;
use hew_cabi::string::string_from_str;

const BIND: &str = "tcp://127.0.0.1:0";

fn unix_uri(path: &std::path::Path) -> String {
    let text = path.display().to_string();
    #[cfg(windows)]
    let text = format!("/{}", text.replace('\\', "/"));
    format!("unix://{text}")
}

fn addresses(values: &[&str]) -> *mut crate::vec::HewVec {
    // SAFETY: this fresh string vector moves into the consumed configuration.
    let mut targets = unsafe { crate::vec::hew_vec_new_str() };
    for seed in values {
        let text = string_from_str(seed);
        // SAFETY: push retains an independent owner for the vector.
        unsafe {
            crate::vec::hew_vec_push_str(&raw mut targets, text);
            crate::string::hew_string_drop(text);
        }
    }
    targets
}

fn start_config(listen: &[&str], key: &str, cluster: &str, seeds: &[&str]) -> i32 {
    crate::endpoints::register_all();
    let config = HewNodeConfig {
        listen: addresses(listen),
        key: string_from_str(key),
        cluster: string_from_str(cluster),
        seeds: addresses(seeds),
    };
    // SAFETY: these moved managed fields are consumed even on failure.
    unsafe { hew_node_api_start_config(&raw const config) }
}

fn identity_key() -> String {
    let key = hew_node_api_identity_key();
    // SAFETY: the returned managed string is owned and may be empty.
    let text = unsafe { hew_cabi::string::string_as_str(key) }.to_owned();
    // SAFETY: release the sole returned owner.
    unsafe { crate::string::hew_string_drop(key) };
    text
}

fn take_node_last_error() -> String {
    let error = hew_node_last_error();
    // SAFETY: the returned managed string is owned and may be empty.
    let text = unsafe { hew_cabi::string::string_as_str(error) }.to_owned();
    // SAFETY: release the sole returned owner.
    unsafe { crate::string::hew_string_drop(error) };
    text
}

fn assert_no_public_node() {
    assert!(identity_key().is_empty());
    let sentinel = HewNodeId { hi: 1, lo: 2 };
    let mut out = sentinel;
    // SAFETY: out remains writable for the call.
    assert_eq!(unsafe { hew_node_api_id(&raw mut out) }, -1);
    assert_eq!(out, sentinel);
    with_current_node_read(|current| assert_eq!(*current, 0));
}

#[test]
fn next_local_route_slot_never_yields_zero_sentinel() {
    // Route slot zero is the local-dispatch sentinel.
    for base in [1u16, 2, 100, 65_534, 65_535] {
        for offset in 0u32..4 {
            assert_ne!(
                next_local_route_slot(base, offset),
                0,
                "base={base} offset={offset} mapped onto the 0 sentinel",
            );
        }
    }
    // The bare-wrapping_add hazard: base 65535 + offset 1 wrapped to 0.
    assert_ne!(next_local_route_slot(65_535, 1), 0);
    // Distinct offsets from the same base stay distinct within the ring.
    assert_ne!(next_local_route_slot(100, 0), next_local_route_slot(100, 1));
    // base==1, offset==0 maps to itself (the common single-node case).
    assert_eq!(next_local_route_slot(1, 0), 1);
}

#[test]
fn local_route_slot_selection_skips_peer_pins() {
    let mut config = crate::peer_binding::PeerAuthConfig::default();
    config
        .pin_peer(
            100,
            PeerCredential::Signer(crate::node_signer::test_public(0x10)),
        )
        .unwrap();
    config
        .pin_peer(
            101,
            PeerCredential::Signer(crate::node_signer::test_public(0x11)),
        )
        .unwrap();

    assert_eq!(
        select_local_route_slot(100, 0, config.bindings()).map(std::num::NonZeroU16::get),
        Some(102)
    );
}

#[test]
fn public_start_rejects_replacement_and_releases_identity_on_shutdown() {
    let _guard = crate::runtime_test_guard();
    let dir = tempfile::tempdir().unwrap();
    let key = dir.path().join("node.key");
    let other = dir.path().join("other.key");
    let signer = NodeSigner::load_or_create(&key).unwrap();
    assert_no_public_node();
    assert_eq!(start_config(&[BIND], key.to_str().unwrap(), "", &[]), 0);
    let active = with_current_node_read(|current| *current);
    assert_ne!(active, 0);
    assert_eq!(
        start_config(&[BIND], other.to_str().unwrap(), "", &[]),
        NodeFailure::AlreadyRunning as i32
    );
    assert!(
        !other.exists(),
        "refuse a second start before creating keys"
    );
    with_current_node_read(|current| assert_eq!(*current, active));
    assert_eq!(
        identity_key(),
        crate::peer_binding::hex_lower(signer.public().as_bytes())
    );
    let mut out = HewNodeId::default();
    // SAFETY: out remains writable for the call.
    assert_eq!(unsafe { hew_node_api_id(&raw mut out) }, 0);
    assert_eq!(out, HewNodeId::from(signer.node_id()));
    // SAFETY: this test owns the public node.
    assert_eq!(unsafe { hew_node_api_shutdown() }, 0);
    assert_no_public_node();
}

#[test]
fn public_lifecycle_cannot_displace_or_free_a_low_level_node() {
    let _guard = crate::runtime_test_guard();
    let (node, port) = start_tcp_test_listener_node(41);
    let dir = tempfile::tempdir().unwrap();
    let key = dir.path().join("other.key");
    assert_eq!(
        start_config(&[BIND], key.to_str().unwrap(), "", &[]),
        NodeFailure::AlreadyRunning as i32
    );
    assert!(identity_key().is_empty());
    // SAFETY: the installed runtime owns a slot, but the test owns this node.
    assert_eq!(unsafe { hew_node_api_shutdown() }, -1);
    with_current_node_read(|current| assert_eq!(*current, node.as_ptr() as usize));
    // SAFETY: the low-level node and its listener still belong to this test.
    let bound =
        unsafe { crate::transport::hew_transport_tcp_bound_port((*node.as_ptr()).transport) };
    assert_eq!(bound, Some(port));
}

#[test]
fn concurrent_start_config_keeps_transactions_atomic() {
    let _guard = crate::runtime_test_guard();
    let dir = tempfile::tempdir().unwrap();
    let keys = [dir.path().join("a.key"), dir.path().join("b.key")];
    let barrier = Arc::new(std::sync::Barrier::new(3));
    let starts = keys.clone().map(|key| {
        let barrier = barrier.clone();
        std::thread::spawn(move || {
            barrier.wait();
            start_config(&[BIND], key.to_str().unwrap(), "", &[])
        })
    });
    barrier.wait();
    let results = starts.map(|start| start.join().expect("start thread must not panic"));
    let winner = results
        .iter()
        .position(|&rc| rc == 0)
        .expect("one start succeeds");
    assert_eq!(results[1 - winner], NodeFailure::AlreadyRunning as i32);
    assert!(!keys[1 - winner].exists());
    assert!(keys[winner].exists());
    let signer = NodeSigner::load_or_create(&keys[winner]).unwrap();
    assert_eq!(
        identity_key(),
        crate::peer_binding::hex_lower(signer.public().as_bytes())
    );
    // SAFETY: the winning transaction owns this node.
    assert_eq!(unsafe { hew_node_api_shutdown() }, 0);
    assert_no_public_node();
}

#[test]
fn invalid_identity_or_enrolment_never_publishes_a_node() {
    let _guard = crate::runtime_test_guard();
    let dir = tempfile::tempdir().unwrap();
    let bad = dir.path().join("corrupt.key");
    std::fs::write(&bad, b"corrupt").unwrap();
    let key = dir.path().join("node.key");
    let other = dir.path().join("other.key");
    let authority = dir.path().join("authority.key");
    let enrolment = dir.path().join("node.enrolment");
    crate::cluster_admission::authority_identity(&authority).unwrap();
    let signer = NodeSigner::load_or_create(&key).unwrap();
    let bundle = crate::cluster_admission::issue(&authority, &signer.public()).unwrap();
    crate::cluster_admission::write_bundle(&enrolment, &bundle).unwrap();
    let enrolment = enrolment.to_str().unwrap();
    let key = key.to_str().unwrap();
    for (identity, cluster) in [
        ("", ""),
        (":ephemeral:", ""),
        (":ephemeral:", enrolment),
        (":ephemeral:", "spiffe:relative.json"),
        ("bad\0name", ""),
        (bad.to_str().unwrap(), ""),
        (key, bad.to_str().unwrap()),
        (other.to_str().unwrap(), enrolment),
    ] {
        assert_eq!(
            start_config(&[BIND], identity, cluster, &[]),
            NodeFailure::Key as i32
        );
        if identity == bad.to_str().unwrap() {
            let error = crate::hew_last_error();
            assert!(!error.is_null());
            // SAFETY: the thread-local error remains live until the next status.
            let message = unsafe { CStr::from_ptr(error) }.to_str().unwrap();
            assert!(message.starts_with("Node.start: cannot load node identity"));
        }
        assert_no_public_node();
    }
    // A failed attempt cannot leave stale policy or consume the valid lease.
    assert_eq!(start_config(&[BIND], key, enrolment, &[]), 0);
    with_current_node_snapshot(|node| {
        let auth = &node.unwrap().auth;
        assert_eq!(auth.admission().unwrap().signer(), &signer.public());
        assert_eq!(auth.session_incarnation(), Some(1));
    });
    // SAFETY: this test owns the public node.
    assert_eq!(unsafe { hew_node_api_shutdown() }, 0);
}

#[test]
fn identity_load_failure_returns_key_error_without_stderr_child() {
    if std::env::var_os("HEW_TEST_IDENTITY_LOAD_SILENT").is_none() {
        return;
    }
    let _guard = crate::runtime_test_guard();
    let dir = tempfile::tempdir().unwrap();
    let bad = dir.path().join("corrupt.key");
    std::fs::write(&bad, b"corrupt").unwrap();
    let key = dir.path().join("node.key");
    let _signer = NodeSigner::load_or_create(&key).unwrap();

    assert_eq!(
        start_config(&[BIND], bad.to_str().unwrap(), "", &[]),
        NodeFailure::Key as i32
    );
    let error = crate::hew_last_error();
    assert!(!error.is_null());
    // SAFETY: thread-local error remains live until the next status update.
    let message = unsafe { CStr::from_ptr(error) }.to_str().unwrap();
    assert!(message.starts_with("Node.start: cannot load node identity"));
    assert_no_public_node();

    assert_eq!(
        start_config(&[BIND], key.to_str().unwrap(), bad.to_str().unwrap(), &[]),
        NodeFailure::Key as i32
    );
    let error = crate::hew_last_error();
    assert!(!error.is_null());
    // SAFETY: thread-local error remains live until the next status update.
    let message = unsafe { CStr::from_ptr(error) }.to_str().unwrap();
    assert!(message.starts_with("Node.start: cannot load cluster enrolment"));
    assert_no_public_node();
}

#[test]
fn identity_load_failure_returns_key_error_without_stderr() {
    let output = std::process::Command::new(std::env::current_exe().unwrap())
        .arg("--exact")
        .arg("hew_node::tests::api::identity_load_failure_returns_key_error_without_stderr_child")
        .arg("--nocapture")
        .env("HEW_TEST_IDENTITY_LOAD_SILENT", "1")
        .output()
        .expect("spawn identity load failure child");
    assert!(
        output.status.success(),
        "child failed: stdout={} stderr={}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    assert!(
        output.stderr.is_empty(),
        "Node.start identity failure must not write to stderr, got: {}",
        String::from_utf8_lossy(&output.stderr)
    );
}

#[test]
fn invalid_transport_or_seed_fails_before_key_creation() {
    let _guard = crate::runtime_test_guard();
    let dir = tempfile::tempdir().unwrap();
    let key = dir.path().join("node.key");
    for (bind, seeds) in [
        ("http://127.0.0.1:0", &[][..]),
        ("127.0.0.1:0", &[][..]),
        ("hew://production/orders", &[][..]),
        (BIND, &["bad-address"][..]),
        (BIND, &["localhost:7000"][..]),
        (BIND, &["tcp://1@127.0.0.1:7000"][..]),
        (BIND, &[""][..]),
        (BIND, &["tcp://127.0.0.1:1\0"][..]),
        (BIND, &["tcp://127.0.0.1:0"][..]),
    ] {
        assert_eq!(
            start_config(&[bind], key.to_str().unwrap(), "", seeds),
            NodeFailure::Config as i32
        );
        assert!(!key.exists());
        assert_no_public_node();
    }
}

#[test]
fn local_listener_failure_rolls_back_the_network_listener_and_preserves_the_file() {
    let _guard = crate::runtime_test_guard();
    let directory = tempfile::tempdir().unwrap();
    let socket = directory.path().join("node.sock");
    let local = unix_uri(&socket);
    let key = directory.path().join("signer");
    let key = key.to_str().unwrap();
    let bind = format!(
        "tcp://127.0.0.1:{}",
        hew_testutil::port::reserve_loopback_port()
    );
    for listen in [
        &["unix://relative"][..],
        &[local.as_str(), local.as_str()][..],
        &[BIND, "relative"][..],
        &[BIND, "unix:/run/node.sock"][..],
    ] {
        assert_eq!(
            start_config(listen, key, "", &[]),
            NodeFailure::Config as i32
        );
        assert!(!std::path::Path::new(key).exists());
        assert_no_public_node();
    }
    let other = directory.path().join("other.sock");
    let other_uri = unix_uri(&other);
    std::fs::write(&socket, b"occupied").unwrap();
    let listeners = [bind.as_str(), other_uri.as_str(), local.as_str()];
    assert_eq!(
        start_config(&listeners, key, "", &[]),
        NodeFailure::BindFailed as i32
    );
    assert_no_public_node();
    assert!(other.symlink_metadata().is_err());
    assert_eq!(std::fs::read(&socket).unwrap(), b"occupied");
    std::fs::remove_file(&socket).unwrap();
    assert_eq!(start_config(&listeners, key, "", &[]), 0);
    assert!(socket.symlink_metadata().is_ok());
    assert!(other.symlink_metadata().is_ok());
    // SAFETY: this test owns the public node.
    assert_eq!(unsafe { hew_node_api_shutdown() }, 0);
    assert!(socket.symlink_metadata().is_err());
    assert!(other.symlink_metadata().is_err());
    assert_eq!(start_config(&[&local], key, "", &[]), 0);
    // SAFETY: this test owns the restarted node.
    assert_eq!(unsafe { hew_node_api_shutdown() }, 0);
}

/// The first local and network dials both allocate slot zero on their own
/// transport. They must stay independently routable in the shared manager.
#[test]
fn mixed_node_dials_distinct_peers_over_both_carriers() {
    let _guard = crate::runtime_test_guard();
    let dir = tempfile::tempdir().unwrap();
    let local_addr = CString::new(unix_uri(&dir.path().join("p.sock"))).unwrap();
    let bind = CString::new("127.0.0.1:0").unwrap();
    let key = |slot| {
        let path = dir.path().join(format!("{slot}.key"));
        (NodeSigner::load_or_create(&path).unwrap(), path)
    };
    let (local_key, local_path) = key(1);
    let (network_key, network_path) = key(2);
    let (mixed_key, mixed_path) = key(3);
    let mixed_pin = mixed_key.public();
    let mut mixed_config = signed_node_config(3, mixed_key, &mixed_path);
    mixed_config
        .pin_peer(1, PeerCredential::Signer(local_key.public()))
        .unwrap();
    mixed_config
        .pin_peer(2, PeerCredential::Signer(network_key.public()))
        .unwrap();
    let mut local_config = signed_node_config(1, local_key, &local_path);
    local_config.transport = Some(PeerTransport::Unix);
    local_config
        .pin_peer(3, PeerCredential::Signer(mixed_pin.clone()))
        .unwrap();
    let (network, port) = start_tcp_node_pinning(2, network_key, &network_path, &[(3, mixed_pin)]);
    let network_addr = CString::new(format!("tcp://127.0.0.1:{port}")).unwrap();
    // SAFETY: each node owns its allocation through all dials and publication
    // checks. The two new nodes are exclusively owned during configuration.
    unsafe {
        let local = TestNode::new(1, &local_addr);
        let mixed = TestNode::new(3, &bind);
        for (node, config) in [(&local, local_config), (&mixed, mixed_config)] {
            assert_eq!(
                hew_node_set_auth_snapshot(node.as_ptr(), config.snapshot_for_start().unwrap()),
                0
            );
        }
        assert_eq!(hew_node_start(local.as_ptr()), 0);
        let listeners = [
            (PeerTransport::Tcp, bind.clone()),
            (
                PeerTransport::Unix,
                CString::new(dir.path().join("m.sock").to_str().unwrap()).unwrap(),
            ),
        ];
        assert_eq!(
            start_node(
                mixed.as_ptr(),
                Some((&listeners, crate::endpoints::allowed()))
            ),
            0
        );
        connect_with_retry(mixed.as_ptr(), &local_addr);
        connect_with_retry(mixed.as_ptr(), &network_addr);
        wait_for_handshake(mixed.as_ptr(), local.as_ptr());
        wait_for_handshake(mixed.as_ptr(), network.as_ptr());
        assert_eq!(connection::hew_connmgr_count((*mixed.as_ptr()).conn_mgr), 2);
    }
}

#[test]
fn failed_bind_releases_the_session_for_a_fresh_start() {
    let _guard = crate::runtime_test_guard();
    let dir = tempfile::tempdir().unwrap();
    let key = dir.path().join("node.key");
    let key = key.to_str().unwrap();
    let occupied = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
    let bind = format!("tcp://{}", occupied.local_addr().unwrap());
    assert_eq!(
        start_config(&[&bind], key, "", &[]),
        NodeFailure::BindFailed as i32
    );
    let detail = take_node_last_error();
    assert!(crate::hew_last_error().is_null());
    assert!(
        detail.contains("failed to bind tcp listener")
            && detail.contains(&occupied.local_addr().unwrap().to_string()),
        "expected bind failure detail, got {detail:?}"
    );
    assert!(
        take_node_last_error().is_empty(),
        "hew_node_last_error must clear after reading"
    );
    assert_no_public_node();
    assert_eq!(start_config(&[BIND], key, "", &[]), 0);
    with_current_node_snapshot(|node| {
        assert_eq!(node.unwrap().auth.session_incarnation(), Some(2));
    });
    // SAFETY: the successful retry owns this node.
    assert_eq!(unsafe { hew_node_api_shutdown() }, 0);
}

#[cfg(not(feature = "quic"))]
#[test]
fn unsupported_quic_never_falls_back_to_tcp() {
    let _guard = crate::runtime_test_guard();
    let dir = tempfile::tempdir().unwrap();
    let key = dir.path().join("node.key");
    assert_eq!(
        start_config(&["quic://127.0.0.1:0"], key.to_str().unwrap(), "", &[]),
        NodeFailure::TransportUnavailable as i32
    );
    assert!(!key.exists());
    assert_no_public_node();

    let bind = CString::new("127.0.0.1:0").unwrap();
    // SAFETY: the address remains live throughout allocation.
    let node = unsafe { TestNode::new(41, &bind) };
    let mut config = crate::peer_binding::PeerAuthConfig::default();
    config.transport = Some(PeerTransport::QuicMesh);
    // SAFETY: the test owns this stopped node and its transport slot.
    unsafe {
        assert_eq!(
            hew_node_set_auth_snapshot(node.as_ptr(), config.snapshot()),
            0
        );
        assert_eq!(hew_node_start(node.as_ptr()), -1);
        assert!((*node.as_ptr()).transport.is_null());
    }
    assert_no_public_node();
}

#[test]
fn concurrent_api_shutdown_claims_current_node_once() {
    let _guard = crate::runtime_test_guard();
    let dir = tempfile::tempdir().unwrap();
    let key = dir.path().join("node.key");
    assert_eq!(start_config(&[BIND], key.to_str().unwrap(), "", &[]), 0);

    let barrier = std::sync::Arc::new(std::sync::Barrier::new(3));
    let handles: Vec<_> = (0..2)
        .map(|_| {
            let barrier = barrier.clone();
            std::thread::spawn(move || {
                barrier.wait();
                // SAFETY: the API owns the current node pointer installed above.
                unsafe { hew_node_api_shutdown() }
            })
        })
        .collect();

    barrier.wait();
    let results: Vec<_> = handles
        .into_iter()
        .map(|handle| handle.join().expect("shutdown thread should not panic"))
        .collect();

    assert_eq!(
        results.iter().filter(|&&rc| rc == 0).count(),
        1,
        "exactly one shutdown caller must claim ownership"
    );
    assert_eq!(
        results.iter().filter(|&&rc| rc == -1).count(),
        1,
        "the losing shutdown caller must observe that no node remains"
    );
    with_current_node_read(|current| {
        assert_eq!(*current, 0);
    });
}

/// Switching carrier preserves the enrolled signer and advances its session.
#[cfg(feature = "quic")]
#[test]
fn transport_change_keeps_node_identity_and_advances_session() {
    let _guard = crate::runtime_test_guard();
    let dir = tempfile::tempdir().unwrap();
    let key = dir.path().join("node.key");
    let key = key.to_str().unwrap();
    let original = std::env::var_os("HEW_TRANSPORT");
    let start = |uri: &str, transport| {
        assert_eq!(start_config(&[uri], key, "", &[]), 0);
        assert_eq!(std::env::var_os("HEW_TRANSPORT"), original);
        let (tls, session) = with_current_node_snapshot(|node| {
            let node = node.unwrap();
            // SAFETY: the active-node read guard pins the live transport.
            unsafe {
                let child = listeners::carrier(node.transport, 0).0;
                assert_eq!(
                    crate::transport::hew_transport_is_tcp(child),
                    transport == PeerTransport::Tcp
                );
                assert_eq!(
                    crate::quic_mesh::hew_transport_is_quic_mesh(child),
                    transport == PeerTransport::QuicMesh
                );
            }
            (
                node.auth.mesh_identity().unwrap().spki().to_vec(),
                node.auth.session_incarnation().unwrap(),
            )
        });
        let public = identity_key();
        // SAFETY: this test owns the public node.
        assert_eq!(unsafe { hew_node_api_shutdown() }, 0);
        (public, tls, session)
    };
    let tcp = start(BIND, PeerTransport::Tcp);
    let mesh = start("quic://127.0.0.1:0", PeerTransport::QuicMesh);
    assert_eq!(mesh.0, tcp.0);
    assert_ne!(mesh.1, tcp.1);
    assert_eq!(mesh.2, tcp.2 + 1);
}

/// Each driver can return its first slot at once. The node keeps those
/// connections distinct while the diallers have no accept path at all.
#[cfg(feature = "quic")]
#[test]
fn dial_only_nodes_reach_one_three_transport_listener() {
    let _guard = crate::runtime_test_guard();
    crate::endpoints::register_all();
    let dir = tempfile::tempdir().unwrap();
    let make = |slot| {
        let path = dir.path().join(format!("{slot}.key"));
        signed_node_config(slot, NodeSigner::load_or_create(&path).unwrap(), &path)
    };
    let mut server_config = make(4);
    let server_pin = server_config.signer.as_ref().unwrap().public();
    let client_configs = [1, 2, 3].map(|slot| {
        let mut config = make(slot);
        server_config
            .pin_peer(
                slot,
                PeerCredential::Signer(config.signer.as_ref().unwrap().public()),
            )
            .unwrap();
        config
            .pin_peer(4, PeerCredential::Signer(server_pin.clone()))
            .unwrap();
        config
    });
    let path = dir.path().join("s.sock");
    let raw = CString::new("127.0.0.1:0").unwrap();
    let addresses = [
        (
            PeerTransport::Unix,
            CString::new(path.to_str().unwrap()).unwrap(),
        ),
        (PeerTransport::Tcp, raw.clone()),
        (PeerTransport::QuicMesh, raw.clone()),
    ];
    let all = crate::endpoints::allowed();
    let mut clients = Vec::new();
    // SAFETY: TestNode owns every node and pins the listener through admission.
    // Each auth snapshot is installed only on a fresh, unpublished allocation.
    unsafe {
        let server = TestNode::new(4, &raw);
        assert_eq!(
            hew_node_set_auth_snapshot(
                server.as_ptr(),
                server_config.snapshot_for_start().unwrap()
            ),
            0
        );
        assert_eq!(start_node(server.as_ptr(), Some((&addresses, all))), 0);
        let transport = (*server.as_ptr()).transport;
        let tcp = hew_dist_bound_port();
        assert!(tcp > 0);
        let mesh = listeners::carrier(
            transport,
            2 * i32::try_from(crate::transport::MAX_CONNS).unwrap(),
        )
        .0;
        let quic = crate::quic_mesh::hew_transport_quic_mesh_bound_port(mesh).unwrap();
        let targets = [
            unix_uri(&path),
            format!("tcp://127.0.0.1:{tcp}"),
            format!("quic://127.0.0.1:{quic}"),
        ];
        for ((slot, config), uri) in [1, 2, 3].into_iter().zip(client_configs).zip(targets) {
            let client = TestNode::new(slot, &CString::default());
            let ptr = client.as_ptr();
            (*ptr).api_owned = true;
            assert_eq!(
                hew_node_set_auth_snapshot(ptr, config.snapshot_for_start().unwrap()),
                0
            );
            let (kind, _) = crate::endpoints::parse(&uri, false).unwrap();
            assert_eq!(start_node(ptr, Some((&[], crate::endpoints::bit(kind)))), 0);
            assert!((*ptr).accept_thread.lock_or_recover().is_none());
            assert_eq!(
                hew_node_connect(ptr, c"127.0.0.1:9".as_ptr()),
                NodeFailure::Config as i32
            );
            if kind != PeerTransport::Tcp {
                assert_eq!(
                    hew_node_connect(ptr, c"tcp://127.0.0.1:9".as_ptr()),
                    NodeFailure::TransportUnavailable as i32
                );
            }
            connect_with_retry(ptr, &CString::new(uri).unwrap());
            wait_for_handshake(ptr, server.as_ptr());
            assert!(listeners::first_ip((*ptr).transport).is_null());
            clients.push(client);
        }
        assert_eq!(
            connection::hew_connmgr_count((*server.as_ptr()).conn_mgr),
            3
        );
        drop(clients);
    }
    assert!(path.symlink_metadata().is_err());
}

#[test]
fn node_error_detail_channel_returns_and_clears_typed_messages() {
    let _guard = crate::runtime_test_guard();
    let _ = take_node_last_error();
    assert!(take_node_last_error().is_empty());

    let target = string_from_str("tcp://127.0.0.1:9");
    // SAFETY: target is a valid borrowed managed string for the call.
    let rc = unsafe { hew_node_api_connect_string(target) };
    // SAFETY: release the test-owned managed string.
    unsafe { crate::string::hew_string_drop(target) };
    assert_eq!(rc, NodeFailure::NotRunning as i32);
    let detail = take_node_last_error();
    assert!(crate::hew_last_error().is_null());
    assert!(
        detail.contains("no active node"),
        "expected NotRunning detail, got {detail:?}"
    );
    assert!(
        take_node_last_error().is_empty(),
        "hew_node_last_error must clear after reading"
    );
}
