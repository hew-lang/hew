//! Public node configuration, ownership and identity.

use super::*;
use crate::node_identity::HewNodeId;
use crate::node_signer::NodeSigner;
use hew_cabi::node::NodeFailure;
use hew_cabi::string::string_from_str;

const BIND: &str = "127.0.0.1:0";

fn start_config(bind: &str, transport: u8, key: &str, cluster: &str, seeds: &[&str]) -> i32 {
    start_with_local(bind, transport, key, cluster, seeds, "")
}

fn start_with_local(
    bind: &str,
    transport: u8,
    key: &str,
    cluster: &str,
    seeds: &[&str],
    local: &str,
) -> i32 {
    // SAFETY: this fresh string vector moves into the consumed configuration.
    let targets = unsafe { crate::vec::hew_vec_new_str() };
    for seed in seeds {
        let text = string_from_str(seed);
        // SAFETY: push retains an independent owner for the vector.
        unsafe {
            crate::vec::hew_vec_push_str(targets, text);
            crate::string::hew_string_drop(text);
        }
    }
    let config = HewNodeConfig {
        bind: string_from_str(bind),
        transport,
        key: string_from_str(key),
        cluster: string_from_str(cluster),
        seeds: targets,
        local: string_from_str(local),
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
        .pin_peer(100, PeerCredential::Signer([0x10; 32]))
        .unwrap();
    config
        .pin_peer(101, PeerCredential::Signer([0x11; 32]))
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
    assert_eq!(start_config(BIND, 0, key.to_str().unwrap(), "", &[]), 0);
    let active = with_current_node_read(|current| *current);
    assert_ne!(active, 0);
    assert_eq!(
        start_config(BIND, 0, other.to_str().unwrap(), "", &[]),
        NodeFailure::Refused as i32
    );
    assert!(
        !other.exists(),
        "refuse a second start before creating keys"
    );
    with_current_node_read(|current| assert_eq!(*current, active));
    assert_eq!(
        identity_key(),
        crate::peer_binding::hex_lower(&signer.public())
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
        start_config(BIND, 0, key.to_str().unwrap(), "", &[]),
        NodeFailure::Refused as i32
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
            start_config(BIND, 0, key.to_str().unwrap(), "", &[])
        })
    });
    barrier.wait();
    let results = starts.map(|start| start.join().expect("start thread must not panic"));
    let winner = results
        .iter()
        .position(|&rc| rc == 0)
        .expect("one start succeeds");
    assert_eq!(results[1 - winner], NodeFailure::Refused as i32);
    assert!(!keys[1 - winner].exists());
    assert!(keys[winner].exists());
    let signer = NodeSigner::load_or_create(&keys[winner]).unwrap();
    assert_eq!(
        identity_key(),
        crate::peer_binding::hex_lower(&signer.public())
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
            start_config(BIND, 0, identity, cluster, &[]),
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
    assert_eq!(start_config(BIND, 0, key, enrolment, &[]), 0);
    with_current_node_snapshot(|node| {
        let auth = &node.unwrap().auth;
        assert_eq!(auth.admission().unwrap().signer(), &signer.public());
        assert_eq!(auth.session_incarnation(), Some(1));
    });
    // SAFETY: this test owns the public node.
    assert_eq!(unsafe { hew_node_api_shutdown() }, 0);
}

#[test]
fn invalid_transport_or_seed_fails_before_key_creation() {
    let _guard = crate::runtime_test_guard();
    let dir = tempfile::tempdir().unwrap();
    let key = dir.path().join("node.key");
    for (transport, seeds) in [
        (u8::MAX, &[][..]),
        (0, &["bad-address"][..]),
        (0, &["localhost:7000"][..]),
        (0, &["1@127.0.0.1:7000"][..]),
        (0, &[""][..]),
        (0, &["127.0.0.1:1\0"][..]),
    ] {
        assert_eq!(
            start_config(BIND, transport, key.to_str().unwrap(), "", seeds),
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
    let local = socket.to_str().unwrap();
    let key = directory.path().join("signer");
    let key = key.to_str().unwrap();
    let listener = std::net::TcpListener::bind(BIND).unwrap();
    let bind = listener.local_addr().unwrap().to_string();
    drop(listener);
    for (addr, tag, second, seeds) in [
        ("relative", 2, "", &[][..]),
        (local, 2, local, &[][..]),
        (local, 2, "", &[BIND][..]),
        (BIND, 0, "relative", &[][..]),
        (BIND, 0, "", &["unix:/run/node.sock"][..]),
    ] {
        assert_eq!(
            start_with_local(addr, tag, key, "", seeds, second),
            NodeFailure::Config as i32
        );
        assert!(!std::path::Path::new(key).exists());
        assert_no_public_node();
    }
    std::fs::write(&socket, b"occupied").unwrap();
    assert_ne!(start_with_local(&bind, 0, key, "", &[], local), 0);
    assert_no_public_node();
    assert_eq!(std::fs::read(&socket).unwrap(), b"occupied");
    std::fs::remove_file(&socket).unwrap();
    assert_eq!(start_with_local(&bind, 0, key, "", &[], local), 0);
    assert!(socket.symlink_metadata().is_ok());
    // SAFETY: this test owns the public node.
    assert_eq!(unsafe { hew_node_api_shutdown() }, 0);
    assert!(socket.symlink_metadata().is_err());
    assert_eq!(start_config(local, 2, key, "", &[]), 0);
    // SAFETY: this test owns the restarted node.
    assert_eq!(unsafe { hew_node_api_shutdown() }, 0);
}

/// The first local and network dials both allocate slot zero on their own
/// transport. They must stay independently routable in the shared manager.
#[test]
fn mixed_node_dials_distinct_peers_over_both_carriers() {
    let _guard = crate::runtime_test_guard();
    let dir = tempfile::tempdir().unwrap();
    let local_addr = CString::new(format!("unix:{}", dir.path().join("p.sock").display())).unwrap();
    let bind = CString::new(BIND).unwrap();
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
        .pin_peer(3, PeerCredential::Signer(mixed_pin))
        .unwrap();
    let (network, port) = start_tcp_node_pinning(2, network_key, &network_path, &[(3, mixed_pin)]);
    let network_addr = CString::new(format!("127.0.0.1:{port}")).unwrap();
    // SAFETY: each node owns its allocation through all dials and publication
    // checks. The two new nodes are exclusively owned during configuration.
    unsafe {
        let local = TestNode::new(1, &local_addr);
        let mixed = TestNode::new(3, &bind);
        (*mixed.as_ptr()).local_listener =
            Some(CString::new(dir.path().join("m.sock").to_str().unwrap()).unwrap());
        for (node, config) in [(&local, local_config), (&mixed, mixed_config)] {
            assert_eq!(
                hew_node_set_auth_snapshot(node.as_ptr(), config.snapshot_for_start().unwrap()),
                0
            );
            assert_eq!(hew_node_start(node.as_ptr()), 0);
        }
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
    let occupied = std::net::TcpListener::bind(BIND).unwrap();
    let bind = occupied.local_addr().unwrap().to_string();
    assert_ne!(start_config(&bind, 0, key, "", &[]), 0);
    assert_no_public_node();
    assert_eq!(start_config(BIND, 0, key, "", &[BIND]), 0);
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
        start_config(BIND, 1, key.to_str().unwrap(), "", &[]),
        NodeFailure::Config as i32
    );
    assert!(!key.exists());
    assert_no_public_node();

    let bind = CString::new(BIND).unwrap();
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
    assert_eq!(start_config(BIND, 0, key.to_str().unwrap(), "", &[]), 0);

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
    let start = |tag, transport| {
        assert_eq!(start_config(BIND, tag, key, "", &[]), 0);
        assert_eq!(std::env::var_os("HEW_TRANSPORT"), original);
        let (tls, session) = with_current_node_snapshot(|node| {
            let node = node.unwrap();
            assert_eq!(node.auth.transport(), transport);
            // SAFETY: the active-node read guard pins the live transport.
            unsafe {
                assert_eq!(
                    crate::transport::hew_transport_is_tcp(node.transport),
                    transport == PeerTransport::Tcp
                );
                assert_eq!(
                    crate::quic_mesh::hew_transport_is_quic_mesh(node.transport),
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
    let tcp = start(0, PeerTransport::Tcp);
    let mesh = start(1, PeerTransport::QuicMesh);
    assert_eq!(mesh.0, tcp.0);
    assert_ne!(mesh.1, tcp.1);
    assert_eq!(mesh.2, tcp.2 + 1);
}
