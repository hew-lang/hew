//! Test the same workload identity on distinct runtime instances. Only the
//! local agent's revision feed is injected. Both endpoints use the production
//! TLS, node-signature, incarnation and route publication paths.

use super::{authority, fixture, issue, Workload, LOCAL, PEER};
use crate::connection;
use crate::hew_node::{
    hew_node_connect, hew_node_free, hew_node_new, hew_node_set_auth_snapshot, hew_node_start,
    HewNode,
};
use crate::node_identity::NodeId;
use crate::node_signer::NodeSigner;
use crate::peer_binding::{ClaimState, PeerAuthConfig, TransportSelection};
use std::ffi::CString;
use std::num::NonZeroU16;
use std::sync::Arc;
use std::time::{Duration, Instant};

struct Node {
    ptr: *mut HewNode,
    identity: NodeId,
    address: CString,
    _directory: Option<tempfile::TempDir>,
}

impl Node {
    fn start(slot: u16, workload: Workload, transport: TransportSelection) -> Self {
        let signer = Arc::new(NodeSigner::ephemeral().unwrap());
        let identity = signer.node_id();
        let mut config = PeerAuthConfig::default();
        config.local_route_slot = NonZeroU16::new(slot);
        config.node_identity = Some(identity);
        config.transport = Some(transport);
        config.signer = Some(signer);
        config.workload = Some(Arc::new(workload));
        config.validate_public().unwrap();
        let snapshot = config.snapshot_for_start().unwrap();
        let directory =
            (transport == TransportSelection::Unix).then(|| tempfile::tempdir().unwrap());
        let bind = directory.as_ref().map_or_else(
            || c"127.0.0.1:0".to_owned(),
            |dir| CString::new(format!("unix:{}", dir.path().join("n.sock").display())).unwrap(),
        );
        // SAFETY: hew_node_new copies the live NUL-terminated bind address.
        let ptr = unsafe { hew_node_new(slot, bind.as_ptr()) };
        assert!(!ptr.is_null());
        let mut node = Self {
            ptr,
            identity,
            address: bind,
            _directory: directory,
        };
        // SAFETY: this node is freshly allocated, stopped, and exclusively owned.
        unsafe {
            assert_eq!(hew_node_set_auth_snapshot(ptr, snapshot), 0);
            assert_eq!(
                hew_node_start(ptr),
                0,
                "{:?}",
                crate::stream_error::take_last_error()
            );
            let handle = (*ptr).transport;
            let port = match transport {
                TransportSelection::Unix => return node,
                TransportSelection::Tcp => crate::transport::hew_transport_tcp_bound_port(handle),
                #[cfg(feature = "quic")]
                TransportSelection::QuicMesh => {
                    crate::quic_mesh::hew_transport_quic_mesh_bound_port(handle)
                }
                #[cfg(not(feature = "quic"))]
                TransportSelection::QuicMesh => unreachable!("test requires QUIC"),
            }
            .unwrap();
            node.address = CString::new(format!("127.0.0.1:{port}")).unwrap();
        }
        node
    }

    fn dial(&self, peer: &Self) -> i32 {
        // SAFETY: both nodes remain started through the dial and the address
        // is a live NUL-terminated string for its duration.
        unsafe { hew_node_connect(self.ptr, peer.address.as_ptr()) }
    }

    fn published(&self, peer: &Self) -> bool {
        // SAFETY: the running node owns the manager until this wrapper drops.
        let manager = unsafe { &*(*self.ptr).conn_mgr };
        let view = connection::peer_connection_view(manager, peer.identity);
        view.installed == 1 && matches!(view.owner, Some((ClaimState::Published, _)))
    }
}

impl Drop for Node {
    fn drop(&mut self) {
        // SAFETY: the wrapper owns this allocation exclusively.
        unsafe { hew_node_free(self.ptr) };
    }
}

fn exercise(transport: TransportSelection) {
    let _guard = crate::runtime_test_guard();
    let ca = authority();
    let (a, source_a) = fixture(LOCAL, LOCAL, &issue(&ca, LOCAL, 1));
    let (b, _source_b) = fixture(LOCAL, LOCAL, &issue(&ca, LOCAL, 2));
    let (c, _source_c) = fixture(PEER, LOCAL, &issue(&ca, PEER, 3));
    let first = Node::start(51, a, transport);
    let second = Node::start(52, b, transport);
    let denied = Node::start(53, c, transport);
    assert_ne!(first.identity, second.identity);
    assert_eq!(
        first.dial(&second),
        0,
        "{:?}",
        crate::stream_error::take_last_error()
    );
    let until = Instant::now() + Duration::from_secs(5);
    while !first.published(&second) || !second.published(&first) {
        assert!(
            Instant::now() < until,
            "both node identities must be routable"
        );
        std::thread::sleep(Duration::from_millis(10));
    }

    // The signer and chain are valid. Only the workload ID is excluded.
    assert_ne!(first.dial(&denied), 0);
    assert_ne!(denied.dial(&second), 0);
    assert!(!first.published(&denied));
    assert!(!second.published(&denied));
    assert!(first.published(&second) && second.published(&first));

    // Withdraw an idle node. Both readers must wake without another frame.
    super::stream::publish(&source_a, None);
    let until = Instant::now() + Duration::from_secs(5);
    while first.published(&second) || second.published(&first) {
        assert!(
            Instant::now() < until,
            "withdrawal must close idle connections"
        );
        std::thread::sleep(Duration::from_millis(10));
    }
    assert_ne!(first.dial(&second), 0);

    // A fresh credential for the same workload preserves the signing identity.
    let id = super::workload_id(LOCAL).unwrap();
    let renewal = super::Material::new(&id, &issue(&ca, LOCAL, 4)).unwrap();
    super::stream::publish(&source_a, Some(renewal));
    assert_eq!(
        first.dial(&second),
        0,
        "{:?}",
        crate::stream_error::take_last_error()
    );
    let until = Instant::now() + Duration::from_secs(5);
    while !first.published(&second) || !second.published(&first) {
        assert!(
            Instant::now() < until,
            "reconnect must publish the original signer"
        );
        std::thread::sleep(Duration::from_millis(10));
    }
}

#[test]
fn unix_admits_distinct_instances_of_one_workload() {
    exercise(TransportSelection::Unix);
}

#[test]
fn tcp_admits_distinct_instances_of_one_workload() {
    exercise(TransportSelection::Tcp);
}

#[cfg(feature = "quic")]
#[test]
fn quic_admits_distinct_instances_of_one_workload() {
    exercise(TransportSelection::QuicMesh);
}
