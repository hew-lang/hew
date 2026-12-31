//! Handshake encoding and compatibility tests.

use super::*;

#[test]
fn null_mgr_safety() {
    // All operations on null manager should return gracefully.
    // SAFETY: testing null safety.
    unsafe {
        let null_mgr: *mut HewConnMgr = std::ptr::null_mut();
        assert_eq!(hew_connmgr_count(null_mgr), -1);
        assert_eq!(hew_connmgr_last_activity(null_mgr, 0), 0);
        assert_eq!(hew_connmgr_conn_state(null_mgr, 0), CONN_STATE_CLOSED);
        hew_connmgr_free(null_mgr); // should not crash
    }
}

#[test]
fn mgr_null_transport_rejected() {
    // SAFETY: testing null transport rejection.
    unsafe {
        let mgr = hew_connmgr_new(
            std::ptr::null_mut(),
            None,
            std::ptr::null_mut(),
            std::ptr::null_mut(),
            0,
        );
        assert!(mgr.is_null());
    }
}

#[test]
fn handshake_round_trip() {
    let hs = HewHandshake {
        protocol_version: u16::from(crate::envelope::WIRE_VERSION),
        schema_hash: 0x1234_5678,
        feature_flags: HEW_FEATURE_SUPPORTS_GOSSIP,
        node_id: test_node_identity(42),
        session_incarnation: 7,
        signer: vec![7; hew_signature::PUBLIC_KEY_LEN],
        proof: vec![3; hew_signature::SIGNATURE_LEN],
        enrollment: vec![1, 2, 3],
    };
    let encoded = hs.serialize();
    let decoded = HewHandshake::deserialize(&encoded).expect("valid handshake");
    assert_eq!(decoded, hs);
}

#[test]
fn a_peer_on_another_protocol_version_is_named() {
    let current = u16::from(crate::envelope::WIRE_VERSION);
    for version in [current - 1, current + 1, 999] {
        let peer = HewHandshake {
            protocol_version: version,
            ..signed_handshake()
        };
        assert_eq!(
            HewHandshake::deserialize(&peer.serialize()),
            Err(HandshakeRefusal::Version(version))
        );
    }
    // The Ed25519-only record of version 15 has other field lengths.
    let old = HewHandshake {
        protocol_version: 15,
        signer: vec![7; 32],
        proof: vec![3; 64],
        ..signed_handshake()
    };
    assert_eq!(
        HewHandshake::deserialize(&old.serialize()),
        Err(HandshakeRefusal::Version(15))
    );
}

/// No configuration outgrows the limit. The enrolment is the only field that
/// varies in length, and a node refuses to start with one above its own limit.
#[test]
fn the_largest_record_fits_the_handshake_limit() {
    let mut record = signed_handshake();
    record.schema_hash = u32::MAX;
    record.feature_flags = u32::MAX;
    record.session_incarnation = u32::MAX;
    record.enrollment = vec![0; crate::cluster_admission::MAX_ENROLLMENT_BYTES];
    let encoded = record.serialize();
    assert_eq!(encoded.len(), 15_648);
    assert!(encoded.len() <= MAX_HANDSHAKE_BYTES);
    assert_eq!(HewHandshake::deserialize(&encoded), Ok(record));
}

/// Two enrolled nodes exchange records over sockets that hold less than one,
/// as Unix sockets on macOS do by default.
#[cfg(unix)]
#[test]
fn records_larger_than_the_socket_buffers_are_exchanged() {
    use crate::peer_binding::ConnectionOrigin::{Accepted, Dialled};
    let mut record = signed_handshake();
    record.enrollment = crate::cluster_admission::fuzzing::peer_enrollment_seeds().remove(0);
    let (dialler, acceptor) = std::os::unix::net::UnixStream::pair().unwrap();
    for socket in [&dialler, &acceptor] {
        let socket = socket2::SockRef::from(socket);
        socket.set_send_buffer_size(1024).unwrap();
        socket.set_recv_buffer_size(1024).unwrap();
        assert!(socket.send_buffer_size().unwrap() < record.serialize().len());
        // Fail instead of hanging when both ends wait to write.
        socket
            .set_write_timeout(Some(std::time::Duration::from_secs(5)))
            .unwrap();
    }
    std::thread::scope(|scope| {
        for (socket, origin) in [(dialler, Dialled), (acceptor, Accepted)] {
            let record = &record;
            scope.spawn(move || {
                let (transport, conn) = crate::transport::unix_transport_with(socket);
                let channel = ChannelProtection::test_transport();
                // SAFETY: this thread owns the transport and its only socket.
                unsafe {
                    let peer = handshake_exchange(&channel, transport, conn, record, origin);
                    assert_eq!(peer.as_ref(), Some(record), "{origin:?}");
                    crate::hew_node::free_transport(transport);
                }
            });
        }
    });
}

/// A peer that hangs up is reported as such, not with an earlier failure.
#[cfg(unix)]
#[test]
fn a_peer_that_closes_without_answering_is_reported() {
    let (dialler, acceptor) = std::os::unix::net::UnixStream::pair().unwrap();
    acceptor.shutdown(std::net::Shutdown::Write).unwrap();
    let (transport, conn) = crate::transport::unix_transport_with(dialler);
    let channel = ChannelProtection::test_transport();
    crate::set_last_error("an earlier failure");
    // SAFETY: this test owns the transport and its only socket.
    unsafe {
        let origin = crate::peer_binding::ConnectionOrigin::Dialled;
        let local = local_handshake(test_node_identity(1), 1);
        assert!(handshake_exchange(&channel, transport, conn, &local, origin).is_none());
        crate::hew_node::free_transport(transport);
    }
    let error = take_hew_last_error().unwrap();
    assert!(error.contains("the peer closed it"), "{error}");
}

#[test]
fn schema_hash_mismatch_rejected() {
    let local = local_handshake(test_node_identity(1), 1);
    let mut peer = local.clone();
    peer.schema_hash ^= 0x0100_0000;
    assert!(!schema_compatible(&local, &peer));
}

fn signed_handshake() -> HewHandshake {
    let signer = crate::node_signer::NodeSigner::ephemeral().unwrap();
    let mut record = local_handshake(signer.node_id(), 1);
    record.sign(&signer, &[5; 32]).unwrap();
    assert!(record.authenticate(&[5; 32]).is_some());
    assert!(record.authenticate(&[6; 32]).is_none());
    record
}

#[test]
fn service_sessions_are_optional_for_handshake_compatibility() {
    let local = local_handshake(test_node_identity(1), 1);
    let mut peer = signed_handshake();
    peer.feature_flags &= !HEW_FEATURE_SUPPORTS_SERVICE_SESSIONS;
    let peer = HewHandshake::deserialize(&peer.serialize()).unwrap();
    assert!(
        peer.authenticate(&[5; 32]).is_none(),
        "the proof covers capability flags"
    );
    assert!(schema_compatible(&local, &peer));
    assert!(super::super::handshake::negotiates_responder_commit(
        &local, &peer
    ));
    assert!(supports_service_sessions(local.feature_flags));
    assert!(!supports_service_sessions(peer.feature_flags));
}

#[test]
fn handshake_rejects_invalid_identity_session_key_and_old_fixed_record() {
    let local = signed_handshake();
    let encoded = local.serialize();
    assert_eq!(HewHandshake::deserialize(&encoded), Ok(local));
    let wire =
        crate::node_protocol_generated::NodeHandshake::decode(hew_codec::Format::Cbor, &encoded)
            .expect("checked record");
    let mut invalid = wire.clone();
    invalid.incarnation = 0;
    assert!(HewHandshake::deserialize(&invalid.encode(hew_codec::Format::Cbor)).is_err());
    invalid = wire.clone();
    invalid.node.fill(0);
    assert!(HewHandshake::deserialize(&invalid.encode(hew_codec::Format::Cbor)).is_err());
    for size in [
        0,
        64,
        hew_signature::SIGNATURE_LEN - 64,
        hew_signature::SIGNATURE_LEN - 1,
        hew_signature::SIGNATURE_LEN + 1,
    ] {
        invalid = wire.clone();
        invalid.proof.resize(size, 0);
        assert!(HewHandshake::deserialize(&invalid.encode(hew_codec::Format::Cbor)).is_err());
    }
    invalid = wire.clone();
    invalid
        .enrollment
        .resize(crate::cluster_admission::MAX_ENROLLMENT_BYTES, 1);
    assert!(HewHandshake::deserialize(&invalid.encode(hew_codec::Format::Cbor)).is_ok());
    invalid.enrollment.push(1);
    assert!(HewHandshake::deserialize(&invalid.encode(hew_codec::Format::Cbor)).is_err());
    invalid = wire;
    invalid.signer.pop();
    assert!(HewHandshake::deserialize(&invalid.encode(hew_codec::Format::Cbor)).is_err());
    assert!(HewHandshake::deserialize(&[0; 72]).is_err());
    assert!(HewHandshake::deserialize(&vec![0; MAX_HANDSHAKE_BYTES + 1]).is_err());
}

#[test]
fn handshake_rejects_unknown_duplicate_missing_and_trailing_fields() {
    let encoded = signed_handshake().serialize();
    assert!(HewHandshake::deserialize(&encoded).is_ok());
    let mut invalid = encoded.clone();
    assert_eq!(invalid[0], 0xa8);
    invalid[0] = 0xa9;
    invalid.extend_from_slice(&[0x18, 99, 0]);
    assert!(HewHandshake::deserialize(&invalid).is_err());
    invalid = encoded.clone();
    invalid[0] = 0xa9;
    invalid.extend_from_slice(&[1, crate::envelope::WIRE_VERSION]);
    assert!(HewHandshake::deserialize(&invalid).is_err());
    invalid = encoded.clone();
    invalid[0] = 0xa7;
    // Omit key 8, the three-byte length and the proof.
    invalid.truncate(invalid.len() - hew_signature::SIGNATURE_LEN - 4);
    assert!(HewHandshake::deserialize(&invalid).is_err());
    invalid = encoded;
    invalid.push(0);
    assert!(HewHandshake::deserialize(&invalid).is_err());
}

#[test]
fn generated_handshake_u16_bounds_share_existing_formats() {
    let encoded = signed_handshake().serialize();
    let mut wire =
        crate::node_protocol_generated::NodeHandshake::decode(hew_codec::Format::Cbor, &encoded)
            .expect("handshake");
    wire.protocol_version = u16::MAX;
    for format in [hew_codec::Format::Cbor, hew_codec::Format::Msgpack] {
        let encoded = wire.encode(format);
        assert_eq!(
            crate::node_protocol_generated::NodeHandshake::decode(format, &encoded)
                .expect("width boundary"),
            wire
        );
    }
    let mut invalid = encoded;
    invalid[2] = 0x1a;
    invalid.splice(3..3, [0, 1, 0, 0]); // Protocol version 65536 exceeds u16.
    assert!(HewHandshake::deserialize(&invalid).is_err());
}

#[test]
fn structural_contract_support_is_signed_and_required() {
    let mut peer = signed_handshake();
    assert!(supports_structural_contracts(peer.feature_flags));
    peer.feature_flags &= !HEW_FEATURE_STRUCTURAL_CONTRACTS;
    let peer = HewHandshake::deserialize(&peer.serialize()).unwrap();
    assert!(!supports_structural_contracts(peer.feature_flags));
    assert!(peer.authenticate(&[5; 32]).is_none());
}

#[test]
fn lookup_requires_signed_support_and_structural_contracts() {
    let mut peer = signed_handshake();
    assert!(supports_lookup(peer.feature_flags));
    assert!(!supports_lookup(
        peer.feature_flags & !HEW_FEATURE_STRUCTURAL_CONTRACTS
    ));
    peer.feature_flags &= !HEW_FEATURE_LOOKUP;
    let changed = HewHandshake::deserialize(&peer.serialize()).unwrap();
    assert!(!supports_lookup(changed.feature_flags));
    assert!(changed.authenticate(&[5; 32]).is_none());
}
