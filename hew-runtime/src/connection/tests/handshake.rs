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
        signer: [7; 32],
        proof: vec![3; 64],
        enrollment: vec![1, 2, 3],
    };
    let encoded = hs.serialize();
    let decoded = HewHandshake::deserialize(&encoded).expect("valid handshake");
    assert_eq!(decoded, hs);
}

#[test]
fn protocol_version_mismatch_rejected() {
    let local = local_handshake(test_node_identity(1), 1);
    let mut peer = local.clone();
    peer.protocol_version = local.protocol_version.wrapping_add(1);
    assert!(!version_compatible(&local, &peer));
    peer.protocol_version = local.protocol_version - 1;
    assert!(!version_compatible(&local, &peer));
}

#[test]
fn handshake_refuses_peers_with_sender_wait_on_tag_two() {
    let local = local_handshake(test_node_identity(1), 1);
    let peer = HewHandshake {
        protocol_version: 14,
        ..local.clone()
    };
    assert!(!version_compatible(&local, &peer));
}

#[test]
fn handshake_rejects_future_protocol_version() {
    let local = local_handshake(test_node_identity(1), 1);
    let peer = HewHandshake {
        protocol_version: 999,
        ..local.clone()
    };
    assert!(!version_compatible(&local, &peer));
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
    record.sign(&signer, &[5; 32]);
    assert!(record.authenticates(&[5; 32]));
    assert!(!record.authenticates(&[6; 32]));
    record
}

#[test]
fn service_sessions_are_optional_for_handshake_compatibility() {
    let local = local_handshake(test_node_identity(1), 1);
    let mut peer = signed_handshake();
    peer.feature_flags &= !HEW_FEATURE_SUPPORTS_SERVICE_SESSIONS;
    let peer = HewHandshake::deserialize(&peer.serialize()).unwrap();
    assert!(
        !peer.authenticates(&[5; 32]),
        "the proof covers capability flags"
    );
    assert!(version_compatible(&local, &peer));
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
    assert_eq!(HewHandshake::deserialize(&encoded), Some(local));
    let wire =
        crate::node_protocol_generated::NodeHandshake::decode(hew_codec::Format::Cbor, &encoded)
            .expect("checked record");
    let mut invalid = wire.clone();
    invalid.incarnation = 0;
    assert!(HewHandshake::deserialize(&invalid.encode(hew_codec::Format::Cbor)).is_none());
    invalid = wire.clone();
    invalid.node.fill(0);
    assert!(HewHandshake::deserialize(&invalid.encode(hew_codec::Format::Cbor)).is_none());
    for size in [0, 63, 65] {
        invalid = wire.clone();
        invalid.proof.resize(size, 0);
        assert!(HewHandshake::deserialize(&invalid.encode(hew_codec::Format::Cbor)).is_none());
    }
    invalid = wire.clone();
    invalid
        .enrollment
        .resize(crate::cluster_admission::MAX_ENROLLMENT_BYTES, 1);
    assert!(HewHandshake::deserialize(&invalid.encode(hew_codec::Format::Cbor)).is_some());
    invalid.enrollment.push(1);
    assert!(HewHandshake::deserialize(&invalid.encode(hew_codec::Format::Cbor)).is_none());
    invalid = wire;
    invalid.signer.pop();
    assert!(HewHandshake::deserialize(&invalid.encode(hew_codec::Format::Cbor)).is_none());
    assert!(HewHandshake::deserialize(&[0; 72]).is_none());
    assert!(HewHandshake::deserialize(&vec![0; MAX_HANDSHAKE_BYTES + 1]).is_none());
}

#[test]
fn handshake_rejects_unknown_duplicate_missing_and_trailing_fields() {
    let encoded = signed_handshake().serialize();
    assert!(HewHandshake::deserialize(&encoded).is_some());
    let mut invalid = encoded.clone();
    assert_eq!(invalid[0], 0xa8);
    invalid[0] = 0xa9;
    invalid.extend_from_slice(&[0x18, 99, 0]);
    assert!(HewHandshake::deserialize(&invalid).is_none());
    invalid = encoded.clone();
    invalid[0] = 0xa9;
    invalid.extend_from_slice(&[1, crate::envelope::WIRE_VERSION]);
    assert!(HewHandshake::deserialize(&invalid).is_none());
    invalid = encoded.clone();
    invalid[0] = 0xa7;
    invalid.truncate(invalid.len() - 67); // Omit key 8 and the 64-byte proof.
    assert!(HewHandshake::deserialize(&invalid).is_none());
    invalid = encoded;
    invalid.push(0);
    assert!(HewHandshake::deserialize(&invalid).is_none());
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
    assert!(HewHandshake::deserialize(&invalid).is_none());
}

#[test]
fn structural_contract_support_is_signed_and_required() {
    let mut peer = signed_handshake();
    assert!(supports_structural_contracts(peer.feature_flags));
    peer.feature_flags &= !HEW_FEATURE_STRUCTURAL_CONTRACTS;
    let peer = HewHandshake::deserialize(&peer.serialize()).unwrap();
    assert!(!supports_structural_contracts(peer.feature_flags));
    assert!(!peer.authenticates(&[5; 32]));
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
    assert!(!changed.authenticates(&[5; 32]));
}
