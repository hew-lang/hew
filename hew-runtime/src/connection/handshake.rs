//! Authenticated node records exchanged inside hybrid TLS.

use std::ffi::c_int;

use crate::envelope::{FRAME_TYPE_CONTROL, FRAME_TYPE_ENVELOPE, WIRE_VERSION};
use crate::node_identity::NodeId;
use crate::peer_binding::ConnectionOrigin;
use crate::set_last_error;
use crate::transport::HewTransport;

use super::channel::ChannelProtection;
use super::{
    HandshakeRefusal, HewHandshake, FNV1A32_OFFSET_BASIS, FNV1A32_PRIME,
    HEW_FEATURE_SUPPORTS_GOSSIP, HEW_FEATURE_SUPPORTS_SERVICE_SESSIONS, MAX_HANDSHAKE_BYTES,
};
use super::{
    HEW_FEATURE_RESPONDER_COMMIT, HEW_FEATURE_SUPPORTS_TERMINAL_FAULT,
    HEW_FEATURE_SUPPORTS_WAIT_PROBES,
};

fn local_feature_flags() -> u32 {
    HEW_FEATURE_SUPPORTS_GOSSIP
        | HEW_FEATURE_RESPONDER_COMMIT
        | HEW_FEATURE_SUPPORTS_SERVICE_SESSIONS
        | HEW_FEATURE_SUPPORTS_TERMINAL_FAULT
        | HEW_FEATURE_SUPPORTS_WAIT_PROBES
        | super::HEW_FEATURE_STRUCTURAL_CONTRACTS
        | super::HEW_FEATURE_LOOKUP
        | super::HEW_FEATURE_REFUSAL_REASONS
}

/// Whether both records advertise the responder-commit step. The records are
/// bound into the channel's handshake transcript, so neither end can be talked
/// out of it.
pub(super) fn negotiates_responder_commit(local: &HewHandshake, peer: &HewHandshake) -> bool {
    local.feature_flags & peer.feature_flags & HEW_FEATURE_RESPONDER_COMMIT != 0
}

/// Send the responder's commit, or the initiator's echo of it: the first
/// frame from that end on the protected channel, carrying the order in which
/// the responder reserved this connection.
///
/// # Safety
///
/// `transport` is live and `conn_id` names the connection `channel` protects.
pub(super) unsafe fn send_commit(
    channel: &ChannelProtection,
    transport: *mut HewTransport,
    conn_id: c_int,
    order: u64,
) -> bool {
    // SAFETY: forwarded caller contract.
    unsafe { channel.send_prepared(transport, conn_id, || Some(order.to_be_bytes())) }.is_ok()
}

/// Receive the peer's commit or echo, or `None` when the peer closed the
/// connection instead (it yielded, refused or gave up) or sent anything else.
///
/// # Safety
///
/// `transport` is live and `conn_id` names the connection `channel` protects;
/// no reader has started on it.
pub(super) unsafe fn recv_commit(
    channel: &ChannelProtection,
    transport: *mut HewTransport,
    conn_id: c_int,
) -> Option<u64> {
    let mut message = [0; 8];
    // SAFETY: caller owns the channel throughout admission.
    if unsafe { channel.recv(transport, conn_id, &mut message) }? != message.len() {
        return None;
    }
    let order = u64::from_be_bytes(message);
    (order != 0).then_some(order)
}

pub(crate) fn supports_gossip(flags: u32) -> bool {
    flags & HEW_FEATURE_SUPPORTS_GOSSIP != 0
}

pub(crate) fn supports_structural_contracts(flags: u32) -> bool {
    flags & super::HEW_FEATURE_STRUCTURAL_CONTRACTS != 0
}

pub(crate) fn supports_lookup(flags: u32) -> bool {
    flags & super::HEW_FEATURE_LOOKUP != 0 && supports_structural_contracts(flags)
}

pub(crate) fn supports_service_sessions(flags: u32) -> bool {
    flags & HEW_FEATURE_SUPPORTS_SERVICE_SESSIONS != 0
}

pub(crate) fn supports_terminal_fault(flags: u32) -> bool {
    flags & HEW_FEATURE_SUPPORTS_TERMINAL_FAULT != 0
}

pub(crate) fn supports_refusal_reasons(flags: u32) -> bool {
    flags & super::HEW_FEATURE_REFUSAL_REASONS != 0
}

pub(crate) fn supports_wait_probes(flags: u32) -> bool {
    flags & HEW_FEATURE_SUPPORTS_WAIT_PROBES != 0
}

pub(super) fn local_schema_hash() -> u32 {
    fn fnv1a32_update(mut hash: u32, bytes: &[u8]) -> u32 {
        for &byte in bytes {
            hash ^= u32::from(byte);
            hash = hash.wrapping_mul(FNV1A32_PRIME);
        }
        hash
    }

    let mut hash = FNV1A32_OFFSET_BASIS;
    hash = fnv1a32_update(hash, b"CBOR-ENVELOPE");
    hash = fnv1a32_update(hash, &[WIRE_VERSION]);
    hash = fnv1a32_update(hash, &[FRAME_TYPE_CONTROL, FRAME_TYPE_ENVELOPE]);
    fnv1a32_update(hash, &[1, 2, 3, 4, 5, 6, 7, 8, 9, 10])
}

pub(super) fn local_handshake(local_node_id: NodeId, session_incarnation: u32) -> HewHandshake {
    HewHandshake {
        protocol_version: u16::from(WIRE_VERSION),
        schema_hash: local_schema_hash(),
        feature_flags: local_feature_flags(),
        node_id: local_node_id,
        session_incarnation,
        signer: Vec::new(),
        proof: Vec::new(),
        enrollment: Vec::new(),
    }
}

pub(super) fn schema_compatible(local: &HewHandshake, peer: &HewHandshake) -> bool {
    local.schema_hash == peer.schema_hash
}

pub(super) fn peer_identity_compatible(local_node_id: NodeId, peer_node_id: NodeId) -> bool {
    peer_node_id != local_node_id
}

pub(super) unsafe fn send_frame(
    transport: *mut HewTransport,
    conn_id: c_int,
    payload: &[u8],
) -> bool {
    if transport.is_null() {
        return false;
    }
    // SAFETY: transport pointer validity is guaranteed by caller.
    let t = unsafe { &*transport };
    // SAFETY: vtable pointer validity is guaranteed by transport construction.
    let Some(ops) = (unsafe { t.ops.as_ref() }) else {
        return false;
    };
    let Some(send_fn) = ops.send else {
        return false;
    };
    let Ok(expected) = c_int::try_from(payload.len()) else {
        return false;
    };
    // SAFETY: payload pointer is valid for payload.len() bytes.
    unsafe { send_fn(t.r#impl, conn_id, payload.as_ptr().cast(), payload.len()) == expected }
}

unsafe fn handshake_recv(
    channel: &ChannelProtection,
    transport: *mut HewTransport,
    conn_id: c_int,
) -> Option<HewHandshake> {
    let mut buf = vec![0u8; MAX_HANDSHAKE_BYTES];
    // SAFETY: the caller pins the channel throughout admission.
    let length = unsafe { channel.recv(transport, conn_id, &mut buf) };
    let Some(length) = length.filter(|length| (1..=buf.len()).contains(length)) else {
        set_last_error(format!(
            "connection {conn_id} refused: the peer closed it, did not answer in time or sent an \
             oversized record; it may run another Hew release, or its log can say why"
        ));
        return None;
    };
    buf.truncate(length);
    match HewHandshake::deserialize(&buf) {
        Ok(handshake) => Some(handshake),
        Err(HandshakeRefusal::Malformed) => {
            set_last_error(format!(
                "hew_connmgr_add: invalid handshake payload for conn {conn_id}"
            ));
            None
        }
        Err(HandshakeRefusal::Version(peer)) => {
            // An accepting node has no caller to read the error.
            let reason = format!(
                "connection {conn_id} refused: the peer speaks cluster protocol {peer} and this \
                 node speaks {WIRE_VERSION}, so run the same Hew release on every node"
            );
            crate::log_core::runtime_warning(&reason);
            set_last_error(reason);
            None
        }
    }
}

/// Exchange node records. A record can be larger than a socket's buffers, as
/// for Unix sockets on macOS, so the accepting end reads before it writes: two
/// ends that both wrote first would wait for each other. It answers even a
/// record it refuses, which tells a peer on protocol 16 or later the version to
/// match. A relay buffers whole records, so both its ends write first.
pub(super) unsafe fn handshake_exchange(
    channel: &ChannelProtection,
    transport: *mut HewTransport,
    conn_id: c_int,
    local: &HewHandshake,
    origin: ConnectionOrigin,
) -> Option<HewHandshake> {
    let send = || {
        // SAFETY: transport and conn_id validated by caller contract.
        let sent = unsafe { channel.send_prepared(transport, conn_id, || Some(local.serialize())) };
        if sent.is_err() {
            set_last_error(format!(
                "hew_connmgr_add: failed to send handshake for conn {conn_id}"
            ));
        }
        sent.ok()
    };
    // SAFETY: same contract; the transport stays valid through the exchange.
    let receive = || unsafe { handshake_recv(channel, transport, conn_id) };
    let peer = if origin == ConnectionOrigin::Accepted {
        let peer = receive();
        if peer.is_some() || channel.valid() {
            send()?;
        }
        peer?
    } else {
        send()?;
        receive()?
    };
    if !schema_compatible(local, &peer) {
        set_last_error(format!(
            "hew_connmgr_add: handshake schema hash mismatch for conn {conn_id} (local={:#010x}, peer={:#010x})",
            local.schema_hash, peer.schema_hash
        ));
        return None;
    }
    if !supports_structural_contracts(local.feature_flags & peer.feature_flags) {
        // An older dialler only understands an eight-byte commit or EOF.
        // Report the cause here even when no caller reads the accept thread's error.
        let reason = format!("connection {conn_id} refused: peer {} lacks structural service contracts (feature 8), upgrade the peer", peer.node_id);
        crate::log_core::runtime_warning(&reason);
        set_last_error(reason);
        return None;
    }
    Some(peer)
}

pub(super) unsafe fn close_transport_conn(transport: *mut HewTransport, conn_id: c_int) {
    if transport.is_null() {
        return;
    }
    // SAFETY: transport pointer validity is guaranteed by caller.
    let t = unsafe { &*transport };
    // SAFETY: vtable pointer validity is guaranteed by transport construction.
    if let Some(ops) = unsafe { t.ops.as_ref() } {
        if let Some(close_fn) = ops.close_conn {
            // SAFETY: conn_id is a transport-provided handle.
            unsafe { close_fn(t.r#impl, conn_id) };
        }
    }
}

/// Suppress one advertised feature before signing the test handshake.
#[cfg(test)]
pub(crate) mod withheld_feature {
    use std::collections::HashMap;
    use std::sync::{LazyLock, Mutex};

    use super::super::HewConnMgr;
    use crate::util::MutexExt;

    static WITHHELD: LazyLock<Mutex<HashMap<usize, u32>>> = LazyLock::new(Mutex::default);

    pub(crate) struct Withheld(usize);

    pub(crate) fn withhold(mgr: *const HewConnMgr, bit: u32) -> Withheld {
        WITHHELD.lock_or_recover().insert(mgr as usize, bit);
        Withheld(mgr as usize)
    }

    impl Drop for Withheld {
        fn drop(&mut self) {
            WITHHELD.lock_or_recover().remove(&self.0);
        }
    }

    pub(in crate::connection) fn mask(mgr: &HewConnMgr) -> u32 {
        WITHHELD
            .lock_or_recover()
            .get(&(std::ptr::from_ref(mgr) as usize))
            .copied()
            .unwrap_or_default()
    }
}
