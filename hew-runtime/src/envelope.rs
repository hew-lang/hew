//! CBOR wire envelope types — the Rust-native representation of the Hew wire
//! protocol described by `schemas/envelope.cddl`.
//!
//! This module contains the native CBOR type definitions plus the small
//! fail-closed codec surface used by runtime call sites.
//!
//! # Payload encoding
//!
//! Runtime frames are encoded as definite-length CBOR maps with unsigned
//! integer keys. Key `2` carries the explicit `frame_type` discriminator, and
//! payload fields are encoded as CBOR byte strings (`bstr`), not arrays.
//! `schemas/envelope.cddl` and `schemas/node-controls.generated.cddl` describe
//! the wire contract. Checked Hew declarations own generated control structure;
//! this module owns domain validation and the remaining frame codecs.
//!
//! # Wire format history
//!
//! The HBF (Hew Binary Format) era closed when the CBOR-native wire format landed. This module is the
//! CBOR-native replacement: `EnvelopeFrame` owns the payload as a `Vec<u8>`,
//! CDDL documents its structure, and there is no fallback HBF path.

use std::collections::BTreeMap;

use ciborium::value::{Integer, Value};
use serde::ser::SerializeMap;
use serde::{Deserialize, Deserializer, Serialize, Serializer};

use crate::node_identity::{Location, NodeId};
use crate::node_protocol_generated as protocol;

/// Current wire protocol version.
///
/// Frames carrying any other version value MUST be rejected by the decoder.
pub const WIRE_VERSION: u8 = 13;
pub use crate::request_state::RequestKind;

/// Discriminant for a control frame (`frame_type` field value 0).
pub const FRAME_TYPE_CONTROL: u8 = 0;

/// Discriminant for an envelope frame (`frame_type` field value 1).
pub const FRAME_TYPE_ENVELOPE: u8 = 1;

/// Control-frame kind for registry-name gossip.
pub const CTRL_REGISTRY_GOSSIP: u64 = 1;

/// Control-frame kind for SWIM failure-detection protocol messages
/// (PING / ACK / `PING_REQ` with piggybacked membership gossip).
pub const CTRL_SWIM: u64 = 2;

/// Control-frame kind for a cross-node monitor request.
///
/// Sent by a watcher node to the node owning the target actor: "node W,
/// registration `ref_id`, is monitoring your actor `serial`." The owning node
/// records a remote-watcher entry so it can fan out a `CTRL_MONITOR_DOWN` when
/// the target reaches a terminal state.
pub const CTRL_MONITOR_REQ: u64 = 3;

/// Control-frame kind for a cross-node monitor DOWN notification.
///
/// Sent by the node owning a monitored actor back to the watcher node when the
/// target reaches a terminal state (clean exit / crash). Carries the watcher's
/// `ref_id` and the terminal reason code.
pub const CTRL_MONITOR_DOWN: u64 = 4;

/// Control-frame kind for a cross-node demonitor request.
///
/// Sent by a watcher node to retract a prior `CTRL_MONITOR_REQ`: "node W,
/// registration `ref_id`, no longer watches your actor `serial`." The owning
/// node removes the remote-watcher entry. Idempotent on the receiver.
pub const CTRL_DEMONITOR: u64 = 5;

/// Control-frame kind for a cross-node link request.
///
/// Sent by a linker node to the node owning the target actor: "node L, actor
/// `linker_serial`, registration `ref_id`, links your actor `target_serial`
/// under `policy_tag`." A cross-node link is BIDIRECTIONAL — the owning node
/// reciprocates by registering a reverse link so the linker's death also fires
/// into the target — so it carries both directions' identity. On the target
/// node this records a target-side remote-linker entry (so the target's death
/// fans a `CTRL_LINK_DOWN` back) AND a reverse watcher entry (so the linker's
/// crash crashes the target too).
pub const CTRL_LINK_REQ: u64 = 6;

/// Control-frame kind for a cross-node link DOWN notification.
///
/// Sent to a linked node when its remote peer reaches a terminal state. Unlike
/// a `CTRL_MONITOR_DOWN` (which queues typed `HewSysMsg::Down`), a crash
/// carried by `CTRL_LINK_DOWN` synthesizes a `HewSysMsg::Exit` into the local linked actor's
/// mailbox and crashes it (the OTP fail-together semantic).
/// Carries the linked node's `ref_id` and the terminal reason code.
pub const CTRL_LINK_DOWN: u64 = 7;

/// Control-frame kind for a cross-node unlink request.
///
/// Sent by a linker node to retract a prior `CTRL_LINK_REQ`. The owning node
/// removes both the target-side remote-linker entry and the reverse watcher
/// entry. Idempotent on the receiver. Carries the same identifying payload as
/// `CTRL_LINK_REQ`.
pub const CTRL_UNLINK: u64 = 8;

/// Control-frame kind acknowledging a cross-node monitor setup request.
///
/// The target node sends this only after it has atomically installed the
/// target-side watcher, or with a terminal setup status when the target no
/// longer exists. The watcher node does not report setup success until this
/// result arrives.
pub const CTRL_MONITOR_SETUP_RESULT: u64 = 9;

/// Control-frame kind acknowledging a cross-node link setup request.
///
/// For an original bidirectional link this is sent only after the reverse half
/// has also completed, so the caller never observes a half-established link.
pub const CTRL_LINK_SETUP_RESULT: u64 = 10;

/// An explicit service offer from the authenticated issuer.
pub const CTRL_SERVICE_OFFER: u64 = 11;
/// Acknowledgement of recipient service-offer admission.
pub const CTRL_SERVICE_OFFER_RESULT: u64 = 12;

/// Opaque carriage for an independently authenticated origin session.
pub const CTRL_RELAY_OPEN: u64 = 13;
pub const CTRL_RELAY_CHUNK: u64 = 14;
pub const CTRL_RELAY_CLOSE: u64 = 15;
/// The issuer closed a service grant. Sent only to peers that advertise the
/// service-session handshake capability.
pub const CTRL_SERVICE_RETRACT: u64 = 16;
pub const MAX_SERVICE_HANDLERS: usize = 256;
pub const MAX_SERVICE_OFFER_BYTES: usize = 65_536;

/// Maximum accepted cross-node link request/unlink payload size, in bytes.
///
/// Link setup carries a fixed map of actor identities, authorization and policy.
/// Terminal notifications use their separate diagnostic bound.
pub const MAX_LINK_PAYLOAD_BYTES: usize = 256;

/// Maximum accepted cross-node monitor request/demonitor payload size, in bytes.
///
/// A monitor request / demonitor payload is a fixed small CBOR map of
/// bounded integers (node id, ref id, serial / reason). 256 bytes is far more
/// than any conformant payload needs and bounds a malicious peer's allocation.
pub const MAX_MONITOR_PAYLOAD_BYTES: usize = 256;

/// Maximum accepted monitor/link terminal payload size, including diagnostic text.
pub const MAX_TERMINAL_PAYLOAD_BYTES: usize = 8192;

/// Maximum UTF-8 byte length of a terminal cleanup fault diagnostic.
pub const MAX_TERMINAL_FAULT_MESSAGE_BYTES: usize = 4096;

/// Maximum accepted SWIM control payload size, in bytes.
///
/// Bounds the piggybacked gossip list so a malicious or buggy peer cannot
/// force an unbounded allocation on decode. A single SWIM frame carries one
/// protocol message plus a small bounded gossip batch; 8 KiB is generous.
pub const MAX_SWIM_PAYLOAD_BYTES: usize = 8192;

/// Maximum number of piggybacked membership-gossip entries per SWIM frame.
///
/// Mirrors `ClusterConfig::max_gossip_per_msg`; the decoder rejects frames
/// carrying more so an oversized list cannot be smuggled past the byte cap
/// via tightly-packed small integers.
pub const MAX_SWIM_GOSSIP_ENTRIES: usize = 64;

/// Registry-gossip payload op for actor-name registration.
///
/// Matches `cluster::GOSSIP_REGISTRY_ADD` on native targets.
pub const REGISTRY_GOSSIP_OP_ADD: u8 = 5;

/// Registry-gossip payload op for actor-name removal.
///
/// Matches `cluster::GOSSIP_REGISTRY_REMOVE` on native targets.
pub const REGISTRY_GOSSIP_OP_REMOVE: u8 = 6;

#[cfg(not(target_arch = "wasm32"))]
const _: () = {
    assert!(REGISTRY_GOSSIP_OP_ADD == crate::cluster::GOSSIP_REGISTRY_ADD);
    assert!(REGISTRY_GOSSIP_OP_REMOVE == crate::cluster::GOSSIP_REGISTRY_REMOVE);
};

/// Maximum accepted registry-gossip control payload size.
pub const MAX_REGISTRY_GOSSIP_PAYLOAD_BYTES: usize = 4096;

/// Maximum accepted registry name length on the gossip wire, in UTF-8 bytes.
pub const MAX_REGISTRY_GOSSIP_NAME_BYTES: usize = 1024;

/// A control frame: node-level signalling with an opaque byte payload.
///
/// CDDL: `control-frame` rule in `schemas/envelope.cddl`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ControlFrame {
    /// Wire protocol version. MUST equal [`WIRE_VERSION`].
    ///
    /// CDDL key 1.
    pub version: u8,

    /// Protocol-defined control kind tag.
    ///
    /// CDDL key 3.
    pub ctrl_kind: u64,

    /// Opaque payload. Empty for bare signals.
    ///
    /// CDDL key 4.
    pub payload: Vec<u8>,
}

/// A request names a declaration; replies carry status outside that namespace.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum EnvelopeMessage {
    Service {
        handler: String,
        grant_id: u64,
        kind: RequestKind,
    },
    Reply,
    Rejected,
    NotAdmitted,
    Withdraw,
    /// Follows the request `request_id` to the actor that serves it, asking
    /// whether that actor's turn waits, through other nodes, on the turn that
    /// sent the probe. Only sent to peers that advertise wait probes.
    WaitProbe(WaitProbe),
}

/// Version of the [`EnvelopeMessage::WaitProbe`] body.
pub const WAIT_PROBE_VERSION: u8 = 1;
/// Hops after which a probe is dropped rather than forwarded.
pub const WAIT_PROBE_MAX_HOPS: u8 = 64;

/// One edge-chasing probe for a cross-node actor wait cycle.
///
/// CDDL: `wait-probe` rule in `schemas/envelope.cddl`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct WaitProbe {
    /// Random identity chosen by the node whose turn started the probe.
    pub probe: u64,
    /// Nodes the probe has crossed before this one, at most
    /// [`WAIT_PROBE_MAX_HOPS`].
    pub hops: u8,
}

impl EnvelopeMessage {
    fn to_value(&self) -> Value {
        match self {
            Self::Service {
                handler,
                grant_id,
                kind,
            } => Value::Map(vec![
                (Value::Integer(1.into()), Value::Text(handler.clone())),
                (Value::Integer(2.into()), Value::Integer((*grant_id).into())),
                (
                    Value::Integer(3.into()),
                    Value::Integer((*kind as u8).into()),
                ),
            ]),
            Self::Reply => Value::Integer(0.into()),
            Self::Rejected => Value::Integer(1.into()),
            Self::NotAdmitted => Value::Integer(3.into()),
            Self::Withdraw => Value::Integer(2.into()),
            Self::WaitProbe(probe) => Value::Array(vec![
                Value::Integer(WAIT_PROBE_VERSION.into()),
                Value::Integer(probe.probe.into()),
                Value::Integer(probe.hops.into()),
            ]),
        }
    }

    fn from_value(value: &Value) -> Result<Self, DecodeError> {
        match value {
            Value::Map(_) => {
                let map = collect_map(value)?;
                ensure_exact_keys(&map, &[1, 2, 3])?;
                let kind = RequestKind::from_wire(value_to_u8(required(&map, 3)?, 3)?).ok_or(
                    DecodeError::MalformedFrame {
                        reason: "invalid request mode",
                    },
                )?;
                let handler = value_to_text(required(&map, 1)?, 1)?;
                let grant_id = value_to_u64(required(&map, 2)?, 2)?;
                if grant_id == 0 || !valid_handler_identity(&handler) {
                    return Err(DecodeError::MalformedFrame {
                        reason: "invalid service request",
                    });
                }
                Ok(Self::Service {
                    handler,
                    grant_id,
                    kind,
                })
            }
            Value::Integer(status) if *status == Integer::from(0) => Ok(Self::Reply),
            Value::Integer(status) if *status == Integer::from(1) => Ok(Self::Rejected),
            Value::Integer(status) if *status == Integer::from(3) => Ok(Self::NotAdmitted),
            Value::Integer(status) if *status == Integer::from(2) => Ok(Self::Withdraw),
            Value::Array(items) => {
                let [version, probe, hops] = items.as_slice() else {
                    return Err(DecodeError::MalformedFrame {
                        reason: "wait probe has three fields",
                    });
                };
                if value_to_u8(version, 5)? != WAIT_PROBE_VERSION {
                    return Err(DecodeError::MalformedFrame {
                        reason: "unsupported wait probe version",
                    });
                }
                let probe = value_to_u64(probe, 5)?;
                let hops = value_to_u8(hops, 5)?;
                if probe == 0 || hops > WAIT_PROBE_MAX_HOPS {
                    return Err(DecodeError::MalformedFrame {
                        reason: "invalid wait probe",
                    });
                }
                Ok(Self::WaitProbe(WaitProbe { probe, hops }))
            }
            _ => Err(DecodeError::MalformedFrame {
                reason: "invalid handler declaration or reply status",
            }),
        }
    }
}

/// An envelope frame: a single actor-to-actor message.
///
/// CDDL: `envelope-frame` rule in `schemas/envelope.cddl`.
///
/// Field numbers are stable across protocol versions; new fields use new
/// keys and leave older decoders unaffected.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct EnvelopeFrame {
    /// Wire protocol version. MUST equal [`WIRE_VERSION`].
    ///
    /// CDDL key 1.
    pub version: u8,

    /// Target actor identity. `None` only for reply envelopes.
    ///
    /// CDDL key 3.
    pub target: Option<Location>,

    /// Source actor identity when the sender is an actor.
    ///
    /// CDDL key 4.
    pub source: Option<Location>,

    /// Granted request, reply status or withdrawal (CDDL key 5).
    pub message: EnvelopeMessage,

    /// Serialised message body. May be empty for zero-payload messages.
    ///
    /// Collapses the legacy `(payload_size: u32, payload: *mut u8)` C-FFI
    /// pair into a single owned byte string. See `schemas/README.md`.
    ///
    /// CDDL key 6.
    pub payload: Vec<u8>,

    /// Positive request ID for distributed request/reply correlation.
    ///
    /// Requests receive a completion; replies and withdrawals echo this ID.
    ///
    /// CDDL key 7.
    pub request_id: u64,

    /// Remaining request budget in nanoseconds; never an absolute clock value.
    /// CDDL key 8. Absent for untimed requests, replies and withdrawals.
    pub budget_ns: Option<u64>,
}

/// Top-level wire-frame dispatch.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum WireFrame {
    /// Node-level signalling frame.
    Control(ControlFrame),
    /// Actor-to-actor message frame.
    Envelope(EnvelopeFrame),
}

/// The granted actor and its exact compiler-selected handler interface.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ServiceOfferPayload {
    pub request_id: u64,
    pub grant_id: u64,
    pub target: Location,
    pub recipient: NodeSessionIdentity,
    pub handlers: Vec<String>,
}

/// The closed grant and the issuer location it named.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ServiceRetractPayload {
    pub grant_id: u64,
    pub target: Location,
}

/// Bounded registry-gossip control payload.
///
/// Encoded as a definite CBOR map `{1: op, 2: name, 3: location}`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RegistryGossipPayload {
    /// Registry operation (`REGISTRY_GOSSIP_OP_ADD` or `_REMOVE`).
    pub op: u8,
    /// Registered actor name.
    pub name: String,
    /// Exact actor identity being added or retracted.
    pub location: Location,
}

/// Key-derived node identity paired with its durable session incarnation.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct NodeSessionIdentity {
    /// Key-derived node identity.
    pub node_id: NodeId,
    /// Durable session incarnation.
    pub session_incarnation: u32,
}

/// A single piggybacked membership-gossip entry carried on a SWIM frame.
///
/// Encoded as a definite CBOR map `{1: member_session, 2: state, 3: incarnation}`.
/// This is the SWIM infection-style dissemination vehicle (C6): every PING /
/// ACK carries a bounded batch of recent membership transitions so that nodes
/// not directly connected to a failing peer still learn of its state change.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SwimGossipEntry {
    /// Affected member identity and durable session.
    pub member: NodeSessionIdentity,
    /// New member state (`MEMBER_ALIVE` / `_SUSPECT` / `_DEAD` / `_LEFT`).
    pub state: i32,
    /// Incarnation of the affected member at the time of the transition.
    pub incarnation: u64,
}

/// Bounded SWIM control payload.
///
/// Encoded as a definite CBOR map
/// `{1: msg_type, 2: from_node, 3: incarnation, 4: target_node, 5: [gossip]}`.
///
/// - `msg_type` is one of the `SWIM_MSG_*` constants (PING / ACK / `PING_REQ`).
/// - `from` is the sender's node identity and durable session. The receiver cross-checks this
///   against the authenticated handshake identity of the connection the frame
///   arrived on and rejects mismatches (cross-attribution defence).
/// - `incarnation` is the sender's current incarnation (used for ACKs and
///   self-refutation).
/// - `target` is the probe subject and durable session for indirect probing;
///   absent for direct PING / ACK.
/// - `gossip` is the bounded piggybacked membership batch (C6).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SwimControlPayload {
    /// SWIM message type (`SWIM_MSG_PING` / `_ACK` / `_PING_REQ`).
    pub msg_type: i32,
    /// Sender's authenticated identity and durable session.
    pub from: NodeSessionIdentity,
    /// Sender's incarnation number.
    pub incarnation: u64,
    /// Indirect-probe target for `PING_REQ`; absent for direct messages.
    pub target: Option<NodeSessionIdentity>,
    /// Piggybacked membership-gossip batch.
    pub gossip: Vec<SwimGossipEntry>,
}

/// Bounded cross-node monitor REQUEST / DEMONITOR control payload.
///
/// Encoded as a definite CBOR map `{1: watcher, 2: ref_id, 3: target,
/// 4: setup_id, 5: grant_id}`. Used by both `CTRL_MONITOR_REQ` and `CTRL_DEMONITOR`: the
/// request registers with a nonzero setup id, while demonitor retracts with
/// `setup_id = 0`.
///
/// - `watcher` is the exact monitoring actor location; the receiver routes the
///   eventual `CTRL_MONITOR_DOWN` back to its node.
/// - `ref_id` is the watcher's local monitor-registration id (the `MonitorRef`
///   value); the receiver echoes it verbatim in the DOWN so the watcher can
///   match the registration.
/// - `target` is the exact monitored actor location on the owning node.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MonitorReqPayload {
    /// Export grant authorizing this exact observation.
    pub grant_id: u64,
    /// Exact watcher actor identity.
    pub watcher: Location,
    /// Watcher's local monitor-registration id.
    pub ref_id: u64,
    /// Exact monitored actor identity.
    pub target: Location,
    /// Correlation id for the acknowledged setup result. Zero for demonitor.
    pub setup_id: u64,
}

/// Bounded cross-node monitor DOWN control payload.
///
/// Sent from the node owning the monitored actor back to the watcher node
/// when the target reaches a terminal state.
///
/// - `ref_id` echoes the watcher's monitor-registration id from the request, so
///   the watcher matches the DOWN to its `MonitorRef`.
/// - `reason` is the carried terminal reason: the target's terminal
///   `HewActorState` value for a clean exit / crash (verbatim, R4 fidelity).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MonitorDownPayload {
    /// Watcher's monitor-registration id (echoed from the request).
    pub ref_id: u64,
    /// Exact actor whose terminal state triggered the DOWN.
    pub target: Location,
    /// Carried terminal reason code, encoded with a typed reason tag.
    pub reason: i32,
    /// Semantic actor end, independent of the scheduler's terminal state.
    pub end_reason: u8,
    /// `CrashKind` discriminant when `reason` is crashed, otherwise zero.
    pub crash_kind: i32,
    /// Actor fault code when available from a peer supporting the extension.
    pub fault_code: Option<i32>,
    /// Cleanup fault code and diagnostic, distinct from the actor end reason.
    pub close_fault: Option<(i32, String)>,
}

/// Bounded cross-node link REQUEST / UNLINK control payload.
///
/// Encoded as a definite CBOR map `{1: linker, 2: ref_id, 3: target,
/// 4: policy_tag, 5: reciprocate, 6: setup_id, 7: grant_id, 8: reciprocal_ref}`. Used by both `CTRL_LINK_REQ`
/// and `CTRL_UNLINK`: a request carries a nonzero setup id, while unlink
/// retracts the identifying tuple with `setup_id = 0`.
///
/// - `linker` is the exact linking actor location; the receiver routes the
///   eventual `CTRL_LINK_DOWN` back to it AND registers a reverse link toward it.
/// - `ref_id` is the linker's local link-registration id; the receiver echoes it
///   verbatim in the DOWN so the linker can match the registration and find the
///   local actor to crash.
/// - `target` is the exact linked actor location on the owning (receiver) node.
/// - `policy_tag` says what a partition does to the link: 3 crashes the linked
///   actor (the default), any other value only removes the link
///   (`LinkPartition.Unlink`). A peer's crash crashes the linked actor either way.
/// - `reciprocate` is 1 for the ORIGINAL request (the receiver registers the
///   reverse half and sends a `reciprocate = 0` reverse request back) and 0 for
///   that reverse request (the original linker completes its target-side
///   registration, acknowledges that reverse setup, and does NOT reciprocate
///   again — bounding the handshake without an infinite request loop).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LinkReqPayload {
    /// Export grant authorizing the original link.
    pub grant_id: u64,
    /// Original caller registration that authorizes a reciprocal request.
    pub reciprocal_ref: u64,
    /// Exact linking actor identity.
    pub linker: Location,
    /// Linker's local link-registration id.
    pub ref_id: u64,
    /// Exact linked actor identity on the owning node.
    pub target: Location,
    /// What a partition does to the link (see `link::LINK_PARTITION_CRASH`).
    pub policy_tag: u8,
    /// 1 = original request (receiver reciprocates); 0 = the reverse request.
    pub reciprocate: u8,
    /// Correlation id for the acknowledged setup result. Zero for unlink.
    pub setup_id: u64,
}

/// Setup-result status shared by monitor and link acknowledgements.
pub const SETUP_STATUS_ACCEPTED: u8 = 0;
/// The exact target actor was already terminal or no longer present.
pub const SETUP_STATUS_TARGET_GONE: u8 = 1;
/// The receiver could not allocate the state needed to complete setup.
pub const SETUP_STATUS_RESOURCE_EXHAUSTED: u8 = 2;
/// The authenticated publication lacks the required export grant.
pub const SETUP_STATUS_REFUSED: u8 = 3;

/// Bounded acknowledged monitor/link setup result.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SetupResultPayload {
    /// Correlation id copied from the request.
    pub setup_id: u64,
    /// Watcher/linker observation id copied from the request.
    pub ref_id: u64,
    /// Exact target identity from the request.
    pub target: Location,
    /// One of the `SETUP_STATUS_*` constants.
    pub status: u8,
}

struct PayloadBytes<'a>(&'a [u8]);

impl Serialize for PayloadBytes<'_> {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: Serializer,
    {
        serializer.serialize_bytes(self.0)
    }
}

impl Serialize for ControlFrame {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: Serializer,
    {
        let mut map = serializer.serialize_map(Some(4))?;
        map.serialize_entry(&1u64, &self.version)?;
        map.serialize_entry(&2u64, &FRAME_TYPE_CONTROL)?;
        map.serialize_entry(&3u64, &self.ctrl_kind)?;
        map.serialize_entry(&4u64, &PayloadBytes(&self.payload))?;
        map.end()
    }
}

impl Serialize for EnvelopeFrame {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: Serializer,
    {
        let mut map = serializer.serialize_map(Some(8))?;
        map.serialize_entry(&1u64, &self.version)?;
        map.serialize_entry(&2u64, &FRAME_TYPE_ENVELOPE)?;
        map.serialize_entry(&3u64, &location_option_to_value(self.target))?;
        map.serialize_entry(&4u64, &location_option_to_value(self.source))?;
        map.serialize_entry(&5u64, &self.message.to_value())?;
        map.serialize_entry(&6u64, &PayloadBytes(&self.payload))?;
        map.serialize_entry(&7u64, &self.request_id)?;
        map.serialize_entry(&8u64, &self.budget_ns)?;
        map.end()
    }
}

impl<'de> Deserialize<'de> for ControlFrame {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        let value = Value::deserialize(deserializer)?;
        control_frame_from_value(&value).map_err(serde::de::Error::custom)
    }
}

impl<'de> Deserialize<'de> for EnvelopeFrame {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        let value = Value::deserialize(deserializer)?;
        envelope_frame_from_value(&value).map_err(serde::de::Error::custom)
    }
}

/// Errors returned by the fail-closed envelope encoder.
#[derive(Debug)]
pub enum EncodeError {
    /// A caller supplied a non-zero payload length with a null payload pointer.
    NullPayload { payload_len: usize },
    /// Handler identity or reply routing violates the envelope contract.
    InvalidEnvelope { reason: &'static str },
    /// The underlying CBOR writer failed.
    Cbor(ciborium::ser::Error<std::io::Error>),
}

impl std::fmt::Display for EncodeError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::NullPayload { payload_len } => {
                write!(
                    f,
                    "payload pointer is null for non-zero payload_len {payload_len}"
                )
            }
            Self::InvalidEnvelope { reason } => write!(f, "invalid envelope: {reason}"),
            Self::Cbor(e) => write!(f, "CBOR encode failed: {e}"),
        }
    }
}

impl std::error::Error for EncodeError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Cbor(e) => Some(e),
            Self::NullPayload { .. } | Self::InvalidEnvelope { .. } => None,
        }
    }
}

impl From<ciborium::ser::Error<std::io::Error>> for EncodeError {
    fn from(e: ciborium::ser::Error<std::io::Error>) -> Self {
        Self::Cbor(e)
    }
}

/// Errors returned by the bounded registry-gossip payload codec.
#[derive(Debug)]
pub enum RegistryGossipPayloadError {
    /// The shared checked data reader refused this control payload.
    Data(hew_codec::DecodeError),
    /// Payload exceeded [`MAX_REGISTRY_GOSSIP_PAYLOAD_BYTES`].
    PayloadTooLarge { len: usize, max: usize },
    /// Payload CBOR was malformed or truncated.
    CborDecode(ciborium::de::Error<std::io::Error>),
    /// Payload CBOR encoding failed.
    CborEncode(ciborium::ser::Error<std::io::Error>),
    /// Top-level payload shape was not the expected map.
    MalformedPayload { reason: &'static str },
    /// A payload map key was malformed.
    MalformedKey,
    /// Required payload key was absent.
    MissingKey { key: u64 },
    /// Unsupported payload key was present.
    UnknownKey { key: u64 },
    /// Payload key appeared more than once.
    DuplicateKey { key: u64 },
    /// Payload field had the wrong CBOR type or value range.
    MalformedField { key: u64, expected: &'static str },
    /// Registry op was not add or remove.
    InvalidOp { op: u8 },
}

impl std::fmt::Display for RegistryGossipPayloadError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Data(error) => write!(f, "checked control decode failed: {error}"),
            Self::PayloadTooLarge { len, max } => {
                write!(f, "registry gossip payload is too large ({len} > {max})")
            }
            Self::CborDecode(e) => write!(f, "registry gossip CBOR decode failed: {e}"),
            Self::CborEncode(e) => write!(f, "registry gossip CBOR encode failed: {e}"),
            Self::MalformedPayload { reason } => {
                write!(f, "malformed registry gossip payload: {reason}")
            }
            Self::MalformedKey => write!(
                f,
                "registry gossip payload map key is not a non-negative integer"
            ),
            Self::MissingKey { key } => {
                write!(f, "registry gossip payload is missing required key {key}")
            }
            Self::UnknownKey { key } => {
                write!(f, "registry gossip payload contains unsupported key {key}")
            }
            Self::DuplicateKey { key } => {
                write!(f, "registry gossip payload contains duplicate key {key}")
            }
            Self::MalformedField { key, expected } => {
                write!(f, "registry gossip payload key {key} is not {expected}")
            }
            Self::InvalidOp { op } => write!(f, "registry gossip op {op} is unsupported"),
        }
    }
}

impl std::error::Error for RegistryGossipPayloadError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Data(error) => Some(error),
            Self::CborDecode(e) => Some(e),
            Self::CborEncode(e) => Some(e),
            Self::PayloadTooLarge { .. }
            | Self::MalformedPayload { .. }
            | Self::MalformedKey
            | Self::MissingKey { .. }
            | Self::UnknownKey { .. }
            | Self::DuplicateKey { .. }
            | Self::MalformedField { .. }
            | Self::InvalidOp { .. } => None,
        }
    }
}

impl From<DecodeError> for RegistryGossipPayloadError {
    fn from(err: DecodeError) -> Self {
        match err {
            DecodeError::Data(error) => Self::Data(error),
            DecodeError::Cbor(e) => Self::CborDecode(e),
            DecodeError::MalformedFrame { reason } => Self::MalformedPayload { reason },
            DecodeError::MalformedKey => Self::MalformedKey,
            DecodeError::MissingKey { key } => Self::MissingKey { key },
            DecodeError::UnknownKey { key } => Self::UnknownKey { key },
            DecodeError::DuplicateKey { key } => Self::DuplicateKey { key },
            DecodeError::MalformedField { key, expected } => Self::MalformedField { key, expected },
            DecodeError::FrameTypeMissing
            | DecodeError::FrameTypeMalformed
            | DecodeError::FrameTypeUnsupported { .. }
            | DecodeError::UnknownVersion { .. } => Self::MalformedPayload {
                reason: "unexpected wire-frame field in registry gossip payload",
            },
        }
    }
}

/// Errors returned by the bounded SWIM control payload codec.
#[derive(Debug)]
pub enum SwimPayloadError {
    /// The shared checked data reader refused this control payload.
    Data(hew_codec::DecodeError),
    /// Encoded payload exceeded [`MAX_SWIM_PAYLOAD_BYTES`].
    PayloadTooLarge { len: usize, max: usize },
    /// Gossip batch exceeded [`MAX_SWIM_GOSSIP_ENTRIES`].
    TooManyGossipEntries { len: usize, max: usize },
    /// Payload CBOR was malformed or truncated.
    CborDecode(ciborium::de::Error<std::io::Error>),
    /// Payload CBOR encoding failed.
    CborEncode(ciborium::ser::Error<std::io::Error>),
    /// Top-level payload shape was not the expected map.
    MalformedPayload { reason: &'static str },
    /// A payload map key was malformed.
    MalformedKey,
    /// Required payload key was absent.
    MissingKey { key: u64 },
    /// Unsupported payload key was present.
    UnknownKey { key: u64 },
    /// Payload key appeared more than once.
    DuplicateKey { key: u64 },
    /// Payload field had the wrong CBOR type or value range.
    MalformedField { key: u64, expected: &'static str },
}

impl std::fmt::Display for SwimPayloadError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Data(error) => write!(f, "checked control decode failed: {error}"),
            Self::PayloadTooLarge { len, max } => {
                write!(f, "SWIM payload is too large ({len} > {max})")
            }
            Self::TooManyGossipEntries { len, max } => {
                write!(
                    f,
                    "SWIM payload carries too many gossip entries ({len} > {max})"
                )
            }
            Self::CborDecode(e) => write!(f, "SWIM CBOR decode failed: {e}"),
            Self::CborEncode(e) => write!(f, "SWIM CBOR encode failed: {e}"),
            Self::MalformedPayload { reason } => write!(f, "malformed SWIM payload: {reason}"),
            Self::MalformedKey => {
                write!(f, "SWIM payload map key is not a non-negative integer")
            }
            Self::MissingKey { key } => {
                write!(f, "SWIM payload is missing required key {key}")
            }
            Self::UnknownKey { key } => {
                write!(f, "SWIM payload contains unsupported key {key}")
            }
            Self::DuplicateKey { key } => {
                write!(f, "SWIM payload contains duplicate key {key}")
            }
            Self::MalformedField { key, expected } => {
                write!(f, "SWIM payload key {key} is not {expected}")
            }
        }
    }
}

impl std::error::Error for SwimPayloadError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Data(error) => Some(error),
            Self::CborDecode(e) => Some(e),
            Self::CborEncode(e) => Some(e),
            Self::PayloadTooLarge { .. }
            | Self::TooManyGossipEntries { .. }
            | Self::MalformedPayload { .. }
            | Self::MalformedKey
            | Self::MissingKey { .. }
            | Self::UnknownKey { .. }
            | Self::DuplicateKey { .. }
            | Self::MalformedField { .. } => None,
        }
    }
}

impl From<DecodeError> for SwimPayloadError {
    fn from(err: DecodeError) -> Self {
        match err {
            DecodeError::Data(error) => Self::Data(error),
            DecodeError::Cbor(e) => Self::CborDecode(e),
            DecodeError::MalformedFrame { reason } => Self::MalformedPayload { reason },
            DecodeError::MalformedKey => Self::MalformedKey,
            DecodeError::MissingKey { key } => Self::MissingKey { key },
            DecodeError::UnknownKey { key } => Self::UnknownKey { key },
            DecodeError::DuplicateKey { key } => Self::DuplicateKey { key },
            DecodeError::MalformedField { key, expected } => Self::MalformedField { key, expected },
            DecodeError::FrameTypeMissing
            | DecodeError::FrameTypeMalformed
            | DecodeError::FrameTypeUnsupported { .. }
            | DecodeError::UnknownVersion { .. } => Self::MalformedPayload {
                reason: "unexpected wire-frame field in SWIM payload",
            },
        }
    }
}

/// Errors returned by the bounded cross-node monitor payload codecs.
#[derive(Debug)]
pub enum MonitorPayloadError {
    /// A checked shared data walk refused a control payload.
    Data(hew_codec::DecodeError),
    /// Encoded payload exceeded its control-message size limit.
    PayloadTooLarge { len: usize, max: usize },
    /// Payload CBOR was malformed or truncated.
    CborDecode(ciborium::de::Error<std::io::Error>),
    /// Payload CBOR encoding failed.
    CborEncode(ciborium::ser::Error<std::io::Error>),
    /// Top-level payload shape was not the expected map.
    MalformedPayload { reason: &'static str },
    /// A payload map key was malformed.
    MalformedKey,
    /// Required payload key was absent.
    MissingKey { key: u64 },
    /// Unsupported payload key was present.
    UnknownKey { key: u64 },
    /// Payload key appeared more than once.
    DuplicateKey { key: u64 },
    /// Payload field had the wrong CBOR type or value range.
    MalformedField { key: u64, expected: &'static str },
}

impl std::fmt::Display for MonitorPayloadError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Data(error) => write!(f, "checked control decode failed: {error}"),
            Self::PayloadTooLarge { len, max } => {
                write!(f, "monitor payload is too large ({len} > {max})")
            }
            Self::CborDecode(e) => write!(f, "monitor CBOR decode failed: {e}"),
            Self::CborEncode(e) => write!(f, "monitor CBOR encode failed: {e}"),
            Self::MalformedPayload { reason } => write!(f, "malformed monitor payload: {reason}"),
            Self::MalformedKey => {
                write!(f, "monitor payload map key is not a non-negative integer")
            }
            Self::MissingKey { key } => {
                write!(f, "monitor payload is missing required key {key}")
            }
            Self::UnknownKey { key } => {
                write!(f, "monitor payload contains unsupported key {key}")
            }
            Self::DuplicateKey { key } => {
                write!(f, "monitor payload contains duplicate key {key}")
            }
            Self::MalformedField { key, expected } => {
                write!(f, "monitor payload key {key} is not {expected}")
            }
        }
    }
}

impl std::error::Error for MonitorPayloadError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Data(error) => Some(error),
            Self::CborDecode(e) => Some(e),
            Self::CborEncode(e) => Some(e),
            Self::PayloadTooLarge { .. }
            | Self::MalformedPayload { .. }
            | Self::MalformedKey
            | Self::MissingKey { .. }
            | Self::UnknownKey { .. }
            | Self::DuplicateKey { .. }
            | Self::MalformedField { .. } => None,
        }
    }
}

impl From<DecodeError> for MonitorPayloadError {
    fn from(err: DecodeError) -> Self {
        match err {
            DecodeError::Data(error) => Self::Data(error),
            DecodeError::Cbor(e) => Self::CborDecode(e),
            DecodeError::MalformedFrame { reason } => Self::MalformedPayload { reason },
            DecodeError::MalformedKey => Self::MalformedKey,
            DecodeError::MissingKey { key } => Self::MissingKey { key },
            DecodeError::UnknownKey { key } => Self::UnknownKey { key },
            DecodeError::DuplicateKey { key } => Self::DuplicateKey { key },
            DecodeError::MalformedField { key, expected } => Self::MalformedField { key, expected },
            DecodeError::FrameTypeMissing
            | DecodeError::FrameTypeMalformed
            | DecodeError::FrameTypeUnsupported { .. }
            | DecodeError::UnknownVersion { .. } => Self::MalformedPayload {
                reason: "unexpected wire-frame field in monitor payload",
            },
        }
    }
}

impl EnvelopeFrame {
    fn validate(&self) -> Result<(), &'static str> {
        if self
            .budget_ns
            .is_some_and(|budget| budget > i64::MAX.cast_unsigned())
        {
            return Err("request budget exceeds the supported range");
        }
        if self.budget_ns.is_some()
            && (self.request_id == 0 || !matches!(self.message, EnvelopeMessage::Service { .. }))
        {
            return Err("only asks may carry a request budget");
        }
        match &self.message {
            EnvelopeMessage::Service {
                handler, grant_id, ..
            } => {
                if self.target.is_none()
                    || self.request_id == 0
                    || *grant_id == 0
                    || !valid_handler_identity(handler)
                {
                    return Err(
                        "service request requires a target, request id and active grant identity",
                    );
                }
            }
            EnvelopeMessage::Withdraw => {
                if self.target.is_none()
                    || self.source.is_some()
                    || self.request_id == 0
                    || !self.payload.is_empty()
                {
                    return Err(
                        "withdrawal requires an exact target and request id without a payload",
                    );
                }
            }
            EnvelopeMessage::WaitProbe(probe) => {
                if self.target.is_none()
                    || self.source.is_some()
                    || self.request_id == 0
                    || !self.payload.is_empty()
                    || probe.probe == 0
                    || probe.hops > WAIT_PROBE_MAX_HOPS
                {
                    return Err(
                        "wait probe requires an exact target and request id without a payload",
                    );
                }
            }
            EnvelopeMessage::Reply | EnvelopeMessage::Rejected | EnvelopeMessage::NotAdmitted => {
                if self.target.is_some() || self.source.is_some() || self.request_id == 0 {
                    return Err("reply status requires reply routing");
                }
            }
        }
        Ok(())
    }
}

/// Encode a CBOR [`ControlFrame`].
///
/// # Errors
///
/// Returns [`EncodeError::Cbor`] when ciborium fails to serialise the frame.
pub fn encode_control_frame(frame: &ControlFrame) -> Result<Vec<u8>, EncodeError> {
    let mut bytes = Vec::new();
    ciborium::ser::into_writer(frame, &mut bytes)?;
    Ok(bytes)
}

/// Encode a CBOR [`EnvelopeFrame`].
///
/// # Errors
///
/// Returns [`EncodeError::Cbor`] when ciborium fails to serialise the frame.
pub fn encode_envelope_frame(frame: &EnvelopeFrame) -> Result<Vec<u8>, EncodeError> {
    frame
        .validate()
        .map_err(|reason| EncodeError::InvalidEnvelope { reason })?;
    let mut bytes = Vec::new();
    ciborium::ser::into_writer(frame, &mut bytes)?;
    Ok(bytes)
}

/// Build and encode an [`EnvelopeFrame`] from a C-ABI payload pointer.
///
/// # Safety
///
/// `payload` must be valid for `payload_len` readable bytes, or null when
/// `payload_len` is zero.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) unsafe fn encode_envelope_frame_from_raw_parts(
    target: Option<Location>,
    source: Option<Location>,
    message: EnvelopeMessage,
    payload: *const u8,
    payload_len: usize,
    request_id: u64,
    budget_ns: Option<u64>,
) -> Result<Vec<u8>, EncodeError> {
    let payload = if payload_len == 0 {
        Vec::new()
    } else if payload.is_null() {
        return Err(EncodeError::NullPayload { payload_len });
    } else {
        // SAFETY: caller guarantees `payload` is valid for `payload_len` bytes.
        unsafe { std::slice::from_raw_parts(payload, payload_len) }.to_vec()
    };
    encode_envelope_frame(&EnvelopeFrame {
        version: WIRE_VERSION,
        target,
        source,
        message,
        payload,
        request_id,
        budget_ns,
    })
}

fn valid_handler_identity(identity: &str) -> bool {
    !identity.is_empty() && identity.len() <= 4096 && !identity.contains('\0')
}

fn valid_service_offer(offer: &ServiceOfferPayload) -> bool {
    offer.request_id != 0
        && offer.grant_id != 0
        && offer.recipient.session_incarnation != 0
        && !offer.handlers.is_empty()
        && offer.handlers.len() <= MAX_SERVICE_HANDLERS
        && offer
            .handlers
            .iter()
            .all(|handler| valid_handler_identity(handler))
        && offer.handlers.windows(2).all(|pair| pair[0] < pair[1])
}

/// Encode one bounded, canonical authenticated service offer.
///
/// # Errors
/// Refuses invalid grants, unordered interfaces and oversized offers.
pub fn encode_service_offer_payload(offer: &ServiceOfferPayload) -> Result<Vec<u8>, EncodeError> {
    if !valid_service_offer(offer) {
        return Err(EncodeError::InvalidEnvelope {
            reason: "invalid service offer",
        });
    }
    let bytes = protocol::ServiceOffer {
        request_id: offer.request_id,
        grant_id: offer.grant_id,
        target: wire_location(offer.target),
        recipient: wire_session(offer.recipient),
        handlers: offer.handlers.clone(),
    }
    .encode(hew_codec::Format::Cbor);
    if bytes.len() > MAX_SERVICE_OFFER_BYTES {
        return Err(EncodeError::InvalidEnvelope {
            reason: "service offer exceeds its size limit",
        });
    }
    Ok(bytes)
}

/// Decode an exact service offer without trailing bytes or duplicate handlers.
///
/// # Errors
/// Refuses malformed, oversized or noncanonical grant/interface data.
pub fn decode_service_offer_payload(bytes: &[u8]) -> Result<ServiceOfferPayload, DecodeError> {
    if bytes.len() > MAX_SERVICE_OFFER_BYTES {
        return Err(DecodeError::MalformedFrame {
            reason: "service offer exceeds its size limit",
        });
    }
    let wire = protocol::ServiceOffer::decode(hew_codec::Format::Cbor, bytes)
        .map_err(DecodeError::Data)?;
    let offer = ServiceOfferPayload {
        request_id: wire.request_id,
        grant_id: wire.grant_id,
        target: checked_location(&wire.target, 2)?,
        recipient: checked_session(&wire.recipient, 3)?,
        handlers: wire.handlers,
    };
    if !valid_service_offer(&offer) {
        return Err(DecodeError::MalformedFrame {
            reason: "invalid service offer",
        });
    }
    Ok(offer)
}

/// Encode a service-grant retraction.
#[must_use]
pub fn encode_service_retract_payload(retract: &ServiceRetractPayload) -> Vec<u8> {
    protocol::ServiceRetract {
        grant_id: retract.grant_id,
        target: wire_location(retract.target),
    }
    .encode(hew_codec::Format::Cbor)
}

/// Decode an exact service-grant retraction.
///
/// # Errors
/// Refuses malformed payloads and the reserved zero grant.
pub fn decode_service_retract_payload(bytes: &[u8]) -> Result<ServiceRetractPayload, DecodeError> {
    let wire = protocol::ServiceRetract::decode(hew_codec::Format::Cbor, bytes)
        .map_err(DecodeError::Data)?;
    if wire.grant_id == 0 {
        return Err(DecodeError::MalformedFrame {
            reason: "invalid service retraction",
        });
    }
    Ok(ServiceRetractPayload {
        grant_id: wire.grant_id,
        target: checked_location(&wire.target, 2)?,
    })
}

/// Encode a bounded registry-gossip control payload.
///
/// # Errors
///
/// Returns [`RegistryGossipPayloadError`] if `payload` is not schema-valid, is
/// too large, or CBOR serialisation fails.
pub fn encode_registry_gossip_payload(
    payload: &RegistryGossipPayload,
) -> Result<Vec<u8>, RegistryGossipPayloadError> {
    validate_registry_gossip_payload(payload)?;

    let bytes = protocol::RegistryGossip {
        op: payload.op,
        name: payload.name.clone(),
        location: wire_location(payload.location),
    }
    .encode(hew_codec::Format::Cbor);
    if bytes.len() > MAX_REGISTRY_GOSSIP_PAYLOAD_BYTES {
        return Err(RegistryGossipPayloadError::PayloadTooLarge {
            len: bytes.len(),
            max: MAX_REGISTRY_GOSSIP_PAYLOAD_BYTES,
        });
    }
    Ok(bytes)
}

// -- Fail-closed decode surface --------------------------------------------

/// Errors returned by the fail-closed envelope decoders.
#[derive(Debug)]
pub enum DecodeError {
    /// A checked shared data walk refused a control payload.
    Data(hew_codec::DecodeError),
    /// The underlying CBOR bytes were malformed or truncated.
    Cbor(ciborium::de::Error<std::io::Error>),
    /// The top-level CBOR item is not a schema-conformant frame map.
    MalformedFrame { reason: &'static str },
    /// A top-level map key was not a non-negative CBOR integer representable as
    /// `u64`.
    MalformedKey,
    /// A required integer key is absent.
    MissingKey { key: u64 },
    /// A key outside the variant's CDDL key set is present.
    UnknownKey { key: u64 },
    /// Any integer key appeared more than once.
    DuplicateKey { key: u64 },
    /// Key 2 (`frame_type`) is absent.
    FrameTypeMissing,
    /// Key 2 is present but is not an `i64`-representable CBOR integer.
    FrameTypeMalformed,
    /// Key 2 is an integer but not supported by the requested decode surface.
    FrameTypeUnsupported { found: i64 },
    /// A required field value had the wrong CBOR major type or did not fit the
    /// Rust field type.
    MalformedField { key: u64, expected: &'static str },
    /// The frame's `version` field did not equal [`WIRE_VERSION`]. The
    /// CDDL contract requires decoders to refuse rather than try to interpret
    /// unknown versions.
    UnknownVersion { found: u8, expected: u8 },
}

impl std::fmt::Display for DecodeError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Data(error) => write!(f, "checked control decode failed: {error}"),
            Self::Cbor(e) => write!(f, "CBOR decode failed: {e}"),
            Self::MalformedFrame { reason } => write!(f, "malformed CBOR frame: {reason}"),
            Self::MalformedKey => {
                write!(f, "CBOR frame map key is not a non-negative integer")
            }
            Self::MissingKey { key } => write!(f, "CBOR frame is missing required key {key}"),
            Self::UnknownKey { key } => write!(f, "CBOR frame contains unsupported key {key}"),
            Self::DuplicateKey { key } => write!(f, "CBOR frame contains duplicate key {key}"),
            Self::FrameTypeMissing => write!(f, "CBOR frame is missing frame_type key 2"),
            Self::FrameTypeMalformed => {
                write!(f, "CBOR frame_type key 2 is not an i64 integer")
            }
            Self::FrameTypeUnsupported { found } => {
                write!(f, "unsupported CBOR frame_type {found}")
            }
            Self::MalformedField { key, expected } => {
                write!(f, "CBOR frame key {key} is not {expected}")
            }
            Self::UnknownVersion { found, expected } => write!(
                f,
                "unknown wire version {found}, expected {expected}; \
                 decoders MUST reject unknown versions (see schemas/envelope.cddl)"
            ),
        }
    }
}

impl std::error::Error for DecodeError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Data(error) => Some(error),
            Self::Cbor(e) => Some(e),
            Self::MalformedFrame { .. }
            | Self::MalformedKey
            | Self::MissingKey { .. }
            | Self::UnknownKey { .. }
            | Self::DuplicateKey { .. }
            | Self::FrameTypeMissing
            | Self::FrameTypeMalformed
            | Self::FrameTypeUnsupported { .. }
            | Self::MalformedField { .. }
            | Self::UnknownVersion { .. } => None,
        }
    }
}

impl From<ciborium::de::Error<std::io::Error>> for DecodeError {
    fn from(e: ciborium::de::Error<std::io::Error>) -> Self {
        Self::Cbor(e)
    }
}

/// Decode any CBOR-encoded wire frame from `bytes`.
///
/// # Errors
///
/// Returns explicit discriminator errors when key 2 is missing, malformed, or
/// unsupported. Malformed CBOR bytes return [`DecodeError::Cbor`].
pub fn decode_wire_frame(bytes: &[u8]) -> Result<WireFrame, DecodeError> {
    let value: Value = ciborium::de::from_reader(bytes)?;
    let map = collect_map(&value)?;
    match frame_type_from_map(&map)? {
        found if found == i64::from(FRAME_TYPE_CONTROL) => {
            let frame = control_frame_from_map(&map)?;
            ensure_wire_version(frame.version)?;
            Ok(WireFrame::Control(frame))
        }
        found if found == i64::from(FRAME_TYPE_ENVELOPE) => {
            let frame = envelope_frame_from_map(&map)?;
            ensure_wire_version(frame.version)?;
            Ok(WireFrame::Envelope(frame))
        }
        found => Err(DecodeError::FrameTypeUnsupported { found }),
    }
}

/// Decode a CBOR-encoded [`EnvelopeFrame`] from `bytes`, enforcing the
/// wire-version invariant.
///
/// # Errors
///
/// - [`DecodeError::Cbor`] if `bytes` are not valid CBOR.
/// - [`DecodeError::FrameTypeMissing`], [`DecodeError::FrameTypeMalformed`],
///   or [`DecodeError::FrameTypeUnsupported`] for discriminator failures.
/// - [`DecodeError::DuplicateKey`] for duplicate integer keys.
/// - [`DecodeError::UnknownVersion`] if decode succeeded but the frame's
///   `version` field does not equal [`WIRE_VERSION`].
pub fn decode_envelope_frame(bytes: &[u8]) -> Result<EnvelopeFrame, DecodeError> {
    let value: Value = ciborium::de::from_reader(bytes)?;
    let frame = envelope_frame_from_value(&value)?;
    ensure_wire_version(frame.version)?;
    Ok(frame)
}

/// Decode a CBOR-encoded [`ControlFrame`] from `bytes`, enforcing the
/// wire-version invariant. See [`decode_envelope_frame`] for the error
/// contract.
///
/// # Errors
///
/// Mirrors [`decode_envelope_frame`].
pub fn decode_control_frame(bytes: &[u8]) -> Result<ControlFrame, DecodeError> {
    let value: Value = ciborium::de::from_reader(bytes)?;
    let frame = control_frame_from_value(&value)?;
    ensure_wire_version(frame.version)?;
    Ok(frame)
}

/// Decode a bounded registry-gossip control payload.
///
/// # Errors
///
/// Returns [`RegistryGossipPayloadError`] if the payload is too large, malformed,
/// contains unknown keys, or carries an unsupported operation.
pub fn decode_registry_gossip_payload(
    bytes: &[u8],
) -> Result<RegistryGossipPayload, RegistryGossipPayloadError> {
    if bytes.len() > MAX_REGISTRY_GOSSIP_PAYLOAD_BYTES {
        return Err(RegistryGossipPayloadError::PayloadTooLarge {
            len: bytes.len(),
            max: MAX_REGISTRY_GOSSIP_PAYLOAD_BYTES,
        });
    }

    let wire = protocol::RegistryGossip::decode(hew_codec::Format::Cbor, bytes)
        .map_err(RegistryGossipPayloadError::Data)?;
    let payload = RegistryGossipPayload {
        op: wire.op,
        name: wire.name,
        location: checked_location(&wire.location, 3)?,
    };
    validate_registry_gossip_payload(&payload)?;
    Ok(payload)
}

/// Encode a bounded SWIM control payload.
///
/// # Errors
///
/// Returns [`SwimPayloadError`] if the gossip batch exceeds
/// [`MAX_SWIM_GOSSIP_ENTRIES`], the encoded payload exceeds
/// [`MAX_SWIM_PAYLOAD_BYTES`], or CBOR serialisation fails.
pub fn encode_swim_payload(payload: &SwimControlPayload) -> Result<Vec<u8>, SwimPayloadError> {
    if payload.gossip.len() > MAX_SWIM_GOSSIP_ENTRIES {
        return Err(SwimPayloadError::TooManyGossipEntries {
            len: payload.gossip.len(),
            max: MAX_SWIM_GOSSIP_ENTRIES,
        });
    }

    let bytes = protocol::SwimControl {
        msg_type: payload.msg_type,
        from: wire_session(payload.from),
        incarnation: payload.incarnation,
        target: payload.target.map(wire_session),
        gossip: payload
            .gossip
            .iter()
            .map(|entry| protocol::SwimGossip {
                member: wire_session(entry.member),
                state: entry.state,
                incarnation: entry.incarnation,
            })
            .collect(),
    }
    .encode(hew_codec::Format::Cbor);
    if bytes.len() > MAX_SWIM_PAYLOAD_BYTES {
        return Err(SwimPayloadError::PayloadTooLarge {
            len: bytes.len(),
            max: MAX_SWIM_PAYLOAD_BYTES,
        });
    }
    Ok(bytes)
}

/// Decode a bounded SWIM control payload.
///
/// # Errors
///
/// Returns [`SwimPayloadError`] if the payload is too large, malformed,
/// contains unknown keys, or carries more than [`MAX_SWIM_GOSSIP_ENTRIES`]
/// gossip entries.
pub fn decode_swim_payload(bytes: &[u8]) -> Result<SwimControlPayload, SwimPayloadError> {
    if bytes.len() > MAX_SWIM_PAYLOAD_BYTES {
        return Err(SwimPayloadError::PayloadTooLarge {
            len: bytes.len(),
            max: MAX_SWIM_PAYLOAD_BYTES,
        });
    }

    let wire = protocol::SwimControl::decode(hew_codec::Format::Cbor, bytes)
        .map_err(SwimPayloadError::Data)?;
    if wire.gossip.len() > MAX_SWIM_GOSSIP_ENTRIES {
        return Err(SwimPayloadError::TooManyGossipEntries {
            len: wire.gossip.len(),
            max: MAX_SWIM_GOSSIP_ENTRIES,
        });
    }
    Ok(SwimControlPayload {
        msg_type: wire.msg_type,
        from: checked_session(&wire.from, 2)?,
        incarnation: wire.incarnation,
        target: wire
            .target
            .as_ref()
            .map(|target| checked_session(target, 4))
            .transpose()?,
        gossip: wire
            .gossip
            .iter()
            .map(|entry| {
                Ok(SwimGossipEntry {
                    member: checked_session(&entry.member, 1)?,
                    state: entry.state,
                    incarnation: entry.incarnation,
                })
            })
            .collect::<Result<_, DecodeError>>()?,
    })
}

/// Encode a bounded cross-node monitor REQUEST / DEMONITOR payload.
///
/// # Errors
///
/// Returns [`MonitorPayloadError`] if CBOR serialisation fails or the encoded
/// payload exceeds [`MAX_MONITOR_PAYLOAD_BYTES`].
pub fn encode_monitor_req_payload(
    payload: &MonitorReqPayload,
) -> Result<Vec<u8>, MonitorPayloadError> {
    let value = Value::Map(vec![
        (
            Value::Integer(Integer::from(1u64)),
            location_to_value(payload.watcher),
        ),
        (
            Value::Integer(Integer::from(2u64)),
            Value::Integer(Integer::from(payload.ref_id)),
        ),
        (
            Value::Integer(Integer::from(3u64)),
            location_to_value(payload.target),
        ),
        (
            Value::Integer(Integer::from(4u64)),
            Value::Integer(Integer::from(payload.setup_id)),
        ),
        (
            Value::Integer(5u64.into()),
            Value::Integer(payload.grant_id.into()),
        ),
    ]);
    let mut bytes = Vec::new();
    ciborium::ser::into_writer(&value, &mut bytes).map_err(MonitorPayloadError::CborEncode)?;
    if bytes.len() > MAX_MONITOR_PAYLOAD_BYTES {
        return Err(MonitorPayloadError::PayloadTooLarge {
            len: bytes.len(),
            max: MAX_MONITOR_PAYLOAD_BYTES,
        });
    }
    Ok(bytes)
}

/// Decode a bounded cross-node monitor REQUEST / DEMONITOR payload.
///
/// # Errors
///
/// Returns [`MonitorPayloadError`] if the payload is too large, malformed, or
/// contains unknown / duplicate / missing keys.
pub fn decode_monitor_req_payload(bytes: &[u8]) -> Result<MonitorReqPayload, MonitorPayloadError> {
    if bytes.len() > MAX_MONITOR_PAYLOAD_BYTES {
        return Err(MonitorPayloadError::PayloadTooLarge {
            len: bytes.len(),
            max: MAX_MONITOR_PAYLOAD_BYTES,
        });
    }
    let value: Value = ciborium::de::from_reader(bytes).map_err(MonitorPayloadError::CborDecode)?;
    let map = collect_map(&value)?;
    ensure_exact_keys(&map, &[1, 2, 3, 4, 5])?;
    Ok(MonitorReqPayload {
        grant_id: value_to_u64(required(&map, 5)?, 5)?,
        watcher: value_to_location(required(&map, 1)?, 1)?,
        ref_id: value_to_u64(required(&map, 2)?, 2)?,
        target: value_to_location(required(&map, 3)?, 3)?,
        setup_id: value_to_u64(required(&map, 4)?, 4)?,
    })
}

/// Encode a bounded cross-node monitor DOWN payload in the original wire format.
///
/// # Errors
///
/// Returns [`MonitorPayloadError`] if CBOR serialisation fails or the encoded
/// payload exceeds [`MAX_TERMINAL_PAYLOAD_BYTES`], or its cleanup fault has a
/// zero code or diagnostic exceeding [`MAX_TERMINAL_FAULT_MESSAGE_BYTES`].
pub fn encode_monitor_down_payload(
    payload: &MonitorDownPayload,
) -> Result<Vec<u8>, MonitorPayloadError> {
    encode_terminal_payload(payload, false)
}

pub(crate) fn encode_terminal_payload(
    payload: &MonitorDownPayload,
    terminal_fault: bool,
) -> Result<Vec<u8>, MonitorPayloadError> {
    validate_cleanup_fault(payload.close_fault.as_ref())?;
    let down = protocol::MonitorDown {
        ref_id: payload.ref_id,
        target: wire_location(payload.target),
        reason: protocol::DownReason {
            tag: DOWN_REASON_ACTOR_STATE,
            code: payload.reason,
        },
        crash_kind: payload.crash_kind,
        end_reason: payload.end_reason,
        close_fault: payload
            .close_fault
            .as_ref()
            .map(|(code, message)| protocol::CleanupFault {
                code: *code,
                message: message.clone(),
            }),
    };
    let bytes = if terminal_fault {
        validate_terminal_fault(payload.end_reason, payload.fault_code)?;
        protocol::MonitorDownWithFault {
            down,
            fault_code: payload.fault_code,
        }
        .encode(hew_codec::Format::Cbor)
    } else {
        down.encode(hew_codec::Format::Cbor)
    };
    if bytes.len() > MAX_TERMINAL_PAYLOAD_BYTES {
        return Err(MonitorPayloadError::PayloadTooLarge {
            len: bytes.len(),
            max: MAX_TERMINAL_PAYLOAD_BYTES,
        });
    }
    Ok(bytes)
}

/// Decode a bounded cross-node monitor DOWN payload in the original wire format.
///
/// # Errors
///
/// Returns [`MonitorPayloadError`] if the payload is too large, malformed, or
/// contains unknown / duplicate / missing keys.
pub fn decode_monitor_down_payload(
    bytes: &[u8],
) -> Result<MonitorDownPayload, MonitorPayloadError> {
    decode_terminal_payload(bytes, false)
}

pub(crate) fn decode_terminal_payload(
    bytes: &[u8],
    terminal_fault: bool,
) -> Result<MonitorDownPayload, MonitorPayloadError> {
    if bytes.len() > MAX_TERMINAL_PAYLOAD_BYTES {
        return Err(MonitorPayloadError::PayloadTooLarge {
            len: bytes.len(),
            max: MAX_TERMINAL_PAYLOAD_BYTES,
        });
    }
    let (wire, fault_code) = if terminal_fault {
        let extended = protocol::MonitorDownWithFault::decode(hew_codec::Format::Cbor, bytes)
            .map_err(DecodeError::Data)?;
        (extended.down, extended.fault_code)
    } else {
        let down = protocol::MonitorDown::decode(hew_codec::Format::Cbor, bytes)
            .map_err(DecodeError::Data)?;
        (down, None)
    };
    if wire.end_reason > 4 {
        return Err(DecodeError::MalformedField {
            key: 5,
            expected: "a known actor end reason",
        }
        .into());
    }
    if wire.reason.tag != DOWN_REASON_ACTOR_STATE {
        return Err(DecodeError::MalformedField {
            key: 3,
            expected: "a known DOWN reason tag",
        }
        .into());
    }
    let close_fault = wire.close_fault.map(|fault| (fault.code, fault.message));
    validate_cleanup_fault(close_fault.as_ref())?;
    validate_terminal_fault(wire.end_reason, fault_code)?;
    Ok(MonitorDownPayload {
        ref_id: wire.ref_id,
        target: checked_location(&wire.target, 2)?,
        reason: wire.reason.code,
        crash_kind: wire.crash_kind,
        end_reason: wire.end_reason,
        fault_code,
        close_fault,
    })
}

fn validate_terminal_fault(end_reason: u8, fault_code: Option<i32>) -> Result<(), DecodeError> {
    if fault_code.is_some_and(|code| {
        code == 0 || end_reason != crate::internal::types::ActorEndReason::Crashed as u8
    }) {
        return Err(DecodeError::MalformedField {
            key: 2,
            expected: "a nonzero fault code for a crashed actor",
        });
    }
    Ok(())
}

/// Encode a bounded cross-node link REQUEST / UNLINK payload.
///
/// # Errors
///
/// Returns [`MonitorPayloadError`] if CBOR serialisation fails or the encoded
/// payload exceeds [`MAX_LINK_PAYLOAD_BYTES`].
pub fn encode_link_req_payload(payload: &LinkReqPayload) -> Result<Vec<u8>, MonitorPayloadError> {
    let value = Value::Map(vec![
        (
            Value::Integer(Integer::from(1u64)),
            location_to_value(payload.linker),
        ),
        (
            Value::Integer(Integer::from(2u64)),
            Value::Integer(Integer::from(payload.ref_id)),
        ),
        (
            Value::Integer(Integer::from(3u64)),
            location_to_value(payload.target),
        ),
        (
            Value::Integer(Integer::from(4u64)),
            Value::Integer(Integer::from(payload.policy_tag)),
        ),
        (
            Value::Integer(Integer::from(5u64)),
            Value::Integer(Integer::from(payload.reciprocate)),
        ),
        (
            Value::Integer(Integer::from(6u64)),
            Value::Integer(Integer::from(payload.setup_id)),
        ),
        (
            Value::Integer(7u64.into()),
            Value::Integer(payload.grant_id.into()),
        ),
        (
            Value::Integer(8u64.into()),
            Value::Integer(payload.reciprocal_ref.into()),
        ),
    ]);
    let mut bytes = Vec::new();
    ciborium::ser::into_writer(&value, &mut bytes).map_err(MonitorPayloadError::CborEncode)?;
    if bytes.len() > MAX_LINK_PAYLOAD_BYTES {
        return Err(MonitorPayloadError::PayloadTooLarge {
            len: bytes.len(),
            max: MAX_LINK_PAYLOAD_BYTES,
        });
    }
    Ok(bytes)
}

/// Decode a bounded cross-node link REQUEST / UNLINK payload.
///
/// # Errors
///
/// Returns [`MonitorPayloadError`] if the payload is too large, malformed, or
/// contains unknown / duplicate / missing keys. The decode bar is HIGHER-stakes
/// than monitor: a fabricated link request would register a link that can later
/// crash a real actor, so the exact-keys / range checks are not optional.
pub fn decode_link_req_payload(bytes: &[u8]) -> Result<LinkReqPayload, MonitorPayloadError> {
    if bytes.len() > MAX_LINK_PAYLOAD_BYTES {
        return Err(MonitorPayloadError::PayloadTooLarge {
            len: bytes.len(),
            max: MAX_LINK_PAYLOAD_BYTES,
        });
    }
    let value: Value = ciborium::de::from_reader(bytes).map_err(MonitorPayloadError::CborDecode)?;
    let map = collect_map(&value)?;
    ensure_exact_keys(&map, &[1, 2, 3, 4, 5, 6, 7, 8])?;
    Ok(LinkReqPayload {
        grant_id: value_to_u64(required(&map, 7)?, 7)?,
        reciprocal_ref: value_to_u64(required(&map, 8)?, 8)?,
        linker: value_to_location(required(&map, 1)?, 1)?,
        ref_id: value_to_u64(required(&map, 2)?, 2)?,
        target: value_to_location(required(&map, 3)?, 3)?,
        policy_tag: value_to_u8(required(&map, 4)?, 4)?,
        reciprocate: value_to_u8(required(&map, 5)?, 5)?,
        setup_id: value_to_u64(required(&map, 6)?, 6)?,
    })
}

/// Encode a bounded acknowledged monitor/link setup result.
///
/// # Errors
///
/// Returns [`MonitorPayloadError`] if CBOR serialisation fails or the encoded
/// payload exceeds [`MAX_LINK_PAYLOAD_BYTES`].
pub fn encode_setup_result_payload(
    payload: &SetupResultPayload,
) -> Result<Vec<u8>, MonitorPayloadError> {
    let value = Value::Map(vec![
        (
            Value::Integer(Integer::from(1u64)),
            Value::Integer(Integer::from(payload.setup_id)),
        ),
        (
            Value::Integer(Integer::from(2u64)),
            Value::Integer(Integer::from(payload.ref_id)),
        ),
        (
            Value::Integer(Integer::from(3u64)),
            location_to_value(payload.target),
        ),
        (
            Value::Integer(Integer::from(4u64)),
            Value::Integer(Integer::from(payload.status)),
        ),
    ]);
    let mut bytes = Vec::new();
    ciborium::ser::into_writer(&value, &mut bytes).map_err(MonitorPayloadError::CborEncode)?;
    if bytes.len() > MAX_LINK_PAYLOAD_BYTES {
        return Err(MonitorPayloadError::PayloadTooLarge {
            len: bytes.len(),
            max: MAX_LINK_PAYLOAD_BYTES,
        });
    }
    Ok(bytes)
}

/// Decode a bounded acknowledged monitor/link setup result.
///
/// # Errors
///
/// Returns [`MonitorPayloadError`] if the payload is oversized, malformed, has
/// unknown keys, or carries an unknown setup status.
pub fn decode_setup_result_payload(
    bytes: &[u8],
) -> Result<SetupResultPayload, MonitorPayloadError> {
    if bytes.len() > MAX_LINK_PAYLOAD_BYTES {
        return Err(MonitorPayloadError::PayloadTooLarge {
            len: bytes.len(),
            max: MAX_LINK_PAYLOAD_BYTES,
        });
    }
    let value: Value = ciborium::de::from_reader(bytes).map_err(MonitorPayloadError::CborDecode)?;
    let map = collect_map(&value)?;
    ensure_exact_keys(&map, &[1, 2, 3, 4])?;
    let status = value_to_u8(required(&map, 4)?, 4)?;
    if status > SETUP_STATUS_REFUSED {
        return Err(MonitorPayloadError::MalformedField {
            key: 4,
            expected: "a known setup status (0..=3)",
        });
    }
    Ok(SetupResultPayload {
        setup_id: value_to_u64(required(&map, 1)?, 1)?,
        ref_id: value_to_u64(required(&map, 2)?, 2)?,
        target: value_to_location(required(&map, 3)?, 3)?,
        status,
    })
}

/// Encode a bounded cross-node link DOWN payload.
///
/// The DOWN shape is identical to the monitor DOWN;
/// the divergence is in the receiver's HANDLING (mailbox-EXIT crash, not a recv
/// slot), not the wire shape. Reuses [`encode_monitor_down_payload`] under the
/// [`MAX_TERMINAL_PAYLOAD_BYTES`] bound.
///
/// # Errors
///
/// Returns [`MonitorPayloadError`] on encode failure or oversize.
pub fn encode_link_down_payload(
    payload: &MonitorDownPayload,
) -> Result<Vec<u8>, MonitorPayloadError> {
    encode_monitor_down_payload(payload)
}

/// Decode a bounded cross-node link DOWN payload with the monitor DOWN shape.
///
/// # Errors
///
/// Returns [`MonitorPayloadError`] if the payload is too large, malformed, or
/// contains unknown / duplicate / missing keys.
pub fn decode_link_down_payload(bytes: &[u8]) -> Result<MonitorDownPayload, MonitorPayloadError> {
    decode_monitor_down_payload(bytes)
}

fn control_frame_from_value(value: &Value) -> Result<ControlFrame, DecodeError> {
    let map = collect_map(value)?;
    control_frame_from_map(&map)
}

fn envelope_frame_from_value(value: &Value) -> Result<EnvelopeFrame, DecodeError> {
    let map = collect_map(value)?;
    envelope_frame_from_map(&map)
}

fn control_frame_from_map(map: &BTreeMap<u64, &Value>) -> Result<ControlFrame, DecodeError> {
    ensure_frame_type(map, FRAME_TYPE_CONTROL)?;
    ensure_exact_keys(map, &[1, 2, 3, 4])?;
    Ok(ControlFrame {
        version: value_to_u8(required(map, 1)?, 1)?,
        ctrl_kind: value_to_u64(required(map, 3)?, 3)?,
        payload: value_to_bytes(required(map, 4)?, 4)?,
    })
}

fn envelope_frame_from_map(map: &BTreeMap<u64, &Value>) -> Result<EnvelopeFrame, DecodeError> {
    ensure_frame_type(map, FRAME_TYPE_ENVELOPE)?;
    ensure_exact_keys(map, &[1, 2, 3, 4, 5, 6, 7, 8])?;
    let frame = EnvelopeFrame {
        version: value_to_u8(required(map, 1)?, 1)?,
        target: value_to_location_option(required(map, 3)?, 3)?,
        source: value_to_location_option(required(map, 4)?, 4)?,
        message: EnvelopeMessage::from_value(required(map, 5)?)?,
        payload: value_to_bytes(required(map, 6)?, 6)?,
        request_id: value_to_u64(required(map, 7)?, 7)?,
        budget_ns: match required(map, 8)? {
            Value::Null => None,
            value => Some(value_to_u64(value, 8)?),
        },
    };
    frame
        .validate()
        .map_err(|reason| DecodeError::MalformedFrame { reason })?;
    Ok(frame)
}

fn collect_map(value: &Value) -> Result<BTreeMap<u64, &Value>, DecodeError> {
    let Value::Map(entries) = value else {
        return Err(DecodeError::MalformedFrame {
            reason: "top-level CBOR item is not a map",
        });
    };

    let mut map = BTreeMap::new();
    for (key, value) in entries {
        let key = key_to_u64(key)?;
        if map.insert(key, value).is_some() {
            return Err(DecodeError::DuplicateKey { key });
        }
    }
    Ok(map)
}

fn key_to_u64(value: &Value) -> Result<u64, DecodeError> {
    let Value::Integer(integer) = value else {
        return Err(DecodeError::MalformedKey);
    };
    let raw = integer_to_i128(*integer);
    u64::try_from(raw).map_err(|_| DecodeError::MalformedKey)
}

fn ensure_exact_keys(
    map: &BTreeMap<u64, &Value>,
    expected_keys: &[u64],
) -> Result<(), DecodeError> {
    for key in expected_keys {
        if !map.contains_key(key) {
            return Err(DecodeError::MissingKey { key: *key });
        }
    }
    for key in map.keys() {
        if !expected_keys.contains(key) {
            return Err(DecodeError::UnknownKey { key: *key });
        }
    }
    Ok(())
}

fn ensure_frame_type(
    map: &BTreeMap<u64, &Value>,
    expected_frame_type: u8,
) -> Result<(), DecodeError> {
    let found = frame_type_from_map(map)?;
    if found == i64::from(expected_frame_type) {
        Ok(())
    } else {
        Err(DecodeError::FrameTypeUnsupported { found })
    }
}

fn frame_type_from_map(map: &BTreeMap<u64, &Value>) -> Result<i64, DecodeError> {
    let value = map.get(&2).copied().ok_or(DecodeError::FrameTypeMissing)?;
    let Value::Integer(integer) = value else {
        return Err(DecodeError::FrameTypeMalformed);
    };
    i64::try_from(integer_to_i128(*integer)).map_err(|_| DecodeError::FrameTypeMalformed)
}

fn required<'a>(map: &'a BTreeMap<u64, &Value>, key: u64) -> Result<&'a Value, DecodeError> {
    map.get(&key)
        .copied()
        .ok_or(DecodeError::MissingKey { key })
}

fn value_to_u8(value: &Value, key: u64) -> Result<u8, DecodeError> {
    let integer = value_to_integer(value, key, "a u8 integer")?;
    u8::try_from(integer).map_err(|_| DecodeError::MalformedField {
        key,
        expected: "a u8 integer",
    })
}

fn value_to_u64(value: &Value, key: u64) -> Result<u64, DecodeError> {
    let integer = value_to_integer(value, key, "a u64 integer")?;
    u64::try_from(integer).map_err(|_| DecodeError::MalformedField {
        key,
        expected: "a u64 integer",
    })
}

fn value_to_integer(value: &Value, key: u64, expected: &'static str) -> Result<i128, DecodeError> {
    match value {
        Value::Integer(integer) => Ok(integer_to_i128(*integer)),
        _ => Err(DecodeError::MalformedField { key, expected }),
    }
}

fn value_to_bytes(value: &Value, key: u64) -> Result<Vec<u8>, DecodeError> {
    match value {
        Value::Bytes(bytes) => Ok(bytes.clone()),
        _ => Err(DecodeError::MalformedField {
            key,
            expected: "a CBOR byte string",
        }),
    }
}

fn value_to_text(value: &Value, key: u64) -> Result<String, DecodeError> {
    match value {
        Value::Text(text) => Ok(text.clone()),
        _ => Err(DecodeError::MalformedField {
            key,
            expected: "a CBOR text string",
        }),
    }
}

fn node_id_to_value(node_id: NodeId) -> Value {
    Value::Bytes(node_id.to_bytes().to_vec())
}

fn value_to_node_id(value: &Value, key: u64) -> Result<NodeId, DecodeError> {
    let Value::Bytes(bytes) = value else {
        return Err(DecodeError::MalformedField {
            key,
            expected: "a 16-byte node id",
        });
    };
    checked_node_id(bytes, key)
}

fn wire_location(location: Location) -> protocol::WireLocation {
    protocol::WireLocation {
        node: location.node().to_bytes().to_vec(),
        target_id: location.target().id(),
        incarnation: location.incarnation(),
        target_kind: location.target().kind(),
    }
}

fn checked_node_id(bytes: &[u8], key: u64) -> Result<NodeId, DecodeError> {
    let bytes: [u8; 16] = bytes.try_into().map_err(|_| DecodeError::MalformedField {
        key,
        expected: "a non-zero 16-byte node id",
    })?;
    if bytes == [0; 16] {
        return Err(DecodeError::MalformedField {
            key,
            expected: "a non-zero 16-byte node id",
        });
    }
    Ok(NodeId::from_bytes(bytes))
}

fn checked_location(wire: &protocol::WireLocation, key: u64) -> Result<Location, DecodeError> {
    Location::try_from(crate::node_identity::HewLocation {
        node: checked_node_id(&wire.node, key)?.into(),
        target_id: wire.target_id,
        incarnation: wire.incarnation,
        target_kind: wire.target_kind,
    })
    .map_err(|_| DecodeError::MalformedField {
        key,
        expected: "a location with a known target kind and non-zero identity and session",
    })
}

fn validate_cleanup_fault(fault: Option<&(i32, String)>) -> Result<(), MonitorPayloadError> {
    match fault {
        Some((0, _)) => Err(MonitorPayloadError::MalformedField {
            key: 6,
            expected: "a nonzero cleanup fault code",
        }),
        Some((_, message)) if message.len() > MAX_TERMINAL_FAULT_MESSAGE_BYTES => {
            Err(MonitorPayloadError::MalformedField {
                key: 6,
                expected: "cleanup fault diagnostic of at most 4096 UTF-8 bytes",
            })
        }
        _ => Ok(()),
    }
}

fn location_to_value(location: Location) -> Value {
    Value::Map(vec![
        (
            Value::Integer(Integer::from(1u64)),
            node_id_to_value(location.node()),
        ),
        (
            Value::Integer(Integer::from(2u64)),
            Value::Integer(Integer::from(location.target().id())),
        ),
        (
            Value::Integer(Integer::from(3u64)),
            Value::Integer(Integer::from(location.incarnation())),
        ),
        (
            Value::Integer(Integer::from(4u64)),
            Value::Integer(Integer::from(location.target().kind())),
        ),
    ])
}

fn location_option_to_value(location: Option<Location>) -> Value {
    location.map_or(Value::Null, location_to_value)
}

fn value_to_location(value: &Value, key: u64) -> Result<Location, DecodeError> {
    let map = collect_map(value).map_err(|_| DecodeError::MalformedField {
        key,
        expected: "a location map",
    })?;
    ensure_exact_keys(&map, &[1, 2, 3, 4])?;
    let node = value_to_node_id(required(&map, 1)?, key)?;
    let slot = value_to_u64(required(&map, 2)?, key)?;
    let incarnation_raw = value_to_u64(required(&map, 3)?, key)?;
    let incarnation = u32::try_from(incarnation_raw).map_err(|_| DecodeError::MalformedField {
        key,
        expected: "a location with a u32 session incarnation",
    })?;
    let kind = value_to_u64(required(&map, 4)?, key)?;
    let kind = u32::try_from(kind).map_err(|_| DecodeError::MalformedField {
        key,
        expected: "a known location target kind",
    })?;
    Location::try_from(crate::node_identity::HewLocation {
        node: node.into(),
        target_id: slot,
        incarnation,
        target_kind: kind,
    })
    .map_err(|_| DecodeError::MalformedField {
        key,
        expected: "a location with a known target kind and non-zero identity and session",
    })
}

fn value_to_location_option(value: &Value, key: u64) -> Result<Option<Location>, DecodeError> {
    if matches!(value, Value::Null) {
        Ok(None)
    } else {
        value_to_location(value, key).map(Some)
    }
}

pub(crate) fn wire_session(identity: NodeSessionIdentity) -> protocol::WireSession {
    protocol::WireSession {
        node: identity.node_id.to_bytes().to_vec(),
        incarnation: identity.session_incarnation,
    }
}

pub(crate) fn checked_session(
    wire: &protocol::WireSession,
    key: u64,
) -> Result<NodeSessionIdentity, DecodeError> {
    if wire.incarnation == 0 {
        return Err(DecodeError::MalformedField {
            key,
            expected: "a node session with non-zero incarnation",
        });
    }
    Ok(NodeSessionIdentity {
        node_id: checked_node_id(&wire.node, key)?,
        session_incarnation: wire.incarnation,
    })
}

const DOWN_REASON_ACTOR_STATE: u8 = 1;

pub(crate) fn validate_registry_gossip_payload(
    payload: &RegistryGossipPayload,
) -> Result<(), RegistryGossipPayloadError> {
    match payload.op {
        REGISTRY_GOSSIP_OP_ADD | REGISTRY_GOSSIP_OP_REMOVE => {}
        op => return Err(RegistryGossipPayloadError::InvalidOp { op }),
    }

    if payload.name.len() > MAX_REGISTRY_GOSSIP_NAME_BYTES {
        return Err(RegistryGossipPayloadError::MalformedField {
            key: 2,
            expected: "a registry name within the gossip name length bound",
        });
    }
    if payload.name.as_bytes().contains(&0) {
        return Err(RegistryGossipPayloadError::MalformedField {
            key: 2,
            expected: "a registry name without NUL bytes",
        });
    }
    Ok(())
}

fn integer_to_i128(integer: Integer) -> i128 {
    integer.into()
}

fn ensure_wire_version(version: u8) -> Result<(), DecodeError> {
    if version == WIRE_VERSION {
        Ok(())
    } else {
        Err(DecodeError::UnknownVersion {
            found: version,
            expected: WIRE_VERSION,
        })
    }
}

#[cfg(test)]
mod schema_version_tests {
    use super::WIRE_VERSION;

    #[test]
    fn envelope_cddl_matches_wire_version_constant() {
        let cddl = include_str!("../schemas/envelope.cddl");
        let parsed = cddl
            .lines()
            .find_map(|line| {
                let rest = line.trim().strip_prefix("wire-version")?;
                let rhs = rest.trim().strip_prefix('=')?.trim();
                let digits = rhs.split_whitespace().next()?;
                digits.parse::<u8>().ok()
            })
            .expect("schemas/envelope.cddl must declare `wire-version = <u8>`");
        assert_eq!(
            parsed, WIRE_VERSION,
            "schemas/envelope.cddl wire-version ({parsed}) drifted from WIRE_VERSION ({WIRE_VERSION})"
        );
    }
}
