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

use std::collections::BTreeMap;

use crate::call_metadata::{DeliveryContext, Entry, Metadata};
use hew_codec::{Format, Member, Sink, Source, Table, Value as CodecValue};
use serde::de::{self, DeserializeSeed, MapAccess, SeqAccess, Visitor};
use serde::ser::SerializeMap;
use serde::{Deserialize, Deserializer, Serialize, Serializer};

use crate::node_identity::{Location, NodeId};
use crate::node_protocol_generated as protocol;

/// Current wire protocol version.
///
/// Frames carrying any other version value MUST be rejected by the decoder.
pub const WIRE_VERSION: u8 = 15;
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
/// Request a typed grant from a named publication.
pub const CTRL_LOOKUP_REQUEST: u64 = 17;
/// Answer one lookup on its authenticated connection.
pub const CTRL_LOOKUP_RESULT: u64 = 18;
/// Cancel or relinquish a recipient session's lookup.
pub const CTRL_LOOKUP_RELEASE: u64 = 19;
pub const MAX_SERVICE_HANDLERS: usize = hew_codec::contract::MAX_OPERATIONS;
pub const MAX_SERVICE_OFFER_BYTES: usize = hew_codec::contract::MAX_OFFER_BYTES;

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
    const SERVICE_MEMBERS: &'static [Member<'static>] = &[
        Member::new("handler", 1, 0),
        Member::new("grant_id", 2, 0),
        Member::new("kind", 3, 0),
    ];

    fn write(&self, sink: &mut Sink<'_>) {
        match self {
            Self::Service {
                handler,
                grant_id,
                kind,
            } => {
                sink.record_begin(Table::new(Self::SERVICE_MEMBERS, true));
                sink.field(0);
                sink.str(handler);
                sink.field(1);
                sink.u64(*grant_id);
                sink.field(2);
                sink.u64(u64::from(*kind as u8));
                sink.record_end();
            }
            Self::Reply => sink.u64(0),
            Self::Rejected => sink.u64(1),
            Self::NotAdmitted => sink.u64(3),
            Self::Withdraw => sink.u64(2),
            Self::WaitProbe(probe) => {
                sink.seq_begin(3);
                sink.u64(u64::from(WAIT_PROBE_VERSION));
                sink.u64(probe.probe);
                sink.u64(u64::from(probe.hops));
                sink.seq_end();
            }
        }
    }

    fn to_value(&self) -> CodecValue {
        match self {
            Self::Service {
                handler,
                grant_id,
                kind,
            } => CodecValue::Map(vec![
                (CodecValue::Int(1), CodecValue::Str(handler.clone())),
                (CodecValue::Int(2), CodecValue::Int(i128::from(*grant_id))),
                (CodecValue::Int(3), CodecValue::Int(i128::from(*kind as u8))),
            ]),
            Self::Reply => CodecValue::Int(0),
            Self::Rejected => CodecValue::Int(1),
            Self::NotAdmitted => CodecValue::Int(3),
            Self::Withdraw => CodecValue::Int(2),
            Self::WaitProbe(probe) => CodecValue::Seq(vec![
                CodecValue::Int(i128::from(WAIT_PROBE_VERSION)),
                CodecValue::Int(i128::from(probe.probe)),
                CodecValue::Int(i128::from(probe.hops)),
            ]),
        }
    }

    fn from_value(value: &CodecValue) -> Result<Self, DecodeError> {
        match value {
            CodecValue::Map(_) => {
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
            CodecValue::Int(0) => Ok(Self::Reply),
            CodecValue::Int(1) => Ok(Self::Rejected),
            CodecValue::Int(3) => Ok(Self::NotAdmitted),
            CodecValue::Int(2) => Ok(Self::Withdraw),
            CodecValue::Seq(items) => {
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

    /// Serialized message body. May be empty for zero-payload messages.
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

    /// Immutable request metadata and originating trace (CDDL keys 9 and 10).
    pub delivery: DeliveryContext,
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
    pub contract: hew_codec::contract::Contract,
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
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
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
/// - `gossip` is the bounded piggybacked membership batch.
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
///   `HewActorState` value for a clean exit / crash, verbatim.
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

/// Maximum valid `PartitionPolicy` discriminant carried in
/// [`LinkReqPayload::policy_tag`] (`0..=4`).
pub const MAX_LINK_POLICY_TAG: u8 = 4;
/// Maximum valid reciprocation flag carried in
/// [`LinkReqPayload::reciprocate`] (`0` or `1`).
pub const MAX_LINK_RECIPROCATE: u8 = 1;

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
        let mut map = serializer.serialize_map(Some(10))?;
        map.serialize_entry(&1u64, &self.version)?;
        map.serialize_entry(&2u64, &FRAME_TYPE_ENVELOPE)?;
        map.serialize_entry(&3u64, &location_option_to_value(self.target))?;
        map.serialize_entry(&4u64, &location_option_to_value(self.source))?;
        map.serialize_entry(&5u64, &self.message.to_value())?;
        map.serialize_entry(&6u64, &PayloadBytes(&self.payload))?;
        map.serialize_entry(&7u64, &self.request_id)?;
        map.serialize_entry(&8u64, &self.budget_ns)?;
        let entries = self
            .delivery
            .metadata
            .entries()
            .iter()
            .map(|entry| (entry.key, entry.schema, PayloadBytes(&entry.bytes)))
            .collect::<Vec<_>>();
        map.serialize_entry(&9u64, &entries)?;
        map.serialize_entry(&10u64, &self.delivery.trace_fields())?;
        map.end()
    }
}

impl<'de> Deserialize<'de> for ControlFrame {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        let value = CodecValueSeed { depth: 0 }.deserialize(deserializer)?;
        control_frame_from_value(&value).map_err(serde::de::Error::custom)
    }
}

impl<'de> Deserialize<'de> for EnvelopeFrame {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        let value = CodecValueSeed { depth: 0 }.deserialize(deserializer)?;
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
        if !matches!(self.message, EnvelopeMessage::Service { .. })
            && self.delivery != DeliveryContext::default()
        {
            return Err("only service requests carry delivery context");
        }
        self.delivery.validate()?;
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

impl ControlFrame {
    const MEMBERS: &'static [Member<'static>] = &[
        Member::new("version", 1, 0),
        Member::new("frame_type", 2, 0),
        Member::new("ctrl_kind", 3, 0),
        Member::new("payload", 4, 0),
    ];

    fn write(&self, sink: &mut Sink<'_>) {
        sink.record_begin(Table::new(Self::MEMBERS, true));
        sink.field(0);
        sink.u64(u64::from(self.version));
        sink.field(1);
        sink.u64(u64::from(FRAME_TYPE_CONTROL));
        sink.field(2);
        sink.u64(self.ctrl_kind);
        sink.field(3);
        sink.bytes(&self.payload);
        sink.record_end();
    }
}

impl EnvelopeFrame {
    const MEMBERS: &'static [Member<'static>] = &[
        Member::new("version", 1, 0),
        Member::new("frame_type", 2, 0),
        Member::new("target", 3, 0),
        Member::new("source", 4, 0),
        Member::new("message", 5, 0),
        Member::new("payload", 6, 0),
        Member::new("request_id", 7, 0),
        Member::new("budget_ns", 8, 0),
        Member::new("metadata", 9, 0),
        Member::new("trace", 10, 0),
    ];

    fn write(&self, sink: &mut Sink<'_>) {
        sink.record_begin(Table::new(Self::MEMBERS, true));
        sink.field(0);
        sink.u64(u64::from(self.version));
        sink.field(1);
        sink.u64(u64::from(FRAME_TYPE_ENVELOPE));
        sink.field(2);
        write_optional_location(self.target, sink);
        sink.field(3);
        write_optional_location(self.source, sink);
        sink.field(4);
        self.message.write(sink);
        sink.field(5);
        sink.bytes(&self.payload);
        sink.field(6);
        sink.u64(self.request_id);
        sink.field(7);
        match self.budget_ns {
            Some(budget) => sink.u64(budget),
            None => sink.null(),
        }
        sink.field(8);
        self.delivery.metadata.write(sink);
        sink.field(9);
        if let Some(fields) = self.delivery.trace_fields() {
            sink.seq_begin(fields.len());
            for value in fields {
                sink.u64(value);
            }
            sink.seq_end();
        } else {
            sink.null();
        }
        sink.record_end();
    }
}

/// Encode a CBOR [`ControlFrame`].
///
/// # Errors
///
/// Never fails for valid in-memory frames. Retains [`EncodeError`] for API symmetry.
pub fn encode_control_frame(frame: &ControlFrame) -> Result<Vec<u8>, EncodeError> {
    let mut sink = Sink::new(Format::Cbor);
    frame.write(&mut sink);
    Ok(sink.finish())
}

/// Encode a CBOR [`EnvelopeFrame`].
///
/// # Errors
///
/// Returns [`EncodeError::InvalidEnvelope`] when the envelope violates framing invariants.
pub fn encode_envelope_frame(frame: &EnvelopeFrame) -> Result<Vec<u8>, EncodeError> {
    frame
        .validate()
        .map_err(|reason| EncodeError::InvalidEnvelope { reason })?;
    let mut sink = Sink::new(Format::Cbor);
    frame.write(&mut sink);
    Ok(sink.finish())
}

/// Build and encode an [`EnvelopeFrame`] from a C-ABI payload pointer.
///
/// # Safety
///
/// `payload` must be valid for `payload_len` readable bytes, or null when
/// `payload_len` is zero.
#[cfg(not(target_arch = "wasm32"))]
#[expect(
    clippy::too_many_arguments,
    reason = "payload borrow and complete wire envelope"
)]
pub(crate) unsafe fn encode_envelope_frame_from_raw_parts(
    target: Option<Location>,
    source: Option<Location>,
    message: EnvelopeMessage,
    payload: *const u8,
    payload_len: usize,
    request_id: u64,
    budget_ns: Option<u64>,
    delivery: DeliveryContext,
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
        delivery,
    })
}

fn valid_handler_identity(identity: &str) -> bool {
    !identity.is_empty() && identity.len() <= 4096 && !identity.contains('\0')
}

fn valid_service_offer(offer: &ServiceOfferPayload) -> bool {
    offer.request_id != 0 && offer.grant_id != 0 && offer.recipient.session_incarnation != 0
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
        contract: offer
            .contract
            .encode()
            .map_err(|_| EncodeError::InvalidEnvelope {
                reason: "invalid structural service contract",
            })?,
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
        contract: hew_codec::contract::Contract::decode(&wire.contract).map_err(|_| {
            DecodeError::MalformedFrame {
                reason: "invalid structural service contract",
            }
        })?,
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
/// too large, or CBOR serialization fails.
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

fn parse_cbor_value(bytes: &[u8]) -> Result<CodecValue, DecodeError> {
    let mut source = Source::new(Format::Cbor, bytes).map_err(DecodeError::Data)?;
    source.read_any().map_err(DecodeError::Data)
}

/// Decode any CBOR-encoded wire frame from `bytes`.
///
/// # Errors
///
/// Returns explicit discriminator errors when key 2 is missing, malformed, or
/// unsupported. Malformed, duplicate-keyed, deeply nested, or trailing-byte
/// CBOR returns [`DecodeError::Data`].
pub fn decode_wire_frame(bytes: &[u8]) -> Result<WireFrame, DecodeError> {
    let value = parse_cbor_value(bytes)?;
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
/// - [`DecodeError::Data`] if `bytes` are not valid CBOR, carry duplicate keys,
///   or have trailing bytes.
/// - [`DecodeError::FrameTypeMissing`], [`DecodeError::FrameTypeMalformed`],
///   or [`DecodeError::FrameTypeUnsupported`] for discriminator failures.
/// - [`DecodeError::UnknownVersion`] if decode succeeded but the frame's
///   `version` field does not equal [`WIRE_VERSION`].
pub fn decode_envelope_frame(bytes: &[u8]) -> Result<EnvelopeFrame, DecodeError> {
    let value = parse_cbor_value(bytes)?;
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
    let value = parse_cbor_value(bytes)?;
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
/// [`MAX_SWIM_PAYLOAD_BYTES`], or CBOR serialization fails.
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

const MONITOR_REQ_MEMBERS: &[Member<'static>] = &[
    Member::new("watcher", 1, 0),
    Member::new("ref_id", 2, 0),
    Member::new("target", 3, 0),
    Member::new("setup_id", 4, 0),
    Member::new("grant_id", 5, 0),
];

/// Encode a bounded cross-node monitor REQUEST / DEMONITOR payload.
///
/// # Errors
///
/// Returns [`MonitorPayloadError`] if the encoded payload exceeds
/// [`MAX_MONITOR_PAYLOAD_BYTES`].
pub fn encode_monitor_req_payload(
    payload: &MonitorReqPayload,
) -> Result<Vec<u8>, MonitorPayloadError> {
    let mut sink = Sink::new(Format::Cbor);
    sink.record_begin(Table::new(MONITOR_REQ_MEMBERS, true));
    sink.field(0);
    write_location(payload.watcher, &mut sink);
    sink.field(1);
    sink.u64(payload.ref_id);
    sink.field(2);
    write_location(payload.target, &mut sink);
    sink.field(3);
    sink.u64(payload.setup_id);
    sink.field(4);
    sink.u64(payload.grant_id);
    sink.record_end();
    let bytes = sink.finish();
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
/// Returns [`MonitorPayloadError`] if the payload is too large, malformed,
/// carries trailing bytes, or contains unknown / duplicate / missing keys.
pub fn decode_monitor_req_payload(bytes: &[u8]) -> Result<MonitorReqPayload, MonitorPayloadError> {
    if bytes.len() > MAX_MONITOR_PAYLOAD_BYTES {
        return Err(MonitorPayloadError::PayloadTooLarge {
            len: bytes.len(),
            max: MAX_MONITOR_PAYLOAD_BYTES,
        });
    }
    let mut source = Source::new(Format::Cbor, bytes)
        .map_err(MonitorPayloadError::Data)?
        .reject_unknown_fields();
    source
        .record_begin(Table::new(MONITOR_REQ_MEMBERS, true))
        .map_err(MonitorPayloadError::Data)?;
    let mut watcher = None;
    let mut ref_id = None;
    let mut target = None;
    let mut setup_id = None;
    let mut grant_id = None;
    while let Some(index) = source.record_next().map_err(MonitorPayloadError::Data)? {
        match index {
            0 => {
                watcher = Some(read_wire_location(&mut source).map_err(MonitorPayloadError::Data)?);
            }
            1 => {
                ref_id = Some(
                    source
                        .read_u64(u64::MAX)
                        .map_err(MonitorPayloadError::Data)?,
                );
            }
            2 => target = Some(read_wire_location(&mut source).map_err(MonitorPayloadError::Data)?),
            3 => {
                setup_id = Some(
                    source
                        .read_u64(u64::MAX)
                        .map_err(MonitorPayloadError::Data)?,
                );
            }
            4 => {
                grant_id = Some(
                    source
                        .read_u64(u64::MAX)
                        .map_err(MonitorPayloadError::Data)?,
                );
            }
            _ => unreachable!("checked record index"),
        }
    }
    Ok(MonitorReqPayload {
        grant_id: grant_id.ok_or(MonitorPayloadError::MissingKey { key: 5 })?,
        watcher: checked_location(
            &watcher.ok_or(MonitorPayloadError::MissingKey { key: 1 })?,
            1,
        )?,
        ref_id: ref_id.ok_or(MonitorPayloadError::MissingKey { key: 2 })?,
        target: checked_location(
            &target.ok_or(MonitorPayloadError::MissingKey { key: 3 })?,
            3,
        )?,
        setup_id: setup_id.ok_or(MonitorPayloadError::MissingKey { key: 4 })?,
    })
}

/// Encode a bounded cross-node monitor DOWN payload in the original wire format.
///
/// # Errors
///
/// Returns [`MonitorPayloadError`] if CBOR serialization fails or the encoded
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

const LINK_REQ_MEMBERS: &[Member<'static>] = &[
    Member::new("linker", 1, 0),
    Member::new("ref_id", 2, 0),
    Member::new("target", 3, 0),
    Member::new("policy_tag", 4, 0),
    Member::new("reciprocate", 5, 0),
    Member::new("setup_id", 6, 0),
    Member::new("grant_id", 7, 0),
    Member::new("reciprocal_ref", 8, 0),
];

const SETUP_RESULT_MEMBERS: &[Member<'static>] = &[
    Member::new("setup_id", 1, 0),
    Member::new("ref_id", 2, 0),
    Member::new("target", 3, 0),
    Member::new("status", 4, 0),
];

fn validate_link_req_tags(policy_tag: u8, reciprocate: u8) -> Result<(), MonitorPayloadError> {
    if policy_tag > MAX_LINK_POLICY_TAG {
        return Err(MonitorPayloadError::MalformedField {
            key: 4,
            expected: "a known partition policy tag (0..=4)",
        });
    }
    if reciprocate > MAX_LINK_RECIPROCATE {
        return Err(MonitorPayloadError::MalformedField {
            key: 5,
            expected: "a reciprocate flag (0 or 1)",
        });
    }
    Ok(())
}

/// Encode a bounded cross-node link REQUEST / UNLINK payload.
///
/// # Errors
///
/// Returns [`MonitorPayloadError`] if `policy_tag` or `reciprocate` is out of
/// range or the encoded payload exceeds [`MAX_LINK_PAYLOAD_BYTES`].
pub fn encode_link_req_payload(payload: &LinkReqPayload) -> Result<Vec<u8>, MonitorPayloadError> {
    validate_link_req_tags(payload.policy_tag, payload.reciprocate)?;
    let mut sink = Sink::new(Format::Cbor);
    sink.record_begin(Table::new(LINK_REQ_MEMBERS, true));
    sink.field(0);
    write_location(payload.linker, &mut sink);
    sink.field(1);
    sink.u64(payload.ref_id);
    sink.field(2);
    write_location(payload.target, &mut sink);
    sink.field(3);
    sink.u64(u64::from(payload.policy_tag));
    sink.field(4);
    sink.u64(u64::from(payload.reciprocate));
    sink.field(5);
    sink.u64(payload.setup_id);
    sink.field(6);
    sink.u64(payload.grant_id);
    sink.field(7);
    sink.u64(payload.reciprocal_ref);
    sink.record_end();
    let bytes = sink.finish();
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
/// Returns [`MonitorPayloadError`] if the payload is too large, malformed,
/// carries trailing bytes, has out-of-range tags, or contains unknown /
/// duplicate / missing keys. The decode bar is HIGHER-stakes than monitor: a
/// fabricated link request would register a link that can later crash a real
/// actor, so the exact-keys / range checks are not optional.
pub fn decode_link_req_payload(bytes: &[u8]) -> Result<LinkReqPayload, MonitorPayloadError> {
    if bytes.len() > MAX_LINK_PAYLOAD_BYTES {
        return Err(MonitorPayloadError::PayloadTooLarge {
            len: bytes.len(),
            max: MAX_LINK_PAYLOAD_BYTES,
        });
    }
    let mut source = Source::new(Format::Cbor, bytes)
        .map_err(MonitorPayloadError::Data)?
        .reject_unknown_fields();
    source
        .record_begin(Table::new(LINK_REQ_MEMBERS, true))
        .map_err(MonitorPayloadError::Data)?;
    let mut linker = None;
    let mut ref_id = None;
    let mut target = None;
    let mut policy_tag = None;
    let mut reciprocate = None;
    let mut setup_id = None;
    let mut grant_id = None;
    let mut reciprocal_ref = None;
    while let Some(index) = source.record_next().map_err(MonitorPayloadError::Data)? {
        match index {
            0 => linker = Some(read_wire_location(&mut source).map_err(MonitorPayloadError::Data)?),
            1 => {
                ref_id = Some(
                    source
                        .read_u64(u64::MAX)
                        .map_err(MonitorPayloadError::Data)?,
                );
            }
            2 => target = Some(read_wire_location(&mut source).map_err(MonitorPayloadError::Data)?),
            3 => {
                let raw = source
                    .read_u64(u64::from(u8::MAX))
                    .map_err(MonitorPayloadError::Data)?;
                policy_tag =
                    Some(
                        u8::try_from(raw).map_err(|_| MonitorPayloadError::MalformedField {
                            key: 4,
                            expected: "a known partition policy tag (0..=4)",
                        })?,
                    );
            }
            4 => {
                let raw = source
                    .read_u64(u64::from(u8::MAX))
                    .map_err(MonitorPayloadError::Data)?;
                reciprocate =
                    Some(
                        u8::try_from(raw).map_err(|_| MonitorPayloadError::MalformedField {
                            key: 5,
                            expected: "a reciprocate flag (0 or 1)",
                        })?,
                    );
            }
            5 => {
                setup_id = Some(
                    source
                        .read_u64(u64::MAX)
                        .map_err(MonitorPayloadError::Data)?,
                );
            }
            6 => {
                grant_id = Some(
                    source
                        .read_u64(u64::MAX)
                        .map_err(MonitorPayloadError::Data)?,
                );
            }
            7 => {
                reciprocal_ref = Some(
                    source
                        .read_u64(u64::MAX)
                        .map_err(MonitorPayloadError::Data)?,
                );
            }
            _ => unreachable!("checked record index"),
        }
    }
    let policy_tag = policy_tag.ok_or(MonitorPayloadError::MissingKey { key: 4 })?;
    let reciprocate = reciprocate.ok_or(MonitorPayloadError::MissingKey { key: 5 })?;
    validate_link_req_tags(policy_tag, reciprocate)?;
    Ok(LinkReqPayload {
        grant_id: grant_id.ok_or(MonitorPayloadError::MissingKey { key: 7 })?,
        reciprocal_ref: reciprocal_ref.ok_or(MonitorPayloadError::MissingKey { key: 8 })?,
        linker: checked_location(
            &linker.ok_or(MonitorPayloadError::MissingKey { key: 1 })?,
            1,
        )?,
        ref_id: ref_id.ok_or(MonitorPayloadError::MissingKey { key: 2 })?,
        target: checked_location(
            &target.ok_or(MonitorPayloadError::MissingKey { key: 3 })?,
            3,
        )?,
        policy_tag,
        reciprocate,
        setup_id: setup_id.ok_or(MonitorPayloadError::MissingKey { key: 6 })?,
    })
}

/// Encode a bounded acknowledged monitor/link setup result.
///
/// # Errors
///
/// Returns [`MonitorPayloadError`] if `status` is unknown or the encoded
/// payload exceeds [`MAX_LINK_PAYLOAD_BYTES`].
pub fn encode_setup_result_payload(
    payload: &SetupResultPayload,
) -> Result<Vec<u8>, MonitorPayloadError> {
    if payload.status > SETUP_STATUS_REFUSED {
        return Err(MonitorPayloadError::MalformedField {
            key: 4,
            expected: "a known setup status (0..=3)",
        });
    }
    let mut sink = Sink::new(Format::Cbor);
    sink.record_begin(Table::new(SETUP_RESULT_MEMBERS, true));
    sink.field(0);
    sink.u64(payload.setup_id);
    sink.field(1);
    sink.u64(payload.ref_id);
    sink.field(2);
    write_location(payload.target, &mut sink);
    sink.field(3);
    sink.u64(u64::from(payload.status));
    sink.record_end();
    let bytes = sink.finish();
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
/// Returns [`MonitorPayloadError`] if the payload is oversized, malformed,
/// carries trailing bytes, has unknown keys, or carries an unknown setup
/// status.
pub fn decode_setup_result_payload(
    bytes: &[u8],
) -> Result<SetupResultPayload, MonitorPayloadError> {
    if bytes.len() > MAX_LINK_PAYLOAD_BYTES {
        return Err(MonitorPayloadError::PayloadTooLarge {
            len: bytes.len(),
            max: MAX_LINK_PAYLOAD_BYTES,
        });
    }
    let mut source = Source::new(Format::Cbor, bytes)
        .map_err(MonitorPayloadError::Data)?
        .reject_unknown_fields();
    source
        .record_begin(Table::new(SETUP_RESULT_MEMBERS, true))
        .map_err(MonitorPayloadError::Data)?;
    let mut setup_id = None;
    let mut ref_id = None;
    let mut target = None;
    let mut status = None;
    while let Some(index) = source.record_next().map_err(MonitorPayloadError::Data)? {
        match index {
            0 => {
                setup_id = Some(
                    source
                        .read_u64(u64::MAX)
                        .map_err(MonitorPayloadError::Data)?,
                );
            }
            1 => {
                ref_id = Some(
                    source
                        .read_u64(u64::MAX)
                        .map_err(MonitorPayloadError::Data)?,
                );
            }
            2 => target = Some(read_wire_location(&mut source).map_err(MonitorPayloadError::Data)?),
            3 => {
                let raw = source
                    .read_u64(u64::from(u8::MAX))
                    .map_err(MonitorPayloadError::Data)?;
                status =
                    Some(
                        u8::try_from(raw).map_err(|_| MonitorPayloadError::MalformedField {
                            key: 4,
                            expected: "a known setup status (0..=3)",
                        })?,
                    );
            }
            _ => unreachable!("checked record index"),
        }
    }
    let status = status.ok_or(MonitorPayloadError::MissingKey { key: 4 })?;
    if status > SETUP_STATUS_REFUSED {
        return Err(MonitorPayloadError::MalformedField {
            key: 4,
            expected: "a known setup status (0..=3)",
        });
    }
    Ok(SetupResultPayload {
        setup_id: setup_id.ok_or(MonitorPayloadError::MissingKey { key: 1 })?,
        ref_id: ref_id.ok_or(MonitorPayloadError::MissingKey { key: 2 })?,
        target: checked_location(
            &target.ok_or(MonitorPayloadError::MissingKey { key: 3 })?,
            3,
        )?,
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

fn control_frame_from_value(value: &CodecValue) -> Result<ControlFrame, DecodeError> {
    let map = collect_map(value)?;
    control_frame_from_map(&map)
}

fn envelope_frame_from_value(value: &CodecValue) -> Result<EnvelopeFrame, DecodeError> {
    let map = collect_map(value)?;
    envelope_frame_from_map(&map)
}

fn control_frame_from_map(map: &BTreeMap<u64, &CodecValue>) -> Result<ControlFrame, DecodeError> {
    ensure_frame_type(map, FRAME_TYPE_CONTROL)?;
    ensure_exact_keys(map, &[1, 2, 3, 4])?;
    Ok(ControlFrame {
        version: value_to_u8(required(map, 1)?, 1)?,
        ctrl_kind: value_to_u64(required(map, 3)?, 3)?,
        payload: value_to_bytes(required(map, 4)?, 4)?,
    })
}

const MAX_METADATA_ENTRIES: usize = 256;
const MAX_METADATA_BYTES: usize = 1 << 20;

impl Metadata {
    pub(crate) fn check_bounds(&self) -> Result<(), &'static str> {
        let entries = self.entries();
        if entries.len() > MAX_METADATA_ENTRIES
            || entries.windows(2).any(|pair| pair[0].key >= pair[1].key)
        {
            return Err("too many, duplicate or unordered metadata keys");
        }
        let mut remaining = MAX_METADATA_BYTES;
        for entry in entries {
            remaining = remaining
                .checked_sub(entry.bytes.len())
                .ok_or("metadata exceeds the wire budget")?;
        }
        Ok(())
    }

    pub(crate) fn write(&self, sink: &mut Sink<'_>) {
        let entries = self.entries();
        sink.seq_begin(entries.len());
        for entry in entries {
            sink.seq_begin(3);
            sink.u64(entry.key);
            sink.u64(entry.schema);
            sink.bytes(&entry.bytes);
            sink.seq_end();
        }
        sink.seq_end();
    }

    fn decode(metadata: &CodecValue) -> Result<Self, DecodeError> {
        let malformed = || DecodeError::MalformedField {
            key: 9,
            expected: "a bounded sequence of declaration, schema and value triples",
        };
        let CodecValue::Seq(items) = metadata else {
            return Err(malformed());
        };
        if items.len() > MAX_METADATA_ENTRIES {
            return Err(malformed());
        }
        let mut entries = Vec::with_capacity(items.len());
        let mut remaining = MAX_METADATA_BYTES;
        for item in items {
            let CodecValue::Seq(fields) = item else {
                return Err(malformed());
            };
            let [key, schema, CodecValue::Bytes(bytes)] = fields.as_slice() else {
                return Err(malformed());
            };
            remaining = remaining.checked_sub(bytes.len()).ok_or_else(malformed)?;
            entries.push(Entry {
                key: value_to_u64(key, 9)?,
                schema: value_to_u64(schema, 9)?,
                bytes: bytes.as_slice().into(),
            });
        }
        Ok(Self(
            (!entries.is_empty()).then(|| std::sync::Arc::new(entries)),
        ))
    }

    pub(crate) fn recover(bytes: &[u8]) -> Result<Self, DecodeError> {
        Self::decode(&parse_cbor_value(bytes)?)
    }
}

impl DeliveryContext {
    fn trace_fields(&self) -> Option<[u64; 5]> {
        let trace = self.trace;
        (trace.span_id != 0).then_some([
            trace.trace_id_hi,
            trace.trace_id_lo,
            trace.span_id,
            trace.parent_span_id,
            u64::from(trace.flags),
        ])
    }

    fn validate(&self) -> Result<(), &'static str> {
        self.metadata.check_bounds()?;
        for entry in self.metadata.entries() {
            Source::new(Format::Cbor, &entry.bytes).map_err(|_| "invalid metadata CBOR")?;
        }
        Ok(())
    }

    fn decode(metadata: &CodecValue, trace: &CodecValue) -> Result<Self, DecodeError> {
        let metadata = Metadata::decode(metadata)?;
        let malformed = || DecodeError::MalformedField {
            key: 10,
            expected: "a nonzero trace and span, parent and flags",
        };
        let trace = match trace {
            CodecValue::Null => crate::tracing::HewTraceContext::default(),
            CodecValue::Seq(items) => {
                let [hi, lo, span, parent, flags] = items.as_slice() else {
                    return Err(malformed());
                };
                let value = crate::tracing::HewTraceContext {
                    trace_id_hi: value_to_u64(hi, 10)?,
                    trace_id_lo: value_to_u64(lo, 10)?,
                    span_id: value_to_u64(span, 10)?,
                    parent_span_id: value_to_u64(parent, 10)?,
                    flags: value_to_u8(flags, 10)?,
                };
                if value.span_id == 0 || (value.trace_id_hi == 0 && value.trace_id_lo == 0) {
                    return Err(malformed());
                }
                value
            }
            _ => return Err(malformed()),
        };
        Ok(Self { metadata, trace })
    }
}

fn envelope_frame_from_map(map: &BTreeMap<u64, &CodecValue>) -> Result<EnvelopeFrame, DecodeError> {
    ensure_frame_type(map, FRAME_TYPE_ENVELOPE)?;
    ensure_exact_keys(map, &[1, 2, 3, 4, 5, 6, 7, 8, 9, 10])?;
    let frame = EnvelopeFrame {
        version: value_to_u8(required(map, 1)?, 1)?,
        target: value_to_location_option(required(map, 3)?, 3)?,
        source: value_to_location_option(required(map, 4)?, 4)?,
        message: EnvelopeMessage::from_value(required(map, 5)?)?,
        payload: value_to_bytes(required(map, 6)?, 6)?,
        request_id: value_to_u64(required(map, 7)?, 7)?,
        delivery: DeliveryContext::decode(required(map, 9)?, required(map, 10)?)?,
        budget_ns: match required(map, 8)? {
            CodecValue::Null => None,
            value => Some(value_to_u64(value, 8)?),
        },
    };
    frame
        .validate()
        .map_err(|reason| DecodeError::MalformedFrame { reason })?;
    Ok(frame)
}

fn collect_map(value: &CodecValue) -> Result<BTreeMap<u64, &CodecValue>, DecodeError> {
    let CodecValue::Map(entries) = value else {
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

fn key_to_u64(value: &CodecValue) -> Result<u64, DecodeError> {
    let CodecValue::Int(raw) = value else {
        return Err(DecodeError::MalformedKey);
    };
    u64::try_from(*raw).map_err(|_| DecodeError::MalformedKey)
}

fn ensure_exact_keys(
    map: &BTreeMap<u64, &CodecValue>,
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
    map: &BTreeMap<u64, &CodecValue>,
    expected_frame_type: u8,
) -> Result<(), DecodeError> {
    let found = frame_type_from_map(map)?;
    if found == i64::from(expected_frame_type) {
        Ok(())
    } else {
        Err(DecodeError::FrameTypeUnsupported { found })
    }
}

fn frame_type_from_map(map: &BTreeMap<u64, &CodecValue>) -> Result<i64, DecodeError> {
    let value = map.get(&2).copied().ok_or(DecodeError::FrameTypeMissing)?;
    let CodecValue::Int(integer) = value else {
        return Err(DecodeError::FrameTypeMalformed);
    };
    i64::try_from(*integer).map_err(|_| DecodeError::FrameTypeMalformed)
}

fn required<'a>(
    map: &'a BTreeMap<u64, &CodecValue>,
    key: u64,
) -> Result<&'a CodecValue, DecodeError> {
    map.get(&key)
        .copied()
        .ok_or(DecodeError::MissingKey { key })
}

fn value_to_u8(value: &CodecValue, key: u64) -> Result<u8, DecodeError> {
    let integer = value_to_integer(value, key, "a u8 integer")?;
    u8::try_from(integer).map_err(|_| DecodeError::MalformedField {
        key,
        expected: "a u8 integer",
    })
}

fn value_to_u64(value: &CodecValue, key: u64) -> Result<u64, DecodeError> {
    let integer = value_to_integer(value, key, "a u64 integer")?;
    u64::try_from(integer).map_err(|_| DecodeError::MalformedField {
        key,
        expected: "a u64 integer",
    })
}

fn value_to_integer(
    value: &CodecValue,
    key: u64,
    expected: &'static str,
) -> Result<i128, DecodeError> {
    match value {
        CodecValue::Int(integer) => Ok(*integer),
        _ => Err(DecodeError::MalformedField { key, expected }),
    }
}

fn value_to_bytes(value: &CodecValue, key: u64) -> Result<Vec<u8>, DecodeError> {
    match value {
        CodecValue::Bytes(bytes) => Ok(bytes.clone()),
        _ => Err(DecodeError::MalformedField {
            key,
            expected: "a CBOR byte string",
        }),
    }
}

fn value_to_text(value: &CodecValue, key: u64) -> Result<String, DecodeError> {
    match value {
        CodecValue::Str(text) => Ok(text.clone()),
        _ => Err(DecodeError::MalformedField {
            key,
            expected: "a CBOR text string",
        }),
    }
}

const WIRE_LOCATION_MEMBERS: &[Member<'static>] = &[
    Member::new("node", 1, 0),
    Member::new("target_id", 2, 0),
    Member::new("incarnation", 3, 0),
    Member::new("target_kind", 4, 0),
];

fn write_location(location: Location, sink: &mut Sink<'_>) {
    sink.record_begin(Table::new(WIRE_LOCATION_MEMBERS, true));
    sink.field(0);
    sink.bytes(&location.node().to_bytes());
    sink.field(1);
    sink.u64(location.target().id());
    sink.field(2);
    sink.u64(u64::from(location.incarnation()));
    sink.field(3);
    sink.u64(u64::from(location.target().kind()));
    sink.record_end();
}

fn write_optional_location(location: Option<Location>, sink: &mut Sink<'_>) {
    match location {
        Some(location) => write_location(location, sink),
        None => sink.null(),
    }
}

fn read_wire_location(
    source: &mut Source<'_>,
) -> Result<protocol::WireLocation, hew_codec::DecodeError> {
    source.record_begin(Table::new(WIRE_LOCATION_MEMBERS, true))?;
    let mut node = None;
    let mut target_id = None;
    let mut incarnation = None;
    let mut target_kind = None;
    while let Some(index) = source.record_next()? {
        match index {
            0 => node = Some(source.read_bytes()?),
            1 => target_id = Some(source.read_u64(u64::MAX)?),
            2 => {
                incarnation = Some(
                    u32::try_from(source.read_u64(u64::from(u32::MAX))?)
                        .expect("checked integer width"),
                );
            }
            3 => {
                target_kind = Some(
                    u32::try_from(source.read_u64(u64::from(u32::MAX))?)
                        .expect("checked integer width"),
                );
            }
            _ => unreachable!("checked record index"),
        }
    }
    Ok(protocol::WireLocation {
        node: node.expect("checked required field"),
        target_id: target_id.expect("checked required field"),
        incarnation: incarnation.expect("checked required field"),
        target_kind: target_kind.expect("checked required field"),
    })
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

fn location_to_value(location: Location) -> CodecValue {
    CodecValue::Map(vec![
        (
            CodecValue::Int(1),
            CodecValue::Bytes(location.node().to_bytes().to_vec()),
        ),
        (
            CodecValue::Int(2),
            CodecValue::Int(i128::from(location.target().id())),
        ),
        (
            CodecValue::Int(3),
            CodecValue::Int(i128::from(location.incarnation())),
        ),
        (
            CodecValue::Int(4),
            CodecValue::Int(i128::from(location.target().kind())),
        ),
    ])
}

fn location_option_to_value(location: Option<Location>) -> CodecValue {
    location.map_or(CodecValue::Null, location_to_value)
}

fn value_to_location(value: &CodecValue, key: u64) -> Result<Location, DecodeError> {
    let mut source = Source::from_value(Format::Cbor, value.clone()).reject_unknown_fields();
    let wire = read_wire_location(&mut source).map_err(|_| DecodeError::MalformedField {
        key,
        expected: "a location map",
    })?;
    checked_location(&wire, key)
}

fn value_to_location_option(value: &CodecValue, key: u64) -> Result<Option<Location>, DecodeError> {
    if matches!(value, CodecValue::Null) {
        Ok(None)
    } else {
        value_to_location(value, key).map(Some)
    }
}

#[derive(Clone, Copy)]
struct CodecValueSeed {
    depth: usize,
}

impl CodecValueSeed {
    fn enter<E: de::Error>(self) -> Result<Self, E> {
        if self.depth >= hew_codec::MAX_DEPTH {
            return Err(E::custom(format_args!(
                "nesting exceeds the limit of {}",
                hew_codec::MAX_DEPTH
            )));
        }
        Ok(Self {
            depth: self.depth + 1,
        })
    }
}

impl<'de> DeserializeSeed<'de> for CodecValueSeed {
    type Value = CodecValue;

    fn deserialize<D: Deserializer<'de>>(self, deserializer: D) -> Result<CodecValue, D::Error> {
        deserializer.deserialize_any(self)
    }
}

impl<'de> Visitor<'de> for CodecValueSeed {
    type Value = CodecValue;

    fn expecting(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str("a CBOR value")
    }

    fn visit_unit<E>(self) -> Result<CodecValue, E> {
        Ok(CodecValue::Null)
    }

    fn visit_none<E>(self) -> Result<CodecValue, E> {
        Ok(CodecValue::Null)
    }

    fn visit_some<D: Deserializer<'de>>(self, deserializer: D) -> Result<CodecValue, D::Error> {
        self.deserialize(deserializer)
    }

    fn visit_bool<E>(self, value: bool) -> Result<CodecValue, E> {
        Ok(CodecValue::Bool(value))
    }

    fn visit_i64<E>(self, value: i64) -> Result<CodecValue, E> {
        Ok(CodecValue::Int(i128::from(value)))
    }

    fn visit_u64<E>(self, value: u64) -> Result<CodecValue, E> {
        Ok(CodecValue::Int(i128::from(value)))
    }

    fn visit_i128<E>(self, value: i128) -> Result<CodecValue, E> {
        Ok(CodecValue::Int(value))
    }

    fn visit_u128<E: de::Error>(self, value: u128) -> Result<CodecValue, E> {
        i128::try_from(value)
            .map(CodecValue::Int)
            .map_err(|_| E::custom("integer exceeds 128 bits"))
    }

    fn visit_f64<E>(self, value: f64) -> Result<CodecValue, E> {
        Ok(CodecValue::Float(value))
    }

    fn visit_str<E>(self, value: &str) -> Result<CodecValue, E> {
        Ok(CodecValue::Str(value.to_owned()))
    }

    fn visit_string<E>(self, value: String) -> Result<CodecValue, E> {
        Ok(CodecValue::Str(value))
    }

    fn visit_bytes<E>(self, value: &[u8]) -> Result<CodecValue, E> {
        Ok(CodecValue::Bytes(value.to_vec()))
    }

    fn visit_byte_buf<E>(self, value: Vec<u8>) -> Result<CodecValue, E> {
        Ok(CodecValue::Bytes(value))
    }

    fn visit_seq<A: SeqAccess<'de>>(self, mut seq: A) -> Result<CodecValue, A::Error> {
        let inner = self.enter()?;
        let mut items = Vec::new();
        while let Some(item) = seq.next_element_seed(inner)? {
            items.push(item);
        }
        Ok(CodecValue::Seq(items))
    }

    fn visit_map<A: MapAccess<'de>>(self, mut map: A) -> Result<CodecValue, A::Error> {
        let inner = self.enter()?;
        let mut entries = Vec::new();
        while let Some(key) = map.next_key_seed(inner)? {
            let value = map.next_value_seed(inner)?;
            entries.push((key, value));
        }
        Ok(CodecValue::Map(entries))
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
