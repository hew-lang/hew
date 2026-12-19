//! Round-trip and byte-shape tests for the CBOR wire envelope types.
//!
//! The gate is the CDDL shape, not just same-type round trips: integer keys,
//! explicit `frame_type`, and `bstr` payload fields.

use ciborium::value::{Integer, Value};
use hew_runtime::cluster::{GOSSIP_REGISTRY_ADD, GOSSIP_REGISTRY_REMOVE};
use hew_runtime::envelope::WaitProbe;
use hew_runtime::envelope::{
    decode_control_frame, decode_envelope_frame, decode_link_down_payload, decode_link_req_payload,
    decode_monitor_down_payload, decode_monitor_req_payload, decode_registry_gossip_payload,
    decode_setup_result_payload, decode_swim_payload, decode_wire_frame, encode_control_frame,
    encode_envelope_frame, encode_link_down_payload, encode_link_req_payload,
    encode_monitor_down_payload, encode_monitor_req_payload, encode_registry_gossip_payload,
    encode_setup_result_payload, encode_swim_payload, ControlFrame, DecodeError, EnvelopeFrame,
    EnvelopeMessage, LinkReqPayload, MonitorDownPayload, MonitorPayloadError, MonitorReqPayload,
    NodeSessionIdentity, RegistryGossipPayload, RegistryGossipPayloadError, RequestKind,
    SetupResultPayload, SwimControlPayload, SwimGossipEntry, SwimPayloadError, WireFrame,
    CTRL_DEMONITOR, CTRL_LINK_DOWN, CTRL_LINK_REQ, CTRL_LINK_SETUP_RESULT, CTRL_MONITOR_DOWN,
    CTRL_MONITOR_REQ, CTRL_MONITOR_SETUP_RESULT, CTRL_REGISTRY_GOSSIP, CTRL_UNLINK,
    FRAME_TYPE_CONTROL, FRAME_TYPE_ENVELOPE, MAX_LINK_PAYLOAD_BYTES, MAX_MONITOR_PAYLOAD_BYTES,
    MAX_REGISTRY_GOSSIP_NAME_BYTES, MAX_REGISTRY_GOSSIP_PAYLOAD_BYTES, MAX_SWIM_GOSSIP_ENTRIES,
    MAX_SWIM_PAYLOAD_BYTES, MAX_TERMINAL_FAULT_MESSAGE_BYTES, MAX_TERMINAL_PAYLOAD_BYTES,
    REGISTRY_GOSSIP_OP_ADD, REGISTRY_GOSSIP_OP_REMOVE, SETUP_STATUS_TARGET_GONE,
    WAIT_PROBE_MAX_HOPS, WAIT_PROBE_VERSION, WIRE_VERSION,
};
use hew_runtime::node_identity::{Location, NodeId};

fn to_cbor<T: serde::Serialize>(value: &T) -> Vec<u8> {
    let mut buf = Vec::new();
    ciborium::ser::into_writer(value, &mut buf).expect("ciborium serialisation failed");
    buf
}

fn from_cbor<T: serde::de::DeserializeOwned>(buf: &[u8]) -> T {
    ciborium::de::from_reader(buf).expect("ciborium deserialisation failed")
}

fn decode_value(buf: &[u8]) -> Value {
    ciborium::de::from_reader(buf).expect("ciborium value deserialisation failed")
}

fn value_to_cbor(value: &Value) -> Vec<u8> {
    to_cbor(value)
}

fn int<T: Into<Integer>>(value: T) -> Value {
    Value::Integer(value.into())
}

fn integer_to_i128(integer: Integer) -> i128 {
    integer.into()
}

fn map_entries(value: &Value) -> &[(Value, Value)] {
    match value {
        Value::Map(entries) => entries,
        other => panic!("expected top-level map, got {other:?}"),
    }
}

fn find_field(entries: &[(Value, Value)], key: u64) -> &Value {
    let mut found = None;
    for (entry_key, entry_value) in entries {
        if matches!(entry_key, Value::Integer(integer) if integer_to_i128(*integer) == i128::from(key))
        {
            assert!(found.is_none(), "duplicate key {key} in decoded value");
            found = Some(entry_value);
        }
    }
    found.unwrap_or_else(|| panic!("missing key {key} in decoded value"))
}

fn assert_integer_keys_and_order(entries: &[(Value, Value)], expected_keys: &[u64]) {
    let actual_keys: Vec<u64> = entries
        .iter()
        .map(|(key, _)| match key {
            Value::Integer(integer) => u64::try_from(integer_to_i128(*integer))
                .expect("key should be non-negative and fit u64"),
            other => panic!("expected integer map key, got {other:?}"),
        })
        .collect();
    assert_eq!(actual_keys, expected_keys);
}

fn assert_integer_value(value: &Value, expected: i128) {
    match value {
        Value::Integer(integer) => assert_eq!(integer_to_i128(*integer), expected),
        other => panic!("expected integer value {expected}, got {other:?}"),
    }
}

fn assert_bytes_value(value: &Value, expected: &[u8]) {
    match value {
        Value::Bytes(bytes) => assert_eq!(bytes, expected),
        Value::Array(_) => panic!("payload encoded as CBOR array, expected bstr"),
        other => panic!("expected CBOR bstr payload, got {other:?}"),
    }
}

fn assert_text_value(value: &Value, expected: &str) {
    match value {
        Value::Text(text) => assert_eq!(text, expected),
        other => panic!("expected CBOR text payload, got {other:?}"),
    }
}

fn node_id(seed: u8) -> NodeId {
    assert_ne!(seed, 0, "test node IDs must be non-zero");
    NodeId::from_bytes([seed; 16])
}

fn location(node_seed: u8, slot: u64, session_incarnation: u32) -> Location {
    Location::direct(node_id(node_seed), slot, session_incarnation)
        .expect("test Location must have non-zero slot and session")
}

fn node_session(node_seed: u8, session_incarnation: u32) -> NodeSessionIdentity {
    assert_ne!(
        session_incarnation, 0,
        "test node sessions must be non-zero"
    );
    NodeSessionIdentity {
        node_id: node_id(node_seed),
        session_incarnation,
    }
}

fn raw_location_value(node: [u8; 16], slot: u64, session_incarnation: u64) -> Value {
    Value::Map(vec![
        (int(1u64), Value::Bytes(node.to_vec())),
        (int(2u64), int(slot)),
        (int(3u64), int(session_incarnation)),
        (int(4u64), int(0u64)),
    ])
}

fn location_value(location: Location) -> Value {
    let raw = hew_runtime::node_identity::HewLocation::from(location);
    Value::Map(vec![
        (int(1u64), Value::Bytes(location.node().to_bytes().to_vec())),
        (int(2u64), int(raw.target_id)),
        (int(3u64), int(raw.incarnation)),
        (int(4u64), int(raw.target_kind)),
    ])
}

fn raw_node_session_value(node: [u8; 16], session_incarnation: u64) -> Value {
    Value::Map(vec![
        (int(1u64), Value::Bytes(node.to_vec())),
        (int(2u64), int(session_incarnation)),
    ])
}

fn node_session_value(identity: NodeSessionIdentity) -> Value {
    raw_node_session_value(
        identity.node_id.to_bytes(),
        u64::from(identity.session_incarnation),
    )
}

fn down_reason_value(reason: i32) -> Value {
    Value::Map(vec![(int(1u64), int(1u8)), (int(2u64), int(reason))])
}

fn assert_location_value(value: &Value, expected: Location) {
    let entries = map_entries(value);
    assert_eq!(entries.len(), 4);
    assert_integer_keys_and_order(entries, &[1, 2, 3, 4]);
    assert_bytes_value(find_field(entries, 1), &expected.node().to_bytes());
    assert_integer_value(
        find_field(entries, 2),
        i128::from(hew_runtime::node_identity::HewLocation::from(expected).target_id),
    );
    assert_integer_value(find_field(entries, 3), i128::from(expected.incarnation()));
    assert_integer_value(
        find_field(entries, 4),
        i128::from(hew_runtime::node_identity::HewLocation::from(expected).target_kind),
    );
}

fn assert_optional_location_value(value: &Value, expected: Option<Location>) {
    match expected {
        Some(location) => assert_location_value(value, location),
        None => assert!(
            matches!(value, Value::Null),
            "expected CBOR nil, got {value:?}"
        ),
    }
}

fn assert_node_session_value(value: &Value, expected: NodeSessionIdentity) {
    let entries = map_entries(value);
    assert_eq!(entries.len(), 2);
    assert_integer_keys_and_order(entries, &[1, 2]);
    assert_bytes_value(find_field(entries, 1), &expected.node_id.to_bytes());
    assert_integer_value(
        find_field(entries, 2),
        i128::from(expected.session_incarnation),
    );
}

fn handler() -> EnvelopeMessage {
    EnvelopeMessage::Service {
        handler: "tests.Actor.handle".into(),
        grant_id: 1,
        kind: RequestKind::CallWait,
    }
}

fn envelope_frame(
    target: Option<Location>,
    source: Option<Location>,
    message: EnvelopeMessage,
    payload: Vec<u8>,
) -> EnvelopeFrame {
    EnvelopeFrame {
        version: WIRE_VERSION,
        target,
        source,
        message,
        payload,
        request_id: 1,
        budget_ns: None,
        delivery: hew_runtime::call_metadata::DeliveryContext::default(),
    }
}

fn assert_published_schema(rule: &str, bytes: &[u8]) {
    const SCHEMA: &str = concat!(
        include_str!("../schemas/envelope.cddl"),
        "\n",
        include_str!("../schemas/node-controls.generated.cddl")
    );
    static CONTEXT: std::sync::LazyLock<cddl_cat::context::BasicContext> =
        std::sync::LazyLock::new(|| {
            cddl_cat::context::BasicContext::new(
                cddl_cat::flatten::flatten_from_str(SCHEMA).expect("valid published CDDL"),
            )
        });
    cddl_cat::validate_cbor(&CONTEXT.rules[rule], &decode_value(bytes), &*CONTEXT).unwrap_or_else(
        |error| panic!("encoded {rule} does not conform to the published schema: {error:?}"),
    );
}

fn cddl_control_shape(frame: &ControlFrame) {
    let bytes = to_cbor(frame);
    assert_published_schema("control-frame", &bytes);
    let value = decode_value(&bytes);
    let entries = map_entries(&value);
    assert_eq!(entries.len(), 4);
    assert_integer_keys_and_order(entries, &[1, 2, 3, 4]);
    assert_integer_value(find_field(entries, 1), i128::from(WIRE_VERSION));
    assert_integer_value(find_field(entries, 2), i128::from(FRAME_TYPE_CONTROL));
    assert_integer_value(find_field(entries, 3), i128::from(frame.ctrl_kind));
    assert_bytes_value(find_field(entries, 4), &frame.payload);
}

fn cddl_envelope_shape(frame: &EnvelopeFrame) {
    let bytes = encode_envelope_frame(frame).expect("envelope should encode");
    assert_published_schema("envelope-frame", &bytes);
    let value = decode_value(&bytes);
    let entries = map_entries(&value);
    assert_eq!(entries.len(), 10);
    assert_integer_keys_and_order(entries, &[1, 2, 3, 4, 5, 6, 7, 8, 9, 10]);
    assert_integer_value(find_field(entries, 1), i128::from(WIRE_VERSION));
    assert_integer_value(find_field(entries, 2), i128::from(FRAME_TYPE_ENVELOPE));
    assert_optional_location_value(find_field(entries, 3), frame.target);
    assert_optional_location_value(find_field(entries, 4), frame.source);
    match &frame.message {
        EnvelopeMessage::Reply => assert_integer_value(find_field(entries, 5), 0),
        EnvelopeMessage::Rejected => assert_integer_value(find_field(entries, 5), 1),
        EnvelopeMessage::NotAdmitted => assert_integer_value(find_field(entries, 5), 3),
        EnvelopeMessage::Withdraw => assert_integer_value(find_field(entries, 5), 2),
        EnvelopeMessage::WaitProbe(probe) => {
            let Value::Array(fields) = find_field(entries, 5) else {
                panic!("wait probe array");
            };
            assert_eq!(fields.len(), 3);
            assert_integer_value(&fields[0], i128::from(WAIT_PROBE_VERSION));
            assert_integer_value(&fields[1], i128::from(probe.probe));
            assert_integer_value(&fields[2], i128::from(probe.hops));
        }
        EnvelopeMessage::Service {
            handler,
            grant_id,
            kind,
        } => {
            let Value::Map(service) = find_field(entries, 5) else {
                panic!("service map");
            };
            assert_eq!(find_field(service, 1), &Value::Text(handler.clone()));
            assert_integer_value(find_field(service, 2), i128::from(*grant_id));
            assert_integer_value(find_field(service, 3), i128::from(*kind as u8));
        }
    }
    assert_bytes_value(find_field(entries, 6), &frame.payload);
    assert_integer_value(find_field(entries, 7), i128::from(frame.request_id));
    match frame.budget_ns {
        Some(budget) => assert_integer_value(find_field(entries, 8), i128::from(budget)),
        None => assert_eq!(find_field(entries, 8), &Value::Null),
    }
}

fn payload(size: usize) -> Vec<u8> {
    (0u8..=255).cycle().take(size).collect()
}

fn minimal_control() -> ControlFrame {
    ControlFrame {
        version: WIRE_VERSION,
        ctrl_kind: 0,
        payload: vec![],
    }
}

fn minimal_envelope() -> EnvelopeFrame {
    envelope_frame(Some(location(1, 1, 1)), None, handler(), vec![])
}

fn registry_payload(op: u8, name: &str, location: Location) -> RegistryGossipPayload {
    RegistryGossipPayload {
        op,
        name: name.to_owned(),
        location,
    }
}

fn service_request_value() -> Value {
    Value::Map(vec![
        (int(1u64), Value::Text("tests.Actor.handle".into())),
        (int(2u64), int(1u64)),
        (int(3u64), int(RequestKind::CallWait as u8)),
    ])
}

#[test]
fn ungranted_handler_text_is_rejected() {
    let mut value = well_formed_envelope_value_with_frame_type(int(FRAME_TYPE_ENVELOPE));
    let Value::Map(fields) = &mut value else {
        unreachable!()
    };
    fields
        .iter_mut()
        .find(|(key, _)| *key == int(5u64))
        .unwrap()
        .1 = Value::Text("tests.Actor.handle".into());
    assert!(matches!(
        decode_envelope_frame(&value_to_cbor(&value)),
        Err(DecodeError::MalformedFrame { .. })
    ));
}

fn well_formed_envelope_value_with_frame_type(frame_type: Value) -> Value {
    Value::Map(vec![
        (int(1u64), int(WIRE_VERSION)),
        (int(2u64), frame_type),
        (int(3u64), location_value(location(1, 1, 1))),
        (int(4u64), Value::Null),
        (int(5u64), service_request_value()),
        (int(6u64), Value::Bytes(vec![])),
        (int(7u64), int(1u64)),
        (int(8u64), Value::Null),
        (int(9u64), Value::Array(vec![])),
        (int(10u64), Value::Null),
    ])
}

fn legacy_text_keyed_envelope_value() -> Value {
    Value::Map(vec![
        (Value::Text("1".to_owned()), int(WIRE_VERSION)),
        (
            Value::Text("3".to_owned()),
            location_value(location(1, 1, 1)),
        ),
        (Value::Text("4".to_owned()), Value::Null),
        (Value::Text("5".to_owned()), int(0i32)),
        (
            Value::Text("6".to_owned()),
            Value::Array(vec![int(0xaau8), int(0xbbu8)]),
        ),
        (Value::Text("7".to_owned()), int(0u64)),
    ])
}

fn legacy_text_keyed_control_value() -> Value {
    Value::Map(vec![
        (Value::Text("1".to_owned()), int(WIRE_VERSION)),
        (Value::Text("3".to_owned()), int(2u64)),
        (
            Value::Text("4".to_owned()),
            Value::Array(vec![int(0xaau8), int(0xbbu8)]),
        ),
    ])
}

// -- Schema constant tests --------------------------------------------------

#[test]
fn frame_type_discriminants_match_cddl() {
    assert_eq!(
        FRAME_TYPE_CONTROL, 0,
        "control frame discriminant must be 0"
    );
    assert_eq!(
        FRAME_TYPE_ENVELOPE, 1,
        "envelope frame discriminant must be 1"
    );
}

#[test]
fn service_offer_and_request_reject_noncanonical_authority() {
    use hew_runtime::envelope::{
        decode_service_offer_payload, encode_service_offer_payload, ServiceOfferPayload,
    };
    let offer = ServiceOfferPayload {
        request_id: 3,
        grant_id: 7,
        target: location(1, 8, 2),
        recipient: node_session(2, 4),
        contract: service_contract("tests.Service.read"),
    };
    let bytes = encode_service_offer_payload(&offer).unwrap();
    assert_eq!(
        bytes,
        value_to_cbor(&Value::Map(vec![
            (int(1u64), int(7u64)),
            (int(2u64), location_value(offer.target)),
            (
                int(3u64),
                Value::Map(vec![
                    (
                        int(1u64),
                        Value::Bytes(offer.recipient.node_id.to_bytes().to_vec())
                    ),
                    (int(2u64), int(4u32)),
                ])
            ),
            (int(5u64), int(3u64)),
            (int(6u64), Value::Bytes(offer.contract.encode().unwrap())),
        ])),
        "encode the structural descriptor at a fresh tag"
    );
    assert_eq!(decode_service_offer_payload(&bytes).unwrap(), offer);
    let mut trailing = bytes.clone();
    trailing.push(0);
    assert!(decode_service_offer_payload(&trailing).is_err());
    let mut duplicate = decode_value(&bytes);
    let Value::Map(entries) = &mut duplicate else {
        panic!("offer map");
    };
    entries.push(entries[0].clone());
    assert!(decode_service_offer_payload(&value_to_cbor(&duplicate)).is_err());
    for invalid in [b"tests.Service.read".to_vec(), vec![], vec![0; 65_537]] {
        let mut value = decode_value(&bytes);
        let Value::Map(entries) = &mut value else {
            panic!("offer map")
        };
        entries
            .iter_mut()
            .find(|(key, _)| *key == int(6u64))
            .unwrap()
            .1 = Value::Bytes(invalid);
        assert!(decode_service_offer_payload(&value_to_cbor(&value)).is_err());
    }
    let mut request = minimal_envelope();
    request.request_id = 3;
    for kind in [
        RequestKind::CallWait,
        RequestKind::CallReject,
        RequestKind::SendDeclared,
        RequestKind::SendReject,
    ] {
        request.message = EnvelopeMessage::Service {
            handler: "tests.Service.read".into(),
            grant_id: 7,
            kind,
        };
        assert_eq!(
            decode_envelope_frame(&encode_envelope_frame(&request).unwrap()).unwrap(),
            request
        );
    }
    request.request_id = 0;
    assert!(encode_envelope_frame(&request).is_err());
    assert!(decode_envelope_frame(&to_cbor(&request)).is_err());
    request.request_id = 3;
    request.message = EnvelopeMessage::Service {
        handler: "tests.Service.read".into(),
        grant_id: 0,
        kind: RequestKind::CallReject,
    };
    assert!(encode_envelope_frame(&request).is_err());
}

#[test]
fn retired_sender_drop_is_not_a_wire_request() {
    let mut frame = decode_value(&encode_envelope_frame(&minimal_envelope()).unwrap());
    let Value::Map(entries) = &mut frame else {
        panic!("envelope")
    };
    let Value::Map(service) = &mut entries[4].1 else {
        panic!("service")
    };
    assert_eq!(service[2].0, int(3_u8));
    service[2].1 = int(4_u8);
    assert!(matches!(
        decode_envelope_frame(&value_to_cbor(&frame)),
        Err(DecodeError::MalformedFrame {
            reason: "invalid request mode"
        })
    ));
}

#[cfg(not(target_arch = "wasm32"))]
mod properties {
    use super::*;
    use proptest::prelude::*;

    fn positive_id() -> impl Strategy<Value = u64> {
        prop_oneof![1 => Just(1), 1 => Just(u64::MAX), 3 => 1..=u64::MAX]
    }

    fn session() -> impl Strategy<Value = NodeSessionIdentity> {
        let node = any::<[u8; 16]>().prop_filter("nonzero node id", |bytes| *bytes != [0; 16]);
        (node, prop_oneof![1 => Just(u32::MAX), 3 => 1..=u32::MAX]).prop_map(
            |(bytes, session_incarnation)| NodeSessionIdentity {
                node_id: NodeId::from_bytes(bytes),
                session_incarnation,
            },
        )
    }

    fn actor_location() -> impl Strategy<Value = Location> {
        (session(), positive_id(), any::<bool>()).prop_map(|(session, id, role)| {
            if role {
                Location::role(session.node_id, id, session.session_incarnation)
            } else {
                Location::direct(session.node_id, id, session.session_incarnation)
            }
            .unwrap()
        })
    }

    fn frame_payload() -> impl Strategy<Value = Vec<u8>> {
        prop_oneof![
            1 => Just(vec![]),
            1 => Just(payload(4096)),
            6 => prop::collection::vec(any::<u8>(), 1..256),
        ]
    }

    fn envelope() -> impl Strategy<Value = EnvelopeFrame> {
        let request_kind = prop::sample::select(vec![
            RequestKind::CallWait,
            RequestKind::CallReject,
            RequestKind::SendDeclared,
            RequestKind::SendReject,
        ]);
        let request = (
            actor_location(),
            prop::option::of(actor_location()),
            "[a-zA-Z.]{1,32}",
            positive_id(),
            request_kind,
            prop::option::of(0..=i64::MAX.cast_unsigned()),
            frame_payload(),
        )
            .prop_map(
                |(target, source, handler, grant_id, kind, budget_ns, payload)| EnvelopeFrame {
                    budget_ns,
                    ..envelope_frame(
                        Some(target),
                        source,
                        EnvelopeMessage::Service {
                            handler,
                            grant_id,
                            kind,
                        },
                        payload,
                    )
                },
            );
        let reply = (
            prop::sample::select(vec![
                EnvelopeMessage::Reply,
                EnvelopeMessage::Rejected,
                EnvelopeMessage::NotAdmitted,
            ]),
            frame_payload(),
        )
            .prop_map(|(message, payload)| envelope_frame(None, None, message, payload));
        let withdraw = actor_location().prop_map(|target| {
            envelope_frame(Some(target), None, EnvelopeMessage::Withdraw, vec![])
        });
        let probe = (actor_location(), 1..=u64::MAX, 0..=WAIT_PROBE_MAX_HOPS).prop_map(
            |(target, probe, hops)| {
                envelope_frame(
                    Some(target),
                    None,
                    EnvelopeMessage::WaitProbe(WaitProbe { probe, hops }),
                    vec![],
                )
            },
        );
        (
            prop_oneof![3 => request, 2 => reply, 1 => withdraw, 1 => probe],
            positive_id(),
        )
            .prop_map(|(frame, request_id)| EnvelopeFrame {
                request_id,
                ..frame
            })
    }

    fn swim() -> impl Strategy<Value = SwimControlPayload> {
        let entry = (session(), 0..=3, any::<u64>()).prop_map(|(member, state, incarnation)| {
            SwimGossipEntry {
                member,
                state,
                incarnation,
            }
        });
        (
            1..=4,
            session(),
            any::<u64>(),
            prop::option::of(session()),
            prop::collection::vec(entry, 0..9),
        )
            .prop_map(
                |(msg_type, from, incarnation, target, gossip)| SwimControlPayload {
                    msg_type,
                    from,
                    incarnation,
                    target,
                    gossip,
                },
            )
    }

    // An actual peer first dispatches the control frame, then reads its typed payload.
    fn check_payload<T: std::fmt::Debug + PartialEq, E: std::fmt::Debug>(
        input: &T,
        kind: u64,
        rule: &str,
        encode: fn(&T) -> Result<Vec<u8>, E>,
        decode: fn(&[u8]) -> Result<T, E>,
    ) {
        let bytes = encode(input).unwrap();
        assert_eq!(encode(input).unwrap(), bytes);
        assert_published_schema(rule, &bytes);
        let control = ControlFrame {
            version: WIRE_VERSION,
            ctrl_kind: kind,
            payload: bytes,
        };
        let frame = encode_control_frame(&control).unwrap();
        assert_published_schema("control-frame", &frame);
        let WireFrame::Control(received) = decode_wire_frame(&frame).unwrap() else {
            panic!("expected a control frame");
        };
        assert_eq!(received.ctrl_kind, kind);
        assert_eq!(&decode(&received.payload).unwrap(), input);
    }

    proptest! {
        #![proptest_config(ProptestConfig::with_cases(64))]
        #[test]
        fn wire_frames_round_trip_deterministically(
            envelope in envelope(),
            kind in prop_oneof![Just(0), any::<u64>()],
            bytes in frame_payload(),
        ) {
            let control = ControlFrame { version: WIRE_VERSION, ctrl_kind: kind, payload: bytes };
            let encoded = encode_control_frame(&control).unwrap();
            prop_assert_eq!(encode_control_frame(&control).unwrap(), &encoded[..]);
            cddl_control_shape(&control);
            prop_assert_eq!(&from_cbor::<ControlFrame>(&encoded), &control);
            prop_assert_eq!(&decode_control_frame(&encoded).unwrap(), &control);
            prop_assert_eq!(decode_wire_frame(&encoded).unwrap(), WireFrame::Control(control));

            let encoded = encode_envelope_frame(&envelope).unwrap();
            prop_assert_eq!(encode_envelope_frame(&envelope).unwrap(), &encoded[..]);
            cddl_envelope_shape(&envelope);
            prop_assert_eq!(&from_cbor::<EnvelopeFrame>(&encoded), &envelope);
            prop_assert_eq!(&decode_envelope_frame(&encoded).unwrap(), &envelope);
            prop_assert_eq!(decode_wire_frame(&encoded).unwrap(), WireFrame::Envelope(envelope));
        }

        #[test]
        fn control_payloads_round_trip_deterministically(
            swim in swim(),
            (watcher, target) in (actor_location(), actor_location()),
            [grant_id, ref_id, setup_id, reciprocal_ref] in any::<[u64; 4]>(),
            (policy_tag, reciprocate, status) in (0u8..=4, 0u8..=1, 0u8..=3),
            (reason, end_reason, crash_kind) in (prop_oneof![Just(-1), any::<i32>()], 0u8..=4, any::<i32>()),
            close_fault in prop::option::of((prop_oneof![i32::MIN..0, 1..=i32::MAX], "(?s:.{0,32})")),
            op in prop::sample::select(vec![REGISTRY_GOSSIP_OP_ADD, REGISTRY_GOSSIP_OP_REMOVE]),
            name in "[^\x00]{0,48}",
        ) {
            use hew_runtime::envelope::CTRL_SWIM;
            check_payload(
                &swim, CTRL_SWIM, "swim-control-payload",
                encode_swim_payload, decode_swim_payload,
            );
            let monitor = MonitorReqPayload { grant_id, watcher, ref_id, target, setup_id };
            check_payload(
                &monitor, CTRL_MONITOR_REQ, "monitor-req-payload",
                encode_monitor_req_payload, decode_monitor_req_payload,
            );
            let link = LinkReqPayload {
                grant_id, reciprocal_ref, linker: watcher, ref_id, target,
                policy_tag, reciprocate, setup_id,
            };
            check_payload(
                &link, CTRL_LINK_REQ, "link-req-payload",
                encode_link_req_payload, decode_link_req_payload,
            );
            let result = SetupResultPayload { ref_id, target, setup_id, status };
            check_payload(
                &result, CTRL_LINK_SETUP_RESULT, "setup-result-payload",
                encode_setup_result_payload, decode_setup_result_payload,
            );
            let down = MonitorDownPayload { ref_id, target, reason, end_reason, crash_kind, fault_code: None, close_fault };
            check_payload(
                &down, CTRL_MONITOR_DOWN, "monitor-down-payload",
                encode_monitor_down_payload, decode_monitor_down_payload,
            );
            check_payload(
                &down, CTRL_LINK_DOWN, "monitor-down-payload",
                encode_link_down_payload, decode_link_down_payload,
            );
            let registry = RegistryGossipPayload { op, name, location: target };
            check_payload(
                &registry, CTRL_REGISTRY_GOSSIP, "registry-gossip-payload",
                encode_registry_gossip_payload, decode_registry_gossip_payload,
            );
        }
    }
}

#[test]
fn role_location_retains_full_token_and_discriminator_across_wire_frames() {
    let role = Location::role(node_id(1), u64::MAX, 7).unwrap();
    let direct = Location::direct(node_id(1), u64::MAX, 7).unwrap();
    let request = envelope_frame(
        Some(role),
        Some(location(2, 7, 11)),
        handler(),
        vec![1, 2, 3],
    );
    let encoded = encode_envelope_frame(&request).unwrap();
    assert_eq!(decode_envelope_frame(&encoded).unwrap(), request);
    let gossip = registry_payload(REGISTRY_GOSSIP_OP_ADD, "stable-role", role);
    let encoded = encode_registry_gossip_payload(&gossip).unwrap();
    assert_eq!(decode_registry_gossip_payload(&encoded).unwrap(), gossip);
    assert_ne!(role, direct);
    let Value::Map(mut target) = location_value(role) else {
        unreachable!()
    };
    target.retain(|(key, _)| *key != int(4u64));
    let invalid = envelope_frame(Some(role), None, handler(), vec![]);
    let Value::Map(mut frame) = decode_value(&encode_envelope_frame(&invalid).unwrap()) else {
        unreachable!()
    };
    *frame.iter_mut().find(|(key, _)| *key == int(3u64)).unwrap() =
        (int(3u64), Value::Map(target.clone()));
    assert!(decode_envelope_frame(&value_to_cbor(&Value::Map(frame.clone()))).is_err());
    target.push((int(4u64), int(2u64)));
    *frame.iter_mut().find(|(key, _)| *key == int(3u64)).unwrap() = (int(3u64), Value::Map(target));
    assert!(decode_envelope_frame(&value_to_cbor(&Value::Map(frame))).is_err());
}

#[test]
fn registry_gossip_payload_round_trips_and_matches_cluster_ops() {
    assert_eq!(REGISTRY_GOSSIP_OP_ADD, GOSSIP_REGISTRY_ADD);
    assert_eq!(REGISTRY_GOSSIP_OP_REMOVE, GOSSIP_REGISTRY_REMOVE);

    let original = registry_payload(
        REGISTRY_GOSSIP_OP_ADD,
        "worker",
        location(10, 0x6200_0000_0000_0042, 31),
    );
    let bytes = encode_registry_gossip_payload(&original).expect("payload should encode");
    assert_published_schema("registry-gossip-payload", &bytes);
    assert_eq!(
        bytes,
        value_to_cbor(&Value::Map(vec![
            (int(1u64), int(original.op)),
            (int(2u64), Value::Text(original.name.clone())),
            (int(3u64), location_value(original.location)),
        ])),
        "preserve registry gossip bytes"
    );
    let decoded = decode_registry_gossip_payload(&bytes).expect("payload should decode");
    assert_eq!(decoded, original);

    let value = decode_value(&bytes);
    let entries = map_entries(&value);
    assert_eq!(entries.len(), 3);
    assert_integer_keys_and_order(entries, &[1, 2, 3]);
    assert_integer_value(find_field(entries, 1), i128::from(REGISTRY_GOSSIP_OP_ADD));
    assert_text_value(find_field(entries, 2), "worker");
    assert_location_value(find_field(entries, 3), original.location);

    let remove = registry_payload(
        REGISTRY_GOSSIP_OP_REMOVE,
        "worker",
        location(10, 0x6200_0000_0000_0042, 31),
    );
    let remove_bytes = encode_registry_gossip_payload(&remove).expect("remove payload");
    assert_eq!(
        decode_registry_gossip_payload(&remove_bytes).unwrap(),
        remove
    );
}

#[test]
fn registry_gossip_payload_codec_rejects_malformed_payloads() {
    let unknown_op = Value::Map(vec![
        (int(1u64), int(99u8)),
        (int(2u64), Value::Text("worker".to_owned())),
        (int(3u64), location_value(location(11, 42, 37))),
    ]);
    assert!(matches!(
        decode_registry_gossip_payload(&value_to_cbor(&unknown_op)),
        Err(RegistryGossipPayloadError::InvalidOp { op: 99 })
    ));

    let missing_name = Value::Map(vec![(int(1u64), int(REGISTRY_GOSSIP_OP_ADD))]);
    assert!(matches!(
        decode_registry_gossip_payload(&value_to_cbor(&missing_name)),
        Err(RegistryGossipPayloadError::Data(hew_codec::DecodeError::Missing { path })) if path == ".name"
    ));

    let duplicate_name = Value::Map(vec![
        (int(1u64), int(REGISTRY_GOSSIP_OP_ADD)),
        (int(2u64), Value::Text("worker".to_owned())),
        (int(2u64), Value::Text("other".to_owned())),
        (int(3u64), location_value(location(11, 42, 37))),
    ]);
    assert!(matches!(
        decode_registry_gossip_payload(&value_to_cbor(&duplicate_name)),
        Err(RegistryGossipPayloadError::Data(
            hew_codec::DecodeError::Syntax { .. }
        ))
    ));

    let unknown_key = Value::Map(vec![
        (int(1u64), int(REGISTRY_GOSSIP_OP_ADD)),
        (int(2u64), Value::Text("worker".to_owned())),
        (int(3u64), location_value(location(11, 42, 37))),
        (int(4u64), int(0u64)),
    ]);
    assert!(matches!(
        decode_registry_gossip_payload(&value_to_cbor(&unknown_key)),
        Err(RegistryGossipPayloadError::Data(hew_codec::DecodeError::Invalid { path, .. })) if path.is_empty()
    ));

    let add_zero_node = Value::Map(vec![
        (int(1u64), int(REGISTRY_GOSSIP_OP_ADD)),
        (int(2u64), Value::Text("worker".to_owned())),
        (int(3u64), raw_location_value([0; 16], 42, 37)),
    ]);
    assert!(matches!(
        decode_registry_gossip_payload(&value_to_cbor(&add_zero_node)),
        Err(RegistryGossipPayloadError::MalformedField { key: 3, .. })
    ));

    let nul_name = Value::Map(vec![
        (int(1u64), int(REGISTRY_GOSSIP_OP_ADD)),
        (int(2u64), Value::Text("bad\0name".to_owned())),
        (int(3u64), location_value(location(11, 42, 37))),
    ]);
    assert!(matches!(
        decode_registry_gossip_payload(&value_to_cbor(&nul_name)),
        Err(RegistryGossipPayloadError::MalformedField { key: 2, .. })
    ));

    let long_name = registry_payload(
        REGISTRY_GOSSIP_OP_ADD,
        &"x".repeat(MAX_REGISTRY_GOSSIP_NAME_BYTES + 1),
        location(11, 42, 37),
    );
    assert!(matches!(
        encode_registry_gossip_payload(&long_name),
        Err(RegistryGossipPayloadError::MalformedField { key: 2, .. })
    ));

    let oversized = vec![0u8; MAX_REGISTRY_GOSSIP_PAYLOAD_BYTES + 1];
    assert!(matches!(
        decode_registry_gossip_payload(&oversized),
        Err(RegistryGossipPayloadError::PayloadTooLarge { .. })
    ));
}

// -- Byte-shape conformance -------------------------------------------------

#[test]
fn control_frame_serialises_to_cddl_shape() {
    cddl_control_shape(&ControlFrame {
        version: WIRE_VERSION,
        ctrl_kind: 2,
        payload: vec![0xaa, 0xbb],
    });
}

#[test]
fn envelope_frame_serialises_to_cddl_shape() {
    cddl_envelope_shape(&EnvelopeFrame {
        version: WIRE_VERSION,
        target: Some(location(12, 10, 41)),
        source: Some(location(13, 20, 43)),
        message: handler(),
        payload: vec![0xaa, 0xbb],
        request_id: 30,
        budget_ns: None,
        delivery: hew_runtime::call_metadata::DeliveryContext::default(),
    });
}

#[test]
fn boundary_payload_sizes_encode_as_bstr_and_round_trip() {
    for size in [0usize, 1, 23, 24, 255, 256, 65_535, 65_536] {
        let envelope = envelope_frame(
            Some(location(14, 1, 47)),
            Some(location(15, 2, 53)),
            handler(),
            payload(size),
        );
        let envelope_bytes = encode_envelope_frame(&envelope).expect("envelope should encode");
        assert_eq!(decode_envelope_frame(&envelope_bytes).unwrap(), envelope);
        let envelope_value = decode_value(&envelope_bytes);
        assert_bytes_value(
            find_field(map_entries(&envelope_value), 6),
            &envelope.payload,
        );

        let control = ControlFrame {
            version: WIRE_VERSION,
            ctrl_kind: 0,
            payload: payload(size),
        };
        let control_bytes = to_cbor(&control);
        assert_eq!(decode_control_frame(&control_bytes).unwrap(), control);
        let control_value = decode_value(&control_bytes);
        assert_bytes_value(find_field(map_entries(&control_value), 4), &control.payload);
    }
}

#[test]
fn public_encoder_preserves_integer_width_boundaries() {
    for request_id in [1u64, 23, 24, 255, 256, u64::MAX] {
        let frame = EnvelopeFrame {
            version: WIRE_VERSION,
            target: Some(location(16, 1, 1)),
            source: Some(location(17, u64::MAX, u32::MAX)),
            message: handler(),
            payload: vec![],
            request_id,
            budget_ns: None,
            delivery: hew_runtime::call_metadata::DeliveryContext::default(),
        };
        cddl_envelope_shape(&frame);
        assert_eq!(
            decode_envelope_frame(&encode_envelope_frame(&frame).unwrap()).unwrap(),
            frame
        );
    }

    for (slot, session_incarnation) in [(1, 1), (u64::MAX, u32::MAX)] {
        let frame = EnvelopeFrame {
            target: Some(location(18, slot, session_incarnation)),
            ..minimal_envelope()
        };
        cddl_envelope_shape(&frame);
    }

    for ctrl_kind in [0u64, u64::MAX] {
        let control = ControlFrame {
            version: WIRE_VERSION,
            ctrl_kind,
            payload: vec![],
        };
        cddl_control_shape(&control);
        assert_eq!(from_cbor::<ControlFrame>(&to_cbor(&control)), control);
    }
}

#[test]
fn request_budgets_and_withdrawals_are_bounded_and_kind_checked() {
    let request = EnvelopeFrame {
        request_id: 42,
        ..minimal_envelope()
    };
    for budget_ns in [None, Some(0), Some(1), Some(i64::MAX.cast_unsigned())] {
        let frame = EnvelopeFrame {
            budget_ns,
            ..request.clone()
        };
        cddl_envelope_shape(&frame);
        assert_eq!(
            decode_envelope_frame(&encode_envelope_frame(&frame).unwrap()).unwrap(),
            frame
        );
    }
    let withdrawal = EnvelopeFrame {
        message: EnvelopeMessage::Withdraw,
        ..request.clone()
    };
    cddl_envelope_shape(&withdrawal);
    assert_eq!(
        decode_envelope_frame(&encode_envelope_frame(&withdrawal).unwrap()).unwrap(),
        withdrawal
    );
    for invalid in [
        EnvelopeFrame {
            budget_ns: Some(u64::MAX),
            ..request.clone()
        },
        EnvelopeFrame {
            budget_ns: Some(1),
            request_id: 0,
            ..request.clone()
        },
        EnvelopeFrame {
            budget_ns: Some(1),
            ..withdrawal.clone()
        },
        EnvelopeFrame {
            payload: vec![1],
            ..withdrawal.clone()
        },
        EnvelopeFrame {
            source: request.target,
            ..withdrawal.clone()
        },
        EnvelopeFrame {
            target: None,
            ..withdrawal.clone()
        },
        EnvelopeFrame {
            request_id: 0,
            ..withdrawal
        },
    ] {
        assert!(encode_envelope_frame(&invalid).is_err());
        assert!(decode_envelope_frame(&to_cbor(&invalid)).is_err());
    }
    for budget in [Value::Text("1".into()), int(-1i64), Value::Bool(false)] {
        let mut value = decode_value(&to_cbor(&request));
        let Value::Map(fields) = &mut value else {
            unreachable!()
        };
        fields
            .iter_mut()
            .find(|(key, _)| *key == int(8u64))
            .unwrap()
            .1 = budget;
        assert!(decode_envelope_frame(&value_to_cbor(&value)).is_err());
    }
}

#[test]
fn wait_probe_follows_a_request_without_payload_or_budget() {
    let probe = EnvelopeFrame {
        version: WIRE_VERSION,
        target: Some(location(1, 9, 1)),
        source: None,
        message: EnvelopeMessage::WaitProbe(WaitProbe {
            probe: 0x5eed,
            hops: 3,
        }),
        payload: Vec::new(),
        request_id: 11,
        budget_ns: None,
        delivery: hew_runtime::call_metadata::DeliveryContext::default(),
    };
    for hops in [0, 3, WAIT_PROBE_MAX_HOPS] {
        let frame = EnvelopeFrame {
            message: EnvelopeMessage::WaitProbe(WaitProbe {
                probe: u64::MAX,
                hops,
            }),
            ..probe.clone()
        };
        cddl_envelope_shape(&frame);
        assert_eq!(
            decode_envelope_frame(&encode_envelope_frame(&frame).unwrap()).unwrap(),
            frame
        );
    }
    for invalid in [
        EnvelopeFrame {
            message: EnvelopeMessage::WaitProbe(WaitProbe { probe: 0, hops: 0 }),
            ..probe.clone()
        },
        EnvelopeFrame {
            message: EnvelopeMessage::WaitProbe(WaitProbe {
                probe: 1,
                hops: WAIT_PROBE_MAX_HOPS + 1,
            }),
            ..probe.clone()
        },
        EnvelopeFrame {
            target: None,
            ..probe.clone()
        },
        EnvelopeFrame {
            source: probe.target,
            ..probe.clone()
        },
        EnvelopeFrame {
            payload: vec![1],
            ..probe.clone()
        },
        EnvelopeFrame {
            budget_ns: Some(1),
            ..probe.clone()
        },
        EnvelopeFrame {
            request_id: 0,
            ..probe.clone()
        },
    ] {
        assert!(encode_envelope_frame(&invalid).is_err());
        assert!(decode_envelope_frame(&to_cbor(&invalid)).is_err());
    }
    // A later probe version, or a probe with a field more or less, is refused.
    let bytes = encode_envelope_frame(&probe).unwrap();
    for body in [
        Value::Array(vec![int(2u64), int(1u64), int(0u64)]),
        Value::Array(vec![int(1u64), int(1u64)]),
        Value::Array(vec![int(1u64), int(1u64), int(0u64), int(0u64)]),
    ] {
        let mut value = decode_value(&bytes);
        let Value::Map(fields) = &mut value else {
            unreachable!()
        };
        fields
            .iter_mut()
            .find(|(key, _)| *key == int(5u64))
            .unwrap()
            .1 = body;
        assert!(decode_envelope_frame(&value_to_cbor(&value)).is_err());
    }
}

#[test]
fn reply_status_round_trips_outside_handler_namespace() {
    for message in [
        EnvelopeMessage::Reply,
        EnvelopeMessage::Rejected,
        EnvelopeMessage::NotAdmitted,
    ] {
        let frame = EnvelopeFrame {
            target: None,
            source: None,
            request_id: 1,
            budget_ns: None,
            delivery: hew_runtime::call_metadata::DeliveryContext::default(),
            message,
            ..minimal_envelope()
        };
        cddl_envelope_shape(&frame);
        assert_eq!(
            decode_envelope_frame(&encode_envelope_frame(&frame).unwrap()).unwrap(),
            frame
        );
    }
}

#[test]
fn encoded_frames_match_cddl_structural_rules() {
    cddl_control_shape(&minimal_control());
    cddl_control_shape(&ControlFrame {
        version: WIRE_VERSION,
        ctrl_kind: 255,
        payload: payload(24),
    });
    cddl_envelope_shape(&minimal_envelope());
    cddl_envelope_shape(&EnvelopeFrame {
        version: WIRE_VERSION,
        target: Some(location(21, u64::MAX, u32::MAX)),
        source: Some(location(22, 1, 1)),
        message: handler(),
        payload: payload(256),
        request_id: u64::MAX,
        budget_ns: None,
        delivery: hew_runtime::call_metadata::DeliveryContext::default(),
    });
}

// -- Stable wire bytes ------------------------------------------------------

#[test]
fn minimal_frames_preserve_wire_bytes() {
    // a4 map(4), then k/v pairs: 1=>version, 2=>frame_type,
    // 3=>ctrl_kind, 4=>empty bstr.
    assert_eq!(
        to_cbor(&minimal_control()),
        vec![0xa4, 0x01, 0x0f, 0x02, 0x00, 0x03, 0x00, 0x04, 0x40]
    );

    // aa map(10), then k/v pairs: 1=>version, 2=>frame_type,
    // 3=>target location, 4=>nil source, 5=>granted request, 6=>empty bstr,
    // 7=>request_id, 8=>nil budget, 9=>empty metadata, 10=>nil trace.
    assert_eq!(
        encode_envelope_frame(&minimal_envelope()).unwrap(),
        vec![
            0xaa, 0x01, 0x0f, 0x02, 0x01, 0x03, 0xa4, 0x01, 0x50, 0x01, 0x01, 0x01, 0x01, 0x01,
            0x01, 0x01, 0x01, 0x01, 0x01, 0x01, 0x01, 0x01, 0x01, 0x01, 0x01, 0x02, 0x01, 0x03,
            0x01, 0x04, 0x00, 0x04, 0xf6, 0x05, 0xa3, 0x01, 0x72, 0x74, 0x65, 0x73, 0x74, 0x73,
            0x2e, 0x41, 0x63, 0x74, 0x6f, 0x72, 0x2e, 0x68, 0x61, 0x6e, 0x64, 0x6c, 0x65, 0x02,
            0x01, 0x03, 0x00, 0x06, 0x40, 0x07, 0x01, 0x08, 0xf6, 0x09, 0x80, 0x0a, 0xf6
        ]
    );
}

// -- Fail-closed decode invariants -----------------------------------------

#[test]
fn wrong_version_frame_is_rejected() {
    let bogus = EnvelopeFrame {
        version: WIRE_VERSION + 1,
        target: Some(location(27, 1, 83)),
        source: Some(location(28, 2, 89)),
        message: handler(),
        payload: vec![],
        request_id: 1,
        budget_ns: None,
        delivery: hew_runtime::call_metadata::DeliveryContext::default(),
    };
    let bytes = to_cbor(&bogus);

    match decode_envelope_frame(&bytes) {
        Err(DecodeError::UnknownVersion { found, expected }) => {
            assert_eq!(found, WIRE_VERSION + 1);
            assert_eq!(expected, WIRE_VERSION);
        }
        Ok(_) => panic!("decoder accepted a frame with a non-current wire version"),
        Err(other) => panic!("expected UnknownVersion, got {other:?}"),
    }

    for version in [12, 13] {
        let previous = EnvelopeFrame {
            version,
            ..minimal_envelope()
        };
        assert!(matches!(
            decode_envelope_frame(&to_cbor(&previous)),
            Err(DecodeError::UnknownVersion {
                found,
                expected: WIRE_VERSION
            }) if found == version
        ));
    }

    let bogus_ctrl = ControlFrame {
        version: 0,
        ctrl_kind: 0,
        payload: vec![],
    };
    let ctrl_bytes = to_cbor(&bogus_ctrl);
    assert!(
        matches!(
            decode_control_frame(&ctrl_bytes),
            Err(DecodeError::UnknownVersion { found: 0, .. })
        ),
        "control-frame decoder must also reject unknown versions",
    );
}

#[test]
fn truncated_cbor_returns_error() {
    let frame = envelope_frame(
        Some(location(29, 42, 97)),
        Some(location(30, 7, 101)),
        handler(),
        vec![1, 2, 3, 4, 5],
    );
    let bytes = to_cbor(&frame);
    assert!(bytes.len() > 4, "need a non-trivial frame to truncate");

    for cut in 1..bytes.len() {
        assert!(
            decode_envelope_frame(&bytes[..cut]).is_err(),
            "decoder returned Ok on a {cut}-byte truncation of a {}-byte frame",
            bytes.len()
        );
    }
}

#[test]
fn mismatched_frame_type_is_rejected() {
    let ctrl = ControlFrame {
        version: WIRE_VERSION,
        ctrl_kind: 9,
        payload: b"keepalive".to_vec(),
    };
    let ctrl_bytes = to_cbor(&ctrl);
    assert!(matches!(
        decode_envelope_frame(&ctrl_bytes),
        Err(DecodeError::FrameTypeUnsupported { found: 0 })
    ));

    let env = envelope_frame(
        Some(location(31, 1, 103)),
        Some(location(32, 2, 107)),
        handler(),
        vec![],
    );
    let env_bytes = to_cbor(&env);
    assert!(matches!(
        decode_control_frame(&env_bytes),
        Err(DecodeError::FrameTypeUnsupported { found: 1 })
    ));
}

#[test]
fn decode_wire_frame_rejects_unsupported_frame_type_values() {
    for (frame_type, expected) in [(int(99u64), 99), (int(256u64), 256), (int(-1i64), -1)] {
        let bytes = value_to_cbor(&well_formed_envelope_value_with_frame_type(frame_type));
        assert!(matches!(
            decode_wire_frame(&bytes),
            Err(DecodeError::FrameTypeUnsupported { found }) if found == expected
        ));
    }
}

#[test]
fn decode_wire_frame_rejects_malformed_frame_type_values() {
    for frame_type in [
        int(u64::MAX),
        Value::Text("control".to_owned()),
        Value::Array(vec![int(0u8)]),
        Value::Bytes(vec![0]),
    ] {
        let bytes = value_to_cbor(&well_formed_envelope_value_with_frame_type(frame_type));
        assert!(matches!(
            decode_wire_frame(&bytes),
            Err(DecodeError::FrameTypeMalformed)
        ));
    }
}

#[test]
fn decode_wire_frame_rejects_missing_and_duplicate_frame_type() {
    let missing = Value::Map(vec![
        (int(1u64), int(WIRE_VERSION)),
        (int(3u64), location_value(location(35, 1, 127))),
        (int(4u64), Value::Null),
        (int(5u64), service_request_value()),
        (int(6u64), Value::Bytes(vec![])),
        (int(7u64), int(1u64)),
        (int(8u64), Value::Null),
        (int(9u64), Value::Array(vec![])),
        (int(10u64), Value::Null),
    ]);
    assert!(matches!(
        decode_wire_frame(&value_to_cbor(&missing)),
        Err(DecodeError::FrameTypeMissing)
    ));

    let duplicate = Value::Map(vec![
        (int(1u64), int(WIRE_VERSION)),
        (int(2u64), int(FRAME_TYPE_CONTROL)),
        (int(2u64), int(FRAME_TYPE_ENVELOPE)),
        (int(3u64), int(0u64)),
        (int(4u64), Value::Bytes(vec![])),
    ]);
    assert!(matches!(
        decode_wire_frame(&value_to_cbor(&duplicate)),
        Err(DecodeError::Data(hew_codec::DecodeError::Syntax { .. }))
    ));
}

#[test]
fn variant_decoders_reject_duplicate_and_malformed_keys() {
    let duplicate_payload_key = Value::Map(vec![
        (int(1u64), int(WIRE_VERSION)),
        (int(2u64), int(FRAME_TYPE_CONTROL)),
        (int(3u64), int(0u64)),
        (int(4u64), Value::Bytes(vec![])),
        (int(4u64), Value::Bytes(vec![1])),
    ]);
    assert!(matches!(
        decode_control_frame(&value_to_cbor(&duplicate_payload_key)),
        Err(DecodeError::Data(hew_codec::DecodeError::Syntax { .. }))
    ));

    let text_key = Value::Map(vec![
        (int(1u64), int(WIRE_VERSION)),
        (Value::Text("2".to_owned()), int(FRAME_TYPE_CONTROL)),
        (int(3u64), int(0u64)),
        (int(4u64), Value::Bytes(vec![])),
    ]);
    assert!(matches!(
        decode_control_frame(&value_to_cbor(&text_key)),
        Err(DecodeError::MalformedKey)
    ));
}

#[test]
fn legacy_text_keyed_array_payload_encodings_are_rejected() {
    let legacy_envelope = value_to_cbor(&legacy_text_keyed_envelope_value());
    assert!(matches!(
        decode_envelope_frame(&legacy_envelope),
        Err(DecodeError::MalformedKey)
    ));
    assert!(matches!(
        decode_wire_frame(&legacy_envelope),
        Err(DecodeError::MalformedKey)
    ));

    let legacy_control = value_to_cbor(&legacy_text_keyed_control_value());
    assert!(matches!(
        decode_control_frame(&legacy_control),
        Err(DecodeError::MalformedKey)
    ));
    assert!(matches!(
        decode_wire_frame(&legacy_control),
        Err(DecodeError::MalformedKey)
    ));
}

#[test]
fn array_payload_with_integer_keys_is_rejected() {
    let array_payload = Value::Map(vec![
        (int(1u64), int(WIRE_VERSION)),
        (int(2u64), int(FRAME_TYPE_ENVELOPE)),
        (int(3u64), location_value(location(36, 1, 131))),
        (int(4u64), Value::Null),
        (int(5u64), service_request_value()),
        (int(6u64), Value::Array(vec![int(0xaau8), int(0xbbu8)])),
        (int(7u64), int(1u64)),
        (int(8u64), Value::Null),
        (int(9u64), Value::Array(vec![])),
        (int(10u64), Value::Null),
    ]);
    assert!(matches!(
        decode_envelope_frame(&value_to_cbor(&array_payload)),
        Err(DecodeError::MalformedField { key: 6, .. })
    ));
}

#[test]
fn envelope_location_fields_reject_malformed_shapes() {
    for malformed_target in [
        int(1u64),
        raw_location_value([0; 16], 1, 1),
        raw_location_value([66; 16], 0, 1),
        raw_location_value([66; 16], 1, 0),
        raw_location_value([66; 16], 1, u64::from(u32::MAX) + 1),
        Value::Map(vec![
            (int(1u64), Value::Bytes(vec![66; 15])),
            (int(2u64), int(1u64)),
            (int(3u64), int(1u64)),
            (int(4u64), int(0u64)),
        ]),
    ] {
        let malformed = Value::Map(vec![
            (int(1u64), int(WIRE_VERSION)),
            (int(2u64), int(FRAME_TYPE_ENVELOPE)),
            (int(3u64), malformed_target),
            (int(4u64), Value::Null),
            (int(5u64), service_request_value()),
            (int(6u64), Value::Bytes(vec![])),
            (int(7u64), int(1u64)),
            (int(8u64), Value::Null),
            (int(9u64), Value::Array(vec![])),
            (int(10u64), Value::Null),
        ]);
        assert!(matches!(
            decode_envelope_frame(&value_to_cbor(&malformed)),
            Err(DecodeError::MalformedField { key: 3, .. })
        ));
    }

    let malformed_source = Value::Map(vec![
        (int(1u64), int(WIRE_VERSION)),
        (int(2u64), int(FRAME_TYPE_ENVELOPE)),
        (int(3u64), location_value(location(67, 1, 269))),
        (int(4u64), int(2u64)),
        (int(5u64), service_request_value()),
        (int(6u64), Value::Bytes(vec![])),
        (int(7u64), int(1u64)),
        (int(8u64), Value::Null),
        (int(9u64), Value::Array(vec![])),
        (int(10u64), Value::Null),
    ]);
    assert!(matches!(
        decode_envelope_frame(&value_to_cbor(&malformed_source)),
        Err(DecodeError::MalformedField { key: 4, .. })
    ));
}

// -- SWIM control payload codec ---------------------------------------------

fn swim_payload(
    msg_type: i32,
    from: NodeSessionIdentity,
    gossip: Vec<SwimGossipEntry>,
) -> SwimControlPayload {
    SwimControlPayload {
        msg_type,
        from,
        incarnation: 7,
        target: None,
        gossip,
    }
}

#[test]
fn swim_payload_round_trips_with_piggybacked_gossip() {
    let original = SwimControlPayload {
        msg_type: 1, // SWIM_MSG_PING
        from: node_session(40, 137),
        incarnation: 9,
        target: Some(node_session(41, 139)),
        gossip: vec![
            SwimGossipEntry {
                member: node_session(42, 149),
                state: 2, // MEMBER_DEAD
                incarnation: 4,
            },
            SwimGossipEntry {
                member: node_session(43, 151),
                state: 0, // MEMBER_ALIVE
                incarnation: 12,
            },
        ],
    };
    let bytes = encode_swim_payload(&original).expect("payload should encode");
    assert_published_schema("swim-control-payload", &bytes);
    assert_eq!(
        bytes,
        value_to_cbor(&Value::Map(vec![
            (int(1u64), int(original.msg_type)),
            (int(2u64), node_session_value(original.from)),
            (int(3u64), int(original.incarnation)),
            (
                int(4u64),
                original.target.map_or(Value::Null, node_session_value)
            ),
            (
                int(5u64),
                Value::Array(
                    original
                        .gossip
                        .iter()
                        .map(|entry| Value::Map(vec![
                            (int(1u64), node_session_value(entry.member)),
                            (int(2u64), int(entry.state)),
                            (int(3u64), int(entry.incarnation)),
                        ]))
                        .collect()
                )
            ),
        ])),
        "preserve populated SWIM bytes"
    );
    let decoded = decode_swim_payload(&bytes).expect("payload should decode");
    assert_eq!(decoded, original);

    // CDDL shape: top-level map keyed {1,2,3,4,5}.
    let value = decode_value(&bytes);
    let entries = map_entries(&value);
    assert_eq!(entries.len(), 5);
    assert_integer_keys_and_order(entries, &[1, 2, 3, 4, 5]);
    assert_integer_value(find_field(entries, 1), 1);
    assert_node_session_value(find_field(entries, 2), original.from);
    assert_integer_value(find_field(entries, 3), 9);
    assert_node_session_value(find_field(entries, 4), original.target.unwrap());

    let Value::Array(gossip) = find_field(entries, 5) else {
        panic!("expected SWIM gossip array");
    };
    assert_eq!(gossip.len(), 2);
    for (encoded, expected) in gossip.iter().zip(&original.gossip) {
        let entry = map_entries(encoded);
        assert_eq!(entry.len(), 3);
        assert_integer_keys_and_order(entry, &[1, 2, 3]);
        assert_node_session_value(find_field(entry, 1), expected.member);
        assert_integer_value(find_field(entry, 2), i128::from(expected.state));
        assert_integer_value(find_field(entry, 3), i128::from(expected.incarnation));
    }
}

#[test]
fn swim_payload_empty_gossip_round_trips() {
    let original = swim_payload(2, node_session(44, 157), vec![]); // SWIM_MSG_ACK, no gossip
    let bytes = encode_swim_payload(&original).expect("payload should encode");
    assert_eq!(decode_swim_payload(&bytes).unwrap(), original);
    let value = decode_value(&bytes);
    assert!(matches!(find_field(map_entries(&value), 4), Value::Null));
}

#[test]
fn swim_payload_codec_rejects_malformed_payloads() {
    // Unknown top-level key.
    let unknown_key = Value::Map(vec![
        (int(1u64), int(1i32)),
        (int(2u64), node_session_value(node_session(45, 163))),
        (int(3u64), int(7u64)),
        (int(4u64), Value::Null),
        (int(5u64), Value::Array(vec![])),
        (int(6u64), int(0u64)),
    ]);
    assert!(matches!(
        decode_swim_payload(&value_to_cbor(&unknown_key)),
        Err(SwimPayloadError::Data(hew_codec::DecodeError::Invalid { path, .. })) if path.is_empty()
    ));

    // Missing required key 5 (gossip array).
    let missing_gossip = Value::Map(vec![
        (int(1u64), int(1i32)),
        (int(2u64), node_session_value(node_session(45, 163))),
        (int(3u64), int(7u64)),
        (int(4u64), Value::Null),
    ]);
    assert!(matches!(
        decode_swim_payload(&value_to_cbor(&missing_gossip)),
        Err(SwimPayloadError::Data(hew_codec::DecodeError::Missing { path })) if path == ".gossip"
    ));

    // Duplicate key 1.
    let duplicate = Value::Map(vec![
        (int(1u64), int(1i32)),
        (int(1u64), int(2i32)),
        (int(2u64), node_session_value(node_session(45, 163))),
        (int(3u64), int(7u64)),
        (int(4u64), Value::Null),
        (int(5u64), Value::Array(vec![])),
    ]);
    assert!(matches!(
        decode_swim_payload(&value_to_cbor(&duplicate)),
        Err(SwimPayloadError::Data(
            hew_codec::DecodeError::Syntax { .. }
        ))
    ));

    // Gossip field is not an array.
    let gossip_not_array = Value::Map(vec![
        (int(1u64), int(1i32)),
        (int(2u64), node_session_value(node_session(45, 163))),
        (int(3u64), int(7u64)),
        (int(4u64), Value::Null),
        (int(5u64), int(0u64)),
    ]);
    assert!(matches!(
        decode_swim_payload(&value_to_cbor(&gossip_not_array)),
        Err(SwimPayloadError::Data(hew_codec::DecodeError::Type { path, .. })) if path == ".gossip"
    ));

    for malformed_from in [
        raw_node_session_value([0; 16], 1),
        raw_node_session_value([46; 16], 0),
        raw_node_session_value([46; 16], u64::from(u32::MAX) + 1),
        Value::Map(vec![
            (int(1u64), Value::Bytes(vec![46; 15])),
            (int(2u64), int(1u64)),
        ]),
    ] {
        let malformed = Value::Map(vec![
            (int(1u64), int(1i32)),
            (int(2u64), malformed_from),
            (int(3u64), int(7u64)),
            (int(4u64), Value::Null),
            (int(5u64), Value::Array(vec![])),
        ]);
        let error = decode_swim_payload(&value_to_cbor(&malformed)).unwrap_err();
        assert!(match error {
            SwimPayloadError::MalformedField { key: 2, .. } => true,
            SwimPayloadError::Data(hew_codec::DecodeError::Range { path, .. }) =>
                path == ".from.incarnation",
            _ => false,
        });
    }

    let malformed_target = Value::Map(vec![
        (int(1u64), int(1i32)),
        (int(2u64), node_session_value(node_session(45, 163))),
        (int(3u64), int(7u64)),
        (int(4u64), int(0u64)),
        (int(5u64), Value::Array(vec![])),
    ]);
    assert!(matches!(
        decode_swim_payload(&value_to_cbor(&malformed_target)),
        Err(SwimPayloadError::Data(hew_codec::DecodeError::Type { path, .. })) if path == ".target"
    ));

    // Oversized payload (byte cap).
    let oversized = vec![0u8; MAX_SWIM_PAYLOAD_BYTES + 1];
    assert!(matches!(
        decode_swim_payload(&oversized),
        Err(SwimPayloadError::PayloadTooLarge { .. })
    ));
}

#[test]
fn swim_payload_rejects_oversized_gossip_batch() {
    // Encode-side guard: too many entries.
    let oversized_count = MAX_SWIM_GOSSIP_ENTRIES + 1;
    let too_many = SwimControlPayload {
        msg_type: 1,
        from: node_session(47, 167),
        incarnation: 1,
        target: None,
        gossip: (0..oversized_count)
            .map(|i| SwimGossipEntry {
                member: node_session(
                    u8::try_from((i % 200) + 1).expect("bounded test seed"),
                    u32::try_from(i + 1).expect("bounded test session"),
                ),
                state: 0,
                incarnation: 1,
            })
            .collect(),
    };
    assert!(matches!(
        encode_swim_payload(&too_many),
        Err(SwimPayloadError::TooManyGossipEntries { .. })
    ));

    // Decode-side guard: a hand-built array exceeding the cap is rejected.
    let entries: Vec<(Value, Value)> = vec![
        (int(1u64), int(1i32)),
        (int(2u64), node_session_value(node_session(47, 167))),
        (int(3u64), int(1u64)),
        (int(4u64), Value::Null),
        (
            int(5u64),
            Value::Array(
                (0..oversized_count)
                    .map(|i| {
                        Value::Map(vec![
                            (
                                int(1u64),
                                node_session_value(node_session(
                                    u8::try_from((i % 200) + 1).expect("bounded test seed"),
                                    u32::try_from(i + 1).expect("bounded test session"),
                                )),
                            ),
                            (int(2u64), int(0i32)),
                            (int(3u64), int(1u64)),
                        ])
                    })
                    .collect(),
            ),
        ),
    ];
    let oversized_batch = Value::Map(entries);
    assert!(matches!(
        decode_swim_payload(&value_to_cbor(&oversized_batch)),
        Err(SwimPayloadError::TooManyGossipEntries { .. })
    ));
}

#[test]
fn swim_payload_truncated_cbor_returns_error() {
    let original = swim_payload(
        1,
        node_session(48, 173),
        vec![SwimGossipEntry {
            member: node_session(49, 179),
            state: 1,
            incarnation: 2,
        }],
    );
    let bytes = encode_swim_payload(&original).expect("payload should encode");
    for cut in 1..bytes.len() {
        assert!(
            decode_swim_payload(&bytes[..cut]).is_err(),
            "decoder returned Ok on a {cut}-byte truncation"
        );
    }
}

// ── Cross-node monitor control payloads ──────────────────────────────────────

#[test]
fn monitor_ctrl_kinds_are_distinct_and_stable() {
    // The wire kinds must be stable and distinct from the existing families so a
    // peer routes each frame to the right handler.
    assert_eq!(CTRL_MONITOR_REQ, 3);
    assert_eq!(CTRL_MONITOR_DOWN, 4);
    assert_eq!(CTRL_DEMONITOR, 5);
    assert_eq!(CTRL_MONITOR_SETUP_RESULT, 9);
    assert_eq!(CTRL_REGISTRY_GOSSIP, 1);
}

#[test]
fn monitor_req_payload_round_trips_with_cddl_shape() {
    let original = MonitorReqPayload {
        grant_id: 17,
        watcher: location(50, 55, 181),
        ref_id: 4242,
        target: location(51, 99, 191),
        setup_id: 8080,
    };
    let bytes = encode_monitor_req_payload(&original).expect("req should encode");
    let decoded = decode_monitor_req_payload(&bytes).expect("req should decode");
    assert_eq!(decoded, original);

    // CDDL shape: definite map keyed {1,2,3,4,5} with exact Location values.
    let value = decode_value(&bytes);
    let entries = map_entries(&value);
    assert_eq!(entries.len(), 5);
    assert_integer_keys_and_order(entries, &[1, 2, 3, 4, 5]);
    assert_location_value(find_field(entries, 1), original.watcher);
    assert_integer_value(find_field(entries, 2), 4242);
    assert_location_value(find_field(entries, 3), original.target);
    assert_integer_value(find_field(entries, 4), 8080);
    assert_integer_value(find_field(entries, 5), 17);
}

#[test]
fn monitor_down_payload_round_trips_with_cddl_shape() {
    // A crash reason (HewActorState::Crashed == 5) on the DOWN frame.
    let original = MonitorDownPayload {
        ref_id: 4242,
        target: location(51, 99, 191),
        reason: 5,
        end_reason: 2,
        crash_kind: 1,
        fault_code: None,
        close_fault: None,
    };
    let bytes = encode_monitor_down_payload(&original).expect("down should encode");
    assert_eq!(
        bytes,
        value_to_cbor(&Value::Map(vec![
            (int(1u64), int(4242u64)),
            (int(2u64), location_value(original.target)),
            (int(3u64), down_reason_value(5)),
            (int(4u64), int(1i32)),
            (int(5u64), int(2u8)),
            (int(6u64), Value::Null),
        ])),
        "preserve the existing monitor-DOWN CBOR bytes"
    );
    let decoded = decode_monitor_down_payload(&bytes).expect("down should decode");
    assert_eq!(decoded, original);

    let value = decode_value(&bytes);
    let entries = map_entries(&value);
    assert_eq!(entries.len(), 6);
    assert_integer_keys_and_order(entries, &[1, 2, 3, 4, 5, 6]);
    assert_integer_value(find_field(entries, 1), 4242);
    assert_location_value(find_field(entries, 2), original.target);
    let reason = map_entries(find_field(entries, 3));
    assert_eq!(reason.len(), 2);
    assert_integer_keys_and_order(reason, &[1, 2]);
    assert_integer_value(find_field(reason, 1), 1);
    assert_integer_value(find_field(reason, 2), 5);
    assert_integer_value(find_field(entries, 4), 1);
    assert_integer_value(find_field(entries, 5), 2);
    assert_eq!(find_field(entries, 6), &Value::Null);
}

#[test]
fn monitor_down_payload_rejects_malformed_location_and_reason_shapes() {
    let malformed_target = Value::Map(vec![
        (int(1u64), int(1u64)),
        (int(2u64), Value::Null),
        (int(3u64), down_reason_value(5)),
        (int(4u64), int(0i32)),
        (int(5u64), int(2u8)),
        (int(6u64), Value::Null),
    ]);
    assert!(matches!(
        decode_monitor_down_payload(&value_to_cbor(&malformed_target)),
        Err(MonitorPayloadError::Data(hew_codec::DecodeError::Type { path, .. })) if path == ".target"
    ));

    let untyped_reason = Value::Map(vec![
        (int(1u64), int(1u64)),
        (int(2u64), location_value(location(52, 101, 193))),
        (int(3u64), int(5i32)),
        (int(4u64), int(0i32)),
        (int(5u64), int(2u8)),
        (int(6u64), Value::Null),
    ]);
    assert!(matches!(
        decode_monitor_down_payload(&value_to_cbor(&untyped_reason)),
        Err(MonitorPayloadError::Data(hew_codec::DecodeError::Type { path, .. })) if path == ".reason"
    ));

    let unknown_reason_tag = Value::Map(vec![
        (int(1u64), int(1u64)),
        (int(2u64), location_value(location(52, 101, 193))),
        (
            int(3u64),
            Value::Map(vec![(int(1u64), int(99u8)), (int(2u64), int(5i32))]),
        ),
        (int(4u64), int(0i32)),
        (int(5u64), int(2u8)),
        (int(6u64), Value::Null),
    ]);
    assert!(matches!(
        decode_monitor_down_payload(&value_to_cbor(&unknown_reason_tag)),
        Err(MonitorPayloadError::MalformedField { key: 3, .. })
    ));
}

#[test]
fn monitor_and_link_down_preserve_cleanup_fault_separately() {
    for code in [i32::MIN, -1, 1, i32::MAX] {
        let original = MonitorDownPayload {
            ref_id: 42,
            target: location(52, 101, 193),
            reason: 6,
            end_reason: 0,
            crash_kind: 0,
            fault_code: None,
            close_fault: Some((code, "cleanup failed: café\0雪".to_owned())),
        };
        let bytes = encode_monitor_down_payload(&original).unwrap();
        assert_published_schema("monitor-down-payload", &bytes);
        assert_eq!(decode_monitor_down_payload(&bytes).unwrap(), original);
        assert_eq!(decode_link_down_payload(&bytes).unwrap(), original);
        assert_eq!(encode_link_down_payload(&original).unwrap(), bytes);
        let value = decode_value(&bytes);
        let fault = map_entries(find_field(map_entries(&value), 6));
        assert_integer_keys_and_order(fault, &[1, 2]);
        assert_integer_value(find_field(fault, 1), i128::from(code));
        assert_eq!(
            find_field(fault, 2),
            &Value::Text("cleanup failed: café\0雪".to_owned())
        );
    }
}

#[test]
fn monitor_down_rejects_incomplete_or_malformed_cleanup_faults() {
    let original = MonitorDownPayload {
        ref_id: 42,
        target: location(52, 101, 193),
        reason: 6,
        end_reason: 0,
        crash_kind: 0,
        fault_code: None,
        close_fault: None,
    };
    let bytes = encode_monitor_down_payload(&original).unwrap();
    let Value::Map(fields) = decode_value(&bytes) else {
        panic!("map")
    };
    let text = Value::Text("cleanup failed".to_owned());
    let malformed = [
        int(1u8),
        Value::Map(vec![]),
        Value::Map(vec![(int(1u8), int(1i32))]),
        Value::Map(vec![(int(2u8), text.clone())]),
        Value::Map(vec![(int(1u8), int(0i32)), (int(2u8), text.clone())]),
        Value::Map(vec![
            (int(1u8), int(i64::from(i32::MAX) + 1)),
            (int(2u8), text.clone()),
        ]),
        Value::Map(vec![
            (int(1u8), int(i64::from(i32::MIN) - 1)),
            (int(2u8), text.clone()),
        ]),
        Value::Map(vec![(int(1u8), text.clone()), (int(2u8), text.clone())]),
        Value::Map(vec![(int(1u8), int(1i32)), (int(2u8), Value::Null)]),
        Value::Map(vec![
            (int(1u8), int(1i32)),
            (int(2u8), text.clone()),
            (int(2u8), text.clone()),
        ]),
        Value::Map(vec![
            (int(1u8), int(1i32)),
            (int(2u8), text.clone()),
            (int(3u8), text),
        ]),
    ];
    for fault in malformed {
        let mut invalid = fields.clone();
        invalid[5].1 = fault;
        let bytes = value_to_cbor(&Value::Map(invalid));
        assert!(decode_monitor_down_payload(&bytes).is_err());
        assert!(decode_link_down_payload(&bytes).is_err());
    }
    let mut missing = fields.clone();
    missing.pop();
    let mut duplicate = fields.clone();
    duplicate.push(fields[5].clone());
    let mut unknown = fields;
    unknown.push((int(7u8), Value::Null));
    for invalid in [missing, duplicate, unknown] {
        assert!(decode_monitor_down_payload(&value_to_cbor(&Value::Map(invalid))).is_err());
    }
    let mut trailing = bytes;
    trailing.push(0xf6);
    assert!(decode_monitor_down_payload(&trailing).is_err());
    assert!(decode_link_down_payload(&trailing).is_err());
    let zero_code = MonitorDownPayload {
        close_fault: Some((0, String::new())),
        ..original.clone()
    };
    assert!(encode_monitor_down_payload(&zero_code).is_err());
    let oversized = MonitorDownPayload {
        close_fault: Some((1, "é".repeat(MAX_TERMINAL_FAULT_MESSAGE_BYTES / 2))),
        ..original
    };
    let boundary = encode_monitor_down_payload(&oversized).unwrap();
    assert_eq!(decode_monitor_down_payload(&boundary).unwrap(), oversized);
    let mut too_long = oversized;
    too_long.close_fault.as_mut().unwrap().1.push('x');
    assert!(encode_monitor_down_payload(&too_long).is_err());
    let Value::Map(mut fields) = decode_value(&boundary) else {
        panic!("map")
    };
    fields[5].1 = Value::Map(vec![
        (int(1u8), int(1i32)),
        (int(2u8), Value::Text(too_long.close_fault.unwrap().1)),
    ]);
    assert!(decode_monitor_down_payload(&value_to_cbor(&Value::Map(fields))).is_err());
}

#[test]
fn monitor_req_payload_codec_rejects_malformed_payloads() {
    // Unknown key beyond the required {1,2,3,4,5} set must be rejected.
    let unknown_key = Value::Map(vec![
        (int(1u64), location_value(location(53, 1, 197))),
        (int(2u64), int(2u64)),
        (int(3u64), location_value(location(54, 3, 199))),
        (int(4u64), int(4u64)),
        (int(6u64), int(6u64)),
        (int(5u64), int(17u64)),
    ]);
    assert!(matches!(
        decode_monitor_req_payload(&value_to_cbor(&unknown_key)),
        Err(MonitorPayloadError::Data(hew_codec::DecodeError::Invalid { path, .. })) if path.is_empty()
    ));

    // Missing required key 3 (target Location).
    let missing = Value::Map(vec![
        (int(1u64), location_value(location(53, 1, 197))),
        (int(2u64), int(2u64)),
        (int(4u64), int(4u64)),
        (int(5u64), int(17u64)),
    ]);
    assert!(matches!(
        decode_monitor_req_payload(&value_to_cbor(&missing)),
        Err(MonitorPayloadError::Data(hew_codec::DecodeError::Missing { path })) if path == ".target"
    ));

    // Wrong field type: watcher is text, not a Location map.
    let wrong_type = Value::Map(vec![
        (int(1u64), Value::Text("nope".to_owned())),
        (int(2u64), int(2u64)),
        (int(3u64), location_value(location(54, 3, 199))),
        (int(4u64), int(4u64)),
        (int(5u64), int(17u64)),
    ]);
    assert!(matches!(
        decode_monitor_req_payload(&value_to_cbor(&wrong_type)),
        Err(MonitorPayloadError::Data(hew_codec::DecodeError::Type { path, .. })) if path == ".watcher"
    ));

    // Invalid node IDs, actor slots, and durable sessions fail closed.
    for malformed_watcher in [
        raw_location_value([0; 16], 1, 1),
        raw_location_value([55; 16], 0, 1),
        raw_location_value([55; 16], 1, 0),
        raw_location_value([55; 16], 1, u64::from(u32::MAX) + 1),
        Value::Map(vec![
            (int(1u64), Value::Bytes(vec![55; 15])),
            (int(2u64), int(1u64)),
            (int(3u64), int(1u64)),
            (int(4u64), int(0u64)),
        ]),
    ] {
        let malformed = Value::Map(vec![
            (int(1u64), malformed_watcher),
            (int(2u64), int(2u64)),
            (int(3u64), location_value(location(54, 3, 199))),
            (int(4u64), int(4u64)),
            (int(5u64), int(17u64)),
        ]);
        let error = decode_monitor_req_payload(&value_to_cbor(&malformed)).unwrap_err();
        assert!(match error {
            MonitorPayloadError::MalformedField { key: 1, .. } => true,
            MonitorPayloadError::Data(hew_codec::DecodeError::Range { path, .. }) =>
                path == ".watcher.incarnation",
            _ => false,
        });
    }

    let malformed_target = Value::Map(vec![
        (int(1u64), location_value(location(53, 1, 197))),
        (int(2u64), int(2u64)),
        (int(3u64), Value::Null),
        (int(4u64), int(4u64)),
        (int(5u64), int(17u64)),
    ]);
    assert!(matches!(
        decode_monitor_req_payload(&value_to_cbor(&malformed_target)),
        Err(MonitorPayloadError::Data(hew_codec::DecodeError::Type { path, .. })) if path == ".target"
    ));
}

#[test]
fn monitor_payload_rejects_oversized_input() {
    // A payload larger than the cap is rejected before any allocation-heavy
    // decode (boundary-fail-closed): an attacker cannot force unbounded work.
    let oversized = vec![0u8; MAX_MONITOR_PAYLOAD_BYTES + 1];
    assert!(matches!(
        decode_monitor_req_payload(&oversized),
        Err(MonitorPayloadError::PayloadTooLarge { .. })
    ));
    let oversized = vec![0u8; MAX_TERMINAL_PAYLOAD_BYTES + 1];
    assert!(matches!(
        decode_monitor_down_payload(&oversized),
        Err(MonitorPayloadError::PayloadTooLarge { .. })
    ));
}

#[test]
fn monitor_payload_truncated_cbor_returns_error() {
    let req = MonitorReqPayload {
        grant_id: 0,
        watcher: location(56, 3, 211),
        ref_id: 7,
        target: location(57, 11, 223),
        setup_id: 9,
    };
    let bytes = encode_monitor_req_payload(&req).expect("req should encode");
    for cut in 1..bytes.len() {
        assert!(
            decode_monitor_req_payload(&bytes[..cut]).is_err(),
            "req decoder returned Ok on a {cut}-byte truncation"
        );
    }

    let down = MonitorDownPayload {
        ref_id: 7,
        target: req.target,
        reason: 6,
        end_reason: 0,
        crash_kind: 0,
        fault_code: None,
        close_fault: None,
    };
    let down_bytes = encode_monitor_down_payload(&down).expect("down should encode");
    for cut in 1..down_bytes.len() {
        assert!(
            decode_monitor_down_payload(&down_bytes[..cut]).is_err(),
            "down decoder returned Ok on a {cut}-byte truncation"
        );
    }
}

// ── Cross-node link control payloads ─────────────────────────────────────────

#[test]
fn link_ctrl_kinds_are_distinct_and_stable() {
    // The link kinds must be stable and distinct from the monitor / gossip / SWIM
    // families so a peer routes each frame to the right handler.
    assert_eq!(CTRL_LINK_REQ, 6);
    assert_eq!(CTRL_LINK_DOWN, 7);
    assert_eq!(CTRL_UNLINK, 8);
    assert_eq!(CTRL_LINK_SETUP_RESULT, 10);
    // Distinct from the monitor family (3/4/5) and the others.
    assert_ne!(CTRL_LINK_REQ, CTRL_MONITOR_REQ);
    assert_ne!(CTRL_LINK_DOWN, CTRL_MONITOR_DOWN);
    assert_ne!(CTRL_UNLINK, CTRL_DEMONITOR);
}

#[test]
fn setup_result_payload_round_trips_with_cddl_shape() {
    let original = SetupResultPayload {
        setup_id: 8083,
        ref_id: 4242,
        target: location(66, 99, 269),
        status: SETUP_STATUS_TARGET_GONE,
    };
    let bytes = encode_setup_result_payload(&original).expect("setup result should encode");
    let decoded = decode_setup_result_payload(&bytes).expect("setup result should decode");
    assert_eq!(decoded, original);

    let value = decode_value(&bytes);
    let entries = map_entries(&value);
    assert_eq!(entries.len(), 4);
    assert_integer_keys_and_order(entries, &[1, 2, 3, 4]);
    assert_integer_value(find_field(entries, 1), 8083);
    assert_integer_value(find_field(entries, 2), 4242);
    assert_location_value(find_field(entries, 3), original.target);
    assert_integer_value(find_field(entries, 4), i128::from(SETUP_STATUS_TARGET_GONE));
}

#[test]
fn link_req_payload_round_trips_with_cddl_shape() {
    // A crash-on-partition (policy_tag == 3) link request carrying both directions'
    // identity for the bidirectional reciprocation.
    let original = LinkReqPayload {
        grant_id: 17,
        reciprocal_ref: 0,
        linker: location(58, 55, 227),
        ref_id: 4242,
        target: location(59, 99, 229),
        policy_tag: 3,
        reciprocate: 1,
        setup_id: 8081,
    };
    let bytes = encode_link_req_payload(&original).expect("link req should encode");
    let decoded = decode_link_req_payload(&bytes).expect("link req should decode");
    assert_eq!(decoded, original);

    // CDDL shape: definite map keyed {1,2,3,4,5,6,7,8} with exact Locations.
    let value = decode_value(&bytes);
    let entries = map_entries(&value);
    assert_eq!(entries.len(), 8);
    assert_integer_keys_and_order(entries, &[1, 2, 3, 4, 5, 6, 7, 8]);
    assert_location_value(find_field(entries, 1), original.linker);
    assert_integer_value(find_field(entries, 2), 4242);
    assert_location_value(find_field(entries, 3), original.target);
    assert_integer_value(find_field(entries, 4), 3);
    assert_integer_value(find_field(entries, 5), 1);
    assert_integer_value(find_field(entries, 6), 8081);
    assert_integer_value(find_field(entries, 7), 17);
    assert_integer_value(find_field(entries, 8), 0);
}

#[test]
fn link_req_payload_codec_rejects_malformed_payloads() {
    // Unknown key beyond the {1..8} set: a fabricated link request with an extra
    // key must be rejected — a HIGHER-stakes bar than monitor because a forged
    // link can later crash a real actor.
    let unknown_key = Value::Map(vec![
        (int(1u64), location_value(location(60, 1, 233))),
        (int(2u64), int(2u64)),
        (int(3u64), location_value(location(61, 3, 239))),
        (int(4u64), int(3u64)),
        (int(5u64), int(1u64)),
        (int(6u64), int(9u64)),
        (int(9u64), int(10u64)),
        (int(7u64), int(17u64)),
        (int(8u64), int(0u64)),
    ]);
    assert!(matches!(
        decode_link_req_payload(&value_to_cbor(&unknown_key)),
        Err(MonitorPayloadError::Data(hew_codec::DecodeError::Invalid { path, .. })) if path.is_empty()
    ));

    // Missing required key 3 (target Location): the reverse-link half cannot be
    // established without it, so it fails closed rather than registering a
    // one-directional link.
    let missing = Value::Map(vec![
        (int(1u64), location_value(location(60, 1, 233))),
        (int(2u64), int(2u64)),
        (int(4u64), int(3u64)),
        (int(5u64), int(1u64)),
        (int(6u64), int(9u64)),
        (int(7u64), int(17u64)),
        (int(8u64), int(0u64)),
    ]);
    assert!(matches!(
        decode_link_req_payload(&value_to_cbor(&missing)),
        Err(MonitorPayloadError::Data(hew_codec::DecodeError::Missing { path })) if path == ".target"
    ));

    let malformed_linker = Value::Map(vec![
        (int(1u64), Value::Null),
        (int(2u64), int(2u64)),
        (int(3u64), location_value(location(61, 3, 239))),
        (int(4u64), int(3u64)),
        (int(5u64), int(1u64)),
        (int(6u64), int(9u64)),
        (int(7u64), int(17u64)),
        (int(8u64), int(0u64)),
    ]);
    assert!(matches!(
        decode_link_req_payload(&value_to_cbor(&malformed_linker)),
        Err(MonitorPayloadError::Data(hew_codec::DecodeError::Type { path, .. })) if path == ".linker"
    ));

    let malformed_target = Value::Map(vec![
        (int(1u64), location_value(location(60, 1, 233))),
        (int(2u64), int(2u64)),
        (int(3u64), raw_location_value([61; 16], 3, 0)),
        (int(4u64), int(3u64)),
        (int(5u64), int(1u64)),
        (int(6u64), int(9u64)),
        (int(7u64), int(17u64)),
        (int(8u64), int(0u64)),
    ]);
    assert!(matches!(
        decode_link_req_payload(&value_to_cbor(&malformed_target)),
        Err(MonitorPayloadError::MalformedField { key: 3, .. })
    ));

    // policy_tag out of u8 range fails closed rather than truncating.
    let oob_policy = Value::Map(vec![
        (int(1u64), location_value(location(60, 1, 233))),
        (int(2u64), int(2u64)),
        (int(3u64), location_value(location(61, 3, 239))),
        (int(4u64), int(9000u64)),
        (int(5u64), int(1u64)),
        (int(6u64), int(9u64)),
        (int(7u64), int(17u64)),
        (int(8u64), int(0u64)),
    ]);
    assert!(matches!(
        decode_link_req_payload(&value_to_cbor(&oob_policy)),
        Err(MonitorPayloadError::Data(hew_codec::DecodeError::Range { path, .. })) if path == ".policy_tag"
    ));

    let oob_reciprocate = Value::Map(vec![
        (int(1u64), location_value(location(60, 1, 233))),
        (int(2u64), int(2u64)),
        (int(3u64), location_value(location(61, 3, 239))),
        (int(4u64), int(3u64)),
        (int(5u64), int(9000u64)),
        (int(6u64), int(9u64)),
        (int(7u64), int(17u64)),
        (int(8u64), int(0u64)),
    ]);
    assert!(matches!(
        decode_link_req_payload(&value_to_cbor(&oob_reciprocate)),
        Err(MonitorPayloadError::Data(hew_codec::DecodeError::Range { path, .. })) if path == ".reciprocate"
    ));
}

#[test]
fn link_req_payload_rejects_out_of_range_policy_and_reciprocate_tags() {
    // In-u8-range but out-of-domain policy_tag (> 4) and reciprocate (> 1) must
    // fail closed on both decode and encode.
    for invalid_policy in [5u8, 6, 255] {
        let bad_policy = Value::Map(vec![
            (int(1u64), location_value(location(60, 1, 233))),
            (int(2u64), int(2u64)),
            (int(3u64), location_value(location(61, 3, 239))),
            (int(4u64), int(invalid_policy)),
            (int(5u64), int(1u64)),
            (int(6u64), int(9u64)),
            (int(7u64), int(17u64)),
            (int(8u64), int(0u64)),
        ]);
        assert!(matches!(
            decode_link_req_payload(&value_to_cbor(&bad_policy)),
            Err(MonitorPayloadError::MalformedField { key: 4, .. })
        ));
        assert!(matches!(
            encode_link_req_payload(&LinkReqPayload {
                grant_id: 17,
                reciprocal_ref: 0,
                linker: location(60, 1, 233),
                ref_id: 2,
                target: location(61, 3, 239),
                policy_tag: invalid_policy,
                reciprocate: 1,
                setup_id: 9,
            }),
            Err(MonitorPayloadError::MalformedField { key: 4, .. })
        ));
    }

    for invalid_reciprocate in [2u8, 3, 255] {
        let bad_reciprocate = Value::Map(vec![
            (int(1u64), location_value(location(60, 1, 233))),
            (int(2u64), int(2u64)),
            (int(3u64), location_value(location(61, 3, 239))),
            (int(4u64), int(3u64)),
            (int(5u64), int(invalid_reciprocate)),
            (int(6u64), int(9u64)),
            (int(7u64), int(17u64)),
            (int(8u64), int(0u64)),
        ]);
        assert!(matches!(
            decode_link_req_payload(&value_to_cbor(&bad_reciprocate)),
            Err(MonitorPayloadError::MalformedField { key: 5, .. })
        ));
        assert!(matches!(
            encode_link_req_payload(&LinkReqPayload {
                grant_id: 17,
                reciprocal_ref: 0,
                linker: location(60, 1, 233),
                ref_id: 2,
                target: location(61, 3, 239),
                policy_tag: 3,
                reciprocate: invalid_reciprocate,
                setup_id: 9,
            }),
            Err(MonitorPayloadError::MalformedField { key: 5, .. })
        ));
    }
}

#[test]
fn link_payload_rejects_oversized_input() {
    // A fabricated payload larger than the cap is rejected before any decode work.
    let oversized = vec![0u8; MAX_LINK_PAYLOAD_BYTES + 1];
    assert!(matches!(
        decode_link_req_payload(&oversized),
        Err(MonitorPayloadError::PayloadTooLarge { .. })
    ));
}

#[test]
fn link_req_payload_truncated_cbor_returns_error() {
    let req = LinkReqPayload {
        grant_id: 0,
        reciprocal_ref: 0,
        linker: location(62, 22, 241),
        ref_id: 7,
        target: location(63, 11, 251),
        policy_tag: 3,
        reciprocate: 1,
        setup_id: 10,
    };
    let bytes = encode_link_req_payload(&req).expect("link req should encode");
    for cut in 1..bytes.len() {
        assert!(
            decode_link_req_payload(&bytes[..cut]).is_err(),
            "link req decoder returned Ok on a {cut}-byte truncation"
        );
    }
}

fn fields_at<'a>(value: &'a mut Value, path: &[u64]) -> &'a mut Vec<(Value, Value)> {
    if let Value::Array(items) = value {
        let (index, tail) = path.split_first().expect("array path index");
        return fields_at(&mut items[usize::try_from(*index).unwrap()], tail);
    }
    let Value::Map(fields) = value else {
        panic!("control record map")
    };
    if let Some((key, tail)) = path.split_first() {
        let child = &mut fields
            .iter_mut()
            .find(|(field, _)| *field == int(*key))
            .unwrap()
            .1;
        fields_at(child, tail)
    } else {
        fields
    }
}

fn service_contract(name: &str) -> hew_codec::contract::Contract {
    use hew_codec::contract::{Contract, Shape, Signature};
    Contract::single(
        name,
        Signature {
            arguments: vec![],
            request: vec![],
            reply: "unit".into(),
            fails: false,
        },
        [("unit".into(), Shape::Unit)].into(),
    )
    .unwrap()
}

fn checked_control_values() -> (Value, Value) {
    use hew_runtime::envelope::{encode_service_offer_payload, ServiceOfferPayload};
    let offer = ServiceOfferPayload {
        request_id: 3,
        grant_id: 7,
        target: location(1, 8, 2),
        recipient: node_session(2, 4),
        contract: service_contract("tests.Service.read"),
    };
    let offer_value = decode_value(&encode_service_offer_payload(&offer).unwrap());
    let down = MonitorDownPayload {
        ref_id: 3,
        target: offer.target,
        reason: 5,
        crash_kind: 0,
        end_reason: 2,
        fault_code: None,
        close_fault: Some((-7, "cleanup diagnostic".into())),
    };
    let down_value = decode_value(&encode_monitor_down_payload(&down).unwrap());
    (offer_value, down_value)
}

#[test]
fn checked_controls_refuse_unknown_duplicate_and_missing_nested_fields() {
    use hew_runtime::envelope::decode_service_offer_payload;
    let (offer_value, down_value) = checked_control_values();
    // Every nested map must obey the same shared strict-reader policy.
    for (value, paths, monitor) in [
        (offer_value.clone(), vec![vec![], vec![2], vec![3]], false),
        (
            down_value.clone(),
            vec![vec![], vec![2], vec![3], vec![6]],
            true,
        ),
    ] {
        for path in paths {
            for mutation in 0..3 {
                let mut invalid = value.clone();
                let fields = fields_at(&mut invalid, &path);
                match mutation {
                    0 => fields.push((int(99u64), int(0u64))),
                    1 => fields.push(fields[0].clone()),
                    _ => {
                        fields.remove(0);
                    }
                }
                let bytes = value_to_cbor(&invalid);
                let refused = if monitor {
                    decode_monitor_down_payload(&bytes).is_err()
                } else {
                    decode_service_offer_payload(&bytes).is_err()
                };
                assert!(
                    refused,
                    "nested path {path:?}, mutation {mutation}, monitor {monitor}"
                );
            }
        }
    }
}

#[test]
fn checked_controls_refuse_invalid_integer_widths_and_identities() {
    use hew_runtime::envelope::decode_service_offer_payload;
    let (offer_value, down_value) = checked_control_values();
    for (value, path, key, invalid_value, monitor) in [
        (
            offer_value.clone(),
            vec![2],
            3,
            int(u64::from(u32::MAX) + 1),
            false,
        ),
        (
            offer_value.clone(),
            vec![3],
            2,
            int(u64::from(u32::MAX) + 1),
            false,
        ),
        (offer_value.clone(), vec![], 1, int(-1i64), false),
        (
            offer_value.clone(),
            vec![2],
            1,
            Value::Bytes(vec![1; 15]),
            false,
        ),
        (
            offer_value.clone(),
            vec![2],
            1,
            Value::Bytes(vec![0; 16]),
            false,
        ),
        (offer_value.clone(), vec![2], 4, int(2u32), false),
        (offer_value.clone(), vec![3], 2, int(0u32), false),
        (
            down_value.clone(),
            vec![3],
            2,
            int(i64::from(i32::MIN) - 1),
            true,
        ),
        (
            down_value.clone(),
            vec![6],
            1,
            int(i64::from(i32::MAX) + 1),
            true,
        ),
        (down_value.clone(), vec![], 5, int(256u32), true),
        (down_value, vec![], 4, Value::Float(1.5), true),
    ] {
        let mut invalid = value;
        fields_at(&mut invalid, &path)
            .iter_mut()
            .find(|(field, _)| *field == int(key))
            .unwrap()
            .1 = invalid_value;
        let bytes = value_to_cbor(&invalid);
        let refused = if monitor {
            decode_monitor_down_payload(&bytes).is_err()
        } else {
            decode_service_offer_payload(&bytes).is_err()
        };
        assert!(refused, "integer/identity boundary at {path:?}/{key}");
    }
}

#[test]
fn membership_controls_refuse_trailing_input() {
    let registry = registry_payload(REGISTRY_GOSSIP_OP_ADD, "worker", location(11, 42, 37));
    let swim = swim_payload(2, node_session(44, 157), vec![]);
    let mut registry_bytes = encode_registry_gossip_payload(&registry).unwrap();
    let mut swim_bytes = encode_swim_payload(&swim).unwrap();
    registry_bytes.push(0);
    swim_bytes.push(0);
    assert!(matches!(
        decode_registry_gossip_payload(&registry_bytes),
        Err(RegistryGossipPayloadError::Data(
            hew_codec::DecodeError::Syntax { .. }
        ))
    ));
    assert!(matches!(
        decode_swim_payload(&swim_bytes),
        Err(SwimPayloadError::Data(
            hew_codec::DecodeError::Syntax { .. }
        ))
    ));
}

fn membership_control_values() -> (Value, Value) {
    let registry = registry_payload(REGISTRY_GOSSIP_OP_ADD, "worker", location(11, 42, 37));
    let mut swim = swim_payload(
        3,
        node_session(44, 157),
        vec![SwimGossipEntry {
            member: node_session(45, 158),
            state: 2,
            incarnation: 19,
        }],
    );
    swim.target = Some(node_session(46, 159));
    (
        decode_value(&encode_registry_gossip_payload(&registry).unwrap()),
        decode_value(&encode_swim_payload(&swim).unwrap()),
    )
}

#[test]
fn membership_controls_refuse_nested_unknown_duplicate_and_missing_fields() {
    let (registry, swim) = membership_control_values();
    for (value, paths, is_swim) in [
        (registry, vec![vec![], vec![3]], false),
        (
            swim,
            vec![vec![], vec![2], vec![4], vec![5, 0], vec![5, 0, 1]],
            true,
        ),
    ] {
        for path in paths {
            for mutation in 0..3 {
                let mut invalid = value.clone();
                let fields = fields_at(&mut invalid, &path);
                match mutation {
                    0 => fields.push((int(99u64), int(0u64))),
                    1 => fields.push(fields[0].clone()),
                    _ => {
                        fields.remove(0);
                    }
                }
                let bytes = value_to_cbor(&invalid);
                let refused = if is_swim {
                    decode_swim_payload(&bytes).is_err()
                } else {
                    decode_registry_gossip_payload(&bytes).is_err()
                };
                assert!(
                    refused,
                    "nested path {path:?}, mutation {mutation}, swim {is_swim}"
                );
            }
        }
    }
}

#[test]
fn membership_controls_refuse_invalid_integer_widths_and_sessions() {
    let (_, swim) = membership_control_values();
    for (path, key, value) in [
        (vec![], 1, int(i64::from(i32::MIN) - 1)),
        (vec![], 3, int(-1i64)),
        (vec![2], 2, int(u64::from(u32::MAX) + 1)),
        (vec![4], 2, int(0u32)),
        (vec![5, 0], 2, int(i64::from(i32::MAX) + 1)),
        (vec![5, 0], 3, Value::Float(1.5)),
        (vec![5, 0, 1], 2, int(0u32)),
        (vec![5, 0, 1], 1, Value::Bytes(vec![0; 16])),
        (vec![5, 0, 1], 1, Value::Bytes(vec![1; 15])),
    ] {
        let mut invalid = swim.clone();
        fields_at(&mut invalid, &path)
            .iter_mut()
            .find(|(field, _)| *field == int(key))
            .unwrap()
            .1 = value;
        assert!(
            decode_swim_payload(&value_to_cbor(&invalid)).is_err(),
            "boundary at {path:?}/{key}"
        );
    }
}

#[test]
fn wire_frames_and_setup_controls_refuse_trailing_bytes() {
    let control_bytes = encode_control_frame(&minimal_control()).unwrap();
    let envelope_bytes = encode_envelope_frame(&minimal_envelope()).unwrap();
    let monitor_req_bytes = encode_monitor_req_payload(&MonitorReqPayload {
        grant_id: 17,
        watcher: location(50, 55, 181),
        ref_id: 4242,
        target: location(51, 99, 191),
        setup_id: 8080,
    })
    .unwrap();
    let link_req_bytes = encode_link_req_payload(&LinkReqPayload {
        grant_id: 17,
        reciprocal_ref: 0,
        linker: location(58, 55, 227),
        ref_id: 4242,
        target: location(59, 99, 229),
        policy_tag: 3,
        reciprocate: 1,
        setup_id: 8081,
    })
    .unwrap();
    let setup_result_bytes = encode_setup_result_payload(&SetupResultPayload {
        setup_id: 8083,
        ref_id: 4242,
        target: location(66, 99, 269),
        status: SETUP_STATUS_TARGET_GONE,
    })
    .unwrap();

    for suffix in [&[0x00u8][..], &[0xf6][..], &[0xa0][..], &[0x01, 0x02][..]] {
        let mut with_tail = control_bytes.clone();
        with_tail.extend_from_slice(suffix);
        assert!(matches!(
            decode_control_frame(&with_tail),
            Err(DecodeError::Data(hew_codec::DecodeError::Syntax { .. }))
        ));
        assert!(matches!(
            decode_wire_frame(&with_tail),
            Err(DecodeError::Data(hew_codec::DecodeError::Syntax { .. }))
        ));

        let mut with_tail = envelope_bytes.clone();
        with_tail.extend_from_slice(suffix);
        assert!(matches!(
            decode_envelope_frame(&with_tail),
            Err(DecodeError::Data(hew_codec::DecodeError::Syntax { .. }))
        ));
        assert!(matches!(
            decode_wire_frame(&with_tail),
            Err(DecodeError::Data(hew_codec::DecodeError::Syntax { .. }))
        ));

        let mut with_tail = monitor_req_bytes.clone();
        with_tail.extend_from_slice(suffix);
        assert!(matches!(
            decode_monitor_req_payload(&with_tail),
            Err(MonitorPayloadError::Data(
                hew_codec::DecodeError::Syntax { .. }
            ))
        ));

        let mut with_tail = link_req_bytes.clone();
        with_tail.extend_from_slice(suffix);
        assert!(matches!(
            decode_link_req_payload(&with_tail),
            Err(MonitorPayloadError::Data(
                hew_codec::DecodeError::Syntax { .. }
            ))
        ));

        let mut with_tail = setup_result_bytes.clone();
        with_tail.extend_from_slice(suffix);
        assert!(matches!(
            decode_setup_result_payload(&with_tail),
            Err(MonitorPayloadError::Data(
                hew_codec::DecodeError::Syntax { .. }
            ))
        ));
    }
}

#[test]
fn setup_result_payload_rejects_out_of_range_status_and_nested_mutations() {
    let valid = SetupResultPayload {
        setup_id: 8083,
        ref_id: 4242,
        target: location(66, 99, 269),
        status: SETUP_STATUS_TARGET_GONE,
    };
    let bytes = encode_setup_result_payload(&valid).unwrap();
    assert_published_schema("setup-result-payload", &bytes);
    let value = decode_value(&bytes);

    for invalid_status in [4u8, 5, 255] {
        let mut invalid = value.clone();
        fields_at(&mut invalid, &[])
            .iter_mut()
            .find(|(key, _)| *key == int(4u64))
            .unwrap()
            .1 = int(invalid_status);
        assert!(matches!(
            decode_setup_result_payload(&value_to_cbor(&invalid)),
            Err(MonitorPayloadError::MalformedField { key: 4, .. })
        ));
        assert!(matches!(
            encode_setup_result_payload(&SetupResultPayload {
                status: invalid_status,
                ..valid.clone()
            }),
            Err(MonitorPayloadError::MalformedField { key: 4, .. })
        ));
    }

    for path in [vec![], vec![3]] {
        for mutation in 0..3 {
            let mut invalid = value.clone();
            let fields = fields_at(&mut invalid, &path);
            match mutation {
                0 => fields.push((int(99u64), int(0u64))),
                1 => fields.push(fields[0].clone()),
                _ => {
                    fields.remove(0);
                }
            }
            assert!(
                decode_setup_result_payload(&value_to_cbor(&invalid)).is_err(),
                "setup_result nested path {path:?}, mutation {mutation}"
            );
        }
    }
}

#[test]
fn monitor_and_link_req_refuse_nested_unknown_duplicate_and_missing_fields() {
    let monitor = MonitorReqPayload {
        grant_id: 17,
        watcher: location(50, 55, 181),
        ref_id: 4242,
        target: location(51, 99, 191),
        setup_id: 8080,
    };
    let monitor_bytes = encode_monitor_req_payload(&monitor).unwrap();
    assert_published_schema("monitor-req-payload", &monitor_bytes);
    let monitor_value = decode_value(&monitor_bytes);

    let link = LinkReqPayload {
        grant_id: 17,
        reciprocal_ref: 0,
        linker: location(58, 55, 227),
        ref_id: 4242,
        target: location(59, 99, 229),
        policy_tag: 3,
        reciprocate: 1,
        setup_id: 8081,
    };
    let link_bytes = encode_link_req_payload(&link).unwrap();
    assert_published_schema("link-req-payload", &link_bytes);
    let link_value = decode_value(&link_bytes);

    for (value, paths, is_link) in [
        (monitor_value, vec![vec![], vec![1], vec![3]], false),
        (link_value, vec![vec![], vec![1], vec![3]], true),
    ] {
        for path in paths {
            for mutation in 0..3 {
                let mut invalid = value.clone();
                let fields = fields_at(&mut invalid, &path);
                match mutation {
                    0 => fields.push((int(99u64), int(0u64))),
                    1 => fields.push(fields[0].clone()),
                    _ => {
                        fields.remove(0);
                    }
                }
                let bytes = value_to_cbor(&invalid);
                let refused = if is_link {
                    decode_link_req_payload(&bytes).is_err()
                } else {
                    decode_monitor_req_payload(&bytes).is_err()
                };
                assert!(
                    refused,
                    "nested path {path:?}, mutation {mutation}, link {is_link}"
                );
            }
        }
    }
}

#[test]
fn maximum_service_contract_fits_the_complete_offer() {
    use hew_codec::contract::MAX_BYTES;
    use hew_runtime::envelope::{
        decode_service_offer_payload, encode_service_offer_payload, ServiceOfferPayload,
        MAX_SERVICE_OFFER_BYTES,
    };
    let mut contract = service_contract("tests.Service.read");
    // An opaque generic argument pads the descriptor to its exact binary limit.
    let arguments = |contract: &mut hew_codec::contract::Contract, size| {
        contract.operations.values_mut().next().unwrap().arguments = vec!["A".repeat(size)];
    };
    arguments(&mut contract, 512);
    let padding = MAX_BYTES - contract.encode().unwrap().len() + 512;
    arguments(&mut contract, padding + 1);
    assert!(contract.encode().is_err());
    arguments(&mut contract, padding);
    assert_eq!(contract.encode().unwrap().len(), MAX_BYTES);
    let offer = ServiceOfferPayload {
        request_id: u64::MAX,
        grant_id: u64::MAX,
        target: location(1, u64::MAX, u32::MAX),
        recipient: node_session(2, u32::MAX),
        contract,
    };
    let bytes = encode_service_offer_payload(&offer).unwrap();
    assert!(bytes.len() <= MAX_SERVICE_OFFER_BYTES);
    assert_eq!(decode_service_offer_payload(&bytes).unwrap(), offer);
}

#[test]
fn incoming_context_round_trip() {
    let Value::Map(mut fields) = decode_value(&to_cbor(&minimal_envelope())) else {
        unreachable!()
    };
    fields.retain(|(key, _)| key != &int(9) && key != &int(10));
    fields.push((
        int(9),
        Value::Array(vec![
            Value::Array(vec![int(1), int(77), Value::Bytes(vec![4])]),
            Value::Array(vec![int(2), int(77), Value::Bytes(vec![8])]),
        ]),
    ));
    fields.push((
        int(10),
        Value::Array(vec![int(9), int(13), int(17), int(3), int(0)]),
    ));
    let bytes = to_cbor(&Value::Map(fields));
    let frame = decode_envelope_frame(&bytes).expect("metadata and trace on a service request");
    cddl_envelope_shape(&frame);
    assert_eq!(to_cbor(&frame), bytes);
    assert_eq!(
        decode_value(&encode_envelope_frame(&frame).unwrap()),
        decode_value(&bytes)
    );
}

#[test]
fn incoming_context_requires_canonical_values_and_a_service_request() {
    let entry = |key, bytes| Value::Array(vec![int(key), int(77), Value::Bytes(bytes)]);
    let trace = |hi, span| Value::Array(vec![int(hi), int(0), int(span), int(0), int(1)]);
    let invalid = |frame: EnvelopeFrame, metadata: Vec<Value>, trace: Value| {
        let Value::Map(mut fields) = decode_value(&to_cbor(&frame)) else {
            unreachable!()
        };
        for (key, value) in &mut fields {
            if *key == int(9) {
                *value = Value::Array(metadata.clone());
            }
            if *key == int(10) {
                *value = trace.clone();
            }
        }
        let bytes = to_cbor(&Value::Map(fields));
        assert!(decode_envelope_frame(&bytes).is_err());
        assert!(decode_wire_frame(&bytes).is_err());
        assert!(ciborium::de::from_reader::<EnvelopeFrame, _>(&*bytes).is_err());
    };
    for metadata in [
        vec![entry(1, vec![1]), entry(1, vec![2])],
        vec![entry(2, vec![1]), entry(1, vec![2])],
        vec![entry(1, vec![0xff])],
        vec![entry(1, vec![0, 0])],
        vec![entry(1, vec![0; (1 << 20) + 1])],
        (0..257).map(|i| entry(i, vec![0])).collect(),
    ] {
        invalid(minimal_envelope(), metadata, trace(1, 2));
    }
    invalid(minimal_envelope(), vec![], trace(0, 2));
    invalid(minimal_envelope(), vec![], trace(1, 0));
    let reply = envelope_frame(None, None, EnvelopeMessage::Reply, vec![]);
    invalid(reply.clone(), vec![entry(1, vec![7])], Value::Null);
    invalid(reply, vec![], trace(1, 2));
}
