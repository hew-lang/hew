//! The generated Rust and ordinary native Hew walks share format machinery.
use crate::support;

#[path = "../../../../runtime/hew-runtime/src/node_protocol_generated.rs"]
mod protocol;

use hew_codec::Format;
use protocol::{
    CleanupFault, ClusterEnrollment, ClusterMember, DownReason, LookupRelease, LookupRequest,
    LookupResult, MonitorDown, MonitorDownWithFault, NodeHandshake, RegionalClusterMember,
    RegistryGossip, RelayChunk, RelayClose, RelayOpen, ServiceOffer, ServiceRetract, SwimControl,
    SwimGossip, WireLocation, WireSession,
};

fn offer() -> ServiceOffer {
    ServiceOffer {
        grant_id: 7,
        target: WireLocation {
            node: b"0123456789abcdef".to_vec(),
            target_id: 4_294_967_297,
            incarnation: 4,
            target_kind: 1,
        },
        recipient: WireSession {
            node: b"fedcba9876543210".to_vec(),
            incarnation: 2,
        },
        contract: b"portable contract".to_vec(),
        request_id: 3,
    }
}

fn down() -> MonitorDown {
    MonitorDown {
        ref_id: 19,
        target: offer().target,
        reason: DownReason { tag: 1, code: 5 },
        crash_kind: 2,
        end_reason: 2,
        close_fault: Some(CleanupFault {
            code: -7,
            message: "cleanup café".into(),
        }),
    }
}

fn down_with_fault() -> MonitorDownWithFault {
    MonitorDownWithFault {
        down: down(),
        fault_code: Some(201),
    }
}

fn registry() -> RegistryGossip {
    RegistryGossip {
        op: 5,
        name: "worker café".into(),
        location: offer().target,
    }
}

fn swim() -> SwimControl {
    SwimControl {
        msg_type: 3,
        from: offer().recipient,
        incarnation: 4_294_967_297,
        target: Some(WireSession {
            node: b"0123456789abcdef".to_vec(),
            incarnation: 4,
        }),
        gossip: vec![SwimGossip {
            member: offer().recipient,
            state: 2,
            incarnation: 19,
        }],
    }
}

fn member() -> ClusterMember {
    ClusterMember {
        signer: b"0123456789abcdef0123456789abcdef".to_vec(),
    }
}

fn enrollment() -> ClusterEnrollment {
    ClusterEnrollment {
        authority: b"authority".to_vec(),
        member: member().encode(Format::Cbor),
        signature: b"signature".to_vec(),
    }
}

fn handshake() -> NodeHandshake {
    NodeHandshake {
        protocol_version: u16::MAX,
        schema_hash: u32::MAX,
        feature_flags: 3,
        node: b"0123456789abcdef".to_vec(),
        incarnation: 4,
        signer: member().signer,
        enrollment: enrollment().encode(Format::Cbor),
        proof: b"proof".to_vec(),
    }
}

fn relay_open() -> RelayOpen {
    RelayOpen {
        circuit: 17,
        origin: offer().recipient,
        target: WireSession {
            node: b"0123456789abcdef".to_vec(),
            incarnation: 4,
        },
    }
}

fn relay_chunk() -> RelayChunk {
    RelayChunk {
        circuit: 17,
        offset: 4,
        body: b"relay bytes".to_vec(),
    }
}
#[test]
fn service_retract_round_trips_in_both_formats() {
    let retract = ServiceRetract {
        grant_id: 7,
        target: offer().target,
    };
    for format in [Format::Cbor, Format::Msgpack] {
        assert_eq!(
            ServiceRetract::decode(format, &retract.encode(format)).unwrap(),
            retract
        );
    }
}

fn relay_close() -> RelayClose {
    RelayClose { circuit: 17 }
}

fn lookup_request() -> LookupRequest {
    LookupRequest {
        request_id: 3,
        name: registry().name,
        contract: offer().contract,
    }
}

fn lookup_result() -> LookupResult {
    LookupResult {
        request_id: 3,
        status: 0,
        grant: offer().encode(Format::Cbor),
    }
}

fn lookup_release() -> LookupRelease {
    LookupRelease { request_id: 3 }
}

fn regional_member() -> RegionalClusterMember {
    RegionalClusterMember {
        signer: member().signer,
        region: "eu".into(),
    }
}

fn write_admission_values(dir: &std::path::Path, format: Format, extension: &str) {
    for (name, bytes) in [
        ("regional-member", regional_member().encode(format)),
        ("lookup-request", lookup_request().encode(format)),
        ("lookup-result", lookup_result().encode(format)),
        ("lookup-release", lookup_release().encode(format)),
        ("member", member().encode(format)),
        ("enrollment", enrollment().encode(format)),
        ("handshake", handshake().encode(format)),
        ("relay-open", relay_open().encode(format)),
        ("relay-chunk", relay_chunk().encode(format)),
        ("relay-close", relay_close().encode(format)),
    ] {
        std::fs::write(dir.join(format!("rust-{name}.{extension}")), bytes).unwrap();
    }
}

fn check_admission_values(dir: &std::path::Path, format: Format, extension: &str) {
    let regional_member_bytes =
        std::fs::read(dir.join(format!("hew-regional-member.{extension}"))).unwrap();
    assert_eq!(
        RegionalClusterMember::decode(format, &regional_member_bytes).unwrap(),
        regional_member()
    );
    assert_eq!(regional_member_bytes, regional_member().encode(format));
    let lookup_request_bytes =
        std::fs::read(dir.join(format!("hew-lookup-request.{extension}"))).unwrap();
    assert_eq!(
        LookupRequest::decode(format, &lookup_request_bytes).unwrap(),
        lookup_request()
    );
    assert_eq!(lookup_request_bytes, lookup_request().encode(format));
    let lookup_result_bytes =
        std::fs::read(dir.join(format!("hew-lookup-result.{extension}"))).unwrap();
    assert_eq!(
        LookupResult::decode(format, &lookup_result_bytes).unwrap(),
        lookup_result()
    );
    assert_eq!(lookup_result_bytes, lookup_result().encode(format));
    let lookup_release_bytes =
        std::fs::read(dir.join(format!("hew-lookup-release.{extension}"))).unwrap();
    assert_eq!(
        LookupRelease::decode(format, &lookup_release_bytes).unwrap(),
        lookup_release()
    );
    assert_eq!(lookup_release_bytes, lookup_release().encode(format));
    let member_bytes = std::fs::read(dir.join(format!("hew-member.{extension}"))).unwrap();
    let enrollment_bytes = std::fs::read(dir.join(format!("hew-enrollment.{extension}"))).unwrap();
    let handshake_bytes = std::fs::read(dir.join(format!("hew-handshake.{extension}"))).unwrap();
    assert_eq!(
        ClusterMember::decode(format, &member_bytes).unwrap(),
        member()
    );
    assert_eq!(
        ClusterEnrollment::decode(format, &enrollment_bytes).unwrap(),
        enrollment()
    );
    assert_eq!(
        NodeHandshake::decode(format, &handshake_bytes).unwrap(),
        handshake()
    );
    assert_eq!(member_bytes, member().encode(format));
    assert_eq!(enrollment_bytes, enrollment().encode(format));
    assert_eq!(handshake_bytes, handshake().encode(format));
    let open = std::fs::read(dir.join(format!("hew-relay-open.{extension}"))).unwrap();
    let chunk = std::fs::read(dir.join(format!("hew-relay-chunk.{extension}"))).unwrap();
    let close = std::fs::read(dir.join(format!("hew-relay-close.{extension}"))).unwrap();
    assert_eq!(RelayOpen::decode(format, &open).unwrap(), relay_open());
    assert_eq!(RelayChunk::decode(format, &chunk).unwrap(), relay_chunk());
    assert_eq!(RelayClose::decode(format, &close).unwrap(), relay_close());
    assert_eq!(open, relay_open().encode(format));
    assert_eq!(chunk, relay_chunk().encode(format));
    assert_eq!(close, relay_close().encode(format));
}

#[test]
fn checked_node_values_cross_native_hew_and_rust_in_both_formats() {
    support::require_codegen();
    let dir = support::tempdir();
    let root = support::repo_root();
    for name in ["node_controls.hew", "codec_probe.hew"] {
        std::fs::copy(
            root.join("runtime/hew-runtime/protocol").join(name),
            dir.path().join(name),
        )
        .unwrap();
    }
    for (format, extension) in [(Format::Cbor, "cbor"), (Format::Msgpack, "msgpack")] {
        write_admission_values(dir.path(), format, extension);
        std::fs::write(
            dir.path().join(format!("rust-registry.{extension}")),
            registry().encode(format),
        )
        .unwrap();
        std::fs::write(
            dir.path().join(format!("rust-swim.{extension}")),
            swim().encode(format),
        )
        .unwrap();
        std::fs::write(
            dir.path().join(format!("rust-offer.{extension}")),
            offer().encode(format),
        )
        .unwrap();
        std::fs::write(
            dir.path().join(format!("rust-down.{extension}")),
            down().encode(format),
        )
        .unwrap();
        std::fs::write(
            dir.path().join(format!("rust-down-with-fault.{extension}")),
            down_with_fault().encode(format),
        )
        .unwrap();
    }
    let binary = hew_testutil::compiled_binary_path(dir.path(), "codec_probe");
    let mut compile = std::process::Command::new(support::hew_binary());
    compile
        .args(["build", "-o"])
        .arg(&binary)
        .arg(dir.path().join("codec_probe.hew"))
        .current_dir(dir.path());
    let output = support::run_bounded_command(compile, "compile checked node codec probe");
    support::assert_success(&output, "compile checked node codec probe");
    let mut run = std::process::Command::new(binary);
    run.current_dir(dir.path());
    let output = support::run_bounded_command(run, "run checked node codec probe");
    support::assert_success(&output, "run checked node codec probe");
    for (format, extension) in [(Format::Cbor, "cbor"), (Format::Msgpack, "msgpack")] {
        check_admission_values(dir.path(), format, extension);
        let registry_bytes =
            std::fs::read(dir.path().join(format!("hew-registry.{extension}"))).unwrap();
        let swim_bytes = std::fs::read(dir.path().join(format!("hew-swim.{extension}"))).unwrap();
        assert_eq!(
            RegistryGossip::decode(format, &registry_bytes).unwrap(),
            registry()
        );
        assert_eq!(SwimControl::decode(format, &swim_bytes).unwrap(), swim());
        assert_eq!(
            registry_bytes,
            registry().encode(format),
            "same accepted registry bytes"
        );
        assert_eq!(
            swim_bytes,
            swim().encode(format),
            "same accepted SWIM bytes"
        );
        let offer_bytes = std::fs::read(dir.path().join(format!("hew-offer.{extension}"))).unwrap();
        let down_bytes = std::fs::read(dir.path().join(format!("hew-down.{extension}"))).unwrap();
        assert_eq!(ServiceOffer::decode(format, &offer_bytes).unwrap(), offer());
        assert_eq!(MonitorDown::decode(format, &down_bytes).unwrap(), down());
        assert_eq!(offer_bytes, offer().encode(format), "same accepted bytes");
        assert_eq!(down_bytes, down().encode(format), "same accepted bytes");
        let with_fault =
            std::fs::read(dir.path().join(format!("hew-down-with-fault.{extension}"))).unwrap();
        assert_eq!(
            MonitorDownWithFault::decode(format, &with_fault).unwrap(),
            down_with_fault()
        );
        assert_eq!(with_fault, down_with_fault().encode(format));
    }
}
