//! Reply routing table and remote call operation tests.

use super::inbound::{connect_started_nodes, SimulatedNodeClock};
use super::*;

#[test]
fn probes_that_overtake_their_ask_follow_its_publication_once() {
    use crate::actor_native::wait_graph::remote::Escape;
    use crate::envelope::{decode_wire_frame, EnvelopeMessage, WaitProbe, WireFrame};

    let table = ReplyRoutingTable::new();
    let (id, pending) = table.register(ConnectionKey::new(ptr::null(), 17));
    let target = test_location(741, 99);
    let route = remote_call::WireEscape::new(&pending, target, 5);
    let own = WaitProbe { probe: 13, hops: 0 };
    let forwarded = WaitProbe { probe: 21, hops: 1 };

    // Neither the initiating probe nor a forwarded one can reach a reader
    // before the request that gives the reader its routing entry.
    route.forward(own);
    route.forward(forwarded);
    route.forward(own);
    let mut delivered = Vec::new();
    route.request_sent(|bytes| {
        let WireFrame::Envelope(frame) = decode_wire_frame(&bytes).unwrap() else {
            panic!("expected a probe envelope");
        };
        assert_eq!(frame.request_id, id);
        assert_eq!(frame.target, Some(target));
        delivered.push(frame.message);
        true
    });
    assert_eq!(
        delivered,
        [
            EnvelopeMessage::WaitProbe(own),
            EnvelopeMessage::WaitProbe(forwarded)
        ]
    );
    route.request_sent(|_| panic!("a probe was replayed"));
}

// ── Reply routing table unit tests ─────────────────────────────────

#[test]
fn remote_ask_without_active_node_returns_null_for_nonvoid_reply() {
    let _guard = crate::runtime_test_guard();

    let saved_current_node = with_current_node(|current| {
        let saved = *current;
        *current = 0;
        saved
    });
    let _reset_current_node = ResetCurrentNode(saved_current_node);

    let local_node_id = crate::pid::hew_pid_local_node();
    let remote_node_id = if local_node_id == u16::MAX {
        u16::MAX - 1
    } else {
        local_node_id + 1
    };
    assert_ne!(remote_node_id, 0);
    assert_ne!(remote_node_id, local_node_id);

    let target = (test_location(remote_node_id, 1), 1);
    // SAFETY: null data with size 0 is valid; the remote path should fail
    // immediately because no active node is installed.
    let (_, status) = unsafe {
        ask_for_test(
            target,
            test_dispatch(),
            7,
            ptr::null_mut(),
            0,
            NO_ASK_DEADLINE_MS,
            std::mem::size_of::<u64>(),
        )
    };

    assert_ne!(status, AskError::None as i32);
    assert_eq!(
        status,
        AskError::NodeNotRunning as i32,
        "ask with no active node should report NodeNotRunning"
    );
}

/// A connection-dropped failure (via `fail_connection`) must report `ConnectionDropped`.
#[test]
fn reply_table_fail_connection_sets_connection_dropped_status() {
    let _guard = crate::runtime_test_guard();

    let key = ConnectionKey {
        conn_mgr: 77,
        conn_id: 11,
    };
    let (id, pending) = reply_table().register(key);

    // Simulate a connection drop.
    reply_table().fail_connection(key);

    let guard = pending
        .outcome
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    let outcome = guard
        .as_ref()
        .expect("outcome should be set after fail_connection");
    assert_eq!(
        outcome.status,
        ReplyStatus::Failed,
        "fail_connection must set Failed status"
    );
    drop(guard);

    // Verify the entry was removed from the pending table.
    let table = reply_table();
    let map = table
        .pending
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    assert!(
        !map.contains_key(&id),
        "fail_connection must remove the entry"
    );
}

/// `fail_connection_with_reason` resolves matching pending asks with the
/// supplied cause (`Partition` for the SWIM-DEAD fan-out) and removes the
/// entry, distinct from the default `ConnectionDropped`.
#[test]
fn reply_table_fail_connection_with_partition_sets_partition_status() {
    let _guard = crate::runtime_test_guard();

    let key = ConnectionKey {
        conn_mgr: 88,
        conn_id: 12,
    };
    let (id, pending) = reply_table().register(key);

    reply_table().fail_connection_with_reason(key, AskError::Partition);

    let guard = pending
        .outcome
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    let outcome = guard
        .as_ref()
        .expect("outcome should be set after partition fan-out");
    assert_eq!(outcome.status, ReplyStatus::Failed);
    assert_eq!(
        outcome.ask_error,
        AskError::Partition,
        "SWIM-DEAD fan-out must carry the Partition cause, not ConnectionDropped"
    );
    drop(guard);

    let table = reply_table();
    let map = table
        .pending
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    assert!(
        !map.contains_key(&id),
        "partition fan-out must remove the entry"
    );
}

#[test]
fn reply_table_fail_all_wakes_all_pending() {
    let _guard = crate::runtime_test_guard();

    let key_a = ConnectionKey {
        conn_mgr: 55,
        conn_id: 1,
    };
    let key_b = ConnectionKey {
        conn_mgr: 55,
        conn_id: 2,
    };
    let (id_a, pending_a) = reply_table().register(key_a);
    let (id_b, pending_b) = reply_table().register(key_b);

    ReplyRoutingTable::fail_taken(reply_table().take_for_manager(ptr::without_provenance(55)));

    for (id, pending) in [(id_a, &pending_a), (id_b, &pending_b)] {
        let guard = pending
            .outcome
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let outcome = guard
            .as_ref()
            .unwrap_or_else(|| panic!("entry {id} not woken"));
        assert_eq!(outcome.status, ReplyStatus::Failed);
    }
    let table = reply_table();
    let map = table
        .pending
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    assert!(!map.contains_key(&id_a));
    assert!(!map.contains_key(&id_b));
}

#[test]
fn reply_table_register_and_complete() {
    let table = ReplyRoutingTable::new();
    let key = ConnectionKey {
        conn_mgr: 1,
        conn_id: 7,
    };
    let (id, pending) = table.register(key);
    assert!(id > 0);
    assert_eq!(pending.connection, key);

    // Complete the pending reply.
    let payload = vec![1, 2, 3, 4];
    assert!(table.complete(id, payload.clone()));

    // The condvar should be signalled and data deposited.
    let guard = pending
        .outcome
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    let outcome = guard.as_ref().expect("reply outcome should be set");
    assert_eq!(outcome.status, ReplyStatus::Success);
    assert_eq!(outcome.data, payload);
}

#[test]
fn remote_call_reply_wakes_and_takes_the_void_reply() {
    let _guard = crate::runtime_test_guard();
    let key = ConnectionKey {
        conn_mgr: 101,
        conn_id: 21,
    };
    let (id, readiness, call) = remote_call_for_test(key);
    // SAFETY: `call` is live and exclusively driven here.
    unsafe {
        assert_eq!(hew_remote_call_poll(call), -1, "no reply yet");
        assert!(!readiness.take_ready());
        assert!(reply_table().complete(id, Vec::new()));
        assert!(readiness.take_ready(), "the reply wakes the caller");
        assert_eq!(hew_remote_call_poll(call), 0);
        assert_eq!(
            hew_remote_call_take(call, ptr::null_mut()),
            AskError::None as i32
        );
        hew_remote_call_free(call);
    }
}

#[test]
fn remote_call_failure_edges_take_their_typed_error() {
    let _guard = crate::runtime_test_guard();
    for (conn_id, fail, expected) in [
        (
            22,
            (|id, _key| {
                reply_table().fail(id, AskError::Partition);
            }) as fn(u64, ConnectionKey),
            AskError::Partition,
        ),
        (
            23,
            |_id, key| reply_table().fail_connection(key),
            AskError::ConnectionDropped,
        ),
    ] {
        let key = ConnectionKey {
            conn_mgr: 102,
            conn_id,
        };
        let (id, readiness, call) = remote_call_for_test(key);
        fail(id, key);
        assert!(readiness.take_ready(), "a failure edge wakes the caller");
        // SAFETY: `call` is live and exclusively driven here.
        unsafe {
            assert_eq!(hew_remote_call_poll(call), 0);
            assert_eq!(hew_remote_call_take(call, ptr::null_mut()), expected as i32);
            hew_remote_call_free(call);
        }
    }
}

#[test]
fn remote_call_free_withdraws_its_registration() {
    let _guard = crate::runtime_test_guard();
    let key = ConnectionKey {
        conn_mgr: 104,
        conn_id: 24,
    };
    let (id, readiness, call) = remote_call_for_test(key);
    // SAFETY: the test owns the live call and releases it once.
    unsafe { hew_remote_call_free(call) };
    // The entry is gone: a late reply finds nothing to complete.
    assert!(!reply_table().complete(id, Vec::new()));
    assert!(!readiness.take_ready(), "a released call is never woken");
}

#[test]
fn remote_call_deadline_withdraws_and_takes_timeout() {
    let _guard = crate::runtime_test_guard();
    let key = ConnectionKey {
        conn_mgr: 105,
        conn_id: 25,
    };
    let (id, _readiness, call) = remote_call_for_test(key);
    // SAFETY: `call` is live; replace its deadline with one already due.
    unsafe {
        (*call).deadline = crate::request_deadline::RequestDeadline::from_raw(0);
        assert_eq!(
            hew_remote_call_poll(call),
            0,
            "an expired deadline is ready"
        );
        assert!(
            !reply_table().complete(id, Vec::new()),
            "the deadline withdrew the registration"
        );
        assert_eq!(
            hew_remote_call_take(call, ptr::null_mut()),
            AskError::Timeout as i32
        );
        hew_remote_call_free(call);
    }
}

/// A reply that arrives on a DIFFERENT `(conn_mgr, conn_id)`
/// than the ask was issued on must not resolve it — a peer cannot complete
/// (or reject) another peer's ask. The pending entry survives the mismatched
/// attempt and is resolvable only by the originating connection.
#[test]
fn reply_completion_requires_the_originating_connection() {
    let _guard = crate::runtime_test_guard();
    let origin = ConnectionKey::new(std::ptr::without_provenance(0x5010), 21);
    let (id, pending) = reply_table().register_with_waker(origin, None, PendingReplyKind::Ask(17));

    // Same request id, wrong manager → rejected, ask stays pending.
    assert!(
        !complete_remote_reply(std::ptr::without_provenance(0x9999), 21, 0, id, &[1, 2, 3]),
        "a reply on a different conn_mgr must not complete the ask"
    );
    // Same manager, wrong conn_id → rejected, ask stays pending.
    assert!(
        !complete_remote_reply(std::ptr::without_provenance(0x5010), 99, 0, id, &[1, 2, 3]),
        "a reply on a different conn_id must not complete the ask"
    );
    // A rejection reply on the wrong connection is likewise rejected.
    assert!(
        !fail_remote_reply(std::ptr::without_provenance(0x9999), 21, 0, id, &[]),
        "a rejection on a different connection must not fail the ask"
    );
    assert!(
        pending.outcome.lock().unwrap().is_none(),
        "the ask must remain unresolved after mismatched attempts"
    );

    assert!(!complete_remote_reply(
        std::ptr::without_provenance(0x5010),
        21,
        18,
        id,
        &[9, 9]
    ));
    assert!(!fail_remote_reply(
        std::ptr::without_provenance(0x5010),
        21,
        18,
        id,
        &[AskError::Timeout as u8]
    ));
    // The originating connection publication resolves it.
    assert!(
        complete_remote_reply(std::ptr::without_provenance(0x5010), 21, 17, id, &[9, 9]),
        "the originating connection must complete the ask"
    );
    let guard = pending.outcome.lock().unwrap();
    let outcome = guard
        .as_ref()
        .expect("outcome set by originating connection");
    assert_eq!(outcome.status, ReplyStatus::Success);
    assert_eq!(outcome.data, vec![9, 9]);
}

#[test]
fn setup_completion_requires_the_originating_publication_token() {
    let table = ReplyRoutingTable::new();
    let connection = ConnectionKey::new(std::ptr::without_provenance(0x5050), 25);
    let (setup_id, pending) = table.register_setup(connection, RemoteSetupKind::Link, 41);

    assert!(
        !table.complete_setup_from_connection(
            setup_id,
            connection,
            RemoteSetupKind::Link,
            42,
            vec![1],
        ),
        "a successor reusing the connection slot must not complete setup"
    );
    assert!(pending.outcome.lock_or_recover().is_none());

    assert!(table.complete_setup_from_connection(
        setup_id,
        connection,
        RemoteSetupKind::Link,
        41,
        vec![2],
    ));
    assert_eq!(
        pending
            .outcome
            .lock_or_recover()
            .as_ref()
            .expect("matching publication should complete")
            .data,
        vec![2]
    );
}

#[test]
fn reply_table_complete_unknown_returns_false() {
    let table = ReplyRoutingTable::new();
    assert!(!table.complete(u64::MAX - 1, vec![42]));
}

#[test]
fn reply_table_remove_prevents_completion() {
    let table = ReplyRoutingTable::new();
    let (id, _pending) = table.register(ConnectionKey {
        conn_mgr: 1,
        conn_id: 0,
    });
    table.remove(id);
    assert!(!table.complete(id, vec![99]));
}

/// Hold the outcome mutex until the condvar parks the waiter. The writer
/// can then publish, and its notification must wake the waiter.
fn wait_for_table_reply(pending: &PendingReply, write: impl FnOnce() + Send) -> ReplyOutcome {
    thread::scope(|scope| {
        let mut guard = pending.outcome.lock_or_recover();
        scope.spawn(write);
        let deadline = std::time::Instant::now() + Duration::from_secs(5);
        loop {
            let (next, timeout) = pending
                .cond
                .wait_timeout(
                    guard,
                    deadline.saturating_duration_since(std::time::Instant::now()),
                )
                .unwrap();
            assert!(!timeout.timed_out(), "reply table did not wake the waiter");
            guard = next;
            if let Some(outcome) = guard.take() {
                return outcome;
            }
        }
    })
}

#[test]
fn reply_table_concurrent_complete_wakes_waiter() {
    let table = ReplyRoutingTable::new();
    let (id, pending) = table.register(ConnectionKey {
        conn_mgr: 1,
        conn_id: 11,
    });
    let outcome = wait_for_table_reply(&pending, || assert!(table.complete(id, vec![10, 20])));
    assert_eq!(outcome.status, ReplyStatus::Success);
    assert_eq!(outcome.data, vec![10, 20]);
}

#[test]
fn reply_table_fail_marks_failure() {
    let table = ReplyRoutingTable::new();
    let (id, pending) = table.register(ConnectionKey {
        conn_mgr: 1,
        conn_id: 13,
    });

    assert!(table.finish(
        id,
        ReplyOutcome {
            status: ReplyStatus::Failed,
            data: Vec::new(),
            ask_error: AskError::ConnectionDropped,
        },
    ));

    let guard = pending
        .outcome
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    let outcome = guard.as_ref().expect("reply outcome should be set");
    assert_eq!(outcome.status, ReplyStatus::Failed);
    assert!(outcome.data.is_empty());
}

#[test]
fn reply_table_fail_with_reason_propagates_correct_ask_error() {
    let _guard = crate::runtime_test_guard();

    let (id, pending) = reply_table().register(ConnectionKey {
        conn_mgr: 90,
        conn_id: 13,
    });
    assert!(reply_table().fail(id, AskError::OrphanedAsk));

    let guard = pending
        .outcome
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    let outcome = guard.as_ref().expect("reply outcome should be set");
    assert_eq!(outcome.status, ReplyStatus::Failed);
    assert_eq!(outcome.ask_error, AskError::OrphanedAsk);
    assert!(outcome.data.is_empty());
}

#[test]
fn send_failure_resolves_registered_reply_as_connection_dropped() {
    // `setup_remote_ask` registers a pending reply BEFORE the outbound send;
    // on a fail-closed send (for example SIGPIPE→EPIPE), the connection
    // fan-out must own the outcome so this path and reader cleanup cannot
    // publish different failure codes. This pins that contract on a fresh
    // table, isolated from the process-global one.
    let table = ReplyRoutingTable::new();
    assert_eq!(table.pending_len(), 0);

    let connection = ConnectionKey {
        conn_mgr: 42,
        conn_id: 7,
    };
    let (_request_id, pending) = table.register(connection);
    assert_eq!(
        table.pending_len(),
        1,
        "register must install exactly one pending reply slot"
    );

    // Mirror `setup_remote_ask`'s `!send_ok` branch.
    table.fail_connection(connection);
    assert_eq!(
        table.pending_len(),
        0,
        "connection-drop cleanup must not leak the reply slot"
    );
    let guard = pending
        .outcome
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    let outcome = guard.as_ref().expect("send failure must resolve the ask");
    assert_eq!(outcome.status, ReplyStatus::Failed);
    assert_eq!(outcome.ask_error, AskError::ConnectionDropped);
    assert!(outcome.data.is_empty());
}

#[test]
fn fail_remote_reply_rejects_empty_and_trailing_payloads() {
    let _guard = crate::runtime_test_guard();
    let (id, pending) = reply_table().register(ConnectionKey {
        conn_mgr: 91,
        conn_id: 14,
    });
    for payload in [&[][..], &[AskError::WorkerAtCapacity as u8, 0][..]] {
        assert!(!fail_remote_reply(
            std::ptr::without_provenance(91),
            14,
            0,
            id,
            payload,
        ));
        assert!(pending.outcome.lock().unwrap().is_none());
    }
    reply_table().remove(id);
}

#[test]
fn remote_trap_retains_validated_failure_only_from_its_connection() {
    let _guard = crate::runtime_test_guard();
    let key = ConnectionKey {
        conn_mgr: 91,
        conn_id: 14,
    };
    let (id, _readiness, call) = remote_call_for_test(key);
    let failure = crate::failure_snapshot::FailureSnapshot {
        stage: Some(crate::actor_caller::DeliveryStage::After),
        code: 212,
        message: Some("broken".into()),
        site: Some(crate::failure_snapshot::Location {
            file: "remote.hew".into(),
            line: 8,
            column: 3,
        }),
        frames: None,
        frames_omitted: 0,
    };
    let mut payload = vec![AskError::HandlerTrapped as u8];
    payload.extend(failure.encode_wire().unwrap());
    assert!(!fail_remote_reply(
        std::ptr::without_provenance(92),
        14,
        0,
        id,
        &payload
    ));
    let mut invalid = payload.clone();
    invalid.push(0);
    assert!(!fail_remote_reply(
        std::ptr::without_provenance(91),
        14,
        0,
        id,
        &invalid
    ));
    assert!(fail_remote_reply(
        std::ptr::without_provenance(91),
        14,
        0,
        id,
        &payload
    ));
    // SAFETY: this test uniquely owns the ready call and releases it once.
    unsafe {
        assert_eq!(
            hew_remote_call_take(call, ptr::null_mut()),
            AskError::HandlerTrapped as i32
        );
        let retained = (*call).failure.clone().unwrap();
        hew_remote_call_free(call);
        assert_eq!(*retained, failure);
    }
}

/// A refusal carries its reason to a peer that reads one. An older peer drops
/// a refusal with a payload and waits out its deadline, so it gets none.
#[test]
fn remote_refusal_carries_its_reason_to_a_peer_that_reads_it() {
    let _guard = crate::runtime_test_guard();
    let refusal = crate::failure_snapshot::FailureSnapshot::refusal("no entry for évé");
    let key = ConnectionKey {
        conn_mgr: 91,
        conn_id: 14,
    };
    for (reads_reasons, expected) in [(true, "no entry for évé"), (false, "")] {
        let payload = crate::hew_node::inbound::rejection_payload(
            AskError::Refused,
            Some(&refusal),
            reads_reasons,
        );
        assert_eq!(payload[1..], *expected.as_bytes());
        let (id, _readiness, call) = remote_call_for_test(key);
        let mut invalid = payload.clone();
        invalid.push(0xFF);
        let manager = std::ptr::without_provenance(91);
        assert!(!fail_remote_reply(manager, 14, 0, id, &invalid));
        assert!(fail_remote_reply(manager, 14, 0, id, &payload));
        // SAFETY: this test uniquely owns the ready call and releases it once.
        unsafe {
            assert_eq!(
                hew_remote_call_take(call, ptr::null_mut()),
                AskError::Refused as i32
            );
            let failure = (*call).failure.clone().expect("refusal");
            hew_remote_call_free(call);
            assert_eq!(failure.message.as_deref(), Some(expected));
        }
    }
}

#[test]
fn remote_reply_payload_length_mismatch_fails_closed_not_overread() {
    // A peer's reply payload whose length differs from the caller's static
    // `reply_size` must fail closed (null → PayloadSizeMismatch), never be
    // handed to the codegen typed-load that reads `reply_size` bytes.
    // Short payload: 1 byte where the caller expects 4 — the over-read case.
    assert!(
        remote_reply_data_to_ptr(&[0xAB], 4).is_null(),
        "short reply payload must fail closed, not be read past its allocation"
    );
    // Long payload: 8 bytes where the caller expects 4 — silent-truncation case.
    assert!(
        remote_reply_data_to_ptr(&[0u8; 8], 4).is_null(),
        "over-long reply payload must fail closed, not be silently truncated"
    );
    // Exact match still succeeds (non-null, owned buffer the caller frees).
    let ok = remote_reply_data_to_ptr(&[1u8, 2, 3, 4], 4);
    assert!(!ok.is_null(), "exact-size reply payload must succeed");
    // SAFETY: ok came from remote_reply_data_to_ptr's sized-block allocation; free it once.
    unsafe { crate::mem::buf_free(ok) };
}

#[test]
fn rejection_reason_codes_round_trip_supported_remote_failures() {
    for ask_error in [
        AskError::Timeout,
        AskError::EncodeFailed,
        AskError::MessageTooLarge,
        AskError::SendFailed,
        AskError::PayloadSizeMismatch,
        AskError::LocalShutdown,
        AskError::HandlerTrapped,
        AskError::Refused,
        AskError::DecodeFailure,
        AskError::WorkerAtCapacity,
        AskError::ActorStopped,
        AskError::MailboxFull,
        AskError::OrphanedAsk,
        AskError::NoRunnableWork,
        AskError::Unauthorized,
        AskError::StaleRef,
        AskError::ConnectionDropped,
    ] {
        let payload = [AskRejectionReasonCode::encode(ask_error)
            .expect("supported remote ask failure must encode to a wire code")];
        assert_eq!(
            decode_rejection_reason(&payload).expect("known code must decode"),
            ask_error,
            "encoded rejection reason must round-trip through the wire payload"
        );
    }
}

#[test]
fn rejection_reason_codes_reject_non_remote_failures() {
    for ask_error in [
        AskError::None,
        AskError::NodeNotRunning,
        AskError::RoutingFailed,
        AskError::Cancelled,
    ] {
        assert!(
            AskRejectionReasonCode::encode(ask_error).is_none(),
            "{ask_error:?} must not be emitted as a remote rejection-reason code"
        );
    }
    assert_eq!(
        decode_rejection_reason(&[AskError::Cancelled as u8]),
        Err(AskRejectionDecodeError::UnknownAskRejectionReason {
            code: AskError::Cancelled as u8
        }),
        "unknown rejection-reason bytes must produce Err, not a fabricated AskError"
    );
}

#[test]
fn fail_remote_reply_unknown_code_returns_false_and_leaves_ask_unresolved() {
    let _guard = crate::runtime_test_guard();

    let (id, pending) = reply_table().register(ConnectionKey {
        conn_mgr: 92,
        conn_id: 15,
    });
    assert!(!fail_remote_reply(
        std::ptr::without_provenance(92),
        15,
        0,
        id,
        &[0xFF]
    ));

    let guard = pending
        .outcome
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    assert!(
        guard.is_none(),
        "unknown code must not resolve the pending ask"
    );
}

#[test]
fn reply_table_fail_all_wakes_waiter() {
    let table = ReplyRoutingTable::new();
    let (_id, pending) = table.register(ConnectionKey {
        conn_mgr: 1,
        conn_id: 17,
    });
    let outcome = wait_for_table_reply(&pending, || {
        ReplyRoutingTable::fail_taken(table.take_for_manager(ptr::without_provenance(1)));
    });
    assert_eq!(outcome.status, ReplyStatus::Failed);
    assert!(outcome.data.is_empty());
}

#[test]
fn reply_table_fail_connection_only_wakes_matching_waiters() {
    let table = ReplyRoutingTable::new();
    let failed_key = ConnectionKey {
        conn_mgr: 1,
        conn_id: 21,
    };
    let (_failed_id, failed_pending) = table.register(failed_key);
    let (_unrelated_id, unrelated_pending) = table.register(ConnectionKey {
        conn_mgr: 2,
        conn_id: 21,
    });

    table.fail_connection(failed_key);

    let failed_guard = failed_pending
        .outcome
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    let failed_outcome = failed_guard.as_ref().expect("matching waiter should fail");
    assert_eq!(failed_outcome.status, ReplyStatus::Failed);
    assert!(failed_outcome.data.is_empty());
    drop(failed_guard);

    let unrelated_guard = unrelated_pending
        .outcome
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    assert!(
        unrelated_guard.is_none(),
        "non-matching waiter must remain pending"
    );
}

/// Dispatch of the `tests.Backpressure` actor type. The codec registry binds
/// one service contract to each dispatch for the life of the process, so this
/// type cannot share `test_dispatch()`, which other tests bind to
/// `tests.Counter`. No backpressure actor runs; the distinct body also keeps
/// function merging from giving it another dispatch's address.
unsafe extern "C-unwind" fn backpressure_dispatch(
    _ctx: *mut crate::execution_context::HewExecutionContext,
    _state: *mut c_void,
    _msg_type: i32,
    _data: *mut c_void,
    _size: usize,
    _borrow_mode: i32,
) -> *mut c_void {
    unreachable!("no tests.Backpressure actor receives messages")
}

#[test]
#[expect(
    clippy::too_many_lines,
    reason = "one authenticated connection exercises setup, expiry and cancellation before releasing the held sender"
)]
fn remote_call_setup_expiry_and_cancel_do_not_wait_for_a_blocked_sender() {
    let _guard = crate::runtime_test_guard();
    let _clock = SimulatedNodeClock::for_process_wheel();
    let _real_sched;
    let (node_a, _, node_b, port_b) = start_authorized_tcp_pair(740, 741);
    _real_sched = init_real_scheduler();
    let address = CString::new(format!("127.0.0.1:{port_b}")).unwrap();
    connect_started_nodes(&node_a, &node_b, &address);
    let saved = with_current_node(|current| std::mem::replace(current, node_a.as_ptr() as usize));
    let _reset = ResetCurrentNode(saved);
    // SAFETY: the test owns both running nodes.
    let (manager, target, conn_id) = unsafe {
        let peer = &*node_b.as_ptr();
        let manager = (*node_a.as_ptr()).conn_mgr;
        (
            manager as usize,
            Location::direct(
                peer.auth.node_identity().unwrap(),
                99,
                peer.auth.session_incarnation().unwrap(),
            )
            .unwrap(),
            connection::first_active_connection_for_test(manager, 741),
        )
    };
    let dispatch = dispatch_key(backpressure_dispatch) as usize;
    register_test_u32_codec(dispatch as *const c_void, 7, c"tests.Backpressure.request");
    let mut completed = Vec::new();
    for action in ["setup", "expiry", "cancel"] {
        let (entered, held) = std::sync::mpsc::channel();
        let (release, released) = std::sync::mpsc::channel();
        let (done, finished) = std::sync::mpsc::channel();
        thread::scope(|scope| {
            {
                // SAFETY: both nodes outlive the held sender and its lease.
                let claim = connection::claim_send_to_location(
                    unsafe { &*(manager as *const connection::HewConnMgr) },
                    conn_id,
                    target,
                )
                .expect("authenticated send claim");
                let publication = claim.publication_token;
                claim
                    .submit(
                        0,
                        move || {
                            entered.send(publication).unwrap();
                            released
                                .recv_timeout(Duration::from_secs(10))
                                .expect("sender release");
                            None
                        },
                        |_| {},
                    )
                    .expect("queued sender");
            }
            let publication = held.recv_timeout(Duration::from_secs(5)).unwrap();
            scope.spawn(move || {
                let (readiness, waker) = crate::wake::blocking::Readiness::new();
                let key = ConnectionKey::new(manager as *const connection::HewConnMgr, conn_id);
                let call = if action == "setup" {
                    // SAFETY: empty request, registered codec and live waker.
                    unsafe {
                        remote_call::start_granted_call(
                            Ok((target, 1)),
                            dispatch as *const c_void,
                            7,
                            ptr::null_mut(),
                            0,
                            0,
                            crate::request_deadline::RequestDeadline::after(
                                i64::try_from(TEST_REMOTE_ASK_TIMEOUT_MS * 1_000_000).unwrap(),
                            )
                            .raw(),
                            waker.descriptor(),
                            crate::request_state::RequestKind::CallWait,
                            crate::call_metadata::DeliveryContext::default(),
                        )
                    }
                } else {
                    let (_, _, call) = remote_call_for_test(key);
                    // SAFETY: this thread exclusively owns the fresh call.
                    unsafe {
                        if let RemoteCallRoute::Wire(pending, route, _) = &mut (*call).route {
                            *route = remote_call::WireEscape::new(pending, target, publication);
                        }
                        (*call).deadline = crate::request_deadline::RequestDeadline::from_raw(0);
                        (*call).dispatch = dispatch as *const c_void;
                    }
                    call
                };
                // SAFETY: this thread exclusively drives and frees the call.
                unsafe {
                    if action != "cancel" {
                        if action == "setup" {
                            assert_eq!(hew_remote_call_poll(call), -1);
                            SimulatedNodeClock::advance_wheel(TEST_REMOTE_ASK_TIMEOUT_MS);
                            assert!(
                                readiness
                                    .wait_until(std::time::Instant::now() + Duration::from_secs(5)),
                                "setup deadline did not wake the caller"
                            );
                        }
                        assert_eq!(hew_remote_call_poll(call), 0);
                        assert_eq!(
                            hew_remote_call_take(call, ptr::null_mut()),
                            AskError::Timeout as i32
                        );
                    }
                    hew_remote_call_free(call);
                }
                done.send(()).unwrap();
            });
            let outcome = finished.recv_timeout(Duration::from_secs(5));
            release.send(()).unwrap();
            completed.push((action, outcome.is_ok()));
        });
    }
    // SAFETY: no scoped caller or sender can still use the nodes.
    unsafe {
        assert_eq!(hew_node_stop(node_a.as_ptr()), 0);
        assert_eq!(hew_node_stop(node_b.as_ptr()), 0);
    }
    assert!(
        completed.iter().all(|(_, ready)| *ready),
        "caller completion must precede releasing the blocked sender: {completed:?}"
    );
}

/// A call that finds its connection full waits as a suspended operation. Until
/// its first byte leaves, every way it can end reports that it was not sent.
#[test]
#[expect(
    clippy::too_many_lines,
    reason = "each ending runs against the same authenticated connection"
)]
fn a_call_that_never_left_reports_that_it_was_not_sent() {
    use crate::request_state::RequestOutcome;

    #[derive(Clone, Copy, Debug, PartialEq)]
    enum Ending {
        Room,
        Expiry,
        ExpiryInQueue,
        Disconnect,
    }

    let _guard = crate::runtime_test_guard();
    let _clock = SimulatedNodeClock::for_process_wheel();
    let _real_sched;
    let (node_a, _, node_b, port_b) = start_authorized_tcp_pair(742, 743);
    _real_sched = init_real_scheduler();
    let address = CString::new(format!("127.0.0.1:{port_b}")).unwrap();
    connect_started_nodes(&node_a, &node_b, &address);
    let saved = with_current_node(|current| std::mem::replace(current, node_a.as_ptr() as usize));
    let _reset = ResetCurrentNode(saved);
    // SAFETY: the test owns both running nodes.
    let (manager, target, conn_id) = unsafe {
        let peer = &*node_b.as_ptr();
        let manager = (*node_a.as_ptr()).conn_mgr;
        (
            manager,
            Location::direct(
                peer.auth.node_identity().unwrap(),
                99,
                peer.auth.session_incarnation().unwrap(),
            )
            .unwrap(),
            connection::first_active_connection_for_test(manager, 743),
        )
    };
    let dispatch = dispatch_key(backpressure_dispatch);
    register_test_u32_codec(dispatch, 7, c"tests.Backpressure.request");
    for ending in [
        Ending::Room,
        Ending::Expiry,
        Ending::ExpiryInQueue,
        Ending::Disconnect,
    ] {
        // SAFETY: the node keeps its manager until it stops below.
        let claim = connection::claim_send_to_location(unsafe { &*manager }, conn_id, target)
            .expect("authenticated send claim");
        let (entered, held) = std::sync::mpsc::channel();
        let (release, released) = std::sync::mpsc::channel::<()>();
        if ending == Ending::ExpiryInQueue {
            claim
                .clone()
                .submit(
                    0,
                    move || {
                        entered.send(()).unwrap();
                        let _ = released.recv();
                        None
                    },
                    |_| {},
                )
                .unwrap();
            held.recv().unwrap();
        } else {
            claim.fill_queue_for_test(true);
        }
        let (readiness, waker) = crate::wake::blocking::Readiness::new();
        let deadline = crate::request_deadline::RequestDeadline::after(
            i64::try_from(TEST_REMOTE_ASK_TIMEOUT_MS * 1_000_000).unwrap(),
        );
        // SAFETY: empty request, registered codec and live waker.
        let call = unsafe {
            remote_call::start_granted_call(
                Ok((target, 1)),
                dispatch,
                7,
                ptr::null_mut(),
                0,
                0,
                deadline.raw(),
                waker.descriptor(),
                crate::request_state::RequestKind::CallWait,
                crate::call_metadata::DeliveryContext::default(),
            )
        };
        // SAFETY: this thread exclusively drives the call.
        assert_eq!(unsafe { hew_remote_call_poll(call) }, -1);
        let expected = match ending {
            Ending::Room => {
                claim.fill_queue_for_test(false);
                // The peer hosts no such actor, which only it can report.
                AskError::StaleRef
            }
            Ending::Expiry | Ending::ExpiryInQueue => {
                SimulatedNodeClock::advance_wheel(TEST_REMOTE_ASK_TIMEOUT_MS);
                AskError::Timeout
            }
            Ending::Disconnect => {
                crate::hew_node::fail_remote_replies_for_connection(manager, conn_id);
                AskError::ConnectionDropped
            }
        };
        // SAFETY: this thread exclusively drives the call.
        while unsafe { hew_remote_call_poll(call) } == -1 {
            assert!(readiness.wait_until(std::time::Instant::now() + Duration::from_mins(1)));
        }
        // SAFETY: the call is ready, is taken once and is freed once.
        let outcome = unsafe {
            let outcome = remote_call::take_imported_request(call, ptr::null_mut());
            hew_remote_call_free(call);
            outcome
        };
        assert!(
            matches!(outcome, RequestOutcome::Refused(reason) if reason == expected),
            "{ending:?} ended as {outcome:?}"
        );
        drop(release);
        if matches!(ending, Ending::Expiry | Ending::Disconnect) {
            claim.fill_queue_for_test(false);
        }
    }
    // SAFETY: no call can still use the nodes.
    unsafe {
        assert_eq!(hew_node_stop(node_a.as_ptr()), 0);
        assert_eq!(hew_node_stop(node_b.as_ptr()), 0);
    }
}
