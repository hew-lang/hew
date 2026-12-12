# Distributed reconnect fencing

`Reconnect.tla` models remote calls from node A to node B across connection
loss, reconnection, superseding admissions and restarts of B. It follows
`hew-runtime/src/connection/` and `hew-runtime/src/hew_node/` as implemented
today. Fire-and-forget sends take the same request path as calls
(`request_state.rs:13-19`), so the model's calls stand for both.

HEW-DIST-SPEC.md promises the following:

- rejoin "never replays an admitted actor request" (§ at line 205);
- a pending call cannot replay or migrate its reply (lines 593-596);
- a reply is taken once, and a later one is ignored (lines 683-686);
- a PID names its node's session incarnation, and a stale one fails (lines
  73-81, 434-440).

The design never resends and never deduplicates, so delivery is at-most-once.
A lost connection leaves the outcome uncertain.

## Running

```sh
make prove-distributed-reconnect
python3 proofs/tla_check.py proofs/distributed_reconnect/checks.json --only settle
```

`TLA2TOOLS` and the output directory (`proofs/target/tla/distributed_reconnect/`)
work as for [supervision](../supervision/README.md).

## Guarantees

| Model            | Bounds                                                                                    | Distinct states |
| ---------------- | ----------------------------------------------------------------------------------------- | --------------- |
| `two_ids`        | 2 calls; B starts twice; 3 admissions; 2 transport ids, so ids are reused                 | 39,603          |
| `three_sessions` | 2 calls; B starts three times; 4 admissions; 2 transport ids                              | 325,443         |
| `settle`         | 1 call; B starts twice; 3 admissions; weak fairness on cleanup, delivery and old sessions | 3,681           |

| Rule                         | Meaning                                                                         | Mutation TLC rejects                                                                             |
| ---------------------------- | ------------------------------------------------------------------------------- | ------------------------------------------------------------------------------------------------ |
| `AtMostOnce`                 | A request runs at most once across reconnects and restarts                      | `replay_on_reconnect` resends pending calls; `duplicate_frames` lets the channel duplicate       |
| `NoCrossIncarnationDelivery` | A request runs only in the incarnation its PID names                            | `no_incarnation_checks` drops the route and receiver incarnation checks                          |
| `OneCompletion`              | At most one reply completes a call                                              | `no_remove` keeps the pending entry and lets replies repeat                                      |
| `ReplyFromItsSession`        | A completing reply comes from the publication and session the call went to      | none: it follows from A's call ids being unique within A's process; never shown falsifiable here |
| `NoReplyFromOldSession`      | Once A admits a newer session of B, no reply from an older one completes a call | `no_claim_gate` accepts replies on a superseded, still-open connection                           |
| `NoSpuriousDrop`             | A call fails `ConnectionDropped` only when its own connection failed            | `remove_before_fail` frees the transport id before cleanup fails calls                           |
| `SessionsAdvance`            | The session A routes to never goes backwards                                    | `accept_lower_session` admits a lower session                                                    |
| `EveryCallSettles`           | Every sent call is answered or failed                                           | none                                                                                             |

Every rule holds. There is no counterexample against the runtime: each
promised property has a mechanism, and TLC finds no interleaving that defeats
it within these bounds.

In-flight frames are not discarded when the network changes. A superseding
admission leaves the old transport open until a later drop, and a restart of
B leaves its frames in flight. So stale replies do reach A, and stale
requests do reach the receiver, and the gates below are what refuse them. A
drop loses only the frames still on the transport it closes.

- **At-most-once:** there is no resend path. Within one channel, Noise's
  implicit nonce turns a duplicated or reordered frame into a closed
  connection (`connection/channel.rs:43-44`, `reader.rs:156-164`). Nothing
  deduplicates on receipt (`inbound_call.rs:60-84`), so this rule rests on the
  channel.
- **Replies:** a reply completes only through a published, open connection
  whose token matches (`connection/peer.rs:306-318`), and it removes its
  pending entry under the table lock (`hew_node/mod.rs:869-933`).
- **Restarts:** a restarted B carries a higher session. A refuses a lower one
  (`identity_claim.rs:295-300`). Routing and the receiver both check the PID's
  incarnation (`routing.rs:306-316`, `connection/send.rs:257-263`,
  `connection/control.rs:302-308`).
- **Reused transport ids:** a reader's cleanup fails calls by transport id
  alone (`hew_node/mod.rs:742-763`). That is safe only because the cleanup
  runs before the entry is removed (`reader.rs:63-73`), and an installed id
  cannot be admitted again (`admission.rs:43`, `admission.rs:330`). The
  `remove_before_fail` witness shows what reordering those two steps would
  break.

## Operating contract and limits

- **Trusted:** a reader's per-frame admission check and its dispatch are one
  step. The runtime checks the gate per frame and does not hold it across
  dispatch (`reader.rs:242-320`). A frame that passed the gate just before a
  supersession can still be dispatched after it, which the model linearizes at
  the gate.
- **Not modelled:**
  - A restarting (A's call ids and publication tokens start again, but its
    sockets close with the process);
  - session-scoped replies (`SessionOffer`, `Import`), SWIM membership and
    failure verdicts, and gossip;
  - authentication, enrollment and the crossing-dial tie-break;
  - three or more nodes. With one caller, peer B and A's view of B, a third
    node adds no new fencing state.
- **sim_transport** models loss, partition, delay and reorder, but not
  duplication or process restart. No test drives a wrong target incarnation
  through the reader. The model covers both, but only abstractly.
