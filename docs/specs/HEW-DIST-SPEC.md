# Hew Cluster Mesh Specification

**Version:** protocol version 16, protocol epoch 2. Nodes negotiate the
protocol version when they connect (§4). For a released compiler, read this
file at that release's tag, such as
`https://github.com/hew-lang/hew/blob/vX.Y.Z/docs/specs/HEW-DIST-SPEC.md`.
**Status:** normative
**Targets:** native only

This document defines node identity, peer admission, actor locations, routing,
registry discovery, messaging, monitors, links, and failure handling for Hew's
distributed runtime. Calls to a remote actor use the syntax, envelopes and error
rules of the [language specification](HEW-SPEC-2026.md) ("language spec §N"
below); no protocol operation adds a call form of its own.

**Scale.** The distributed core serves small clusters of long-lived services:
tens of nodes, with a design bound of about 64. Membership, failure detection,
publication and lookup are specified and tested for clusters up to that bound.
Larger meshes, service discovery systems and virtual-actor platforms are
packages built on these primitives, not part of this contract.

## 1. Conformance language

The terms **MUST**, **MUST NOT**, **SHOULD**, and **MAY** are normative.

Implementations MUST reject malformed, unauthenticated, stale, or
version-incompatible input before publishing routes or mutating distributed
lifecycle state. There is no protocol-epoch fallback.

## 2. Identity and routing terms

### 2.1 `NodeId`

A `NodeId` is an immutable 128-bit identity derived from the node's stable
authenticated public credential. It is not configured independently and is not
derived from an operating-system process identifier, address, or route slot.

A node has its own signing key, which signs with ML-DSA-65 and Ed25519
together (§2.5). All node transports derive its identifier from the same public
key, independent of the TLS certificate and workload name.

```text
NodeId = SHA-256("hew-node-id-mldsa65-ed25519-v1\0" || public_signing_key[1984])[0..16]
```

The text representation is exactly 32 lowercase hexadecimal digits. Parsers MAY
accept uppercase hexadecimal input but MUST render lowercase.

Rotating the stable key rotates the `NodeId`. Reusing the same stable key
preserves the `NodeId`.

### 2.2 Route slots

A route slot is a non-zero `u16` alias local to one receiving node. Slot `0` is
reserved for local dispatch and MUST NOT be assigned to a peer.

Route slots are not distributed identity and do not appear in `Location`.
Different nodes MAY assign different route slots to the same peer. The canonical
identity-claim owner assigns an unused slot at admission, retains that alias
across the peer's session changes, and rejects exhaustion. Slots never establish
identity or cluster membership and are absent from programmer configuration.

### 2.3 Session incarnation

Each persistent node identity owns a durable, non-zero `u32` session incarnation.
Starting a node burns and persists the next incarnation before the node becomes
routable. The journal is locked for exclusive use, recovers from a torn latest
record, rejects a key-derived identity mismatch, and refuses overflow.

A same-key restart therefore keeps the `NodeId` and advances the session
incarnation. A carried location from an earlier session is stale.

### 2.4 `Location`

A carried destination identifies a direct actor allocation or a stable supervised role:

```text
Location {
    node: NodeId,          // 16 bytes
    target_id: u64,        // non-zero exact actor serial or canonical role token
    incarnation: u32,      // non-zero durable node session
    target_kind: u32       // 0 = direct actor, 1 = stable role
}
```

The native C ABI representation is 32 bytes. Target identity `0`, session
incarnation `0` and unknown target kinds are invalid. Direct and role targets
remain distinct even when their scalar identities coincide. Role tokens retain
all 64 bits; receiver-local actor packing never interprets them as actor slots.

Source code compares complete `Location` values and may read `node_id()` and
`incarnation()`. Display includes `actor:<serial>` or `role:<token>`; there is no
public slot projection.

`Location` is discovery metadata. Moving, storing or duplicating it does not
grant authority and does not affect actor lifetime. Membership and naming
observation (§7) reports locations from authenticated registry discovery. An
imported actor value `A` comes from `Node.lookup<A>` through a publication
that admits the caller (§7), or from an authenticated export offer (§7.1);
either carries the authority needed for calls and observations.

### 2.5 Node signatures

Nodes and cluster authorities sign with `id-MLDSA65-Ed25519-SHA512`
([RFC 10073](https://www.rfc-editor.org/rfc/rfc10073)), which signs one message
with both ML-DSA-65 and Ed25519. A verifier MUST accept a signature only when
both parts are valid. Both parts sign the name of the combination, so neither
part can be removed, replaced or presented as a signature of its own.

| Value      | Bytes | Layout                                 |
| ---------- | ----- | -------------------------------------- |
| Public key | 1984  | ML-DSA-65 key (1952), Ed25519 key (32) |
| Signature  | 3373  | ML-DSA-65 (3309), Ed25519 (64)         |

The RFC's context string separates the uses of a key:

| Context                     | Signed message                                               |
| --------------------------- | ------------------------------------------------------------ |
| `hew-node-admission-v2`     | the connection's TLS exporter and the handshake record (§4) |
| `hew-cluster-enrollment-v3` | the canonical cluster member record                          |

There is one algorithm and no negotiation. A peer that uses another one has
another protocol version and is refused.

### Identity files

By default a node loads or creates its signing key at `NodeConfig.key`.
Keep this key and its session journal together. Concurrent copies of the same
signer and journal on different machines cannot coordinate through a local
file lock. Deployment MUST fence the previous owner before moving the files.
Replacing the signer creates a new identity and requires new native enrolment.

With [SPIFFE workload admission](../spiffe.md), `key = ":ephemeral:"`
creates a unique signer at startup, with incarnation 1 and no journal.
Each replica and restart gets a new `NodeId`. The runtime MUST reject this
option with an ordinary enrolment or an empty cluster path.

Native node identities are created exclusively and published only after their complete
contents are validated and synced. Concurrent creators adopt the same validated winner;
loading never replaces or truncates an existing identity. Loads reject symbolic links,
Windows reparse points, non-regular files, unsafe ownership and non-private permissions
or ACLs. The stored private key must match the digest of its public key. Files from
before protocol version 16 hold an Ed25519 key alone; loading one fails and names the
replacement steps. Private mesh keys share zeroizing
storage and are omitted from diagnostic formatting.

The node transports are Unix sockets (`unix`), TCP (`tcp`) and QUIC mesh (`quic-mesh`). All
authenticate with hybrid TLS 1.3. Ordinary `std.net.quic` endpoints implement
a separate socket API.

## 3. Stable credentials and peer configuration

Node setup is one call. `Node.start(config: NodeConfig) -> Result<(), NodeError>`
is the only start, and a refusal is an `Err` the caller must handle, never a
message on stderr under a program that keeps running.

`NodeConfig` is a prelude record:

```text
NodeConfig {
    listen: Vec<string>,   // zero or more concrete endpoint URIs
    key: string,           // persistent path or ":ephemeral:" with SPIFFE
    cluster: string,       // enrolment path, SPIFFE policy or empty for isolation
    seeds: Vec<string>     // peer URIs for persistent discovery
}
```

The key's public half determines `Node.id()` across transport changes and TLS
certificate renewals. An empty `cluster` isolates the node. Only a `spiffe:`
[workload admission policy](../spiffe.md) permits `key = ":ephemeral:"`, which
creates a new signing identity on every start.

`NodeConfig.at(uri)` selects a single listener.
Import `std.net` to use `NodeConfig.load() -> Result<NodeConfig, ConfigError>`.
The loader reads `[cluster]` from `hew.toml` in the working directory or the
file selected by `HEW_NODE_CONFIG`, then applies `HEW_LISTEN`, `HEW_NODE_KEY`,
`HEW_NODE_CLUSTER` and `HEW_NODE_SEEDS`. The key is required. The cluster
path and both lists default to empty. Environment lists use TOML array
syntax. `HEW_LISTEN` also accepts one URI. Use `[]` to clear a list.
An absent default file permits environment-only configuration; an explicitly
selected file must exist. Malformed TOML, unknown cluster fields and wrong
field types are errors even when an environment override replaces that field.
File identity and enrolment paths are relative to the configuration file's
directory. Environment paths are relative to the process working directory.
The `:ephemeral:` selector is preserved verbatim. A `spiffe:` policy path
must be absolute regardless of its source.

Concrete endpoints use `unix:///absolute/path`, `tcp://host:port` or
`quic://host:port`. On Windows use `unix:///C:/Hew/node.sock`. Unix endpoints
MUST have an empty authority. Use numeric IP addresses for listeners.
The port MAY be zero for a listener. Dials MAY use a DNS name. A dial or
seed MAY use a logical name such as `hew://production/orders`. Resolve it
through `HEW_ROUTES` before applying transport policy. Each line maps one
name to one concrete URI with `=`. Reject missing, duplicate or recursive
routes. A route never establishes identity or grants access.

All listeners MUST start together or fail together. An empty list permits
outbound operation without an inbound listener. All endpoints share one
signer, incarnation, membership and route table. The effective transport
set is the intersection of the compiled carriers and `HEW_TRANSPORTS`.
Validate every listener and seed before acquiring identity. Reject a dial
outside the frozen set. See [network security](../network-security.md#choose-which-processes-can-communicate).

Configuration errors carry typed Hew enum variants (`std.net.config.ConfigError`):

```hew,ignore
pub enum ConfigError {
    Io { source: string; cause: fs.IoError; }
    Parse { source: string; detail: string; }
    UnknownField { source: string; field: string; }
    InvalidValue { source: string; field: string; expected: string; }
    MissingRequired { source: string; field: string; }
}
```

`ConfigError` implements `Display` and `Error`; for example,
`InvalidValue: hew.toml: cluster.seeds: expected an array of strings`. Loading configuration
does not start a node, create keys or advance a session. Runtime admission
continues to report `NodeError` through `Node.start`, `Node.connect` and
`Node.peer`.

```toml
[cluster]
listen = ["tcp://127.0.0.1:9000"]
key = "node.key"
cluster = "node.enrollment"
seeds = ["tcp://127.0.0.1:9001"]
```

Use `hew node identity --key node.key` to load or create a persistent
signing key and print the 1984-byte public key in hexadecimal.
This operation leaves the session journal untouched. Paste the printed
credential into `hew node admit --credential` to obtain its cluster enrolment,
or pass the key file itself with `hew node admit --key node.key` when the
authority and the key are on the same machine. Admission allocates internal
routing aliases separately from identity.

`Node.start` acquires the signing identity and session, validates the
configured membership policy and starts the selected listeners. It supervises
each configured seed while skipping its own listeners and duplicate targets.
Seed discovery retries initial absence, refused authentication and later
connection loss with exponential backoff and jitter until shutdown. The wait
between attempts never exceeds about 2 s, so a cluster rejoins soon after its
seed returns.
`Node.start` succeeds once the local node and seed supervision are running;
seed availability is not a startup requirement. All node transports authenticate
enrolled peers before publishing routes. Rejoin preserves cluster authority and
session fences and never replays an admitted actor request. Shutdown cancels
retry waits and joins discovery workers. Dial and authenticated admission
share a bounded attempt budget. A QUIC hostname lookup that outlives this
budget retains the resolver permit until it finishes. The node can shut
down while the platform resolver finishes the lookup.
`NodeError` carries eight distinct typed variants, each with an owned `string`
diagnostic detail (`Display` formats `<Variant>: <detail>`):

- `NodeError.Config(detail)` — invalid configuration, URI syntax, duplicate
  listener, or invalid/unresolved `HEW_ROUTES` entry;
- `NodeError.Key(detail)` — invalid signing key, session journal, cluster
  enrolment, or SPIFFE workload policy;
- `NodeError.BindFailed(detail)` — binding a configured listener endpoint failed;
- `NodeError.Unreachable(detail)` — explicit dial failed or peer has no active
  authenticated session;
- `NodeError.Refused(detail)` — peer or local admission refused the operation;
- `NodeError.TransportUnavailable(detail)` — requested transport carrier
  (`unix`, `tcp`, or `quic`) is disabled or unavailable on this node;
- `NodeError.AlreadyRunning(detail)` — `Node.start` called while a node is
  already active in this process;
- `NodeError.NotRunning(detail)` — `Node.connect` or `Node.peer` called with no
  active node.

`Node.connect(addr) -> Result<(), NodeError>` makes an explicit dial.
`Node.shutdown()` returns `()`.

`Node.identity_key()` returns the local public credential as lowercase
hexadecimal for out-of-band exchange. There is no separate `Node.load_keys`,
`Node.set_transport`, or `Node.allow_peer`: each carried one fact that is now
a `NodeConfig` field, and a setup sequence whose steps can be reordered or
skipped is a second configuration authority.

For native enrolment, the operator signs the node's public signing key.
The runtime authenticates possession on every connection. A locally installed
enrolment determines the trusted root. With `cluster = "spiffe:/absolute/path"`,
the local Workload API and policy supply membership instead. The peer MUST
present a valid X.509-SVID with an allowed SPIFFE ID and a valid node proof.
Workload mode requires an empty enrolment field. Peers in different admission
modes cannot connect. Neither membership mode confers actor grants.

Before publishing a peer the runtime MUST check the proof, derived `NodeId`,
membership, current incarnation, route slot and publication ownership.

An unbound credential, mismatched credential, duplicate identity owner,
retired-identity replay, malformed key, or identity collision MUST fail closed.

### 3.1 Channel protection

Every node connection is authenticated and encrypted. No plaintext node
transport exists, and the transport alone selects the protection; nothing a
peer sends can select a weaker one.

All node transports and end-to-end relays MUST negotiate TLS 1.3 with
`X25519MLKEM768` and exchange certificates. A native node generates fresh
TLS credentials at start. These prove possession of the connection keys.
Only a valid signed record bound to this connection can authenticate a node.
TLS resumption and early data are disabled. A failed authenticated read or
partial frame write terminates the connection. Application frames carry
at most 16 MiB. An ordinary socket cannot carry admitted node traffic.

An inbound connection is untrusted until admission completes, and it cannot
hold resources other peers need. A TCP or Unix socket connection has 2 seconds to dial and
authenticate. A node authenticates at most 16 inbound connections at once and
at most 4 from one IPv4 address or IPv6 /64; it closes a further connection
from that source at accept. Local sockets share one source allowance. A quic-mesh node completes at most 64 inbound
handshakes at once, each within 5 seconds, and refuses further attempts.

## 4. Protocol-version 16 handshake

An admitted
carrier may introduce another enrolled node's identity and session as a hint.
The recipient establishes a separate end-to-end authenticated logical session
through the carrier before accepting that origin's names, grants or calls.
Both endpoints verify the TLS channel and signing proof independently of the
carrier. Direct and relayed sessions share the same membership, publication,
incarnation and grant checks.
The carrier forwards opaque protected bytes; its own credential cannot attest
to another node's identity. Circuit identifiers, ordered byte offsets and the
carrier's exact publication fence replay and endpoint reuse. Carrier loss
closes its dependent logical sessions and pending admission attempts.

One carrier can join every pair of a cluster at the design bound: a node holds
up to 128 relayed sessions of its own, and forwards up to 128 circuits for each
peer it is connected to, at most 8 of them between the same two peers. A node
opens at most 16 relayed sessions at once and starts with one. The number grows
while sessions open about as fast as the fastest has, and shrinks when they are
slower or time out, so a cluster on busy hosts forms slowly instead of timing
out together. A node whose connection or relayed session table is full says so
once on standard error.

A new authenticated publication sends the origin's current local name snapshot,
including names whose transition gossip has aged out. Name updates are accepted
only from their exact authenticated origin session and publication. Delayed
outbound name intents read the canonical local map as each frame is written. Relay carriage preserves the selected channel's frame capacity and actor
request semantics.

The peers exchange a CBOR `NodeHandshake` record of at most 16 KiB after TLS.
The signer is 1984 bytes and the enrolment is at most 10 KiB. The
generated schema in `node_controls.hew` fixes the tags and widths of the version,
schema hash, feature flags, `NodeId`, incarnation, signer, enrolment and proof.
The 3373-byte proof signs, under the context `hew-node-admission-v2` (§2.5),
the concatenation of the 32-byte [TLS exporter](https://www.rfc-editor.org/rfc/rfc8446.html#section-7.5) for this connection
(label `EXPORTER-Hew-node-admission-v1`, empty context), and the canonical
record with its proof field set to empty bytes. On a direct connection the
dialling node sends its record first and the accepting node answers, because a
record can be larger than a socket's buffers. The accepting node also answers
a record whose version it refuses. A proof from another connection cannot be
reused, including after TLS key rotation.

The receiver MUST reject:

- oversized, malformed, duplicate, unknown, missing or trailing fields;
- protocol version other than `16`, which is checked before the fields whose size depends on it;
- an all-zero `NodeId`;
- session incarnation `0`;
- schema incompatibility;
- a `NodeId` that differs from the authenticated credential derivation;
- a proof with either part invalid, a mismatched or forged native enrolment, or an unauthorized
  workload identity;
- a lower-session replay;
- an equal-session attempt to revive a member that left.

An equal-session reconnect is admitted for a live member. For a member buried
DEAD at that session it is admitted to refute: the connection carries SWIM
alone and publishes nothing for the peer (see section 11). A strictly higher
durable session can replace an earlier connection and readmit a buried
member. Once membership retires a buried member (§11), its identity is
unknown again and any session is admitted as a new member.

Optional feature bit `5` (service sessions) acknowledges service offers per
peer session and retracts closed grants (§7.1). Nodes act on it only when both
records set it. It does not change the schema hash, so peers without bit `5`
can still complete the required bit `4` handshake.

Optional feature bit `6` (terminal fault, `HEW_FEATURE_SUPPORTS_TERMINAL_FAULT`)
selects the extended `MonitorDownWithFault` payload on monitor and link `DOWN`
frames (`HEW-WIRE-FORMAT-DOCTRINE.md` §1), carrying an optional nonzero actor
fault code alongside the base `MonitorDown` fields for crashed actors. Nodes
exchange the extended payload only when both records set bit `6`; it does not
change the schema hash, and peers without bit `6` exchange the base
`MonitorDown` payload.

Optional feature bit `7` (wait probes) lets a node send wait probes (§8.1) on
the connection. A node sends one only when the peer's record sets the bit; it
does not change the schema hash, and a peer without it never receives one.

Feature bit `8` (structural contracts, `HEW_FEATURE_STRUCTURAL_CONTRACTS`) is
required. A service grant carries a length-delimited structural contract
(language spec §7.2), and a node MUST refuse a peer whose record lacks the bit,
once the records are exchanged and before any admission step of §4.1.

Optional feature bit `9` (lookup, `HEW_FEATURE_LOOKUP`) says that the node
answers `CTRL_LOOKUP_REQUEST` and `CTRL_LOOKUP_RELEASE` (§7). A node sends a
lookup request only to a peer whose record sets the bit.

Optional feature bit `10` (refusal reasons) lets a refused call's reply carry the
interceptor's reason (core specification §2.1.4) as UTF-8 text after its reason
code, at most 4,096 bytes. A node sends the text only when the peer's record sets
the bit. It does not change the schema hash, and a peer without it receives the
code alone and reports an empty reason.

### 4.1 One connection per peer

Two nodes can dial each other at once. Both ends MUST keep the same connection
and close the other, and neither may lose the other's member while they switch.
The node whose `NodeId` sorts lower (bytewise) is the pair's *initiator*.
The other is the *responder*. In a crossing, the connection the
initiator dialled is kept.

The responder settles a same-session admission against the peer's published
connection by this crossing rule: if the two were opened from opposite ends
and their admissions overlapped on the responder, the initiator's dial is
kept; otherwise the newer connection replaces the older, so a redial still
replaces a half-open connection. A relayed circuit is not a crossing. Only one
end applies the rule: each end's overlap is measured on its own clock, and two
ends measuring separately can each keep the connection the other closed.

Feature bit `4` (responder commit) settles the pair through the responder. It
is the minimum cluster protocol: a node MUST refuse a peer whose record lacks
it, closing the connection once the records are exchanged and reporting that
the peer requires cluster protocol feature 4. Both ends see both records, so
both refuse, and neither keeps a connection or a claim for the other. Cluster
members are upgraded together: a node that predates the bit cannot join a
cluster of nodes that require it. Between two nodes that set it:

1. Once the channel is established and the peer authenticated, the responder
   reserves the peer's claim by the crossing rule and §4. If it yields or
   refuses, it closes the connection without sending a frame. Otherwise its
   first channel frame is its commit: an 8-byte big-endian, non-zero commit
   order that increases with each reservation the responder makes.
2. The initiator reserves nothing until the commit arrives, and closes the
   connection if it does not. Of its same-session connections to the
   responder, it keeps the one with the highest commit order, in whatever order
   the commits arrive; a lower one yields. Once its claim has moved to the
   connection, its first channel frame echoes the commit order. It then
   publishes and closes the connection it superseded.
3. The commit is provisional until the echo arrives. The responder publishes
   the connection, and closes the one it superseded, only after the echo. If
   the connection ends first, or its first frame is anything else, the
   initiator never switched: the responder abandons the reservation and keeps
   the connection it would have superseded. Until the reservation settles,
   that connection keeps carrying the peer's traffic at both ends.

So the responder switches before the initiator settles, and the initiator
switches before the responder closes anything; neither end closes a
connection the other still owns. The initiator never waits on the network
while holding a reservation, so the two ends cannot wait on each other. The
step costs the initiator half a round trip and the responder a round trip.

The records are bound into the channel transcript, so feature bits cannot be
altered without failing the handshake. Feature bit `1` advertises gossip, bit
`2` is reserved, bit `3` is retired and is not reused, bits `4` (responder
commit) and `8` (structural contracts) are required, and bits `5`–`7`, `9` and
`10` are optional (service sessions, terminal fault, wait probes, lookup,
refusal reasons).

## 5. Wire framing and schema

Transport framing carries CBOR wire frames defined by
`runtime/hew-runtime/schemas/envelope.cddl` together with
`runtime/hew-runtime/schemas/node-controls.generated.cddl`. The wire schema version
is `16`. A trapped reply can carry a version 2 failure diagnostic. Its
`stage` is `0` before the handler, `1` in the handler, `2` after the handler
or `nil` outside delivery. The stage survives omission of diagnostic detail.

Service offers, registry gossip, SWIM and monitor/link DOWN payloads use checked
internal Hew data declarations in `runtime/hew-runtime/protocol/node_controls.hew`. The frontend's closed
data plans generate concrete Rust value walks and CDDL through
`make node-protocol`. These walks use the same format-neutral `hew_codec`
Sink/Source implementation as developer wire types. Internal controls opt into
recursive unknown-field refusal; ordinary evolving user data retains its
existing policy. Runtime adapters continue to enforce grants, identity, terminal
reasons and size limits. Valid CBOR bytes remain stable; shared readers reject
malformed or trailing input. Other frame and handshake structures remain separate
pending the next protocol cutover.

Envelope key `5` carries the operation identity (§7.1) for a request,
reply status `0` (success), `1` (failure after admission or unknown admission),
or `3` (definitely not admitted), withdrawal tag `2`, or a wait probe
`[1, probe, hops]` (§8.1). Local dispatch indices
do not cross the wire. A receiver resolves the handler within the target actor
type before decoding the payload. Root declarations have no portable module
prefix; shared protocols use their declared module/package path.

Envelope key `8` is a remaining request budget in nanoseconds in
`0..=i64::MAX`, or `nil` for an untimed request. One-way frames and replies
MUST carry `nil`. A withdrawal has an exact target, positive request id, nil
source and budget, and an empty payload; a wait probe has the same envelope
shape with key `5` set to `[1, probe, hops]` (§8.1). Other combinations are
rejected.

A wire `location` is a CBOR map containing:

```text
{
    1: node-id bstr of exactly 16 bytes,
    2: non-zero exact actor serial or canonical role token,
    3: non-zero session incarnation no greater than u32::MAX,
    4: target kind (0 = direct actor, 1 = stable role)
}
```

Unknown versions, duplicate or unknown map keys, malformed lengths, zero fields,
unknown target kinds, invalid reason tags, and truncated CBOR MUST be
rejected without state mutation.

Actor-message bodies use the per-type `#[wire]` CBOR schema. Message and reply
types crossing a node boundary MUST satisfy the compiler's serializability
requirements.

## 6. Route publication and stale checks

The routing table maps a key-derived `NodeId` to the receiver-local route slot,
connection owner, and durable peer session. Publication occurs only after
transport authentication and handshake admission complete.

Every send, ask, monitor, or link operation resolves the carried `NodeId` to the
current published route, compares the carried session incarnation, and validates
the semantic target. Direct actors resolve by exact allocation serial. Roles
resolve through the canonical owning supervisor and select one exact worker
incarnation. Every admitted call freezes that worker and its codecs; dispatch
rechecks the grant without resolving a replacement or replaying the request.
It MUST fail closed if identity, session or authority differs.

A same-key restart with a higher session fences every earlier location, even if
the replacement process deliberately reuses the same scalar target identity. The exact
public error is `StaleRef`.

When a connection is superseded, the previous connection loses data-plane and
control-plane authority immediately. Payload-carried route hints never restore
that authority.

### 6.1 Send queue and stalled peers

Each connection has one send queue. Frames leave it in the order they were
accepted, one writer at a time, and no sender waits for another connection's
peer. Failure-detector messages use a lane of their own, which is written before
the next queued frame and holds 16 messages; a new one replaces the oldest. A
long queue therefore does not make a live peer look dead.

A connection whose peer accepts no byte for 10 seconds is closed, on TCP, Unix
sockets and QUIC alike. Unsent data is bounded at 64 MiB per connection. At
that point:

- a new call to the peer waits, as a suspended turn, for room or for its own
  expiry;
- a new request from the peer is refused with `WorkerAtCapacity`, while requests
  already admitted still get their reply;
- a circuit forwarded to the peer waits at most 1 second and is then closed. That
  wait can delay the connection it came in on and its other circuits, but does
  not close them.

Refusals, notices and other control frames, whose senders cannot wait, are
bounded at 64 MiB of their own. A peer that leaves more than that unread loses
its connection. That is about 150,000 ordinary notices, so one actor's death
closes the connection to a node that holds more watchers of it than that. A name
published, moved or withdrawn while the peer is connected counts towards this
bound; the list of names sent when it connects does not. The bounds are checked
as a frame is accepted, so concurrent senders can pass one by the frames they
were already encoding.

A call that ends before its first byte is written leaves the queue and reports
that it was not sent, whether it expired, was cancelled or lost its connection.
Once its write has begun, the outcome is uncertain.

At most 64 connections are written at once on a node. If the peers of that many
stall together, other queues wait until one of them moves or is closed.

### 6.2 Message size and route capacity

Local actor calls transfer ordinary values without wire serialization or a
transport-derived size cap. `#[wire]` supplies the portable codec; it does not
restrict a local value to a network frame's capacity.

A remote route checks the complete encoded frame, including the body, handler
identity, locations and envelope metadata, before consuming a cipher nonce or
writing bytes. Encoded expansion counts toward the same 16 MiB limit on TCP
and QUIC, including through a relay.

An oversized request reports `ActorError.MessageTooLarge`. A reject-policy
call or mailbox submission instead returns its sealed unaccepted request as
`ActorError.Rejected`, with `SendError.MessageTooLarge`. It can be redirected
to a compatible local actor through the existing `.to(target)` operation.
The destination handler has not claimed that request. Other pending or later
calls keep their connection and authority.

An oversized successful reply or declared handler error reports
`ActorError.MessageTooLarge` through a bounded terminal failure. The handler
has already run; its reply is released once and is neither truncated nor
replayed. Only `Rejected` returns an unaccepted request for safe resubmission.
Other error variants alone establish neither handler execution nor permission
to repeat a call. Hostile inbound frames still obey the bounded transport
length checks and authenticated decoding rules.

## 7. Registry and names

`Node.publish(name, actor: A, visibility: ...) -> Result<Publication<A>, PublishError>`
binds a name to a local actor handle, its type and its service contract, with
or without a running node. The visibility is local (this process only),
cluster (every admitted member) or a peer filter
(`Visibility.Filter(fn[nowait, send](PeerInfo) -> bool)`), admitting only the
members for which the predicate returns `true`. `PeerInfo` carries
`id: NodeId` (the requesting peer's authenticated node identity) and
`region: string` (the peer's admitted region, or `""` when admission metadata
is absent). Publishing fails with `PublishError.InvalidName` for an empty name,
one holding a NUL or a cluster-visible name longer than 1,024 bytes of UTF-8,
and with `PublishError.Dead` for an actor that has ended. Only cluster
visibility announces a direct or stable-role `Location` in the authenticated
registry, including for names published before startup. A filtered name is never
advertised in the registry or in gossip, and only an admitted caller receives a
grant for it. The name is not secret from the peers a caller asks (below).
There is no separate registration verb.

`Node.lookup<A>(name) -> Result<A, LookupError>` returns an ordinary actor
value. A local name returns the local handle. A remote name is resolved by an
authenticated lookup request, naming the name and the caller's contract for
`A`. When the caller's registry records the publishing node and that node's
connection supports lookup, the caller sends one request, to that node.
Otherwise the caller does not know the publisher, as for every filtered name
and for a cluster name it has not yet learnt, and it sends the same request to
every connected, admitted peer that advertises lookup (handshake bit `9`, §4).
Each of those peers therefore receives the name and the contract, including
peers that hold no such publication or that the filter excludes. The lookup
returns the first grant. Without one, it completes when every request has been
answered or its connection has been lost, or when the caller's deadline
expires. The publishing node checks the publication's visibility
against the requesting session and the contract against the published one
(language spec §7.2), and answers with a grant for the requesting session or a
refusal. A caller outside the visibility receives `LookupError.NotFound`, the
same answer as for an unknown name. An incompatible contract receives
`LookupError.TypeMismatch`. A visible, compatible publication without a free
grant slot returns `LookupError.AtCapacity`. A grant obtained by lookup has the
same authority rules as an export grant (§7.1). `A` must be an actor type or an
interface, and instantiations of one generic actor are different types.

`CTRL_LOOKUP_REQUEST` carries a request ID, name and required contract.
`CTRL_LOOKUP_RESULT` echoes that ID and carries status 0 (granted), 1
(not found), 2 (type mismatch) or 3 (at capacity). Only a successful result
carries a grant. `CTRL_LOOKUP_RELEASE` identifies the original request in the
authenticated recipient session. It cancels pending admission or returns
the grant, including when cancellation crosses the result in flight.
Stopping a remote handle releases that import. The issuer retains control
of the actor's lifetime. A monitor or link made through a handle obtained by
lookup keeps the grant while it lasts, so the grant returns when the handle and
every such observation are gone.

The `Publication` is a resource. Closing it, or letting it leave scope,
withdraws the name locally and from the registry and revokes every grant
issued through it: a later call on a handle obtained by lookup answers
`ActorError.Dead` within one round trip. Completed direct actor shutdown
withdraws its publications even while handles remain. Its grants then serve
only to observe how the actor ended (§9.1), and give way when a new grant needs
their slot. A role publication
survives worker replacement and is withdrawn when its stable owning supervisor
completes shutdown.

Names are discovery aliases, not identity:

- each `Node.publish` returns an independent `Publication<A>` lease;
- publishing the same name for the same live actor, type and non-filtered
  visibility (`Local` or `Cluster`) appends an independent lease and selects
  the newest entry for subsequent lookups; closing one duplicate lease revokes
  only grants issued through that lease and leaves the name available while
  another lease remains open;
- publishing the same name with a different actor, a different visibility or a
  filter predicate replaces the active binding for future lookups (earlier
  leases remain live until closed or the actor ends, and closing them still
  revokes grants issued through them);
- a `Location` observed in the registry is metadata and grants nothing;
- direct actor death makes its direct location stale;
- role worker replacement preserves the role location and existing live grants;
- registry add and remove operations carry the exact `Location`.

Registry gossip from an unauthenticated, unverified, stale, or superseded
connection MUST be rejected.

### Filter evaluation and grant limits

`Visibility.Filter` is experimental (language spec §1.2). A filter predicate
runs once per lookup on a bounded admission worker on the publishing node. It
cannot wait or declare a failure, and every capture must be `Send`. Do any
waiting before publishing and capture the result. A trap or an evaluation that
exceeds the node's filter budget denies the lookup with `LookupError.NotFound`.
The budget is the CPU time the predicate uses, counted from the call. Waiting
for a processor on a busy host is never charged. A lookup still undecided 30
seconds plus one budget after it reaches the publisher is denied as an overrun,
whether its predicate is blocked or it is waiting behind other lookups. The
publisher queues up to 256 lookups for its admission workers and denies more
with `LookupError.NotFound`. After a trap or an overrun, it abandons the
result, records a local publication-filter event and continues serving
requests. A full queue records one event for each publication it denies, and no
more for that publication until the queue has emptied. The publisher also
denies a lookup when it cannot start a thread to run the predicate. It records
one such event for each publication until a worker runs again.
`std.net.cluster.watch()` signals the change. The publisher's
`cluster.snapshot().filter_events` holds the latest 64 events in order. Each
`PublicationFilterEvent` carries the publication `name`, the requesting `peer`
in `NodeId.display()` form and a `reason` of `"trap"`, `"budget"`,
`"queue_full"` or `"no_worker"`.

The node reads these deployment settings once at startup.

- `HEW_NODE_FILTER_BUDGET_MS` sets the per-evaluation budget in milliseconds
  of CPU time (default 50). Windows measures CPU time in ticks of about
  16 ms and allows one more tick.
- `HEW_NODE_GRANT_LIMIT` sets the maximum simultaneous grants per recipient
  node identity (default 64, capped at 255). Lookup grants and explicit
  session exports share the node's 256 slots. Opening another connection
  does not increase a recipient's quota. The end of a recipient's session
  frees its grants (§7.1).

Both settings accept positive 32-bit unsigned integers. Missing, malformed
or zero values select the defaults. Only after visibility and type admission
can a remote lookup return `LookupError.AtCapacity`, meaning the publication
exists but the recipient or node has no free grant slot. An excluded peer
still receives only `LookupError.NotFound`.

### Membership and naming observation

`std.net.cluster.snapshot()` returns a copied `Snapshot` containing the local
`Member`, known `members` and all known `registrations`. A `Member` carries the
canonical `NodeId`, durable `session` and `State` (`Alive`, `Suspect`, `Dead` or
`Left`). A `Registration` carries a name and exact discovery `Location`.
`Snapshot.local_registrations()` selects registrations of the local identity.
These are current local observations, not quorum or liveness guarantees. The
membership and name collections do not form a cross-collection transaction.

`cluster.watch()` returns an instance-bound `Subscription` with `initial`,
`changes: Stream<()>` and `snapshot()`. Subscription precedes the initial read:
a concurrent change is visible in that read or leaves readiness queued,
possibly both. Readiness coalesces and consumers re-read snapshots; this is not
a lossless departure/join event log. Each node admits at most 64 live
subscriptions and reports `ObserveError.Limit` beyond that bound.

`cluster.wait_registered(name)` waits cancellably for a current discovery
location. `cluster.wait_departed(member)` waits until that exact identity and
durable session is absent, dead or left; a higher-session rejoin does not hide
the predecessor's departure. Neither operation mints actor authority. Both
subscribe before checking, use ordinary stream waits and release their
subscriptions on completion or scope cancellation.

A subscription never adopts a replacement node instance. Snapshot reads report
`ObserveError.NotRunning` when admission closes. The changes stream reaches EOF
after owned network workers and teardown finish, with any queued readiness
consumed first. `subscription.wait_shutdown()` drains that stream to completion
and remains cancellable by its enclosing scope. It does not request shutdown.
Global snapshot and watch creation require a running node.

## 7.1 Supplied service grants

`Node.peer(id: NodeId) -> Result<net.PeerSession, NodeError>` selects a
currently authenticated node session. It does not dial. Obtain the identity from
a discovered `Location.node_id()` or an authenticated membership snapshot.
The peer proves possession of the corresponding signing key at admission.
The peer handle binds the
local and remote `NodeId` and session incarnations. A discovered identity alone
grants no actor access: the issuer must still offer an actor interface.
`Node.connect(address)` retains its existing discovery and connection behaviour.

`peer.export(actor)` suspends until the recipient acknowledges admission of an
offer, then returns a resource `net.Export<A>`. The issuer owns a bounded grant
record naming the recipient, both sessions, semantic target and portable
handler wire identities, including canonical generic arguments. A direct export
binds its exact actor incarnation; a role export binds the canonical role and
its owning lifetime. Role interface checks use the declared actor specification,
so an empty worker slot does not require a substitute worker. Keep the returned export resource alive while the
recipient needs admission: discarding it or leaving its scope revokes the grant
through ordinary affine cleanup. For example:

```hew
import std.net;

actor Store {
    #[wire]
    receive fn get(key: string) -> string {
        key
    }
}

fn offer(peer: net.PeerSession, store: Store, done: Stream<i64>) {
    let export = peer.export(store).expect("offer admission");
    let _ = done.recv();
    export.close();
}
```

The recipient's cancellable
`peer.receive_service<A>()` waits for an offer and returns an ordinary actor
value `A` inside `Result<A, ActorError<Never, Never>>`. An incompatible offer for the requested service fails
promptly with `ActorError.Refused("incompatible service contract")`
(`ServiceError.Incompatible` through `std.net.service`). A receive waits past unrelated
services under ordinary scope cancellation and deadlines. An exact match
takes priority among queued offers and among pending receives. Unmatched
offers stay queued and can be received in a different order from publication.

An operation's declaration combines its service owner and handler name.
For example, a client importing an interface annotated with
`#[wire(owner = "original.Worker")]` as `api.Worker` requests
`original.Worker.compute`. The import alias and the client's package name
do not participate. The owner identifies candidate grants within an
authenticated session. The client still needs a compatible grant.

Each operation carries its dotted declaration and its contract: concrete
type arguments, ordered parameters, reply, declared failure and the graph of
payload schemas they reach. Each payload type is named by its declaration
name without its module, so one contract cannot reach two types with one name
(`E_WIRE_SERVICE_CONTRACT`). A tagged field or variant is identified by its
number and its text key together: the `#[serial(key)]` value or the
case-converted declared name (language spec §7.2). A key found at another
number on the other side is a changed number, even when both numbers are
still in use. A named
payload field is identified by its encoded key. Local dispatch order, actor
state and method bodies do not participate. The issuer session and service
owner select candidates. A provider must offer every operation the client
requests with a contract structurally compatible with the client's (language
spec §7.2): optional fields added with fresh numbers, optional fields removed
with their numbers reserved, added operations and added variants of `#[open]`
enums all pass, and every breaking change fails with the typed incompatibility refusal above.
Among candidates, an identical set wins first, then the earliest compatible
one. This comparison does not establish that the implementation fulfils its
business promises.
Different generic specializations are incompatible even when
they share a handler declaration.
Imported actor methods use ordinary named or positional arguments and the same
completion-call results as local actor methods. Every
request and reply uses the actor's checked wire codec. Native handles cannot be
transferred as payloads or forwarded as service descriptors.

A new export through a nested supervisor requires its containing supervisor's
declared interface metadata to be available. While that owner is absent during
replacement, export returns `StaleRef`; stable role identity and existing grants
remain valid. New export can succeed again after owner restart. Making descendant
interface metadata available throughout that gap remains follow-up work.

The receiver MUST validate the current authenticated publication, recipient and
sessions, active grant, selected live actor incarnation and exact handler before decoding
or mailbox admission. Queued dispatch MUST recheck the same authority when it
claims the request. Closing `Export` revokes future claims; an already claimed
request may finish. An actor becomes capability-only at its first export and
remains so for that incarnation: raw locations, names, asks, sends and new link
or monitor requests cannot bypass a grant after revocation. Previously admitted
observations settle through their existing owners. Local calls retain their
normal actor contracts.

Equal-session reconnect permits new calls through the current publication. A
pending call or monitor/link setup acknowledgement remains bound to its original
publication; it cannot replay or migrate its reply onto a replacement
connection.

Between two nodes that both set handshake bit `5`, a service offer belongs to
the recipient's session rather than to one connection:

- The issuer sends the offer (`CTRL_SERVICE_OFFER`) on the session's current
  publication and sends it again, with the same grant and request identifiers,
  on each successor publication of that session until the recipient
  acknowledges it. Losing a connection does not fail `export`; a session change,
  node shutdown or the operation's deadline does, and membership burying the
  recipient session (DEAD or LEFT) fails it with `Partition`.
- The recipient identifies an offer by its issuer session and grant. A repeated
  offer it still holds or has already imported is acknowledged as accepted again
  and is not imported a second time; the same grant with a different target or
  interface is refused. It remembers at most 256 imported grants. At capacity,
  a new session-scoped import is refused with `WorkerAtCapacity` before any
  value is delivered; duplicate offers are still acknowledged. A retraction or
  replacement of the issuer session frees history capacity, and so does the end
  of that session (see below). A queued offer
  remains queued when a receive is refused for capacity, and a waiting receive
  remains pending when a new offer is refused.
- A `peer.receive_service` wait belongs to the issuer session and survives the
  loss of one connection. Membership burying that session fails it with
  `Partition`.
- A recipient session ends for the issuer when membership records it LEFT, or
  when membership retires it after burying it DEAD (§11). The issuer then frees
  every grant the session holds, whether from an export or a lookup, with its
  retractions and queued offers. A session that is buried DEAD and refutes
  before retirement keeps its grants. One that returns after retirement is a
  new member: a handle it obtained by lookup before then answers
  `ActorError.Dead`, and a handle from an export is refused.
- Closing an `Export` revokes the grant at the issuer and sends
  `CTRL_SERVICE_RETRACT` naming the grant and its target. The recipient removes a
  queued offer for that grant, so it can no longer be received, and forgets the
  grant. The issuer repeats its retractions on each successor publication of the
  recipient session, keeping at most the 256 most recent until that session is
  replaced. A retraction does not revoke a value already received; the issuer
  refuses its calls.

With a peer that does not set bit `5`, the issuer binds each offer to the
publication it was sent on and fails `export` with `ConnectionDropped` when that
connection is lost, and it sends no retraction. A closed grant that peer has
already queued stays receivable there, and every call on it is refused
`Unauthorized`. A receive wait still belongs to the issuer session. A node
session change, actor retirement or node shutdown makes old descriptors stale.
A provider exports the operations of its named interface, or the set of
`#[wire]` receive handlers when it names no interface. That set MUST be
nonempty. A receive requires a complete wire interface. The checker refuses
a concrete import type with any local-only receive handlers. An imported value MUST NOT be offered onward: `peer.export` returns
`ActorError.RoutingFailed` for it without sending an offer.

Lifecycle requests on an imported value do not reach the issuer. `stop` or
`terminate` releases the recipient's grant for that value and its copies:
later calls return `ActorError.Dead`, submissions are rejected with their
request, and `stopped` completes at once. The issuer's actor, its export
record and other grants for it are unchanged.

Service acquisition and remote service calls are native-only; WebAssembly targets
report the distributed-platform refusal at source.

## 8. Messaging and asks

Calling a handler on an imported actor value uses the same completion-call
syntax as a local actor value. The call creates a request identifier, sends the
typed request, suspends the caller and resumes with its `Result` and
`ActorError` envelope. `mailbox(actor)` selects submission-only delivery and
returns `ActorError<Never, Req>` on failure. Only a definite rejection returns
the original request.

An ask's effective expiry is the earliest incoming request budget, active
scope expiry and explicit timeout. Setup, payload encoding and transport send
admission consume the budget. The sender stamps the remaining budget after
send admission; the receiver establishes a local monotonic expiry on receipt,
before payload decoding and actor admission. Absolute clocks are never sent
or compared. Transit and a blocked transport write cannot be measured across
independent clocks, so this is a relative budget, not a shared-clock deadline.

A caller's expiry or cancellation MUST NOT wait for another sender or for the
peer to accept bytes. Request submission rechecks its remaining budget after
reaching the front of the send queue. Withdrawal is submitted without waiting
for network completion; a frame already being written finishes in order or
faults the channel.

An expired request MUST NOT start a handler. On caller abandonment or expiry,
the sender also attempts one authenticated withdrawal on the original
connection publication. The receiver matches the exact local target, request
id and authenticated connection publication in its existing inbound owner.
A different peer, node session or replacement connection cannot withdraw that
request. Withdrawal is idempotent and best-effort; receiver-side expiry still
applies if it is lost. It removes queued ownership, while a claimed handler
remains actor-owned and any late reply is released. No retry is automatic.

A claimed handler carries the remaining expiry through suspension, ordinary
calls and child tasks. Nested local, local-Node and remote calls and waiting
I/O cannot extend it, and once it is exhausted each fails with its visible
deadline error, `ActorError.TimedOut` for a call (language spec §4.5.1). The
handler itself is never unwound by the caller's expiry. Required payload
and late-reply cleanup is shielded from the abandoned request expiry; cleanup
may establish its own explicit deadline. Timeout and
partition leave the remote outcome uncertain; neither undoes a mutation.

Inbound asks use the actor-call readiness protocol without retaining an OS
thread while waiting. A node admits at most 64 pending inbound asks for one
exact actor incarnation; saturation returns `WorkerAtCapacity` without
dispatching the request. Another destination retains its own capacity. A
declared mailbox bound still refuses full-mailbox admission independently.
Node shutdown refuses new requests and waits up to 5 seconds for the requests it
has admitted to finish and for their replies to be written. It then cancels the
remaining observations and releases their request/reply ownership.

Pending asks are owned by one reply table. Connection loss, SWIM death, local
shutdown, cancellation, timeout, version mismatch, stale identity, and explicit
peer rejection resolve through that authority. A terminal resolution removes
the request exactly once; a later reply or failure signal is ignored.

Distributed operations MUST return typed failure rather than fabricate success
or wait indefinitely after the route is known dead. Under every partition
policy, a new request to a member the failure detector has buried (DEAD or
LEFT) fails with `Partition` before encoding, even while its connection stays
open, until the member is readmitted.

### 8.1 Wait cycles across nodes

A completion call to an imported actor takes part in wait-cycle detection as a
local call does (language spec §5.7). A node cannot read another node's turns,
so it follows the request instead. When a waiting turn's set of stuck turns
waits on exactly one remote ask, the node sends a wait probe after that ask:
an envelope with the ask's target and request id, no source, no payload and no
budget, whose field 5 is `[1, probe, hops]`. `1` is the probe format version,
`probe` a nonzero random identifier and `hops` the number of nodes it has
crossed, at most 64. A receiver matches the probe to its inbound ask for the
same target, request id and connection publication, as for a withdrawal. If
the actor serving that ask is stuck, and its set waits on exactly one remote
ask, the receiver forwards the probe after that ask with `hops` raised by one;
otherwise it drops the probe. A node forwards a given probe from a given actor
at most once.

A probe that returns to a set holding the turn that started it has found a
cycle. The starting node reads that set again, and if it still waits on the
same remote ask, that ask is the wait that closes the cycle: its turn crashes
with `CrashKind.WaitCycle`, as for a local cycle. When two turns
of one cycle start probes, the turn reached by the smaller probe sends its own
again, so only the larger probe closes the cycle. A set that waits on two or
more remote asks is never probed, since either could reply. Probes are
best-effort: a lost probe leaves the cycle waiting until a deadline, a
partition or a later probe ends it.

## 9. Monitors and `DOWN`

Watcher-side monitor and link registrations share one `MonitorState`
observation authority. Target-side remote watcher entries exist only to fan
terminal control frames back to the owning watcher.

`monitor(remote_pid)` returns `Result<MonitorRef, LinkError>`.
`MonitorRef.id()` borrows the resource and returns its stable `MonitorId`;
`MonitorRef.close()` removes the registration. Observation identifiers are
non-zero `u64` values, never reused, and exhaust only after issuing
`u64::MAX`.

Monitor and link notifications share `std.failure.DownTarget`: `.Local(u64)`
for a process-local actor, `.Remote(Location)` for the complete remote
identity, and `.Role(u64)` for a stable local supervised role with no current
actor incarnation. `CrashNotification.target` replaces the earlier `actor_id`
field; imports of `DownTarget` move from `std.link_monitor` to `std.failure`.

An actor receives monitor termination through one typed hook:

```hew
import std.failure.{DownTarget};
import std.link_monitor.{DownNotification, DownReason};

actor Watcher {
    #[on(down)]
    fn on_down(note: DownNotification) {
        match note.target {
            DownTarget.Remote(location) => {
                println(f"remote actor down: {location}");
            }
            DownTarget.Local(serial) => {
                println(f"local actor {serial} down");
            }
            DownTarget.Role(token) => {
                println(f"local supervised role {token} has no occupant");
            }
        }
        match note.reason {
            DownReason.Stopped => println("clean stop"),
            DownReason.Terminated => println("terminated"),
            DownReason.Crashed(_) => println("crash"),
            DownReason.MonitorLost => println("partition"),
            DownReason.LocalShutdown => println("local shutdown"),
        }
    }
}
```

The delivered `DownNotification.monitor` MUST equal the originating
`MonitorRef.id()`. Clean exit, crash, partition, SWIM death, and local shutdown
each produce at most one terminal claim. The first valid terminal claim removes
the observation before mailbox delivery, so duplicate frames and close-versus-
DOWN races cannot produce a second notification.

The copied mailbox payload has one owner and is freed exactly once after hook
dispatch, no-hook discard, or mailbox shutdown drain.

Closing a monitor delivers no `DOWN`. Close, watcher-node death, actor teardown,
and node shutdown MUST leave the corresponding watcher-side and target-side
tables empty.

### 9.1 A terminal `DOWN` needs certainty

A terminal `DOWN` cannot be taken back, so a monitor or link ends only when the
target's fate is settled: the target's node reports its end, the peer is ruled
DEAD or LEFT, or the peer comes back as a new session. Suspicion alone ends
nothing. An ask may still fail fast on suspicion, because it can be retried.

When a connection drops while a running failure detector counts the peer ALIVE
or SUSPECT at the same session, the watcher holds the observations that
connection carried, and the target drops the peer's registrations. Then:

- The peer reconnects at the same session: each held observation moves to the
  new connection and registers with the target again, with its original grant
  and identifier. A target that ended meanwhile answers with its ordinary
  terminal notice, so the watcher learns the real end, whether or not the
  actor's names ended with it. A refused registration ends the observation as
  `MonitorLost`: the publication the grant came from was closed while the
  target ran, or the target no longer exists.
  A link's two ends register again independently; each end's registration is
  authorized by the other end's observation. A node remembers the last 1,024
  link ends that ended or were unlinked there. It answers a registration for
  one of them with that end, and for an unlinked one with a clean end, so the
  linked actor does not crash.
- The peer is ruled DEAD or LEFT at that session, or a new session of it is
  admitted: every held observation ends as `MonitorLost`, and a linked actor
  crashes with `PartitionDetected` unless its link was made with
  `LinkPartition.Unlink`.

Without a running failure detector nothing would rule on the peer, so a
dropped connection ends its observations at once, as `MonitorLost`. A monitor
or link set up while no connection to the peer is live has nothing to hold
and reports at once, as setup on an unreachable target does (HEW-SPEC-2026
§5.7.1).

## 10. Links

Cross-node links use the same observation identifier allocator and route/session
validation as monitors. A link request carries the exact linker and target
locations plus the link's partition choice: `policy_tag` 3 for the default
`LinkPartition.Crash`, and 0 for `LinkPartition.Unlink`. A receiver reads any
tag other than 3 as `Unlink`, which is what earlier nodes meant by every other
policy.

A link reports what a local link reports (HEW-SPEC-2026 §5.7.1). A crash of
either end delivers a system exit to the actor at the other end. A clean stop,
a termination and the local node's shutdown deliver nothing. A partition,
ruled as in §9.1, delivers a system exit with `PartitionDetected` under
`Crash` and only removes the link under `Unlink`. Link clean exit, crash,
partition, unlink, and shutdown cleanup are claimed by the same lifecycle
authority used for monitor observations.

### 10.1 Supervision stays on its node

A supervisor supervises actors on its own node only. Neither this
specification nor HEW-SPEC-2026 defines a remote child, and none is planned:
restarting an actor on another node needs a membership and placement layer
that Hew does not have.

Recovery across nodes is composed from local parts. Each node supervises its
own actors, and an actor that depends on a remote one monitors or links to it
(§9, §10). When the remote actor goes down, the local actor decides what to
do: look the name up again in the registry, wait for the peer to rejoin
(§11), or fail and let its own supervisor restart it.

```hew,ignore
import std.link_monitor.{DownNotification};

actor Client {
    #[on(down)]
    fn on_down(_note: DownNotification) {
        // The remote service is gone. Fail, and let this node's
        // supervisor restart the client, which looks the service up again.
        panic("lost the service");
    }
}
```

### 10.2 Sharing work across nodes

`std.work` is the composed form of §10.1 for a queue of independent jobs. It
adds no protocol: it uses registry names (§7), supplied service grants (§7.1)
and membership observation (§7, §11).

- A hub's `work.map(name, …)` registers `work.hub.<name>`. A helper's
  `work.serve(name, …)` registers `work.helper.<name>.<node id>` and waits for
  the hub's grant.
- The hub offers each registered helper session its own lane actor through
  `peer.export`. The lane's interface carries the job and result types as its
  generic arguments, so a helper that asks for a different specialization is
  refused (§7.1). Jobs and results cross as CBOR.
- A job taken through a lane is leased to that lane. When the helper's member
  session is buried (DEAD or LEFT, §11) or its registration is withdrawn, the
  hub revokes the lane's grant and returns the lane's jobs to the front of the
  queue. A job returned three times fails the hub's `work.map`.
- The hub settles a job with its first result and drops later ones, so the
  map's consumer sees each result once while a job may run more than once.
- When the source is exhausted and every job is settled, each lane answers
  `Closed`; the hub then revokes the grants and `serve` returns `Ok`.

A job held by a helper that stays a live member is never reclaimed: a lease
ends only through burial or withdrawal. Remote work is native-only (§12).

## 11. Membership, burial, and rejoin

SWIM membership is keyed by `NodeId` and durable node session. SWIM's own
incarnation orders membership updates within that node session.

SWIM control payloads (`SwimControl` in `node_controls.hew`) carry
`msg_type`, the sender's session and incarnation, an optional `target`
session and piggybacked gossip. A receiver accepts a frame only when `from`
is the connection's authenticated peer and `target`, when present, is an
admitted session:

- `PING` (1) is answered with an `ACK` (2).
- `PING_REQ` (3) names the probed member in `target`. The relay sends that
  member a `PING` and, when the member's `ACK` arrives within
  `ping_timeout_ms`, forwards an `ACK` to the requester with `target` set to
  the member, once per request.
- An `ACK` with `target` set is a forwarded `ACK`. It is an ordinary `ACK`
  from the relay, and it counts as contact with the target only when it
  answers a `PING_REQ` the receiver sent that relay about that target within
  `ping_timeout_ms`, once per request; an unsolicited one is not contact.
  Its `incarnation` is the relay's and is never applied to the target.

A node that predates forwarded ACKs never forwards, so a requester probing
through it sees no indirect answer, as before. It validates `target` on a
forwarded `ACK` like any other and treats the frame as a plain `ACK` from the
relay. The payload schema is unchanged.

A PING, ACK or `PING_REQ` is an ALIVE claim by its sender at its stated
incarnation. A member suspected or declared DEAD at or above its own
incarnation refutes by advancing its incarnation. Every SWIM frame sent to a
member its sender holds DEAD leads its gossip with that member's DEAD entry.
The entry takes one of the frame's `max_gossip_per_msg` slots but not the
event's retransmit budget, so a buried member that stays connected learns of
its burial and refutes it even when every gossiped copy was lost.

A member is suspected when a direct probe stays unanswered past
`ping_timeout_ms`. With `N` members and protocol period `P`, a member silent
since its last contact is probed within `(N-1)·P`, and its probe is overdue
at the first period strictly past the timeout, so it is suspected within
`(N-1)·P + (⌊ping_timeout_ms / P⌋ + 1)·P` of the last contact while the
failure detector is cold. A warm detector (at least 10 contact intervals)
also requires `φ > 8`, which can delay suspicion further; see
[failure-philosophy](./failure-philosophy.md#detection-time). A SUSPECT member
becomes DEAD at the first period strictly past `suspect_timeout_ms` after its
last contact, and never in the period that suspected it.

A DEAD or LEFT member is buried. Within its durable session it returns only
through its own SWIM traffic or gossip at a strictly higher incarnation, which
may report it ALIVE or SUSPECT; a reconnect, or any claim at or below the
buried incarnation, cannot revive it.
A strictly higher durable session can be admitted. Either readmission clears
quarantine and then resumes registry and routing publication.

A member buried DEAD while it was still running does not know it was buried.
When it reconnects at the same session, the burying node admits the
connection to refute: it carries SWIM frames alone, with no route, membership,
name, service or actor traffic published in either direction, and every other
frame the member sends is dropped. The burying node opens it with a `PING`,
since a member that buried it in turn never probes it. The member learns of
its burial from the obituary, refutes, and its refuting frame readmits it and
publishes the connection. A refuting connection closes when it carries more
than 1024 frames or a frame larger than 64 KiB, when the member is not
readmitted within `suspect_timeout_ms`, or when the burial is retired.

A member told by a peer that it is DEAD answers once per local incarnation on
that connection: a SWIM frame carrying its refutation, then its registered
names, which the peer dropped. The refutation goes first, so the peer has
readmitted the member before the names arrive.

A member can return without having heard of its burial: another node reports
both the burial and the refutation, or the refutation answers another node's
obituary. A node that readmits a connected member, or publishes a refuting
connection, therefore sends it a `GOSSIP` frame with a DEAD entry one below the
incarnation that readmitted it. The member answers this notice even if it has
answered an obituary at the same incarnation, because the peer drops names that
reach it before the connection is published. It does not advance its
incarnation again.

Quarantine blocks sends, asks, monitors, and links until a valid readmission.
SWIM frames are not blocked, so the protocol can reach a buried member.

A buried member is retained, then retired. Retention starts when the node first
sees the member DEAD or LEFT: a LEFT member is retained for one
`suspect_timeout_ms`, long enough for its departure to be gossiped, and a DEAD
member for ten (30 s by default), the window in which the burial rules above
apply. At most 64 buried members are retained, the size of the gossip window;
beyond that the oldest burial is retired first, so churn through node ids that
never return uses bounded memory. A buried member whose connection is still
published is never retired: that connection carries its obituary and can
readmit it.

Retirement forgets the member: its membership entry, durable session, failure
detector, pending gossip and quarantine, its identity claim and session replay
fence, and its admitted routing session. Its receiver-local route slot can then
be assigned to another identity. A location on a retired discovered peer
resolves as a stale reference rather than a partition. Retirement wakes node
observers once and reports no second departure: an observer already saw the
member DEAD or LEFT, and now sees it absent. A retired node that returns,
whatever its session, is admitted as a new member at incarnation 1 and
refutes any burial other nodes still hold through the usual SWIM rules.

This includes a node that left. A node leaves as it stops, so a redial
normally finds nothing listening. If it is still reachable, for example
because its leave was gossiped while it kept running, a redial at the same
session is refused during the LEFT grace. After the grace, the redial
succeeds and the node is admitted as a new member. A longer DEAD window would
not help a disconnected buried member: its gossip is not accepted without a
published connection, so the window would only lengthen its outage.

## 12. Native-only target posture

Distributed nodes, remote messaging, authenticated transports, registry gossip,
SWIM, monitors, and cross-node links are native-only. The wasm32 checker rejects
these surfaces. There is no wasm networking shim and no success-shaped fallback.

## 13. Configuration example

An operator creates one cluster authority with `hew node authority --key authority.key`,
loads each public credential with `hew node identity --key node.key`, and issues
an enrolment with `hew node admit --authority authority.key --credential HEX
--output node.enrollment`. Where the operator holds the node's key, one command
creates the key and its enrolment: `hew node admit --authority authority.key
--key node.key --output node.enrollment`. The authority key remains with the operator.
Each node installs its own identity and enrolment; peers authenticate under that
same root.

```hew,no_run
import std.os;

fn main() {
    var config = NodeConfig.at("tcp://127.0.0.1:9000");
    config.key = "server.key";
    config.cluster = os.env("HEW_NODE_CLUSTER").expect("supply the cluster enrolment path");
    Node.start(config).expect("node starts");
    println(f"node credential: {Node.identity_key()}");
    Node.shutdown();
}
```

An enrolled client connects with:

```hew,ignore
match Node.connect("tcp://127.0.0.1:9000") {
    .Ok(_) => {},
    .Err(e) => println(f"dial refused: {e}"),
}
let counter: Result<Counter, LookupError> = Node.lookup<Counter>("counter");
```

The peer's signing key determines its `NodeId`. The client receives callable
actor authority from a publication whose visibility admits it (§7), or from
the server's authenticated export offer (§7.1).
