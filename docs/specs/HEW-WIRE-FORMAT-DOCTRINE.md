# HEW-WIRE-FORMAT-DOCTRINE

> **Status:** Canonical wire-format choices across the project.
> **Audience:** language designers, runtime implementers, stdlib maintainers,
> codegen/ABI reviewers, docs reviewers, integration authors.
> **Stance:** different layers of the system have different wire-format
> needs. This document fixes which format is canonical at which layer, what
> is implemented today and where the boundaries lie.

This doctrine governs four orthogonal questions:

1. What format does the Hew runtime use for **inter-process** (actor-to-actor,
   cross-node) messaging?
2. What formats are available to **user code** that needs to read or write
   wire bytes at the language layer?
3. What is Hew's posture toward **consumer interop** tooling (OpenAPI,
   `proto-gen`, schema-first generators)?
4. What patterns are explicitly **anti-doctrine** — known footguns to avoid?

Each section identifies the current format and its source of truth.

---

## 1. Inter-process messaging — CDDL + CBOR

### Decision

The Hew runtime's actor-to-actor wire format is **CBOR** (RFC 8949), with
structural schemas described in **CDDL** (RFC 8610).
[`runtime/hew-runtime/schemas/envelope.cddl`][cddl] combines with
`runtime/hew-runtime/schemas/node-controls.generated.cddl`. Service-offer, registry-gossip, SWIM and terminal
observation structures are checked Hew declarations in
`runtime/hew-runtime/protocol/node_controls.hew`; their generated Rust walks use the
ordinary format-neutral codec Sink/Source. Runtime adapters retain semantic
validation. The remaining Rust-native frame codecs live in
[`runtime/hew-runtime/src/envelope.rs`][envelope-rs].

[cddl]: ../../runtime/hew-runtime/schemas/envelope.cddl
[envelope-rs]: ../../runtime/hew-runtime/src/envelope.rs

### What lives in the substrate

- A `wire-frame` is either a `control-frame` or an `envelope-frame`. Both
  are CBOR maps keyed by small integers. `frame_type` (key `2`) selects the
  branch.
- An `envelope-frame` carries one actor-to-actor message and includes
  `version`, `frame_type`, exact target/source `Location` values, `message`,
  `payload` (the user-level serialised body, as `bstr`), `request_id` and
  the optional remaining ask budget `budget_ns`.
- A `Location` carries a 16-byte `NodeId` derived from the node's public
  signing key, a tagged non-zero exact actor serial or full-width canonical role
  token, and a non-zero session incarnation. Receiver-local route slots
  do not enter the frame.
- `version` is fixed at `16`. Decoders **must** reject unknown
  versions with `UnknownVersion`; they must not best-effort parse a frame
  whose version they do not recognise.

The Rust mirror is `EnvelopeFrame` (and `ControlFrame`) in
[`runtime/hew-runtime/src/envelope.rs`][envelope-rs] starting near line 30. The
CDDL integer keys are mirrored as field-doc comments on each Rust mirror field.

### Handler identity and reply status

Wire version 16 carries a service-request map in envelope key 5. Its key 1 is
the canonical dotted handler declaration (`package.module.Actor.handler`);
keys 2 and 3 carry the recipient-bound export grant and request kind. Calls
wait for capacity (0) or reject (1). Mailbox submissions apply the declared
policy (2) or tighten a capacity wait to rejection (3). Receivers reject
retired kind 4 and peers using the former meaning of kind 2.

The checker renders the handler declaration
from declaration ownership; import aliases, local dispatch indices and
absolute source paths are not wire identities. Compilation roots have no
portable module prefix; shared protocol modules provide their declared path.
A generic actor's handler declaration carries no type arguments: every
instantiation sends `Actor.handler`. The concrete arguments belong to the
service contract, whose signature for each operation lists the actor's type
`arguments` in canonical form beside its `request` types, `reply` type and
declared failure (`fails`). Portable declaration ownership names a named type
there. For `actor Store<K> { receive fn get(key: K) -> i64 { ... } }`, a request
to a `Store<string>` carries `Store.get` in key 1, and the contract records
`arguments: ["string"]`, `request: ["string"]`, `reply: "i64"` and
`fails: false`. Admission requires equal signatures, so distinct substitutions
remain distinct even when their payload layouts are identical. The receiver
resolves the declaration within the target actor's registered codecs. Handler reordering and
local dispatch numbering therefore do not change the protocol. Admission
compares the two sides' service contracts structurally, not by an exact
digest of the schema: compatible evolution such as an added optional field,
an added handler or a reserved number passes, and a breaking change is
refused with a typed error (language spec §7.2).

Replies use key 5 status `0` for success, `1` for failure after admission or
unknown admission, and `3` for definitely not admitted, with no target or source
and a positive request ID. The [version 16 handshake](HEW-DIST-SPEC.md#4-protocol-version-16-handshake)
binds each node's signing proof to its TLS connection. Envelope decoders
reject other versions before dispatch. Communicating peers must upgrade
together.

Monitor and link DOWN payloads retain the terminal actor state, semantic end
reason and crash class independently. Required key 6 of `MonitorDown` carries
`null` when cleanup succeeded, or `{1: code, 2: message}` for a cleanup fault.
The code is a nonzero signed 32-bit integer and the diagnostic is text. Cleanup
failure does not replace the original terminal reason. When both peers
advertise handshake feature bit `6` (`HEW_FEATURE_SUPPORTS_TERMINAL_FAULT`),
monitor and link DOWN frames carry the extended `MonitorDownWithFault` wrapper
(`{1: down, 2: fault_code}`), where `fault_code` is `null` or a nonzero signed
32-bit actor fault code present only when `end_reason` is `Crashed`; peers that
do not both set bit `6` exchange the base `MonitorDown` payload. These
notifications go only to authenticated peers with an established monitor or
link for that actor. The complete payload remains bounded to 8192 bytes, with
at most 4096 UTF-8 bytes of diagnostic text. Producers truncate longer
diagnostics at a UTF-8 boundary with an explicit ` [truncated]` suffix inside
that limit. Decoders reject missing, duplicate or unknown keys, malformed
values and trailing bytes.

### The message body — CDDL-described tagged CBOR

The `envelope-frame` `payload` (key `6`) is a `bstr` to the *frame* schema:
the frame does not interpret it. The bytes inside that `bstr` are the
**per-`#[wire]`-type CBOR body** the codegen serializer emits for the
message being sent, and they have their own doc-of-truth schema in
[`runtime/hew-runtime/schemas/wire-body.cddl`][wire-body-cddl]. Together,
`envelope.cddl` with `node-controls.generated.cddl` (the container) and
`wire-body.cddl` (the body) make the
whole internode wire — frame and body — CDDL-described.

[wire-body-cddl]: ../../runtime/hew-runtime/schemas/wire-body.cddl

The body shapes (the `wire-body` rule and its parts):

- A **`#[wire]` type** encodes as a CBOR **map keyed by the unsigned `@N`
  field tags** from its wire layout. Keys are emitted in canonical
  (ascending) order. Forward-compatible: a decoder tolerates unknown keys
  but tolerates an absent known key only when checked field metadata marks it
  `optional`. Required fields use the failing selector.
- A **`#[wire]` enum** encodes as either a **bare unsigned tag `N`** (a unit
  variant) or a **single-entry map from `N` to its payload** (the
  "map-of-one"): the value itself for one positional field, an array for
  several, a map keyed by text key for named fields. Each variant has a stable tag, assigned automatically or explicitly
  (`Joined(string) @1;`). The reader accepts exactly these
  shapes and fails closed on a multi-entry map or a payload of the wrong
  shape. An unknown tag fails closed for a closed enum; an `#[open]` enum
  decodes it, with its payload, into the enum's built-in unknown-variant
  value, which only a `_` arm matches (language spec §7.1).
- The **leaf floor** is scalars (CBOR int / uint / bool / float), `string`
  (CBOR text), `bytes` (CBOR byte string), `Option<T>` (`null` for `None`,
  the inner encoding for `Some`), `Vec<T>` (a CBOR array), `HashMap<K, V>`
  (a map of recursively encoded keys and values), `HashSet<T>` (a canonical
  array), and nested `#[wire]` types/enums. Nested owned containers and
  optional elements use the same native copy/drop recipes as ordinary values;
  strings preserve their full UTF-8 payload, including NUL. SIR checks the
  exact schema before native code generation. `Option<Option<T>>` remains
  ambiguous under null encoding and is rejected.

Field presence and value shape are orthogonal. A required `Option<T>` always
emits its key (`None` is CBOR null) and rejects an absent key. An
`optional Option<T>` omits its key for `None`, reconstructs `None` from either
absence or a present null, and emits the key for `Some`. A required bare `T`
always emits its key and rejects both absence and null. Unknown tags remain
tolerated. The compiler carries this choice as `WireFieldPresence`; text
descriptors repeat it explicitly and the runtime rejects descriptors where it
is missing. A plain record has no wire layout and never crosses a node: a
remote actor message or reply must be a scalar, a collection of portable
values, or a `#[wire]` type, and the checker refuses anything else at the
remote call.

### Stable member numbers

Records and enums share one numbering policy. Explicit `@N` numbers are
preserved. Missing numbers are assigned in declaration order, beginning at 1
for record fields and 0 for enum variants, skipping all explicit and reserved
numbers, including numbers declared later. `reserved @N;` prevents reuse.

Automatic numbers are convenient for a new schema. Reordering automatically
numbered members can change their identities and break compatibility; use
explicit numbers when evolving a published record or enum. Reordering
explicitly numbered members preserves their numeric identities. Text formats
also use effective encoded keys, so changing a key is a compatibility change.
An explicit `#[serial(key = "name")]` can preserve the text key across a source
field rename. The checked serial layout owns these keys, tags and omission
rules; codec emission and compatibility checks consume that same layout.

Generic wire declarations are schema families. Renaming a type parameter
preserves its position; rebinding a member to another parameter changes its
schema. Concrete arguments must satisfy the ordinary data rules at codec and
remote-actor use sites. `#[wire] machine` applies these same rules to the
machine's generated ordinary state, event, report and snapshot declarations.
`hew wire check` compares those expanded declarations as well.

The CDDL is an **additive description**, not a second decoder: a body that
does not match `wire-body.cddl` still fails closed at the runtime reader
(`xnode_serial.rs::decode_payload` returns null; the codec thunks trap on
malformed / out-of-range / arity-mismatch input). The conformance test
[`runtime/hew-runtime/tests/wire_body_cddl_conformance.rs`][wire-body-test]
validates the emitted bytes against `wire-body.cddl` with a real RFC 8610
validator, and a compiled cross-process round-trip
(`distributed_two_process_e2e.rs::wire_cbor_cross_process_round_trip`)
proves an explicit-`@N` `#[wire]` payload decodes to exact values in a
second OS process. The legacy positional codec is retired — the tagged CBOR
body is the sole internode body format.

[wire-body-test]: ../../runtime/hew-runtime/tests/wire_body_cddl_conformance.rs

A cross-node payload for an actor that registered no codec for its target
member has none to select, so `encode_payload` fails closed
(returns null, `*out_len = 0`) rather than sending raw bytes — the
fail-closed posture extends to "no codec for this type", not just malformed
input.

### Why CBOR, not JSON / msgpack / Protobuf / HBF

- **JSON.** Text-based, ambiguous numeric typing (no native `i64` vs
  `f64`), no native byte-string type. Unsuitable for a tight
  actor-messaging hot path that carries arbitrary user payloads as
  opaque bytes.
- **MessagePack.** Closely related to CBOR but has no equivalent of
  CDDL: no widely adopted schema language with formal validation
  tooling. Schema-first decoders are the fail-closed posture we want for
  cross-node traffic from untrusted peers.
- **Protocol Buffers (and the legacy HBF TLV substrate).** Schema-first,
  but the v0.5 substrate retired the C++/MLIR codegen path that produced
  HBF descriptors (see `CHANGELOG.md [Unreleased]`). Doubling down on a
  Protobuf variant would require re-introducing a schema compiler we do
  not own.
  CBOR + CDDL gets us schema-first validation without owning a code
  generator.
- **Cap'n Proto.** Considered during the HBF retirement. The zero-copy
  win is real, but the toolchain commitment and code-generation surface
  exceeded what v0.5 could absorb. CBOR is the deliberate, smaller-scope
  alternative.

### Substrate provenance

The CBOR envelope substrate is built from three layers:

- **Envelope types + CDDL schema** — `EnvelopeFrame` / `ControlFrame` Rust
  types in `runtime/hew-runtime/src/envelope.rs` and the canonical schema in
  `runtime/hew-runtime/schemas/envelope.cddl`.
- **Fail-closed decoder** — unknown versions and truncated input are rejected
  (`UnknownVersion`); this is what makes CBOR usable as a trust boundary,
  not just a serialisation format.
- **Runtime cutover** — the runtime's actor-messaging call sites use the CBOR
  envelope; HBF is not on the inter-process hot path.

The round-trip and version-rejection tests live in
[`runtime/hew-runtime/tests/envelope_round_trip.rs`][envelope-test].

[envelope-test]: ../../runtime/hew-runtime/tests/envelope_round_trip.rs

### Required posture for runtime code touching the wire

- Add new envelope fields **first to the CDDL**, then to `EnvelopeFrame`.
  The CDDL is the doc-of-truth; the Rust mirror conforms to it, not the
  other way around. The same rule holds for the body: a change to the
  per-type body shape the codegen serializer emits must be reflected in
  `wire-body.cddl`, and the conformance test keeps the two from drifting.
- New frame kinds extend the `wire-frame` rule alternatives. Do not
  invent a parallel framing layer.
- Decoders must reject unknown `version` values rather than degrading.
  Best-effort parsing of an unrecognised version is a silent
  compatibility hazard.
- A required/optional presence flip is a wire-shape change. Compatibility
  tooling rejects both directions until directional interoperability is
  separately proven and specified.
- The transport container (QUIC stream or TCP length-prefix) is
  responsible for framing on the wire. Do **not** re-encode payload
  length inside the CBOR envelope — the schema deliberately omits a
  redundant length field for this reason.

---

## 2. User-facing wire formats — stdlib encoding modules

### Decision

User code that needs to read or write wire bytes at the **language
layer** (HTTP bodies, file formats, third-party APIs) reaches for a
module under `std.encoding.*`. Hew does **not** expose the runtime
CBOR envelope to user code as a general-purpose serialisation surface.
That envelope is an internal trust boundary, not a user API.

Every format module offers `encode(value)` and `decode<T>(document)` over
any data type. A failed decode returns `wire.DecodeError`, which names the
path of the value that did not fit. The shared error and the `#[wire]`
tagged-schema layer are described in
[`std/encoding/wire/README.md`](../../std/encoding/wire/README.md).

### Module inventory and honest status

| Module | Status | What's there today |
| --- | --- | --- |
| `std.encoding.cbor` | **Real.** `encode` / `decode<T>` of any data value; `#[wire]` types encode by `@N` tag. | `std/encoding/cbor/`. |
| `std.encoding.json` | **Real.** Production-shape encoder/decoder. | `std/encoding/json/` (~2k LOC). Backing parser, the opaque `Value` surface and `encode` / `decode<T>`. |
| `std.encoding.yaml` | **Real.** Full parser/serialiser. | `std/encoding/yaml/` (~2.4k LOC). |
| `std.encoding.toml` | **Real.** Parser/generator + datetime variant. | `std/encoding/toml/` (~1.2k LOC). |
| `std.encoding.msgpack` | **Real.** `encode` / `decode<T>` of any data value, plus `from_json` / `to_json` bridging JSON text. | `std/encoding/msgpack/`. |
| `std.encoding.protobuf` | **Real, scoped.** Wire-format encode/decode helpers; not a schema compiler. | `std/encoding/protobuf/` (~1.5k LOC). |
| `std.encoding.xml` | **Real, scoped.** Parse/serialise. | `std/encoding/xml/` (~850 LOC). |
| `std.encoding.csv` | **Real, scoped.** | `std/encoding/csv/`. |
| `std.encoding.markdown` | **Real, scoped.** Markdown → HTML rendering only. | `std/encoding/markdown/`. |
| `std.encoding.base64` | **Real.** | `std/encoding/base64/`. |
| `std.encoding.hex` | **Real.** | `std/encoding/hex/`. |
| `std.encoding.compress` | **Real.** gzip/deflate/zlib. | `std/encoding/compress/`. |
| `std.encoding.wire` | **Substrate.** Holds the shared `DecodeError` and the `#[wire]` tagged-schema layer. The legacy HBF byte-layout helpers (`encode_header` / framing) were removed when the CBOR-native wire format replaced HBF. | `std/encoding/wire/`. |

Each module's README states its own scope. The doctrine here is about
**which one to reach for**, not how each one is implemented.

### Recommended path for user code that needs wire serialisation

- **Talking to an HTTP / file ecosystem:** pick the module that matches
  the wire format you owe the other side. JSON for most HTTP, MessagePack
  for compact RPC, Protobuf when interoperating with a Protobuf-defined
  service, YAML/TOML for config files, XML when you must.
- **Talking to another Hew node (same cluster):** you do not pick. The
  runtime owns this. Your message types compile through the runtime's
  CBOR envelope automatically. User code does not import `envelope.rs`.
- **Talking to a non-Hew consumer that wants to read your message
  types:** see §3 for declared source-generation steps.

### Anti-pattern: do not look for codecs in `std.encoding.wire`

`std.encoding.wire` held low-level HBF byte-layout helpers
(`encode_header` and friends) that reflected the pre-v0.5 format, and
later a generic `wire.to_json` / `wire.encode` facade. Both are gone: the
format modules encode and decode, and `wire` holds the shared `DecodeError`
and the tagged-schema layer. Code that needs wire bytes or text calls
`encode` / `decode<T>` on the format-specific module (`json`, `cbor`,
`msgpack`, etc.).

---

## 3. Consumer interop tooling

Schema-to-Hew generators are ordinary Hew programs declared through
`[[generate]]` in `hew.toml`. `hew generate` owns inputs, output directories,
content stamps, formatting and scratch-space verification. Generated files are
ordinary source, shipped in package archives; registry consumers do not execute
the generator.

The reference JSON Schema generator in `examples/generate/jsonschema` covers
object records with scalar properties and optional fields, then decodes a JSON
document into its generated record. It makes no claim to implement the entire
JSON Schema standard. OpenAPI and Protobuf service generators can use the same
package mechanism when implemented; their support is not implied by the driver.

This replaces the earlier v0.5 ban on generation tooling. The compiler's
format-neutral data model and codecs remain the authority for serialization.
Generators emit normal Hew types and do not introduce a second wire metadata
or codec system.

---

## 4. Anti-doctrine — do not do these things

The following patterns are known footguns. They are listed here so that
reviewers can point at this section by number rather than re-deriving
the argument each time.

### A1. Do not roll your own framing on top of CBOR

The CBOR envelope deliberately omits a redundant payload-length field;
the transport container (QUIC stream / TCP length-prefix) owns framing.
Adding a parallel length or magic-number prefix inside or around the
envelope creates two sources of truth that will drift.

> **Where this would tempt you:** writing a new transport adapter and
> deciding to "be safe" by re-prefixing. Don't. Use the existing
> framing the transport already provides.

### A2. Do not use CBOR (or `EnvelopeFrame`) in user-facing API contracts

The runtime envelope is an internal trust boundary between Hew nodes
talking to other Hew nodes. It is not a public RPC format. Exposing it
as one couples external consumers to schema decisions that the runtime
team reserves the right to evolve.

> **What to do instead:** if your service has external consumers, pick
> the stdlib encoding module that matches what those consumers speak
> (typically JSON or Protobuf), and translate at the edge.

### A3. Do not mix the two substrates in one module

A single module either talks the runtime CBOR envelope (it's runtime
code, lives under `runtime/hew-runtime/`) or it talks a user-facing wire format
(it's stdlib code, lives under `std/encoding/<format>/`). A module that
does both is a sign that the layer boundary has been crossed and should
be split.

### A4. HBF helpers are gone — use format-specific stdlib modules

The HBF byte-layout helpers (`encode_header`, `decode_header`,
`validate_header`) in `std/encoding/wire/wire.hew` were removed when
the CBOR-native wire format replaced HBF. There is no legacy path to
reach for. User and stdlib code that
needs wire bytes uses the format-specific module (`json`, `msgpack`,
etc.).

### A5. Do not best-effort parse an unknown envelope `version`

Decoders must reject unknown `version` values. Best-effort parsing of
an unrecognised version silently couples the receiver to whatever
the next sender happens to send and defeats the schema-validation posture
the CBOR substrate provides.

### A6. Do not introduce new `unwrap_or_default` / silent-`None` paths in encoders

Per the project's fail-closed codegen rule, wire encoders must return
explicit errors (e.g. `EnvelopeEncodeError::Cbor`), not paper over the
failure. The existing `EnvelopeFrame::encode` surface is the template.

---

## Cross-references

- CDDL frame schema: [`runtime/hew-runtime/schemas/envelope.cddl`](../../runtime/hew-runtime/schemas/envelope.cddl).
- CDDL body schema: [`runtime/hew-runtime/schemas/wire-body.cddl`](../../runtime/hew-runtime/schemas/wire-body.cddl).
- Runtime envelope types: [`runtime/hew-runtime/src/envelope.rs`](../../runtime/hew-runtime/src/envelope.rs).
- Frame round-trip tests: [`runtime/hew-runtime/tests/envelope_round_trip.rs`](../../runtime/hew-runtime/tests/envelope_round_trip.rs).
- Body conformance test: [`runtime/hew-runtime/tests/wire_body_cddl_conformance.rs`](../../runtime/hew-runtime/tests/wire_body_cddl_conformance.rs).
- Cross-process body round-trip: [`tools/hew-cli/tests/suite/distributed_two_process_e2e.rs`](../../tools/hew-cli/tests/suite/distributed_two_process_e2e.rs).
- Stdlib `Value` contract: [`std/encoding/wire/README.md`](../../std/encoding/wire/README.md), issue #1247.
- Distributed actor companion doc: [`HEW-DIST-SPEC.md`](./HEW-DIST-SPEC.md).

## Actor request budgets

The envelope's budget is a bounded relative nanosecond count, never a sender's
absolute clock. `nil` denotes an untimed request; zero is already expired.
Only asks carry budgets. The sender charges setup and send admission, then the
receiver charges decoding, admission and queue time against a local expiry.
Nested calls inherit that expiry without making the handler cancellable by its
caller. Transport transit cannot be deducted using independent clocks.

The withdrawal message names the exact target and request id and is accepted
only from the authenticated connection publication that submitted the ask.
It reuses the inbound request owner and the existing queued-dispatch claim;
there is no separate cancellation registry or token on the wire. Late replies
are ignored after the outbound reply-table owner retires. The CDDL specifies
all field ranges and permitted combinations; incompatible versions fail closed.
