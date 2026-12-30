# Hew Compiler & Runtime Diagrams

Visual documentation of the Hew compilation pipeline, runtime architecture, and
protocol formats using Mermaid diagrams. Every diagram reflects the current
compiler pipeline.

> **Rendering:** These diagrams use [Mermaid](https://mermaid.js.org/) syntax. GitHub renders them natively in Markdown. For local viewing, use a Mermaid-compatible Markdown previewer or the [Mermaid Live Editor](https://mermaid.live/).

---

## 1. Compilation Pipeline

Hew compiles through an explicit IR ladder. Each layer has a distinct owner, a
verifier or diagnostic class, and a deterministic text dump. Ownership is proven
in SIR (a fail-closed gate); physical MIR verifies its own contract against
those facts, and the Rust/Inkwell backend lowers proven MIR facts directly into
LLVM IR and re-derives no semantics.

```mermaid
flowchart TD
    SRC["source.hew"] --> LEX["lexer<br/>(hew-lexer)"]
    LEX --> AST["AST<br/>(hew-parser)<br/><i>syntactic only; no resolution</i>"]
    AST --> EXP["macro expansion<br/>(hew-expand)<br/><i>declarative macros</i>"]
    EXP --> CHK["checker<br/>(hew-types)<br/><i>types, traits, effects</i>"]
    CHK --> HIR["Typed HIR<br/>(hew-hir)<br/><i>names, scopes, imports, capabilities</i>"]
    HIR --> SIR["Ownership SIR<br/>(hew-sir, semantic SSA)<br/><b>ownership proven; fail-closed gate</b>"]
    SIR --> MIR["Checked physical MIR<br/>(hew-mir)<br/><i>CFG, places, explicit Drop edges; layout and ABI facts</i>"]
    MIR --> LLVM["LLVM IR<br/>(hew-codegen-rs / Inkwell)<br/><i>direct emission from proven MIR facts</i>"]
    LLVM --> OBJ["Native / WASM object<br/>(LLVM TargetMachine / wasm-ld)<br/><i>target-specific; no Hew decisions remain</i>"]
    OBJ --> LINK["link"]
    LINK --> EXE["runtime + executable<br/>(hew-runtime, hew-lib)"]
```

**Inspection commands:**

- `hew tool compile --dump-ast <file.hew>` — inspect the import-expanded AST before type checking
- `hew tool compile --dump-defs <file.hew>` — inspect checker declaration identities without HIR or SIR lowering
- `hew tool compile --dump-hir <file.hew>` — inspect typed HIR, declaration paths, checked sites and recorded source origins
- `hew tool compile --dump-sir <file.hew>` — inspect the ownership IR
- `hew tool compile --dump-mir physical <file.hew>` — inspect physical MIR without LLVM emission
- `hew tool compile --emit-dir <dir> <file.hew>` — write LLVM/object/WASM artefacts for the Rust codegen path
- `hew machine diagram [--format mermaid|dot|json] [file.hew]` — draw the machines of a file or package
- `hew machine list [--format text|json] [file.hew]` — list machines, states, events and transitions

`hew tool compile` does not accept `--emit-mlir` or `--emit-obj`; it accepts
`--emit-dir` (directory for emitted `.ll`/`.o`/`.wasm` artefacts) and
`--emit-llvm` (retain the textual LLVM IR after the selected pass pipeline).

Choose one `--dump-*` stage per command. Each dump stops at that stage and
creates no LLVM or object artefacts. HIR site and scope ranges are byte offsets;
checked file indices come from the module graph. Generated sites can share a
recorded source origin or have no checked-site identity. `module=None` means
that the HIR source facts record no module qualifier; it does not invent a
source file for generated code. With `--format json`, stdout remains the
diagnostic array and the textual dump goes to stderr.

---

## 2. Actor Lifecycle State Machine

Governs the lifecycle of each actor instance within the runtime scheduler. Defined in `hew-runtime/src/internal/types.rs` as `HewActorState` (10 states: `Idle(0)`, `Runnable(1)`, `Running(2)`, `Suspended(3)`, `Stopping(4)`, `Crashed(5)`, `Stopped(6)`, `Sleeping(7)`, `Crashing(8)`, `Constructing(9)`). This is distinct from the per-task state machine (§4.1 in the spec).

```mermaid
stateDiagram-v2
    [*] --> Constructing: hew_actor_spawn()
    Constructing --> Idle: init / #[on(start)] complete
    Constructing --> Runnable: messages queued during init

    Idle --> Runnable: message arrives / timer fires
    Runnable --> Running: scheduler picks actor<br/>(worker thread)
    Running --> Idle: budget exhausted /<br/>no more messages
    Running --> Suspended: dispatch suspends
    Suspended --> Running: readiness source fires
    Running --> Sleeping: cooperative WASM sleep
    Sleeping --> Runnable: sleep timer fires
    Running --> Stopping: stop requested /<br/>supervisor shutdown
    Stopping --> Stopped: cleanup complete

    Running --> Crashing: unrecoverable trap
    Idle --> Crashing: unrecoverable trap
    Stopping --> Crashing: unrecoverable trap
    Crashing --> Crashed: per-activation cleanup complete

    Crashed --> Stopped: crash finalized,<br/>supervisor notified (ChildCrashed)

    Stopped --> [*]
```

**Preemption budget (3-level hierarchy):**

| Level             | Budget                                       | Mechanism                                                                                      |
| ----------------- | -------------------------------------------- | ---------------------------------------------------------------------------------------------- |
| Message budget    | `HEW_MSG_BUDGET = 256` messages/activation   | Coarse scheduler preemption — yield after 256 messages                                         |
| Compute budget | `SAFEPOINT_BUDGET = 4000` per invocation chain | SIR polls at non-leaf entry and loop headers observe cancellation and yield when other work is runnable |
| Cooperative yield | Per-continuation                             | LLVM coroutine resumption through `hew_cont_resume`, including `await` of a `fork`-started task |

**Actor dispatch signature** (`HewDispatchFn` in `hew-runtime/src/internal/types.rs`, §9.1.1):

```c
void *(*dispatch)(HewExecutionContext *ctx, void *state, int32_t msg_type,
                  void *data, size_t data_size, int32_t borrow_mode);
```

`HewDispatchFn` in `hew-runtime/src/internal/types.rs` is the definition. The
returned pointer is the continuation when the turn suspends.

---

## 3. Actor Message Flow

Shows the internal mechanics of sending a message between actors. Deep-copy semantics ensure actor isolation — no shared memory between actors.

```mermaid
sequenceDiagram
    participant Sender as Sender Actor<br/>(Running)
    participant Runtime as Runtime<br/>(actor send path)
    participant Mailbox as HewMailbox<br/>(dual-queue)
    participant MPSC as MpscQueue<br/>(lock-free)
    participant Scheduler as Scheduler<br/>(sched_enqueue)
    participant Worker as Worker Thread
    participant Receiver as Receiver Actor

    Sender->>Runtime: send(target, msg_type, data, size)
    Runtime->>Runtime: deep copy data into HewMsgNode<br/>(msg_type, data, data_size)

    alt Mailbox has capacity
        Runtime->>Mailbox: enqueue user node
        Mailbox->>MPSC: push(node) — lock-free CAS
    else Mailbox full
        Runtime->>Runtime: apply HewOverflowPolicy<br/>(Block / DropNew / DropOld / Fail / Coalesce)
    end

    MPSC-->>Mailbox: count++

    alt Receiver is Idle
        Runtime->>Runtime: CAS state: Idle → Runnable
        Runtime->>Scheduler: sched_enqueue(actor)
        Scheduler->>Scheduler: push to global_queue<br/>(crossbeam Injector)
        Scheduler->>Worker: sched_try_wake()<br/>(Condvar notify)
    end

    Worker->>Worker: run the LIFO-slot actor<br/>or pop the oldest local deque entry<br/>or steal_batch_and_pop from global<br/>or steal from peer
    Worker->>Receiver: set state → Running

    loop up to HEW_MSG_BUDGET (256)
        Worker->>Mailbox: try_recv (system queue first, then user)
        Mailbox->>Worker: HewMsgNode + Origin (or empty)
        alt Origin::Sys(kind)
            Worker->>Receiver: sys_dispatch(ctx, state, kind, data, data_size)<br/>(#[on(link)] / #[on(down)])
        else Origin::User
            Worker->>Receiver: dispatch(ctx, state, msg_type, data, data_size, borrow_mode)
        end
    end

    Worker->>Receiver: set state → Idle<br/>(budget exhausted or no messages)
```

**Mailbox internals** (`hew-runtime/src/mailbox.rs`):

- Separate user and system queues. Which queue a node arrived on IS its
  provenance: a receive returns the node together with an `Origin`, and a
  lifecycle signal is `Origin::Sys(kind)` because of the queue, never because
  its `msg_type` matched a reserved integer
- The system queue is runtime-private. No mailbox operation is exported: every
  send, receive, length and emptiness query is a runtime-internal function
- Dual-path user queue: fast lock-free MPSC (Vyukov queue) + slow Mutex-guarded VecDeque
- Configurable `HewOverflowPolicy`: Block, DropNew, DropOld, Fail, Coalesce
- Optional `coalesce_key_fn` for in-place message replacement

---

## 4. Runtime Architecture

Layered architecture of `libhew_runtime.a` (`hew-runtime/src/`). All layers export C ABI functions via `#[no_mangle] extern "C"`.

```mermaid
block-beta
    columns 1

    block:L5["<b>L5: Networking & Distribution</b>"]
        columns 5
        wire["envelope.rs<br/>CBOR EnvelopeFrame<br/>ControlFrame"]
        transport["transport.rs<br/>HewTransportOps vtable<br/>Protected channels"]
        connection["connection/mod.rs<br/>Connection Manager<br/>MAX_CONNS=128"]
        hew_node["hew_node/mod.rs<br/>HewNode<br/>HewRegistry"]
        remote_sup["hew_node/monitor_link.rs<br/>Cross-node Monitor & Link"]
    end

    block:L4["<b>L4: Async & Timers</b>"]
        columns 4
        task_scope["task_scope.rs<br/>HewTask / HewTaskScope<br/>Ready→Running→Suspended→Done"]
        timer_wheel["timer_wheel.rs<br/>2-level hierarchical wheel<br/>L0: 256×1ms, L1: 64×256ms"]
        cont["cont.rs<br/>HewCont frame + C ABI<br/>await / scope join / gen fn"]
        coro_exec["coro_exec.rs<br/>poll/resume executor<br/>resume/destroy serialization"]
    end

    block:L3["<b>L3: Actors & Supervision</b>"]
        columns 2
        actor["actor/mod.rs & internal/types.rs<br/>HewActor<br/>HewActorState (10 states)"]
        supervisor["supervisor/mod.rs<br/>HewNativeChildSpec<br/>OneForOne/OneForAll/RestForOne"]
    end

    block:L2["<b>L2: Scheduling & Messaging</b>"]
        columns 3
        mailbox["mailbox.rs<br/>HewMailbox (dual-queue)<br/>HewMsgNode / HewOverflowPolicy"]
        scheduler["scheduler.rs<br/>M:N work-stealing<br/>per-worker Parker"]
        blocking["blocking_pool.rs<br/>OS thread pool<br/>for blocking ops"]
    end

    block:L1["<b>L1: Lock-free Data Structures</b>"]
        columns 3
        mpsc["mpsc.rs<br/>Vyukov MPSC queue<br/>(lock-free CAS)"]
        deque["deque.rs<br/>Chase-Lev work deque<br/>(crossbeam)"]
        semaphore["semaphore.rs<br/>Counting semaphore"]
    end

    block:L0["<b>L0: Primitives & Collections</b>"]
        columns 4
        print["print.rs"]
        string["string.rs"]
        vec["vec.rs"]
        hashmap["hashmap.rs"]
    end

    L5 --> L4
    L4 --> L3
    L3 --> L2
    L2 --> L1
    L1 --> L0
```

**Key constants:**

| Constant                 | Value  | Source         |
| ------------------------ | ------ | -------------- |
| `HEW_MSG_BUDGET`         | 256    | `actor/mod.rs` |
| `SAFEPOINT_BUDGET` | 4000 | `hew-sir` |
| `HEW_MAX_WORKERS`        | 256    | `actor/mod.rs` |
| `MAX_CONNS`              | 128    | `transport.rs` |
| `MAX_FRAME_SIZE`         | 16 MiB | `transport.rs` |
| `PARK_TIMEOUT`           | 10 ms  | `scheduler.rs` |

---

## 5. Distributed Node State Machine

Governs the lifecycle of a `HewNode` in distributed mode
(`hew-runtime/src/hew_node/mod.rs`). A persistent node advances its session
incarnation on each start. A SPIFFE replica configured with `:ephemeral:`
starts with a new signing key, a new `NodeId` and incarnation 1.

```mermaid
stateDiagram-v2
    [*] --> STARTING: hew_node_start()<br/>claim session

    STARTING --> RUNNING: signer and TLS ready,<br/>transport.listen() succeeds
    STARTING --> STOPPED: identity/session/bind failure

    RUNNING --> STOPPING: hew_node_stop()
    RUNNING --> RUNNING: full-Location send/ask/<br/>monitor/link routing

    STOPPING --> STOPPED: accept_thread joined,<br/>connections closed,<br/>transport.destroy()

    STOPPED --> [*]: hew_node_free()

    note right of STARTING
        NODE_STATE_STARTING = 0
        AtomicU8 state transitions
    end note

    note right of RUNNING
        NODE_STATE_RUNNING = 1
        Publishes authenticated
        NodeId/session routes and
        exact registry Locations
    end note

    note right of STOPPING
        NODE_STATE_STOPPING = 2
    end note

    note right of STOPPED
        NODE_STATE_STOPPED = 3
    end note
```

**Node components:**

- `NodeId` — first 16 bytes of the domain-separated SHA-256 digest of the Ed25519 public signing key
- `Location` — `{ NodeId, target ID, session incarnation, target kind }`
- `HewRegistry` — maps string discovery names to exact `Location` values
- `PeerBindings` — maps receiver-local non-zero route slots to authenticated peers
- `HewTransportOps` — vtable: `connect`, `listen`, `accept`, `send`, `recv`, `close_conn`, `destroy`
- `SendClaim` — manager-issued authenticated peer, route slot and protected channel lease
- `MonitorState` — single watcher-side monitor/link observation authority

---

## 6. Wire Protocol Frame Format (CBOR)

Unix sockets, TCP, QUIC mesh and end-to-end relay connections require TLS 1.3 with
`X25519MLKEM768`. The [version 15 handshake](specs/HEW-DIST-SPEC.md#4-protocol-version-15-handshake)
binds the node's signing proof to the connection. Both peers verify cluster
enrolment or SPIFFE workload admission before publishing routes.

The Hew runtime encodes inter-node actor messages as CBOR (RFC 8949) frames.
The structural schemas are `hew-runtime/schemas/envelope.cddl` together with
`node-controls.generated.cddl` (frame container), and
`hew-runtime/schemas/wire-body.cddl` (per-type message body). Checked internal
Hew declarations generate the service-offer, registry-gossip, SWIM and terminal-observation structures;
`hew-runtime/src/envelope.rs` retains domain validation and other frame codecs.

### 6.1 Frame structure

A CBOR frame is an `EnvelopeFrame` (actor message) or a `ControlFrame`
(node-level signalling). Both are definite-length CBOR maps keyed by small
unsigned integers. `frame_type` (key `2`) selects the branch.

```mermaid
flowchart LR
    F["wire-frame<br/>(CBOR map)"] -->|"frame_type=0"| CF["ControlFrame"]
    F -->|"frame_type=1"| EF["EnvelopeFrame"]

    CF --> CV["version (key 1) = 15"]
    CF --> CT["frame_type (key 2) = 0"]
    CF --> CK["ctrl_kind (key 3): uint"]
    CF --> CP["payload (key 4): bstr"]

    EF --> EV["version (key 1) = 15"]
    EF --> ET["frame_type (key 2) = 1"]
    EF --> EA["target (key 3): Location or nil"]
    EF --> ES["source (key 4): Location or nil"]
    EF --> EM["message (key 5): request, reply,<br/>withdrawal or wait probe"]
    EF --> EP["payload (key 6): bstr<br/>(wire-body.cddl body)"]
    EF --> ER["request_id (key 7): positive uint"]
    EF --> EB["budget_ns (key 8): uint or nil"]
```

**EnvelopeFrame fields:**

| CDDL key | Field        | Type                 | Notes                                              |
| -------- | ------------ | -------------------- | -------------------------------------------------- |
| 1        | `version`    | `uint`               | Must equal `15`                                    |
| 2        | `frame_type` | `uint`               | `0` = control, `1` = envelope                      |
| 3        | `target`     | `Location / nil`     | Destination, nil only for replies                  |
| 4        | `source`     | `Location / nil`     | Authenticated sender when present                  |
| 5        | `message`    | `map / uint / array` | Request, reply status, withdrawal or wait probe    |
| 6        | `payload`    | `bstr`               | Serialized message body (see §6.2)                 |
| 7        | `request_id` | `uint`               | Positive ID shared with the reply or withdrawal    |
| 8        | `budget_ns`  | `uint / nil`         | Remaining ask budget in nanoseconds, if applicable |

`Location` is the map `{ 1: node-id bstr(16), 2: non-zero target ID,
3: non-zero u32 session incarnation, 4: target kind }`. The target kind
distinguishes an actor serial from a role token. Route slots stay local.

Each protected stream frames the CBOR envelope with a four-byte little-endian
length prefix. The envelope does not repeat that length.

### 6.2 Message body — `wire-body.cddl`

The bytes inside `payload` (key 6) are the per-`#[wire]`-type CBOR body:

- **`#[wire]` type** → CBOR map keyed by unsigned `@N` field tags in ascending
  order. Plain records without `#[wire]` have no wire layout and are refused at
  remote calls.
- **`#[wire]` enum** → either a bare unsigned tag `N` (unit variant) or a
  single-entry map from `N` to its payload: the value itself for one positional
  field, a CBOR array for several positional fields, or a text-keyed CBOR map
  for named fields.

A type outside the supported leaf floor (scalars, `string`, `bytes`,
`Option<T>`, `Vec<T>`, `HashMap<K, V>`, `HashSet<T>`, nested `#[wire]`
types/enums) fails closed at checking/codegen and never reaches the wire.

---

## 7. Supervisor State Machine

Supervisors manage child actor lifecycles with configurable restart strategies. Defined in `hew-runtime/src/supervisor/mod.rs`.

```mermaid
stateDiagram-v2
    [*] --> Healthy: supervisor started

    Healthy --> Restarting: ChildCrashed / ChildStopped<br/>(per restart policy)

    Restarting --> Healthy: restart succeeds<br/>(strategy applied)
    Restarting --> Escalating: RestartBudgetExceeded /<br/>#[on(crash)] Escalate

    Healthy --> Stopped: stop(sup) / all children stopped
    Escalating --> Stopped: no parent supervisor, or<br/>escalated (ChildSupervisorEscalated)

    Stopped --> [*]

    note right of Restarting
        Strategies:
        STRATEGY_ONE_FOR_ONE (0) — restart failed child only
        STRATEGY_ONE_FOR_ALL (1) — restart all children
        STRATEGY_REST_FOR_ONE (2) — restart failed + later children
        A set member fault restarts only that member under every strategy.

        Backoff: none unless declared (immediate restart)
    end note
```

**Restart policies** (`HewNativeChildSpec.restart_policy`):

| Policy              | Value | Behaviour                               |
| ------------------- | ----- | --------------------------------------- |
| `RESTART_PERMANENT` | 0     | Always restart                          |
| `RESTART_TRANSIENT` | 1     | Restart only on crash (not normal stop) |
| `RESTART_TEMPORARY` | 2     | Never restart                           |

**System messages** (`HewSysMsg`, `hew-runtime/src/mailbox_header.rs`):

These travel on a mailbox's system queue and are delivered through a dispatch
entry point separate from the application trampoline, so they share no
namespace with application message tags — an application `msg_type` is
unrestricted over the full `i32` range and cannot express a lifecycle signal.
The set is closed: a stop is a state transition rather than a message, so there
is no `Shutdown` variant and no reserved `msg_type` encoding a stop. None of
these variants is reachable from Hew source; the runtime is their only
producer.

| Variant                    | Discriminant | Trigger                                       |
| -------------------------- | ------------ | --------------------------------------------- |
| `ChildStopped`             | 1            | Supervised child stopped normally             |
| `ChildCrashed`             | 2            | Supervised child crashed                      |
| `Exit`                     | 4            | Exit signal from a linked actor               |
| `Down`                     | 5            | Monitored actor down                          |
| `DelayedRestart`           | 6            | Timer thread → supervisor restart handoff     |
| `ChildSupervisorEscalated` | 7            | Child supervisor exhausted its restart budget |
| `ChildSupervisorStopped`   | 8            | Child supervisor finished a normal stop       |
| `GroupRestart`             | 9            | Stopped child finished cleanup during group restart |

---

## Cross-References

- **Language specification:** [`docs/specs/HEW-SPEC-2026.md`](specs/HEW-SPEC-2026.md) — §8 (Compilation Model), §9 (Runtime Model)
- **Runtime source:** [`hew-runtime/src/`](../hew-runtime/src/)
- **Codegen source:** [`hew-codegen-rs/src/`](../hew-codegen-rs/src/)
- **Wire format doctrine:** [`docs/specs/HEW-WIRE-FORMAT-DOCTRINE.md`](specs/HEW-WIRE-FORMAT-DOCTRINE.md) §1; schemas at [`hew-runtime/schemas/envelope.cddl`](../hew-runtime/schemas/envelope.cddl) and [`hew-runtime/schemas/wire-body.cddl`](../hew-runtime/schemas/wire-body.cddl)
