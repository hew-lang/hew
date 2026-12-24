# Hew observability (`std.observe` and `hew observe`)

Use `std.observe` to inspect heap use, queued work and actor activity in
a running native program or WASI command. Hew code can read the runtime's
measurements without starting a profiler server.

```hew
import std.observe;

observe.read("heap.live_bytes"); // Option<i64>
observe.series();                 // string
observe.scrape();                 // string
```

For actor attribution and allocation/turn counters, start the program with the
hot tier enabled:

```sh
HEW_OBSERVE=hot hew eval --timeout 30 -f observe_demo.hew
```

For a WASI command, pass the setting to the guest. The first instruction
in `main` can read the counters even if the program never spawns an actor.

```sh
hew build observe_demo.hew --target wasm32-wasi -o demo.wasm
wasmtime run --env HEW_OBSERVE=hot demo.wasm
```

## Hew API

### `observe.read(name: string) -> Option<i64>`

Reads one scalar metric by its canonical dotted name and returns its current
value as `Option<i64>`.

```hew
import std.observe;

println(observe.read("heap.live_bytes") ?? 0);
println(observe.read("actors.turns_total") ?? 0);
match observe.read("does.not.exist") {
    .Some(value) => println(value),
    .None => println("None"),
}
```

Unknown names return `None`, and so does a hot-tier counter while that tier is
off: an uncollected counter has no value, never a misleading zero. Runtime
`u64` values are converted to `i64`; values larger than `i64::MAX` saturate at
`i64::MAX`.

`read` only addresses scalar metrics. Labelled actor-attribution series are
visible in `scrape()` output, not by a labelled `read` call.

### `observe.series() -> string`

Returns the canonical metric names, one per line. It lists scalar names
accepted by `observe.read` and labelled series for actor attribution,
supervisor restarts and mailbox loss.

```hew
import std.observe;

println(observe.series());
```

Use this as the discovery surface when you are not sure which metric names are
available.

### `observe.scrape() -> string`

Returns Prometheus-style text for the current registry:

```hew
import std.observe;

println(observe.scrape());
```

Scrape output uses underscore metric names (`heap_live_bytes`) while `read` and
`series` use dotted names (`heap.live_bytes`). Each scalar metric is emitted with
a `# TYPE` line and an integer sample. When actor attribution has samples, the
scrape also includes labelled per-handler series.

Each scrape samples heap and hot counters once, before allocating its output
buffers. For example, `string_copied_bytes_total` reports the UTF-8 bytes
copied when the scrape began. A later `observe.read("string.copied_bytes_total")`
includes copies made since that sample.

Example excerpt:

```text
# TYPE heap_live_bytes gauge
heap_live_bytes 32
# TYPE string_copied_bytes_total counter
string_copied_bytes_total 242
# TYPE actors_attributed_turns_by_handler_total counter
actors_attributed_turns_by_handler_total{dispatch="0x...",msg_type="...",handler="Counter.increment"} 2
# TYPE supervisor_restarts_by_child_total counter
supervisor_restarts_by_child_total{supervisor="supervisor:1",child="store"} 1
```

## Getting started: read and scrape a small workload

Save this as `observe_demo.hew`:

```hew
import std.observe;

actor Counter {
    var count: i64;

    receive fn increment(n: i64) {
        count = count + n;
    }

    receive fn total() -> i64 {
        count
    }
}

let counter = spawn Counter { count: 0 };
counter.increment(1).expect("increment completes");
counter.increment(2).expect("increment completes");
let total = counter.total().expect("total query completes");
let _barrier = observe.barrier().expect("barrier succeeds");

println(total);
println(observe.read("actors.turns_total") ?? 0);
println(observe.series());
println(observe.scrape());
```

Run it with hot counters enabled:

```sh
HEW_OBSERVE=hot hew eval --timeout 30 -f observe_demo.hew
```

Expected useful output includes:

- `3` from the actor's `total` handler.
- A non-zero `actors.turns_total` scalar.
- `actors.attributed_turns_by_handler_total` in the series list.
- Scrape samples labelled with handlers such as `Counter.increment` and
  `Counter.total`.

`observe.barrier()` is a synchronization helper, not a metric API. It
waits until actor dispatches that started before the call have reached their
observe-attribution point and returns `Result<(), ObserveError>`. It returns
`ObserveError.ActorTurn` inside an actor dispatch and `ObserveError.TimedOut`
when the native runtime's bounded 30-second wait expires. In WASI it returns
`Ok` at once: the single driver publishes attribution as each dispatch ends,
so there is nothing to wait for.

## Metrics surface

`Kind` is the scrape type; `Hot?` means the series is collected only while
`HEW_OBSERVE` enables the hot tier. Otherwise `read` returns `None` for it and
the scrape leaves it out.

| Metric | Kind | Hot? | What it measures |
| --- | --- | --- | --- |
| `observe.hot_enabled` | gauge | no | `1` when hot counters are enabled, otherwise `0`. |
| `heap.live_bytes` | gauge | no | Bytes of live storage requested from the runtime allocator, including retained pools. |
| `heap.allocated_total` | counter | yes | Total bytes recorded by hot-tier heap allocation probes. |
| `heap.freed_total` | counter | yes | Total bytes recorded by hot-tier heap free probes. |
| `string.copied_bytes_total` | counter | yes | UTF-8 bytes copied by string concatenation and append, charging the prefix on growth or detach. |
| `string.retains_total` | counter | yes | Copies of a string that share its text. Literals and the empty string have no owner count and are not included. The browser sandbox does not count owners of strings, so it does not report this series. |
| `collection.retains_total` | counter | yes | Collection backing retain operations. |
| `collection.detaches_total` | counter | yes | Shared collection backings detached for a write. |
| `collection.copied_elements_total` | counter | yes | Occupied collection elements copied into private storage during detach. |
| `collection.copied_bytes_total` | counter | yes | Payload bytes copied into private collection storage during detach. |
| `collection.traversed_slots_total` | counter | yes | Collection slots examined during detach and traversal, including vacancies and tombstones. |
| `heap.allocations_total` | counter | yes | Number of heap allocations recorded by hot-tier probes. |
| `heap.frees_total` | counter | yes | Number of heap frees recorded by hot-tier probes. |
| `scheduler.workers` | gauge | no | Worker count. A WASI command has one worker. |
| `scheduler.runnable_actors` | gauge | no | Actors in the runnable state. |
| `scheduler.runnable_coroutines` | gauge | no | Runnable actors with a continuation ready to resume. |
| `scheduler.queue_depth` | gauge | no | Entries waiting in the scheduler queues or the process driver’s ready list. |
| `scheduler.steals_total` | counter | no | Work-steal count from scheduler metrics. |
| `scheduler.parks_total` | counter | no | Scheduler park events recorded by runtime hooks. |
| `scheduler.unparks_total` | counter | no | Scheduler unpark events recorded by runtime hooks. |
| `actors.live` | gauge | no | Actors tracked by the selected runtime. |
| `actors.turns_total` | counter | yes | Actor turns completed by the scheduler. |
| `actors.turn_duration_ns_total` | counter | yes | Sum of actor-turn duration in nanoseconds. |
| `actors.attributed_turns_total` | counter | yes | Sum of all per-handler attributed actor turns. |
| `actors.attributed_turn_duration_ns_total` | counter | yes | Sum of all per-handler attributed turn duration in nanoseconds. |
| `actors.crashes_total` | counter | no | Actor crash count recorded by runtime hooks. |
| `actors.restarts_total` | counter | no | Actor restart count recorded by runtime hooks. |
| `coroutines.live` | gauge | no | Live coroutine frame count. |
| `coroutines.suspended` | gauge | no | Suspended coroutine count. |
| `coroutines.resumes_total` | counter | no | Coroutine resume count. |
| `coroutines.suspends_total` | counter | no | Coroutine suspend count. |
| `coroutines.frame_bytes_live` | gauge | no | Bytes held by live coroutine frames; small frames count their 64-byte size class. |
| `threads.blocking_count` | gauge | no | Blocking-pool jobs running now. |
| `reactor.registrations_live` | gauge | no | Operations currently waiting on socket readiness. |
| `reactor.ready_events_total` | counter | no | Readiness reports handed to waiting operations. |
| `io.handles_live` | gauge | no | Open socket and listener handles. |
| `pool.threads` | gauge | no | Threads in the blocking-work pool. |
| `pool.saturations_total` | counter | no | Jobs that queued because every pool thread was busy at the cap. |
| `mailbox.depth` | gauge | no | Sum of live actors' queued user messages and bounded fast-path producer reservations. |
| `mailbox.depth_max` | gauge | no | Largest current actor mailbox depth. |
| `mailbox.depth_p99` | gauge | no | Nearest-rank 99th percentile of current actor mailbox depths. |
| `node.peers` | gauge | no | Published authenticated peer claims, excluding reserved, retired and unverified connections. |
| `node.routes` | gauge | no | Current routes in the node's routing table. |
| `node.gossip_in_total` | counter | yes | Authenticated, validated SWIM and registry control frames received during this node lifetime. |
| `node.gossip_out_total` | counter | yes | Successfully sent SWIM and registry control frames during this node lifetime; failed attempts do not increment it. |
| `node.pending_asks` | gauge | no | Outbound asks awaiting a reply; service offers, imports and link setup are excluded. |
| `swim.alive`, `swim.suspect`, `swim.dead` | gauge | no | Membership entries in each failure-detector state. |
| `swim.quarantined` | gauge | no | Peers currently quarantined by this runtime. |
| `registry.names` | gauge | no | Names in the running node's distributed registry, or local registered names when no node runs. |
| `registry.conflicts_total` | counter | yes | Duplicate-name refusals by the local registry during this runtime lifetime. |

Native node gauges report zero when no node runs. Node counters reset when a
new node is constructed; distributed registry winner policy is unchanged.

### What the heap counters cover

The `heap.*` counters wrap the Rust global allocator, and every allocation Hew
owns goes through it: collection storage, `bytes` and `string` buffers, the
per-object headers, mailbox payloads, reply values, actor state wrappers and
serialization buffers. The coverage is structural rather than instrumented -
there is no separate accounting call a new allocation could forget to make.
A worker keeps a few released coroutine frames, message envelopes and call
records for reuse: a kept block stays in `heap.live_bytes`, and reusing it adds
to no total.

Two things are outside the counters:

- Memory a native package allocates with its own allocator. The package owns
  both ends of that allocation, so the runtime never sees it. The one
  documented list of such boundaries is
  [allocation boundaries](internal/allocation-boundaries.md).
- Memory the process holds that is not a Hew allocation: the executable, thread
  stacks, and whatever the C library keeps.

A drop in `heap.live_bytes` says the allocator was told the memory is free. It
does not say resident memory fell: the allocator usually keeps freed pages for
the next request, so RSS follows later, or not at all.

The labelled series are emitted by `observe.scrape()` when attribution data
exists:

| Scrape series | Kind | Labels | What it measures |
| --- | --- | --- | --- |
| `actors_attributed_turns_by_handler_total` | counter | `dispatch`, `msg_type`, `handler` | Actor turn count grouped by dispatch pointer, message type id, and resolved handler name. |
| `actors_attributed_turn_duration_ns_by_handler_total` | counter | `dispatch`, `msg_type`, `handler` | Total actor turn duration in nanoseconds for the same label set. |
| `supervisor_restarts_by_child_total` | counter | `supervisor`, `child` | Each supervised child's lifetime restart count, one row per child across every registered supervisor tree. |
| `mailbox_dropped_new_total` | counter | `actor` | Incoming user messages discarded by the declared policy. |
| `mailbox_dropped_old_total` | counter | `actor` | Queued one-way messages evicted to admit a new message. |
| `mailbox_coalesced_total` | counter | `actor` | Queued user messages superseded by a matching key. |
| `mailbox_dropped_on_stop_total` | counter | `actor` | Queued user messages retired at terminal stop, termination or fault. |
| `mailbox_dropped_on_stop_by_type_total` | counter | `dispatch`, `actor_type` | The same retired messages, summed over every incarnation of an actor type. |
| `timer_refused_total` | counter | `actor` | Deliveries refused by the destination's declared overflow policy (`actor.timer_refused`). |
| `timer_rejected_total` | counter | `actor` | Deliveries discarded because `on_full: .Reject` ruled out a capacity wait (`actor.timer_rejected`). |

A one-shot message lost under a discarding mailbox policy emits
`actor.timer_discarded` unless its overdue guard faults the actor. These
losses count under the mailbox policy that caused them.

Mailbox loss and timer counters require the hot tier. Without it the scrape
leaves their series out. Per-actor series disappear when the runtime retires that
incarnation, even if another handle still retains its storage. The by-type series
lasts the whole run, so the requests a terminated pool discarded stay readable
after its workers are gone; it holds one row per actor type. A refused send is
not a discarded message. System-lane signals and unpublished blocked senders
are excluded. The actor API also reports capacity, policy and the mailbox
loss counters beside depth and the high-water mark.

`hew observe` lists actors under their supervisors. Press Enter on a row for
its mailbox, restarts, waits, crashes and latest events, and `e` for all of its
events. The desktop app also offers **View supervisor decisions** for the
role's owning supervisor.
Selection uses producer and incarnation identities, not display labels.
Older v1 producers remain readable and explicitly show unavailable details.
The additive HTTP `runtime_series` list uses the same `std.observe` catalogue
and exact decimal counter values; it does not introduce a second registry.

How to read the labelled series:

- `handler` is the most useful label. With profiler support enabled, it resolves
  to names such as `Counter.increment`.
- `msg_type` is an integer message type id. It is useful for joining samples but
  is not meant to be hand-decoded.
- `dispatch` is the dispatch function pointer rendered as hex. Treat it as a
  process-local grouping key, not a stable cross-run identifier.
- `actor` names one actor incarnation by its serial, its place in the
  process's spawn order: `Worker#7` in a crash report, trace or `hew observe`
  is the same actor. No other actor of the process takes that number.
- `child` is the declared child slot name (e.g. `store`), not the actor type.
  `supervisor` identifies the owning supervisor as `supervisor:` and its own
  serial, a process-local grouping key like `dispatch`, not a stable cross-run
  identifier.
- The labelled series are scrape-only. Use the aggregate scalar metrics when you
  need `observe.read`.

## Actor attribution

Actor attribution is enabled by the hot tier. During actor dispatch, the runtime
records a turn count and duration against the actor handler. This lets you answer
questions such as:

- Which actor handler is receiving the most turns?
- Which handler is accumulating the most processing time?
- Did a specific workload reach the handler you expected?

Use this pattern in examples and tests that need deterministic scrape output:

This fragment uses the `Counter` actor and `std.observe` import from the example above.

```hew,ignore
let counter = spawn Counter { count: 0 };
counter.increment(1).expect("increment completes");
let value = counter.total().expect("total query completes");
let _barrier = observe.barrier().expect("barrier succeeds");
println(observe.scrape());
```

Then look for handler-labelled lines in the scrape text. Without
`HEW_OBSERVE=hot`, the attribution counters read `None` and their labelled
series are absent from the scrape.

## `HEW_OBSERVE=hot`

`HEW_OBSERVE` controls the hot observe tier. The runtime enables it when the
environment variable is one of:

```text
1, true, yes, on, hot
```

Use `HEW_OBSERVE=hot` when you need:

- Heap allocation totals and counts.
- String copy costs and collection detach counts.
- Actor turn totals and duration totals.
- Per-handler actor attribution in scrape output.

Cheap gauges and many runtime-hook counters are readable without the hot tier.
A hot-tier counter reads `None` and is absent from the scrape until the tier is
enabled, so a missing series never reads as a zero count. Hew code cannot enable the hot
tier at runtime today; set the environment before launching the program.

## Profiler HTTP endpoints and `hew observe`

Start a Hew program with the runtime profiler enabled:

```sh
hew run --profile myapp.hew
```

On Unix, `--profile` sets `HEW_PPROF=auto` if it is unset, which uses a per-user
Unix socket that `hew observe` can discover. To use a TCP endpoint directly:

```sh
HEW_PPROF=:6067 HEW_OBSERVE=hot hew run --profile myapp.hew
```

Then query the HTTP endpoints:

```sh
curl -fsS http://127.0.0.1:6067/api/observe/scrape
curl -fsS http://127.0.0.1:6067/api/actors
curl -fsS http://127.0.0.1:6067/api/metrics
```

The key endpoints for observe users are:

| Endpoint | Format | Use for |
| --- | --- | --- |
| `GET /api/observe/scrape` | plain text | Full observe registry in scrape format, including hot counters and labelled actor attribution. |
| `GET /api/actors` | JSON envelope | Per-actor rows: `id`, `pid`, `actor_type`, `state`, `msgs`, `time_ns`, `mbox_depth`, `mbox_hwm`, `activity`. |
| `GET /api/metrics` | JSON envelope | Current profiler metrics: timestamp, task/message counters, active workers, allocator stats, and TCP counters. |
| `GET /api/metrics/history` | JSON envelope | Five-minute, one-sample-per-second profiler ring buffer with abbreviated keys. |
| `GET /api/memory` | JSON envelope | Current allocator stats. |
| `GET /api/cluster/members` | JSON envelope | Cluster membership and relative last-seen ages. |
| `GET /api/connections` | JSON envelope | Connection-manager state and monotonic last-activity readings. |
| `GET /api/routing/table` | JSON envelope | Full node identities, route slots, session incarnations, and connection IDs. |
| `GET /api/traces` | JSON envelope | Reads a non-destructive, cursor-addressed page from the bounded process trace stream. |
| `GET /api/supervisors` | JSON envelope | Flattened supervision tree rows. |
| `GET /api/crashes` | JSON envelope | Recent actor crash records and resolved trap kinds. |
| `GET /api/edges` | JSON envelope | Every message counted by sender type, receiver type and handler, with queue-time and handling-time distributions. |
| `GET /debug/pprof/heap` | gzip protobuf | pprof-compatible heap profile. |
| `GET /debug/pprof/profile` | text | Flat profile text. |

While an actor has a turn, its `activity` says what the turn is doing:

| Field | Value |
| --- | --- |
| `kind` | `running`, `runnable`, `waiting` or `stopping` |
| `handler` | The `Type.handler` of a running or waiting turn |
| `wait` | `reply`, `stream`, `io`, `task` or `sleep` |
| `wakes_in_ns` | Time left in a sleep |
| `elapsed_ns` | Time since the turn began its message, waits included |
| `waiting_for` | Identities of the actors the turn and its tasks wait for |

Each `/api/edges` row counts the messages that actors of one type took from one
kind of sender for one handler, since the program started:

| Field | Value |
| --- | --- |
| `from_kind`, `from_type` | `actor` and its type, or `task` (code outside any actor, such as `main`), `timer` or `peer` |
| `to_type`, `handler`, `msg_type` | The receiver's type and its `Type.handler` |
| `started`, `handled`, `failed` | Turns begun, completed, and cut short by a fault or a stop; the rest are in progress |
| `queued` | From the send to the start of the turn, time spent waiting for mailbox room included |
| `handling` | From the start of the turn to its end, waits included |

`queued` and `handling` hold `total_ns`, `max_ns` and `buckets`. Bucket ends are
fixed, four to each power of two, so a percentile read from them is at most a
quarter too high, and two readings subtract into the distribution between them.
The runtime counts edges while `HEW_PPROF`, `HEW_PROF_OUTPUT` or
`HEW_OBSERVE_RECORD` is set.
Each new sender, receiver and message id adds an entry that stays until the
program ends. Compiled Hew programs have a fixed set of handlers; a C embedder
that keeps inventing message ids grows the table while it is observed.

JSON endpoints are wrapped as:

```json
{"schema_version":"v1","data":{}}
```

They also include the `X-Hew-Schema-Version: v1` header. The scrape endpoint
is plain text and is not JSON-enveloped.

All signed and unsigned 64-bit integer fields are canonical base-10 JSON
strings. Bounded 32-bit and 16-bit fields remain JSON numbers. This preserves
full precision through ordinary JavaScript JSON parsing and native-app IPC.

The machine-readable authority is
[`protocol/observe/v1/openapi.json`](../protocol/observe/v1/openapi.json).
It defines required and nullable fields, integer widths, units, clock semantics,
open string taxonomies, error bodies, and both TCP and Unix-socket transports.
Rust, Swift, and TypeScript bindings are generated from that file; run
`make observe-protocol-check` to validate the schema, generated-code drift, and
lossless 64-bit codec tests.

The first trace request omits `stream_id` and `after` and starts at the oldest
event still retained. Continue with the returned stream epoch and exclusive
cursor:

```sh
curl -fsS 'http://127.0.0.1:6067/api/traces?stream_id=<stream_id>&after=<next_cursor>&limit=256'
```

Both cursor parameters must be supplied together. Each observer maintains its
own cursor, so polling does not consume events needed by another observer. A
page containing 256 events only reached the response limit: `has_more` reports
whether retained events remain, while a non-null `overrun` gives the exact
sequence range lost to bounded retention.

`producer_instance_id` changes across process restarts, and `stream_id` changes
when tracing is cleared, reset, or re-enabled. A `409 trace_stream_mismatch`
therefore starts a new observation segment; an old cursor must never be applied
to the new stream. Event `timestamp_ns` values use the producer's monotonic
clock. `clock_anchor` supplies an approximate mapping to Unix time with an
explicit uncertainty, not a cross-node synchronization guarantee.

Trace events carry an honest nullable `subject`, `source_actor`, and
`destination_actor`. Unknown attribution stays `null`; consumers must not infer
causality or destinations from timestamp proximity. Producer overwrite and
sampling counters describe source-side loss. Consumer storage or transport
loss must be tracked separately by the consumer.

For the terminal UI, let it build and start the program, or attach to a running
profiler:

```sh
hew observe                       # the running program, or this package
hew observe app.hew
hew observe app.hew -- --port 8080
hew observe -p shop               # a member of this workspace
hew observe --list
hew observe --pid 12345
hew observe --pid 12345 --pid 23456
hew observe --addr 127.0.0.1:6067
hew observe --addr https://profiler.example.com
```

TCP endpoints use the system proxy settings. Set `NO_PROXY` to bypass the proxy for a particular host. HTTPS verifies the certificate of the profiler or its reverse proxy against the platform trust store.

Inside a package, `hew observe` alone builds and starts the package, with the
entry point `hew run` uses. If Hew programs that listen (`HEW_PPROF=auto` or
`hew run --profile`) are already running, it lists them and the package to
choose from. Outside a package it attaches to the only one running, lists
several, or waits for one to start. The header says `started` or `attached`:
`q` ends a program that the observer started and leaves an attached one
running. A started program reads no standard input; to type into one, run it in
its own terminal and attach.

Repeat `--pid` (or use comma-separated PIDs) to watch several processes in one
observer, and `[` and `]` to switch between them.

The observer has five views: `1` actors in their supervision tree, `2` the map
of who sends to whom, `3` waits (cycles first, then who waits for whom), `4`
trace events, and `5` cluster state and every runtime series.
`Enter` opens a row in place and `?` lists the keys. In views `1`, `4` and `6`,
`/` keeps the rows that hold every word typed, so `/crash payments` in the
events finds that actor's crashes. The observer keeps the latest 4,000 events
and drops sends before others. The last state stays on
screen after the program ends. A program that the observer started has its
output in view `6`, its exit status in the header and the source around each
crash, and quitting the observer ends it.

The map hangs each actor type below the senders that reach it. `WAIT` is the
time from a send to the start of its turn, `TURN` the time from there to the
turn's end, `NOW` the turns in progress and `QUEUE` the fullest mailbox of the
type against its room. Rates and percentiles cover the last ten seconds;
percentiles of the whole run are dimmed while a path is idle. `↑` marks a type
whose own paths are drawn elsewhere. An open row splits a path by handler, with
one bar for each power of two. These come from the runtime's own counts, so
they include every message however busy the program is.

### Recording how a program ended

`HEW_OBSERVE_RECORD=<file>` makes a program write its last state to `<file>` in
the v1 envelope: actors, supervisors, message edges, crashes, the latest 4,096 trace events,
metrics and cluster state (`Recording` in the contract). The actors and edges are read
before a stop, a stall recovery or a shutdown deadline touches them, so the
file shows what each one was waiting for. `hew observe <file>.json` opens it.

A recording turns on tracing and the hot tier, as `HEW_PPROF` does, and needs
no listener. A program that starts no actor runtime writes none, and neither
does one that a signal kills outright. WASI programs do not support it.

`hew observe` is included in the `hew` CLI.

## Choosing an observation surface

- Use `std.metrics` to define application counters, gauges, and histograms;
  `std.observe` reads runtime-owned measurements.
- Choose the endpoint for the shape you need: `observe.read`,
  `observe.scrape`, `/api/metrics`, `/api/actors`, and
  `/api/metrics/history` expose purpose-specific schemas.
- `series()` lists metric names and `scrape()` includes names and `# TYPE`.
  The current API has no description or unit fields; document those alongside
  the application that defines each metric.
- `observe.barrier` waits for attribution visibility. It does not flush or
  publish custom metrics.
- `hew observe` provides the terminal observer in the `hew` CLI.
- The TUI targets interactive terminals. Use the HTTP endpoints for scripts,
  CI, and other non-TTY clients.
