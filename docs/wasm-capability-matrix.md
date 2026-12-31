# Hew WASM Capability Matrix

Use this matrix to choose between browser analysis, browser sandbox execution,
and WASI execution. The feature table is generated from
`wasm-capability-manifest.toml`, which also supplies the type checker’s WASI
diagnostics. The checker rejects unavailable calls before code generation.

---

## Target tiers

| Tier | Crate / Target | Use case |
|------|----------------|----------|
| **Tier 1** | `hew-wasm` compiled to `wasm32-unknown-unknown` via `wasm-bindgen` | Browser source analysis and verified SIR package compilation |
| **sandbox-vm** | `hew-sandbox-vm` TypeScript worker | Deterministic execution of verified SIR packages |
| **Tier 2** | `hew-runtime` compiled to `wasm32-wasip1` (formerly `wasm32-wasi`) | WASI execution — `hew build --target=wasm32-wasi` |

**Tier 1** exposes editor APIs and `compileToSandboxBytecode` in the canonical
`@hew-lang/wasm` package. It runs the shared frontend through verified ownership
SIR and projects the result into the VM package.

**sandbox-vm** loads that package and checks its declared operations against
implemented runtime shims before executing any instruction. Actors, tasks,
selection and pipes resume through explicit SIR edges on a deterministic
scheduler. Native host I/O is rejected with `native_only`; missing VM operations
use `not_implemented`; malformed packages use `invalid_package`. Native/VM
parity is established by source execution tests, not matching refusals.

**Tier 2** is a genuine execution runtime on top of the WASI ABI.  It uses a
single-threaded cooperative actor scheduler and provides a meaningful subset of
the native runtime capabilities.

`hew build --target=wasm32-wasi --link=dynamic` and the browser compiler build a
**side module** for a module host such as `@hew-lang/wasm-host`, in a page or in
Node. A row marked "Side modules only" is admitted there, because the host
supplies the operation, and refused in a standalone WASI program.

Native `hew eval` compiles an expression or script ahead of time and executes a
child process; its prompt loads each line into one long-lived worker. Hew supports native AOT, WASI runtime execution, and browser sandbox
execution.

For CLI eval, `hew eval --target wasm32-wasi <expr>` and
`hew eval --target wasm32-wasi <file>` run through Tier 2. The interactive
prompt (`hew eval --target wasm32-wasi` with no file or expression) is rejected,
and `--format json` is supported only for those non-interactive eval modes.

---

## Feature disposition table

The **Checker disposition** column documents what the type checker emits when
compiling for Tier 2. An unsupported capability without a dedicated diagnostic
is identified directly; its runtime-status cell states the current behaviour.

| ID | Feature surface | Diagnostic label | Checker disposition | Diagnostic reason | Runtime status |
|----|-----------------|------------------|---------------------|-------------------|----------------|
| `basic-actors` | Basic actors (`spawn`, `send`, `receive`, `ask/await`) | Basic actors (`spawn`, `send`, `receive`, `ask/await`) | Pass | — | Implemented on the wasm32 process driver: the same actor core the native target runs, with the parked root draining the run queue in place of worker threads |
| `exit-status-range` | Process exit statuses above 125 | Process exit statuses above 125 | Pass | — | WASI `proc_exit` refuses a status above 125, so `exit(n)` for n greater than 125 reaches the host as 1 rather than n. Every other status matches native, including the exit-1 rule an unrecovered fault follows (HEW-SPEC-2026 5.8), whose trap code is a diagnostic tag and never the status |
| `actor-crash-containment` | Actor-local checked faults and restart | Actor-local checked faults and restart | Pass | — | Checked handler, init and start faults release owned state and return through failure edges; supervised faults use the shared restart and settlement policy |
| `observe-counters` | Runtime counters and in-process scrapes (`std.observe`) | Runtime counters and in-process scrapes (`std.observe`) | Pass | — | WASI and the browser VM measure live storage, actors, ready work and mailbox depth. The VM counts compiler-described guest storage. HEW_OBSERVE=hot enables heap byte totals, turns, mailbox losses by actor and retirement by type on both WASI and the browser VM; WASI also counts allocation/free events and turn duration. The profiler HTTP server, and the message edges that only it and HEW_OBSERVE_RECORD report, require native execution. |
| `actor-heap-limits` | Actor and scope limits (`#[max_heap]`) | Actor and scope limits (`#[max_heap]`) | Pass | — | The shared budget accounts for retained payloads, queue entries, suspension and cleanup. A failed charge follows the checked failure path. |
| `actor-drain` | Actor-set drain (`hew_actor_drain_set`) | Actor-set drain (`hew_actor_drain_set`) | Pass | — | The driver runs pending work up to the deadline. The embedder receives the remaining live and crashed actor IDs. |
| `generators` | Generators (`gen fn`) | Generators (`gen fn`) | Pass | — | Scalar-parameter and `fn[clone]`-parameter `gen fn` forms execute through checked continuation frames on Tier 2; full consumption and early-break cleanup verified under wasmtime at O0 and O2 |
| `patterns-adts-generics` | Pattern matching, ADTs, generics | Pattern matching, ADTs, generics | Pass | — | Implemented |
| `collections-arithmetic` | Standard collections, arithmetic | Standard collections, arithmetic | Pass | — | Implemented |
| `layout-hashmap-hashset` | Layout-backed `HashMap` / `HashSet` | Layout-backed `HashMap` / `HashSet` | Pass | — | Supported on Tier 2; descriptor ABI uses target-width layout fields and descriptor hook pointers are value-correct under wasmtime |
| `actor-ask-reply` | Actor ask/reply | Actor ask/reply | Pass | — | Implemented |
| `select` | `select {}` (any arm kind, any timeout expression) | `select {}` operations | Pass | — | Checked readiness waitsets for tasks, actor calls, streams and timers on the cooperative driver |
| `supervision-trees` | Supervision trees (`supervisor`, child role access, `stop(supervisor)`) | Supervision tree operations | Pass | — | Checked child construction, restart strategies, stable roles and cooperative teardown use the shared actor runtime |
| `link-monitor` | Actor `link` / `unlink` / `monitor` / `MonitorRef.close` | Link/monitor operations | Pass | — | Local actor and role observations share typed LINK/DOWN delivery and owned subscription cleanup |
| `structured-concurrency` | Structured concurrency (`scope {}`, `fork`, `await`) | Structured concurrency scopes | Pass | — | Checked scope joins, cancellation and cleanup on the cooperative driver |
| `tasks` | Scope-spawned `Task` handles | Task handles spawned from scopes | Pass | — | Checked task continuations, ordered batches and races on the cooperative driver |
| `semaphore-non-blocking` | `semaphore.new`, `Semaphore.clone/try_acquire/release/count/close` | `semaphore.new`, `Semaphore.clone/try_acquire/release/count/close` | Pass | — | Explicitly cloned affine handles share a permit count and close independently |
| `semaphore-blocking-acquire` | `Semaphore.acquire`, `Semaphore.acquire_timeout` | `Semaphore.acquire`, `Semaphore.acquire_timeout` | Pass | — | Owned permit acquisition with cancellation and shared-wheel deadlines |
| `utc-calendar` | `std.time.datetime` and `std.time.cron` | UTC dates and schedules | Pass | — | Native, WASI and browser programs share the UTC calendar implementation. |
| `timers-sleep` | `sleep`, `sleep_until` | Timer operations | Pass | — | Cooperative coroutine suspension, including within actor handlers |
| `io-deadlines` | `deadline_remaining()` and per-operation `timeout:` | Ambient I/O deadlines | Pass | — | Files and standard I/O use the earlier of the request deadline, the enclosing scope and the operation timeout. The browser VM uses virtual time. WASI checks expiry before synchronous host I/O and polls stdin readiness against the deadline; preview1 cannot interrupt a host file syscall already in progress. The native-only network and readiness operations below retain their capability refusals with a timeout. |
| `blocking-on` | `#[blocking_on]` | Blocking calls on borrowed resources | Pass | — | WASI executes linked C functions synchronously after checking the deadline. The browser VM runs registered synchronous operations and refuses the blocking-on capability for other endpoints before execution. |
| `timers-every` | `#[every(duration)]` periodic handlers | Timer operations | Pass | — | Cooperative periodic dispatch on WASI and checked periodic handlers in the browser VM |
| `streams` | Pipe operations (`stream.pipe`, `Stream<T>.*`, `Sink<T>.*`) | Pipe operations (`stream.pipe`, `Stream<T>.*`, `Sink<T>.*`) | Pass | — | Implemented on the wasm32 process driver: the same suspending queue core the native target runs, with a parked producer or consumer resumed from the driver's run queue instead of a worker thread. The file and socket backings of the same handle types are separately classified |
| `filesystem-streams` | `std.fs.read`, `std.stream.open`, `std.fs.open_read`, `std.fs.open_write` | Files and file-backed streams | Pass | the WASI host must preopen a directory containing the guest path. The CLI and browser supply no ambient filesystem access | Browser file opens, whole-file reads and writes, file streams and directory creation use the OPFS directory supplied for that direction. File deletion requires removal through a file handle. WASI preview1 reads and writes regular files under explicit directory grants. On WASI, stream reads, line adapters, EOF and select use the same managed results as native execution. Atomic replacement reports uncertain durability when the host cannot sync the directory after a rename. Metadata and bounded reads without following the final symlink use the same grants. WASI preview1 lacks numeric owners, Unix modes, file locks and filesystem capacity queries. |
| `directory-resources` | Host-supplied directory resources | Host-supplied directory resources | Pass | the host must explicitly supply directory authority; no ambient directory is granted by default; browser cancellation drains or aborts pending file operations, while synchronous WASI host syscalls cannot be interrupted after entry | WASI preview1 uses explicitly preopened directories; the browser VM uses explicitly supplied OPFS descendant handles with existing directional directory/file owners and asynchronous host completion; external picker handles are refused |
| `shutdown-observation` | `std.os.wait_for_shutdown` | Shutdown observation | Pass | — | Waits for Close on the WASI driver and sandbox VM. A program can request shutdown on either engine. |
| `termination-signals` | `std.os.shutdown_signal` | Termination signal subscriptions | Reject (`TerminationSignals`) | termination requests arrive through native signal handlers and a dispatcher thread; a wasm32 module receives no SIGTERM or console control events | Native-only signal dispatcher |
| `descriptor-readiness` | `std.io.watch_readable`, `std.io.watch_writable` | Descriptor readiness watches | Reject (`DescriptorReadiness`) | a readiness watch waits on the native I/O reactor, which is not compiled for wasm32 | Native-only reactor watch |
| `http-client` | `std.net.http.client.*`, `client.Response.*` | std.net.http.client operations | Side modules only (`HttpClient`) | a WASI program has no network; `hew build --link=dynamic` builds a module for a host that carries HTTP | A module host carries the messages: `@hew-lang/wasm-host` routes local addresses to the same program and fetches others |
| `smtp` | `std.net.smtp.*`, `smtp.Conn.*` | std.net.smtp operations | Reject (`Smtp`) | the std.net.smtp transport is native-only and has no wasm32 SMTP bridge | Native-only transport wrapper |
| `websocket` | `websocket.connect`, `websocket.listen`, `websocket.Conn.*`, `websocket.Server.*` | std.net.websocket operations | Reject (`WebSocket`) | the std.net.websocket transport uses native sockets and OS threads and has no wasm32 WebSocket bridge | Native-only socket and reader-thread transport |
| `http-server` | `http.listen`, `http.Server.*`, `http.Request.*` | HTTP server operations | Side modules only (`HttpServer`) | a WASI program has no network; `hew build --link=dynamic` builds a module for a host that carries HTTP | A module host carries the messages: `@hew-lang/wasm-host` routes local addresses to the same program and fetches others |
| `endpoint-parsing` | `net.parse_endpoint`, `net.port_arg`, `net.size_arg`, `net.duration_ms`, `tls.options`, `websocket.options` | Endpoint validation and connection settings | Pass | — | Validating an address and constructing options use ordinary values without opening a socket |
| `tcp-networking` | `net.listen`, `net.connect`, `net.Listener.*`, `net.Connection.*` | TCP networking operations | Reject (`TcpNetworking`) | hew_tcp_listen / hew_tcp_connect require the native OS socket layer; the transport runtime module is not compiled for wasm32 | Native-only runtime module |
| `process-settings` | `process.command`, `process.inherited_options` and `http.Limits` | Command and server configuration | Pass | — | Arguments, spawn options and HTTP limits are ordinary values. Launching a child or binding a socket requires a native host. |
| `process-execution` | `process.run`, `process.run_argv`, `process.start`, `Command.output`, `process.Child.*` | Process execution operations | Reject (`ProcessExecution`) | hew_process_start_shell / hew_process_start require the native OS process model; the process runtime module is not compiled for wasm32 | Native-only runtime module |
| `tls` | `tls.connect`, `tls.TlsStream.*` | std.net.tls operations | Reject (`Tls`) | the std.net.tls transport is backed by rustls over native sockets and has no wasm32 TLS bridge | Native TLS-over-TCP stack today; no documented wasm32 path |
| `quic` | `std.net.quic.*`, `quic.QUICEndpoint.*`, `quic.QUICConnection.*`, `quic.QUICStream.*`, `quic.QUICEvent.*` | std.net.quic operations | Reject (`Quic`) | the std.net.quic transport is backed by quinn over native sockets and has no wasm32 QUIC bridge | native QUIC is feature-gated and not compiled for wasm32 |
| `dns` | `std.net.dns.resolve`, `dns.lookup_host` | std.net.dns resolver operations | Reject (`Dns`) | the std.net.dns resolver uses the native OS resolver and has no wasm32 implementation | Native OS resolver; not compiled for wasm32 |
| `process-context` | `std.os.args`, `args_tail`, `env`, `has_env`, `set_env`, `remove_env`, `cwd`, `home_dir` and `temp_dir` | Program arguments, environment and guest paths | Pass | — | Arguments and environment come from the WASI host. Changes stay in the guest. Directory names do not grant filesystem access. |
| `std-os` | `std.os.hostname` and `pid` | std.os host identity | Reject (`OsEnv`) | WASI supplies no host name or process ID | Requires host information outside the WASI process environment |
| `distributed` | `Node.*` (`start`, `shutdown`, `connect`, `identity_key`, `id`, `peer`, `publish`, `lookup<A>`), `std.net.cluster` observation operations, `std.net.service` acquisition and grants, `std.work`, remote actor calls, and remote monitor/link operations | Distributed node and remote-actor operations | Reject (`Distributed`) | the Node cluster API and remote actor calls route through the native mesh transport (hew_node_api_* / hew_remote_call_*), which is not compiled for wasm32 | Node signing identities, hybrid TLS connections, cluster admission, registry/SWIM, structural service acquisition, cross-node lifecycle and metadata transport between nodes are native-only. WASI and the sandbox VM retain ordinary data codecs, including open enums, and support local metadata, deadlines and trace context. |
| `stdin-input` | Standard input reads | Standard input reads | Pass | — | Native and WASI standard input is host-provided |
| `crypto-random` | `std.crypto.hash.random_bytes` | std.crypto.hash.random_bytes operations | Pass | — | Implemented via OS entropy on native targets and WASI `random_get` (`getrandom`) on `wasm32-wasip1`; fails closed when entropy is unavailable |
| `crypto-encrypt` | `std.crypto.encrypt.*` | std.crypto.encrypt operations | Pass | — | Implemented in pure Rust (`aes-gcm` + `getrandom`) across native and `wasm32-wasip1` |
| `crypto-sign` | `std.crypto.sign.*` | std.crypto.sign operations | Pass | — | ML-DSA-65 and Ed25519 (RFC 10073). ML-DSA comes from AWS-LC on native targets and from pure Rust (`ml-dsa`) on `wasm32-wasip1` |
| `jwt` | `std.crypto.jwt` | JSON Web Tokens | Pass | — | Native and WASI programs share JWT claim validation and support HS256, HS384 and HS512. |
| `unseeded-random` | Unseeded UUID and password-salt generation | Unseeded UUID and password-salt generation | Pass | — | Native and WASI programs use host entropy for UUIDs and Argon2id salts. The seeded program PRNG does not supply either. |
| `filesystem-inspection` | Filesystem inspection outside std.fs | Filesystem inspection outside std.fs | Pass | — | Lexical path operations use the target separator. Path metadata and glob expansion require a preopened directory on WASI or a supplied OPFS read root in the browser. Browser glob matching uses the Wasm compiler module. |

---

## Disposition rationale

### Cooperative execution

`sleep` and `sleep_until` suspend the calling coroutine until its deadline.
They share the timer wheel with `#[every(duration)]` handlers. The process
driver advances the wheel against the WASI clock while the root waits.

Local actors, supervision trees, links, monitors, structured task scopes,
`select` and in-memory pipes share the cooperative runtime on Tier 2.
Supervisor construction and restart retain the same configuration and stable
roles, and terminal hooks complete before child state is released. Semaphore
acquisition, timed acquisition and cancellation also share their owned permit
operation with native execution.

### Host requirements

WASI programs can use ordinary files, file streams and directory resources
within directories the host has opened for them. A missing grant is an I/O
error at run time. The browser sandbox has no ambient filesystem.

Hew rejects operations that need native sockets, subprocesses, termination
signals, descriptor readiness or a distributed node. The WASI Preview 1
target has no portable way to bind and connect the sockets Hew needs.
A host extension by itself does not provide a Hew transport.

The native profiler samples worker threads. A WASI instance drives its own
queue without native workers or a blocking pool. Host profilers can observe
the instance from outside it.

### Faults and cleanup

Checked actor faults follow the same failure and restart rules on native
and WASI. The shared acceptance cases cover calls queued behind a failed
turn, charged values held by a mailbox, failure during cleanup and the
status of an unrecovered fault. A hardware fault or a WebAssembly engine
trap outside a checked Hew operation can end the process or instance.

---

## Program end

Every execution target follows the same rule (HEW-SPEC-2026 §5.9): returning
from `main` ends the root task, and the program runs until its actors have
finished their accepted turns, sleeps and pending one-shot timers. Nothing has
a default time limit.

- **Native and the deterministic driver** wait on the runtime clock. Under
  `HEW_DETERMINISTIC` a program that sleeps an hour after `main` returns ends at
  once, at virtual time one hour, and a `shutdown(within:)` deadline cuts work at
  exactly its virtual instant.
- **WASI** waits for timers instead of stopping sleepers, and stops actors in
  the native order.
- **The sandbox VM** keeps actor timers running after `main` returns, stops
  unsupervised actors before supervisors, and honours `stop: none`,
  `#[background]`, `shutdown` and the same reports as native.
- **`shutdown()` and `os.wait_for_shutdown()` work on every target.**
  WASI and the sandbox VM observe program-requested Close directly and in
  `select`. Data streams continue to their source EOF. Termination signals and
  `HEW_SHUTDOWN_WITHIN` are native-only (`termination-signals` above): a wasm32
  module receives no SIGTERM or console event, so a program there ends when its
  work is done or when it calls `shutdown` or `exit`.
- **A closed standard output** ends a native Unix program by SIGPIPE. A wasm32
  module has no such signal: the failed write is dropped and the program
  carries on.
- **A stalled program** (work remains, nothing can wake it) is reported at once
  with the native report and exits 1 on every target. The sandbox VM reports an
  exhausted step budget with the same held-open lines.

---

## Generators on WASM — note

`gen fn` uses LLVM's switched-resume coroutine lowering, emitted by
`hew-codegen-rs/src/physical_coro.rs`, with checked polling and cleanup through
`hew-runtime/src/generator_checked.rs` and `cont.rs`. LLVM constructs and
optimizes frames using the target data layout, and these runtime modules
are compiled for wasm32. WASI execution at O0 and O2 verifies scalar parameters
and a named function supplied to a `fn[clone]` parameter through full consumption
and early break, including producer defer cleanup.

A generator reads a file stream under the same guest directory grant as
any other caller. A socket operation still requires a native transport.

---

## Playground capability contract

`examples/playground/manifest.json` carries a `capabilities` object on every
entry that maps the feature disposition from this table into a machine-readable
form consumed by browser/playground tooling and the WASI e2e test suite.

```jsonc
{
  "capabilities": {
    "browser": "analysis-only",  // always — Tier 1 is analysis-only
    "wasi":    "runnable"        // or "unsupported" — see table below
  }
}
```

### Capability values

| Field | Value | Meaning |
|-------|-------|---------|
| `browser` | `"analysis-only"` | The entry can be analysed (lex/parse/typecheck) in-browser via `hew-wasm`. This value tracks the `hew-wasm` analysis crate and is invariant for all curated entries in this manifest; the sandbox VM execution target is tracked separately in `hew-lang/playground`. |
| `wasi` | `"runnable"` | The example compiles and executes correctly under `hew build --target=wasm32-wasi` (Tier 2). |
| `wasi` | `"unsupported"` | The example requires an operation the checker rejects. Its entry names the feature and gives the reason. |

### Current WASI capability summary

<!-- BEGIN GENERATED: playground-wasi-capability-summary -->
| Example | `capabilities.wasi` | Reason |
|---------|---------------------|--------|
| `basics/hello_world` | `runnable` | Verified by WASI end-to-end execution |
| `basics/fibonacci` | `runnable` | Verified by WASI end-to-end execution |
| `basics/float_arithmetic` | `runnable` | Verified by WASI end-to-end execution |
| `basics/float_division` | `runnable` | Verified by WASI end-to-end execution |
| `basics/float_nonfinite_compare` | `runnable` | Verified by WASI end-to-end execution |
| `basics/higher_order_functions` | `runnable` | Verified by WASI end-to-end execution |
| `basics/if_let_value` | `runnable` | Verified by WASI end-to-end execution |
| `basics/mixed_numeric` | `runnable` | Verified by WASI end-to-end execution |
| `basics/stmt_control_flow` | `runnable` | Verified by WASI end-to-end execution |
| `basics/stmt_if` | `runnable` | Verified by WASI end-to-end execution |
| `basics/stmt_if_let` | `runnable` | Verified by WASI end-to-end execution |
| `basics/stmt_match` | `runnable` | Verified by WASI end-to-end execution |
| `basics/string_interpolation` | `runnable` | Verified by WASI end-to-end execution |
| `basics/clone_value` | `runnable` | Verified by WASI end-to-end execution |
| `basics/display_scalars` | `runnable` | Verified by WASI end-to-end execution |
| `concurrency/actor_pipeline` | `runnable` | Verified by WASI end-to-end execution |
| `concurrency/async_await` | `runnable` | Verified by WASI end-to-end execution |
| `concurrency/counter_actor` | `runnable` | Verified by WASI end-to-end execution |
| `concurrency/supervisor` | `runnable` | Verified by WASI end-to-end execution |
| `language/arithmetic_operators` | `runnable` | Verified by WASI end-to-end execution |
| `language/array_indexing` | `runnable` | Verified by WASI end-to-end execution |
| `language/string_slicing` | `runnable` | Verified by WASI end-to-end execution |
| `language/while_loop` | `runnable` | Verified by WASI end-to-end execution |
| `language/wildcard_match` | `runnable` | Verified by WASI end-to-end execution |
| `language/match_guard` | `runnable` | Verified by WASI end-to-end execution |
| `language/compound_assign` | `runnable` | Verified by WASI end-to-end execution |
| `language/f64_nonfinite_render` | `runnable` | Verified by WASI end-to-end execution |
| `language/f64_finite_render` | `runnable` | Verified by WASI end-to-end execution |
| `machines/traffic_light` | `runnable` | Verified by WASI end-to-end execution |
| `types/collections` | `runnable` | Verified by WASI end-to-end execution |
| `types/pattern_matching` | `runnable` | Verified by WASI end-to-end execution |
| `types/record_types` | `runnable` | Verified by WASI end-to-end execution |
| `types/field_shorthand` | `runnable` | Verified by WASI end-to-end execution |
| `types/wire_types` | `runnable` | Verified by WASI end-to-end execution |
| `types/structural_bounds` | `runnable` | Verified by WASI end-to-end execution |
| `types/record_equality` | `runnable` | Verified by WASI end-to-end execution |
| `types/tuple_values` | `runnable` | Verified by WASI end-to-end execution |
| `types/generic_aggregate_eq` | `runnable` | Verified by WASI end-to-end execution |
| `types/option_result_methods` | `runnable` | Verified by WASI end-to-end execution |
| `types/vec_operations` | `runnable` | Verified by WASI end-to-end execution |
| `types/vec_f64_nonfinite_contains` | `runnable` | Verified by WASI end-to-end execution |
| `types/vec_inclusive_slice` | `runnable` | Verified by WASI end-to-end execution |
| `types/record_clone` | `runnable` | Verified by WASI end-to-end execution |
| `types/fn_field_call` | `runnable` | Verified by WASI end-to-end execution |
| `types/method_clone` | `runnable` | Verified by WASI end-to-end execution |
<!-- END GENERATED: playground-wasi-capability-summary -->

Each `runnable` example is compiled and executed by the WASI end-to-end test,
which compares its output with the checked expectation. Each `unsupported`
example is checked for the capability-specific diagnostic shown above.

Run `make playground-wasi-check` in a codegen-capable environment to verify
the curated examples against the Tier 2 runtime.
