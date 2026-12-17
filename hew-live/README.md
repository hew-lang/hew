# Experimental live execution

Stage the compiler, standard library, shared runtime, both live companions and
the prepared native node module together:

```sh
make live-sdk LIVE_SDK_DEST=/path/to/new/hew-live-sdk
export PATH=/path/to/new/hew-live-sdk/bin:$PATH
export HEW_WASI_SDK=/path/to/wasi-sdk
```

The destination must be new. The SDK uses the ordinary release layout and can
be moved after staging. The companions find their matching compiler, runtime,
portable libraries and node module relative to their executable. Build inputs
stay in the selected Cargo target; `make clean` cleans that target after its
consumers finish. Native preparation is implemented for ELF and Mach-O; the
end-to-end SDK controls currently run on Linux.

For a checked C export called `create` that returns an opaque owner, the
generated header defines `hew_result_create` and `hew_release_result_create`.
The same names work for an asynchronous export. They refer to the actual
owner and its release function, including when another module defines it.
The component adapters use these names for guest state and owned results.

The staged reference source is `share/hew/live/router.hew`. For the persistent
source prompt, run `hew tool live --runtime /path/to/new/hew-live-sdk/lib/hew/libhew.so`
(use `libhew.dylib` on macOS).

`hew-live` prepares and loads native Hew host exports in a persistent process.
It imports one shared `libhew` runtime and retains code generations through
explicit executable roots and dependency edges. The native boundary is trusted
and tied to an exact build; it is not a public cross-version ABI or an isolation
boundary.

Build and exercise the native execution path with:

```sh
make test-live-native
make test-live-host
make test-live-authoring
```

The test compiles ordinary Hew into a native module, retains a resource owning
an actor and mutable closure across calls, verifies consuming ownership slots,
and closes the actor before retiring its generation. It also rejects a mismatched
compiler identity and reclaims an unreachable generation dependency cycle.

An embedding process must not statically link another Hew runtime. Open the
shared runtime once with `NativeHost::open`, clone that host for additional
owners, and prepare modules with `native::prepare`. That function links a
verified `hew build --emit-obj --export-c` object against the selected runtime.
The returned manifest records the exact module and runtime hashes alongside
compiler and target identities. Load only trusted, immutable prepared artefacts.
The loader checks their identities and runtime symbol resolution before
exposing exports.

Retain a `Generation` with every owning value, suspended call, actor, callback,
borrowed foreign view and destructor descriptor that can enter that code.
Register dependencies with `Generation::depends_on`. Call `NativeHost::collect`
after closing registrations and completing callbacks; dependency cycles without
roots are reclaimed together. The unsafe symbol API requires the generated
header's exact signature and ownership contract. A native runtime lifetime token
still follows the existing `hew_runtime_new` / `hew_runtime_release` contract.

`NativeSession` executes compiler-generated submissions over persistent typed
places. Each result reports actual initialization and write/move revisions,
including work completed before a fault. Clearing a session runs ordinary Hew
cleanup in reverse declaration order and collects cleanup failures. The typed
places retain their defining code until their values and cleanup are released.

The `hew-live-host` worker runs these sessions separately from the compiler,
which already statically links a runtime. One local control connection carries
ordered prepare, execute, inspect, retire and cleanup commands; ordinary Hew
stdio remains available to the program. A lost reply leaves the caller with an
uncertain outcome. The worker never retries or replays a submission.

Preparation supports ELF and Mach-O linker drivers; execution has been tested
on Linux. `hew_compile::live::frontend::LiveFrontend` prepares source inputs
against immutable declaration snapshots and the retained bindings' exact types.
Publish a prepared input using the worker's actual occupancy, even after a
fault, and release the superseded slots it returns. Earlier values and closures
keep their original declarations when a later input replaces a same-name type
or function. Expanded syntax retains macro hygiene and source spans.

An experimental source prompt is available with the matching compiler, worker
and shared runtime:

```sh
make hew-native live-host
target/debug/hew tool live --runtime target/debug/libhew_native.so
```

In a macOS source build use `target/debug/libhew_native.dylib`. Enter declarations, statements or
expressions using ordinary Hew syntax. Values persist between inputs;
initializers execute once. `:type expression` checks without execution,
`:session` lists retained bindings, and `:clear` completes cleanup before
forgetting them. Logical failures preserve completed mutations and actual field
ownership. If the worker disconnects or an operation times out, the prompt ends
with an uncertain-outcome diagnostic and never replays the input. Retired code
artefacts are removed when the worker reports them unloaded; active artefacts
live in the session's scoped temporary directory.

Source snippets and `:load` resolve imports relative to `--project` (the current
directory by default). Ordinary Hew imports retain each imported file's own
resolution context. The worker owns program stdout and stderr; the prompt owns
stdin. Source diagnostics and exact fixes use the original input's offsets;
compiler-generated scaffolding retains its own diagnostic context.
Use `--show-wrapper` to inspect each checked submission's generated source on
stderr before execution.

### Work on a retained service

The circuit-breaker example separates reusable service declarations from its
entry point. Start the prompt at that project with the matching SDK runtime:

```sh
hew tool live --runtime /path/to/hew-live-sdk/lib/hew/libhew.so --project examples/services
```

Then import the service and retain its supervised backend and breaker:

```hew
import breaker;
let service = spawn breaker.BackendService;
let circuit = spawn breaker.CircuitBreaker { backend: service.backend };
fn issue(circuit: breaker.CircuitBreaker, id: i64) -> i64 {
    circuit.request(id).expect("breaker").expect("backend")
}
issue(circuit, 1)
```

The result is `10`. Replace the helper and call it again:

```hew
fn issue(circuit: breaker.CircuitBreaker, id: i64) -> i64 {
    circuit.request(id).expect("breaker").expect("backend") + 1
}
issue(circuit, 2)
circuit.accepted_count().expect("count")
```

The results are `21` and `2`: fresh helper calls use the new declaration while
the actor retains its state. A rejected edit leaves the preceding declaration
available. Actors and retained closures keep their defining code alive; staged
component replacement below supplies quiescence and migration when replacing
the service itself. Finish with `:clear` to release retained owners and code.

### Process standard-input lines

```sh
printf 'first\n\nlast\n' | hew eval --lines 'if line != "" { println(line); }'
hew eval --lines -f filter.hew < events.log
```

The inline body or file contains ordinary Hew statements with an immutable
`line: string` binding. The harness compiles once and processes input in order.
Each iteration has its own local bindings; it can use `continue`, `break` or
`return` just like an ordinary loop. Output is streamed as the program runs.
`--show-wrapper` prints the generated program on stderr; diagnostics identify
the original inline body or file.

Input follows `std.io.read_line`: LF and CRLF delimit lines, blank lines are
preserved, a final unterminated line is processed, and invalid UTF-8 becomes
U+FFFD. No input means no iterations. Read or execution failure exits nonzero;
`--timeout` bounds the complete execution after compilation. `--json` captures
the output and terminal result using the existing eval contract. Standard input
belongs to the data stream, so `-f -` is unavailable in this mode.

## Portable components

The optional `component` feature provides typed bindings for the portable
reference router in `wit/router.wit`. Its Hew implementation uses ordinary
typed pipes to await imported services and retains its accepted-event count in
a guest actor. WIT generation supplies ordinary Hew service functions returning
`Result` and `Option`; the SDK owns their carriers and lifecycle adapter. The
router source uses those typed functions without authoring foreign-call plumbing.
Each component instance contains its own Hew runtime. The same
WIT contract also has an independent Rust implementation.

With an installed WASI SDK, run both implementations through the shared oracle:

```sh
HEW_WASI_SDK=/path/to/wasi-sdk make test-live-component
```

The oracle checks concurrent calls, service errors, Unicode and embedded NULs,
admission refusal while paused, retained-state resume, disposal and snapshot
activation with different instance grants. Generate guest C/Hew bindings and
TypeScript declarations from the same WIT with:

```sh
npm --prefix hew-live/typescript ci
make live-component-bindings COMPONENT_BINDINGS_DIR=output
```

The TypeScript generator uses the pinned Bytecode Alliance Jco transpiler.
Pass `COMPONENT_FILE=router.wasm` to the same Make command to also generate
executable ES modules and core Wasm under `output/typescript/component`.
`output/typescript/wit` contains the canonical contract declarations; generated
component declarations describe its concrete imports, including WASI.
Use the component's generated `instantiate` function to supply its
services and a core-module loader; see `typescript/consumer.ts` for a complete
host consumer. The runtime output contains the lifting/lowering and cleanup
code, rather than relying on TypeScript declarations alone.

WIT `u64` is `bigint`, `option<T>` is `T | undefined`, and `async func` returns
a `Promise`. Top-level `result` errors reject/throw their WIT error payload
(a string in this contract); successful results return the success value.
Errors must be caught as `unknown`, since a Wasm trap or JavaScript host failure
can also reject. Jco owns canonical ABI allocation and copying. This contract
has value records and strings, with no borrowed resource handles. Its versioned
interface names are retained in the generated declarations. This Jco version
uses unversioned runtime import keys despite emitting versioned declaration
keys; the consumer supplies both spellings to the same objects. It also confines
a type assertion to WASI's component-specific resource classes, whose methods
are narrower than the shim's full declarations. The Hew services and handler
are checked directly against the generated WIT declarations.

Cancellation remains the contract's cooperative `resume()` withdrawal of
quiescence. Dropping a JavaScript promise does not cancel a call or undo a
service effect. Await admitted calls and quiescence, then disposal, before
discarding an instance; do not infer that a timeout or promise rejection freed
its guest state. The existing Rust host remains the lifecycle authority for
the full replacement protocol.

Node 24 needs `--experimental-wasm-jspi` when executing these async components.
With a matched SDK and WASI SDK installed, run the actual generated binding
consumer (it builds the existing `preview_router.hew` fixture):

```sh
HEW_WASI_SDK=/path/to/wasi-sdk make test-live-typescript \
  HEW_LIVE_NODE=/path/to/live-sdk/bin/hew-live-node
make lint-live-typescript
```

The consumer typechecks the real component against the canonical WIT types,
then checks a suspended imported service, missing values, service errors,
Unicode/NUL strings, a snapshot above JavaScript's exact-number range,
pause/resume, disposal and replacement. `COMPONENT_FILE` can reuse a component
already built from that fixture. This Linux Node consumer is an experimental
host example; the generator uses portable Node filesystem APIs, but other
platforms and browsers need their own execution validation.

The Hew reference also runs a sleeping periodic actor. The adapter fences host
calls before pausing periodic admission, then drains existing actor turns, child
tasks and one-shot actor requests through the guest's ordinary driver. Suspended
frames block that drain. Periodic registrations and actor state remain owned by
the old instance, so an unsuccessful replacement can resume them. The oracle
checks periodic progress after resume and unchanged state during a sleeping
snapshot. A host must drain every exported call and its release before using the
runtime drain API; an empty ready queue alone does not establish quiescence.
Resuming an in-progress attempt withdraws its snapshot authority and requests
cooperative cancellation. Its borrowed state stays retained until release; a
new snapshot or disposal cannot bypass that cleanup. Ordinary calls may resume
without waiting for the abandoned snapshot's result.

`component::host` runs each Store in a persistent task and keeps deployment
admission outside that task. `Host::prepare` compiles immutable bytes before the
fence. `Host::prepare_cached` also publishes validated bytes to an `ArtifactCache`.
The cache survives host restarts; reload verifies the content digest and compiles
with the current engine. `Host::restore` never loads unchecked native machine code.
`Deployment::status` reads the active epoch and component digest together.
`Deployment::replace` drains admitted calls, snapshots the retained
instance and initializes an ungranted candidate within one host deadline. Fuel
yields let the deadline expire even when candidate initialization loops. Expiry
withdraws the attempt and resumes the old instance; commit enables the candidate
and returns a separate retirement handle for old-instance cleanup. A caller
cancelled after admission does not release its running guest call's lease.
`Deployment::dispose` consumes the deployment and retains its cleanup task.
The host also requests SDK driver turns between calls. Each turn uses the guest's
existing scheduler and reports its next timer delay; the host waits for that
deadline or new ingress. A drive turn retains imported service calls through
completion, including calls made by autonomous actors. These operations run
inside a Tokio runtime.

The host oracle exercises admission drain, caller cancellation, snapshot expiry,
non-terminating candidate initialization, retained-state recovery, predecessor
fencing, autonomous service calls without ingress, cache reopening and disposal.
Reads reject corrupt entries. Uploading the validated component again
atomically repairs its cache entry. Matching concurrent requests share
one compilation and live instances retain their own leases.

### Vibration monitor

[The portable monitor](examples/telemetry.hew) compares each vibration reading
with the mean of the previous two readings. Its host supplies the calibrated
limit for each sample sequence. The first two readings warm the window. Later
observations report the baseline and whether the new reading exceeds the limit.

The monitor has its own [WIT contract](wit/telemetry/telemetry.wit). Its typed
snapshot holds the two readings and the accepted count. Build it with
`component::build::build_telemetry` and activate it through
`component::telemetry::Host`. The latter uses the same store owner, admission
fence and retirement path as the router.

`make test-live-component` warms the monitor, holds an in-flight calibration
request and starts a replacement with a tighter alert threshold. It then
releases the request and checks that the admitted sample reaches the retained
window before the candidate begins serving. A candidate that requires an
empty window is refused, and the active generation continues applying the
retained window. A failed calibration leaves the next observation's baseline
unchanged.

### Authenticated source deployment

`make live-node` builds the experimental `hew-live-node` companion. Its native
transport is ordinary Hew source using `Node`, authenticated peer sessions and a
`#[wire]` control actor. The companion loads that code against one shared native
runtime; each portable deployment keeps its own component Store and guest runtime.
Only the explicitly authorized peer receives the control actor grant.

The staged SDK includes its same-build transport. With individually built
companions, prepare it once in an unused output directory:

```sh
hew-live-node prepare-transport --compiler /path/to/hew \
  --runtime /path/to/libhew.so --output /path/to/live-node
```

Use `HEW_NODE_CONFIG` for the identity, enrolment, listener URIs and seeds.
`HEW_LISTEN` accepts a URI or TOML array. `HEW_TRANSPORTS` restricts the
embedded host's permitted carriers. Set `HEW_LIVE_NODE_MODULE` to the
prepared directory. `HEW_LIVE_RUNTIME` selects the shared runtime when it is not
beside the companion or under the SDK's `lib/hew` directory.

```sh
hew-live-node serve --cache component-cache --allow-peer AUTHORIZED_NODE_ID
hew-live-node attach --endpoint HOST:PORT --node SERVER_NODE_ID
```

`serve` provides reference router services: destination lookup returns the source
name, optionally prefixed by `--destination-prefix`, and emitted deliveries go to
standard error. Embed `network::Server::open` with application `Services`
implementations to provide real destinations and
emission. Closing standard input shuts down the reference server. Its peer grant
owner cancels its observation turn, revokes the export and waits for cleanup.
A new authenticated session for the same authorized identity can reconnect.

`attach` reads and writes JSON lines for a local editor. Its remote operations
use the typed control actor. Every request has `id` and `op`; successful replies
have the same `id`, `ok: true` and `result`. Failures have `ok: false` and `error`.
A line that is not a valid request, including one naming an unknown operation,
fails only that request: its reply carries the request's `id` when one can be
read, otherwise `null`, and the session keeps serving later lines.
Standard output contains only protocol replies. The operations are:

- `context`: `source` names the ordinary source entry. This local operation
  returns `version: 1`, the selected SDK `compiler` path and exact generated
  `sources: [{path, source}]`. Editors register them with that compiler's LSP
  as virtual analysis inputs; no generated module is written into the project.
- `build_prepare`: `source` names an ordinary Hew router source file. The SDK
  generates service bindings and lifecycle glue, builds a portable component,
  uploads it and returns its `digest`. This never activates the candidate.
- `prepare`: `component` names an already built portable component.
- `status`: returns the current `epoch` and `digest`; epoch zero means no active
  deployment.
- `replace`: supplies `digest`, the observed `predecessor` epoch and `within_ms`.
  A successful reply includes the new `epoch`, `digest` and retained `accepted`
  count. A stale predecessor leaves the active instance unchanged.
- `route`: supplies an event's `source` and `body` and returns `accepted`.
- `route_at` supplies the same event plus the `epoch` and `digest` returned
  by `status` or `replace` on this deployment. A stale job returns
  `{"accepted":null}` before the guest runs. A guest can return `false`
  after running. If the connection drops, the effect may already have
  happened. Reconcile it before retrying and read the new peer's status.
- `preview`: supplies a prepared `digest`, `within_ms`, and a `preview` object
  containing independent `state`, `input` and ordered service `fixtures`.
  The result reports `accepted`, `needs_input`, fixture consumption and whether
  guest cleanup completed. Production services and the active deployment are
  untouched. Missing or mismatched fixtures request input instead of performing
  the operation.

Source builds use `HEW_LIVE_COMPILER`, `HEW_WASI_SDK` and
`HEW_LIVE_WASM_LIB_DIR`, with corresponding command-line options and SDK-relative
fallbacks. The compiler defaults to the sibling `hew` executable. Generated C
headers travel with the companion. The source builder compiles the original file
using the normal project manifest, installed packages and relative-import resolver.
Only the generated `router_services` module uses the compiler source overlay;
the SDK does not write into the authored source tree or relocate diagnostic paths. The reference contract requires public `create`,
`route`, `snapshot` and `dispose` functions, as shown in
`tests/fixtures/router.hew`. `hew-live-node build --source router.hew --output
router.wasm` runs this build without connecting to a node.

For a router that retains only a count, use an ordinary
`pub type Router { initial: u64; }` and `pub fn dispose(consume router: Router) {}`.
The adapter keeps the record alive until disposal finishes and releases its
storage. For an owning state, `dispose` must consume its parameter. Put
operations that may wait, such as stopping an actor and waiting for it to
finish, in `dispose`. The resource's `close` method must never suspend.

The Linux native QUIC regression, `HEW_WASI_SDK=/path/to/wasi-sdk make
test-live-network`, executes source preparation, activation, state-preserving
replacement, stale-predecessor refusal, client reconnection, cache reuse after
host restart and orderly shutdown with or without a connected peer. The protocol
must not automatically retry an unconfirmed replacement after disconnect; query
status after reconnecting and reconcile its epoch and digest first.

The VS Code live session prepares saved source through this companion and shows
the active and prepared identities separately. Activation is explicit. Observe
associates invocation metadata with the code digest and activation epoch; its
desktop companion exposes status and isolated preview. Ordinary trace collection
records metadata without source event bodies or service responses. Preview uses
operator-supplied state, inputs and fixtures; metadata-only traces do not supply
those responses.

The same network oracle also installs identical component bytes on two running
nodes with different destination services. Select only that witness with
`LIVE_NETWORK_TEST_ARGS=one_portable_source_uses_two_nodes_destination_grants`.

### Run a processing queue

With the experimental Linux SDK, set `SDK` to the installation directory
and put its binaries on your path. Start two local workers with a
component and its descriptor from the provider.

```sh
export PATH="$SDK/bin:$PATH"
pool="$SDK/share/hew/live/examples/processor"
python3 "$pool/run.py" --jobs normalize=/srv/jobs/labels.wasm.json --state ./label-pool
```

The launcher builds the coordinator from the two public interfaces shipped
with the SDK. It uses the installed transport. Send labels as shown under
[Choose a transform](#choose-a-transform-for-each-http-request).
After Ctrl+C, use `python3 "$pool/run.py" --resume ./label-pool`.

To build the sample guests locally, set `HEW_WASI_SDK` to the root of your
WASI SDK and run `python3 "$pool/run.py" --jobs`. From a source checkout
you can also run the stateful example with the same WASI SDK.

```sh
make live-processor
```

The [coordinator](examples/processor/main.hew) queues the first label
before any processor connects. Watch for `listening` and the port. Use
that port in a second terminal to send the next label and read the totals.

```sh
curl -i "http://127.0.0.1:$PORT/jobs" -H 'Content-Type: application/json' \
  -d '{"seq":2,"label":"  NORTH  ","target":""}'
curl "http://127.0.0.1:$PORT/status"
```

Look for a delivery of `north` on A or B and a matching completion from
the coordinator. A blank label is filtered. Send consecutive sequence
numbers starting at 2. An empty target lets either worker take a job.
Use the node ID in a `ready` line to request a particular processor. Try
`make live-processor LIVE_PROCESSOR_ARGS=--actor` for per-processor numbering.
A restarted actor starts a new sequence. Cached bytes preserve code alone.

The [queue](examples/processor/pool.hew) admits four jobs across waiting
and running work. Its direct caller and HTTP endpoint submit the same
`Job`. HTTP 202 confirms admission. A full queue returns 429 without
taking the sequence number. A repeat returns 409. Requests are limited to
4 KiB and labels to 1 KiB. The sequence and queue are local to this run.

With two processors, jobs pinned to one can hold two slots and 32 MiB
of component bytes, including the job being processed. If B goes offline
with two jobs, a third job targeting B gets 429. A can still take new
work. Leave the target empty for jobs that can run anywhere. These can
use all four slots and the full 64 MiB. When no connected worker offers
the required profile, movable jobs for all unavailable profiles share two
slots and 32 MiB. Once a worker connects, jobs pinned to an offline or
incompatible worker count against that same limit. For example, with A
online, one job waiting for B and one waiting for a missing profile leave
two slots for A. Retry a 429 with the same sequence number.

The launcher creates temporary credentials and runs three processes on
loopback. The AOT Hew coordinator compiles against an emitted interface.
It gives each worker the component only on a cache miss and sends jobs
through the observed activation. Each worker grants control only to the
coordinator. The HTTP example accepts local jobs and has no endpoint for
publishing code. Press Ctrl+C to close admission, classify queued work
and drain the running calls.

Run `make test-live-processor` for the interruption test. One processor
leaves and returns with a warm cache. The test later kills it immediately
after a delivery, while the guest holds the reply. The queue reports
`unknown`, refuses an automatic repeat and continues on the surviving
worker. The test damages the stopped worker's cache and verifies that a
fresh upload restores the component before the next delivery. A caller
must reconcile an unknown effect before retrying it.

### Choose a transform for each HTTP request

Run `make live-processor LIVE_PROCESSOR_ARGS=--jobs` and use the port it
prints. The coordinator starts with an empty queue. Each worker grants
it permission to run jobs. Only the operator can choose which components
the coordinator offers.

```sh
curl -i "http://127.0.0.1:$PORT/jobs/normalize" -H 'Content-Type: application/json' \
  -d '{"seq":1,"label":"  CAFÉ  ","target":""}'
curl "http://127.0.0.1:$PORT/results/1"
```

A submission returns 202. A lookup returns 202 while the job is pending
and 200 with the sequence, worker, outcome, body and digest when it finishes.
The digest identifies the component accepted for this job, even if you
replace it before the worker connects. A rejected or uncertain result
carries the same identity. Check the outcome to learn what ran.
Here the body is `café`. The queue retains the last four completions.
An unknown or evicted sequence returns 404. Submit sequence 2 to
`/jobs/number` for an actor that starts fresh on every job. Both
endpoints share the same sequence and capacity.

The queue reserves the full component size for each waiting or running
job, up to 64 MiB in total. A full queue returns 429 and leaves the
sequence free for another attempt. This bounds potential uploads even
when several jobs arrive before the first worker connects.

For one runnable, movable job, the queue wakes an idle worker that
recently used the transform first. Jobs waiting for a missing worker or
profile leave that preference intact. A second runnable job wakes the
pool so a cold worker can help.

When two movable jobs are waiting, a worker can take the second one
first if it uses the worker's most recent successful transform. The
first job can be passed only once. A worker without a match takes the
oldest eligible job immediately. Targeted jobs keep their order. The
worker still checks the digest, so eviction just causes a cache miss.

To use your own portable router component, pass
`LIVE_PROCESSOR_ARGS="--jobs normalize=/absolute/path/labels.wasm"`.
Supply additional `NAME=FILE` pairs to offer more transforms. The
caller sends bytes on a cache miss. HTTP paths never name local files.
A worker rejection and an uncertain reply have separate counts.
Only a missing component triggers a second request.

### Replace a transform while the queue runs

Start the queue with `--jobs`. The coordinator prints each published name
and the SHA-256 digest of its component. To replace `normalize`, enter one
line on the coordinator's standard input. Use the printed digest and the
absolute path to the new component on the coordinator.

```json
{
  "name": "normalize",
  "expected": "<current digest>",
  "path": "/srv/jobs/normalize-v2.wasm"
}
```

The [queue](examples/processor/pool.hew) checks the predecessor and publishes
the new bytes in one actor turn. A stale digest leaves the current binding
in place. An empty `expected` creates a new name. Names use ASCII letters,
digits, underscores and hyphens. The operator supplies regular files up to
32 MiB. Workers validate components before execution, so publication alone
does not guarantee a job will succeed.

Send another label to the same HTTP path. Each accepted job keeps its
original component even if its worker has yet to connect. To roll back,
publish the previous file with the new digest as `expected`. Closing standard input ends operator
updates and leaves the HTTP service running.

### Share a transform between projects

Build the component once. In the provider's project, check its router
interface and write a descriptor beside it.

```sh
hew-live-node describe --component labels.wasm \
  --operation acme.labels.normalize --revision 1 > labels.wasm.json
```

Send both files to the operator. The coordinator needs no provider source.
Keep the two filenames together. The coordinator removes the final `.json`
to locate the component and verifies its size and SHA-256 digest.

```sh
make live-processor LIVE_PROCESSOR_ARGS="--jobs normalize=/srv/jobs/labels.wasm.json"
curl "http://127.0.0.1:$PORT/contracts/normalize"
```

Here `normalize` belongs to the HTTP service. Another queue can offer
the same operation at `/jobs/clean`. A result records the accepted
contract and digest even if the operator replaces the component before
execution. An unqualified local component has a `null` contract.

Use the same publication command on standard input with the replacement
descriptor's path and the current digest. The operation, positive revision
and execution profile must match. Give a new revision its own binding.
A digest lets you check the bytes. Choose a trusted provider and test the
behaviour promised by the revision.

Workers advertise the component interface, return-only service and
resource limits when they join. A contracted job waits for a matching
worker, even if a different worker has a warm copy. It runs in Wasm so
the advertised memory, time and fuel limits apply. Local jobs without a
contract can still use a paired native filter.

The [fixed worker](examples/fixed_worker.rs) runs the same isolated guest
for comparisons with conventional queues. Give it component paths at
startup. After `ready`, send one JSON line such as
`{"index":0,"label":" Café "}` per input on standard input. It writes
the result as a JSON string or `null`.

### Restart a processor queue

By default the coordinator keeps jobs and publications in memory. To keep
them across restarts, give the launcher a new directory on local storage.

```sh
make live-processor LIVE_PROCESSOR_ARGS="--jobs --state ./label-pool"
```

Stop the pool with Ctrl+C, then reopen it from the same directory.

```sh
make live-processor LIVE_PROCESSOR_ARGS="--resume ./label-pool"
```

Keep this directory private. It contains node credentials, job data and
component bytes. One coordinator holds the lock. It prints the highest
accepted sequence and the current names and digests on restart. Continue
with the next sequence, using the new HTTP port.

A 202 response means the queue has saved the job and its chosen transform.
Waiting jobs keep their original bytes across updates and shutdown. If
the coordinator stops after claiming a job but before saving its reply,
the result is `unknown`. Reconcile it before submitting new work. The
queue never sends it again. The last four results survive in completion
order. A missing or damaged checkpoint or required component prevents
startup. The stateful router uses a separate recovery protocol.

### Build a coordinator separately

A processor operator can give a caller just the public interfaces. From
the directory containing the prepared transport, export them with Hew.

```sh
mkdir -p contracts
hew wire emit node.hew --actor Control > contracts/control.hew
hew wire emit node.hew --actor Processor > contracts/processor.hew
```

On the caller's machine, use the Hew SDK and the processor example to
build the coordinator from the two files.

```sh
python3 hew-live/examples/processor/run.py --build-coordinator contracts ./coordinator
```

The build needs no worker implementation or running node. At connection
time the worker still grants access separately. A jobs-only caller can
submit a transform but cannot replace the worker's active router.

### Run an isolated job

Use `hew-live-node serve --cache ./cache --allow-jobs NODE_ID` on an
enrolled worker with the prepared transport. It offers only `Processor`
to that identity. Use `--allow-peer` separately for an administrator who
can replace the active component and send real deliveries. The two modes
are mutually exclusive.

Each submitting node has its own cache, even when a Rust host grants
several nodes access to one worker. The grant identifies the submitter.
A job names only the component and input. The worker keeps the most
recently uploaded components on disk across restarts. The default is 16
per submitter, up to 32 MiB each. Rust hosts set these bounds with
`HostPolicy.max_prepared_components` and `max_component_bytes`. The
compiled component limit applies across the whole host. Evicting job
bytes leaves running jobs and deployed components alone.

Emit the processor interface from the prepared transport with
`hew wire emit --actor Processor transport/node.hew > processor.hew`.
The [Hew client](examples/processor/portable.hew) accepts the resulting
handle and a module. A call can supply the bytes directly. The convenience
function sends them only when the worker replies `NeedComponent`.
If the stored file is missing, corrupt or too large to read, the worker
asks for a fresh copy. It checks the size and digest of the upload
before preparing it. A failed upload ends the call.

```hew
let module = portable.transform(fs.read_bytes("labels.wasm").expect("load labels"));
let input = processor.Event { source: "sensor", body: "  CAFÉ  " };
let result = portable.apply(worker, module, input).expect("transform");
assert(result == .Some("café"));
```

Each job starts with fresh state. Its single output returns to the
caller after cleanup. A filtered input returns `.None`. The guest cannot
use the deployment's destination service. A digest mismatch, guest failure
or uncertain reply ends the call. The [job check](examples/processor/jobs.hew)
in `make test-live-processor` requests a forbidden operation, alternates
two components and verifies that cached actor code still starts at one.

### Use an approved local implementation

The [local filter host](examples/local_filter.rs) builds both adapters
from its own copy of [the normalization function](examples/labels/function.hew).
It gives the caller the portable component and keeps the native code in
its private build directory. The caller uses the same `Processor` handle
throughout. A matching job can run without sending any component bytes.
For a different digest the worker checks its portable cache as usual.

`network::prepare_filter` compiles the local Hew function and checks
its generated C declaration before linking. The driver checks the compiler
build, target, runtime, module and entry point at installation. The example
uses the local compiler's generic CPU target. Only the operator can approve
a pairing. The operator must trust the native code and verify equivalent
behaviour. Keep native filters bounded and stateless. They run with host
privileges and have no Wasm fuel limit. A job cannot supply a path or a
native executable.

The native path charges a successful result for the same destination
lookup and delivery as the isolated router. The payload limit includes
the destination and the transformed UTF-8 bytes. Lowercasing a short
input can expand it beyond that limit. Filtered inputs emit nothing.

`make test-live-processor` installs the local filter while the worker is
running, refuses incompatible replacements and then retires it. The next
job supplies the portable component and subsequent calls reuse the cache.
A failed native invocation returns an error without retrying in Wasm.

### Bring a transform to a running processor

Start one node without any application component. A second node joins,
brings a portable Wasm component and shares work with the first. Try the
two experimental forms side by side, first as ordinary native Hew.

```sh
hew run hew-live/examples/labels/local.hew
```

The [function](examples/labels/function.hew) trims and lowercases each label.
The [actor](examples/labels/numbered.hew) uses that same function and numbers
nonempty labels in the order it handles them. Each instance owns its own
sequence. Start a second instance and see both counters advance independently.

Run the network checks on Linux with a WASI SDK and the normal Hew build
dependencies installed.

```sh
HEW_WASI_SDK=/path/to/wasi-sdk make test-live-network LIVE_NETWORK_TEST_ARGS=joining_peer
```

The test creates temporary identities, enrols both nodes and grants the
joining peer control of the first. It starts the receiver **before** building
the component. Both processes use the compiled Hew transport. The
[joining application](examples/transform_pool.rs) embeds the component
host and sends the portable bytes through the authenticated control actor.
It checks the receiver's digest against its own instance before activation.

Each pair of labels runs concurrently, one per node. An odd final label
goes to the receiver. Both nodes reject blank labels and deliver accepted
labels to their own services. The test checks both deliveries, attempts to
substitute a different component and rejoins with the original one.
A different active transform stays untouched. Rejoining with the same
digest skips upload. Each job names the chosen processor's own activation
epoch and the shared digest. A replacement, even with identical bytes,
closes admission to jobs from that batch. Jobs already running finish
under their original activation.

| Transform | Receiver on first batch | Receiver after rejoin | Joining process each time |
| --------- | ----------------------- | --------------------- | ------------------------- |
| Function  | `north`, `south`        | `north`, `south`      | `north`                   |
| Actor     | `1:north`, `2:south`    | `3:north`, `4:south`  | `1:north`                 |

The [function adapter](examples/labels/function_router.hew) and
[actor adapter](examples/labels/actor_router.hew) implement the existing
router contract. Both are handwritten for the experiment. The actor's
sequence shows why sending identical code does not move an existing state
or establish a global order.

This example processes one transform per batch with one authorized writer.
It drains each pair before taking the next. It does not retry uncertain
deliveries. Only the local operator supplies the native runtime and transport.
Use the explicit replacement protocol above to change a running deployment.

### Measuring authoring and runtime loops

Use a staged SDK from the same revision as the host library:

```sh
HEW_WASI_SDK=/path/to/wasi-sdk make bench-live-loop \
  LIVE_BENCH_SDK=/path/to/live-sdk > live-loop.json
```

For user-facing latency measurements, build with `make live-sdk-release` and
select its matching optimized host with `LIVE_BENCH_PROFILE=release-lib`.
The default `dev` host and debug SDK are useful for functional checks; their
compiler and component-preparation costs include unoptimized implementation code.

The JSON report contains machine and binary identities, every timing sample,
median and nearest-rank p95, and an informative comparison with 250 ms. Defaults
are 20 samples and four retained generations; set `LIVE_BENCH_SAMPLES` and
`LIVE_BENCH_GENERATIONS` to change them. Checks validate each evaluated result,
route and preserved snapshot before accepting its measurement.

First-process eval and warm-filesystem process runs are separate from two-line
edits in one retained `hew tool live` session. OS caches are not flushed. Source
build and component preparation are measured separately; cached activation,
invocation and replacement consume prepared handles without compiling. The
replacement samples alternate two distinct prepared code identities. The
asynchronous comparison includes guest work and scheduling as well as service
dispatch. Replacement pause covers snapshot through commit with no concurrent
ingress.

A separate source-edit workload retains an admitted service call while its
caller is cancelled and the edited component is built and prepared. Service
notifications hold that work until replacement reaches its admission fence.
The report separates `component_edit_to_ready`, source build and preparation
from `prepared_replace_under_work_total` and
`replacement_under_work_fenced_pause`. It verifies a service failure, exactly
one completion of the cancelled caller's admitted work, changed routing behaviour,
preserved state and retirement of both replaced instances. This is one controlled
edit under work; the configured sample count applies to the repeated cached loops.

Linux RSS is recorded with prepared generations and active instances
retained, then released; it includes engine and allocator retention and is not
an allocation count or a leak diagnosis. Other platforms report no RSS value.
