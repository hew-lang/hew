# Hew Language Specification — Edition 2026

Hew is a compiled language for long-lived networked services. A service is
built from actors that exchange typed messages, under supervisors that restart
the actors that crash. Its design rests on five pillars:

- **Actor isolation** with compile-time data-race freedom.
- **Supervision**: restart policy is part of the language, not a framework.
- **Structured concurrency** with cooperative cancellation inside an actor.
- **Wire contracts** whose evolution the compiler checks.
- **One clear way**: code reads correctly with little context, for the people
  and the AI agents who write it.

Section 1 states the tenets these pillars commit to; the rest of the
specification is held to them.

This document is the **normative specification for edition 2026**. It
covers goals, core semantics, type/effects model, module and trait systems,
memory management, `machine` types, runtime state machines, compilation
model, and an EBNF grammar sufficient to implement a working compiler and
runtime.

### Editions and release alignment

Hew tracks **two version axes** that move independently:

- **Compiler version** is SemVer on the binary (`hew --version` → `hew
  0.Y.Z`). Before 1.0, patch releases may add compatible language and
  standard-library features as well as correctness and performance fixes.
  Packages using an addition declare the compiler versions they support as a
  SemVer range through `hew` in `hew.toml`; compiling, `hew check` and
  `hew pkg publish` refuse a compiler outside it, and `hew pkg install` skips package
  versions whose range excludes the running compiler. The major release is the
  v1.0 stability event.
- **Spec edition** is a year-shaped identifier declared once per package in
  `hew.toml` as `edition = "2026"`. **2026** is the edition being developed;
  it has not yet stabilized. Editions are cadence-free: the next edition lands when
  accumulated breaking changes are worth a migration, expected every two
  to three years.

Edition 2026 remains under development. Compatible additions identify their
first supported compiler version. Release notes for intentional incompatible
changes identify affected versions and provide migration instructions;
in-tree consumers migrate with the change.
Each surface change updates this specification. An older compiler need not
support features introduced by a newer compiler in the same edition.

The edition stamp is package-level; Hew does not use per-file edition pragmas.
An edition changes the source rules of the package that declares it and
nothing else: it does not change the ABI, the wire format, the meaning of a
compiled interface or the standard library's types. A package may therefore
depend on packages written for a different edition, and a program may combine
packages of several editions. Each package is checked under its own edition's
source rules; the interfaces they share are checked once, the same way for
every edition. Adopting a new edition never waits for a dependency to adopt
it.

---

## 1. Design goals

The tenets below are normative. Every rule in this specification serves one
of them, and a proposed rule that breaks one is a defect in the proposal.

### 1.1 Tenets

1. **Actors own their state.** How an actor's state can change is readable
   from that actor's code. Each actor owns its state and handles one message
   at a time. Actors share no mutable state, so the compiler rules out data
   races between them (§2.1, §3.3).
2. **Failures leave a clear record.** After any failure, code can tell what
   may have happened, what it still owns, what can still run and what is safe
   to retry. Where the honest answer is that the outcome is unknown, Hew says
   so: a call that timed out may still have run (§2.1.1, §2.2). Actors are the
   unit of consistency and of failure; a supervisor restarts them (§5).
3. **Concurrent work finishes inside its scope.** A scope returns only after
   its tasks and their cleanup have finished (§4.2). Inside an actor turn,
   cancellation is cooperative. Cancellation crosses an actor boundary only as
   data: a callee receives the caller's deadline as its incoming expiry, and
   its later calls, sends, stream reads and I/O fail with a visible deadline
   error. A handler that
   has claimed a message is never unwound by its caller (§4.5).
4. **Services upgrade one node at a time.** Old and new versions of a service
   exchange messages during a rolling upgrade. A change to a message type is
   checked against the contract in use; a compatible change, such as adding an
   optional field with a fresh field number, is admitted, and a breaking one
   is refused with a typed error (§7.2).
5. **The receiver sets the limit.** Every mailbox has a limit, and the actor
   that does the work decides what happens when it fills. A sender may give up
   sooner; it cannot override the receiver's policy to force a message into
   the queue (§6).
6. **Code reads correctly with little context.** There is one clear way to
   express each operation, and methods have explicit names that say what they
   do: `+` between numbers means addition. Diagnostics are precise and carry
   fixes a tool can apply without a person, because people and AI agents both
   read and change Hew code.
7. **Inference changes cost, never meaning.** The compiler decides where a
   task suspends, when a value moves or is copied, when a resource closes,
   how a coroutine is laid out and how far code is optimized. Each of those
   choices may change what a program costs; none may change what it means.
   The toolchain shows the waits, copies and closes it chose for each line
   through `hew check --show-costs` (text or `--format json`) and `hew lsp`
   (hover details and opt-in `hew.inlayHints.costs` inlay hints; §10).
   Implicit cleanup never waits: neither a resource's `close` nor a
   `#[linear]` type's `#[on(abandon)]` action may suspend, and a type that
   must flush or wait to clean up is `#[linear]` and finishes through an
   explicit consuming call (§3.7.8).
8. **Guarantees come with a stated cost.** Hew promises data-race freedom
   with a stated, predictable cost model rather than no cost. Values are
   immutable by default and share storage until a copy changes; a resource
   closes exactly once. The cost of these guarantees is published as the
   performance budgets of §1.3 and checked on every change.
9. **A small distributed core.** The core language and runtime provide
   nodes, typed lookup, links and monitors, and failure detection for small
   clusters of long-lived services: tens of nodes, with a design bound of
   about 64. Larger meshes, service discovery and virtual-actor platforms are
   packages built on those primitives (§11).
10. **Learn by running code.** Every lesson and example runs in a browser. A
    program starts as soon as it is run, and one such as hello world shows its
    output within milliseconds.

### 1.2 How Hew grows

A surface may land as **experimental**: it is specified, marked experimental
where it is specified, and may change or be withdrawn within the edition. It
becomes a stable part of the edition only once a real program — an example,
a package or an application — depends on it. Packages on different editions
interoperate (see *Editions and release alignment*), so a new edition never
splits the package ecosystem.

### 1.3 Performance budgets

The runtime commits to the following deterministic, structural figures on its
native targets (allocations, frame bytes, detaches, copies and timer
operations — never wall-clock timings). They are part of the contract: a
change that exceeds one is a regression, and the budgets are checked on every
change.

| Operation | Budget |
| --- | --- |
| A completion call to a local actor (an ask), end to end | at most 2 heap allocations |
| Memory held by a turn parked at a wait | at most 8 KB |

These budgets are measured differentially so fixed process startup costs do not
obscure per-operation work:

- **Warmed local ask:** measured as the median allocation-count delta across
  repeated warmed batches of local asks (after warmup, subtracting baseline
  loop allocations), covering scalar, unit, record, text and metadata-decorated
  request shapes.
- **Runtime-owned parked-turn memory:** measured as the delta between a
  low-scale and a high-scale batch of parked turns over runtime-owned live heap
  bytes (and, on Linux, process anonymous resident pages via
  `/proc/self/smaps_rollup` `Anonymous:`, which accounts for resident fiber
  stacks and heap pages while excluding clean file-backed code pages).

**Cost model (normative).** Each operation below has a fixed cost, stated in
terms of `N`, the number of elements in the collection the operation touches.
A cost that does not mention `N` does not grow with it. The costs follow from
the storage rule of §3.4.3: every collection is one reference-counted buffer
shared by its copies, a write changes a buffer in place when it is the only
holder, and a shared buffer is detached one level before it is written.

| Operation | Cost |
| --- | --- |
| Bind, pass, return, capture or iterate with `for` any value that is not a resource | one retain per buffer the value holds; no element is copied |
| Read an element, index, take `len` | no copy and no reference-count change |
| Write through a `var` place whose buffers are unique (`v.push(x)`, `m[k].push(x)`, `m[k] += 1`, `grid[i][j] = x`) | the write alone, in place: amortized O(1) for `push` and `insert`, O(1) for an element store |
| First write through a place whose buffer is shared | one detach: a new buffer for that level, its elements retained rather than copied, O(N); later writes to the detached copy are unique |
| `s = s + t` or `s += t` when the old `s` is not used again | O(length of `t`), amortized |
| Send a value the sender still uses | one retain per buffer; no element is copied |
| Send a value at its last use | O(1) transfer |
| Arm or cancel a timer: a one-shot timer, a `sleep`, a `scope within` deadline or a `select` timer arm | O(1) in the number of pending timers |

A retain or release is one atomic update of a reference count.

These costs are checked in CI. Each value shape in the table runs at `N` and
`4N` elements with deterministic counters of detaches and copied elements,
and each timer operation runs with `N` and `4N` timers pending. The check fails
when a cost stated as independent of `N` grows, or a cost stated as O(N) grows
faster than linearly.

### 1.4 Non-goals

- No reflection-based runtime metaprogramming.
- No global shared mutable state.
- No “ambient” threads; all concurrency is via actors and structured tasks.
- No operator overloading beyond the arithmetic traits a type implements by
  name (§3.6); the other operators keep their built-in meaning.

---

## 2. Core programming model

### 2.1 Units of execution

- **Actor**: isolated, single-threaded state machine with a mailbox.
- **Task**: structured concurrent work _within_ an actor, cancellable via scope.

The native runtime supplies platform-specific scheduling and synchronization;
the compiler links the libraries required by its target.

Rules:

- An actor processes **one message at a time** (no intra-actor races).
- Actors do not share mutable state. They communicate by sending **messages**.
- All actors are isolated by definition in Hew's actor model. No separate `isolated` modifier is needed — isolation is a fundamental property of all actors.

**Stopping an actor (normative).**

`stop(actor)` requests a graceful stop and returns immediately. It closes
admission, drains queued messages, then runs `#[on(stop)]` and cleanup.
`terminate(actor)` requests cancellation, discards queued messages, and
returns immediately. `stopped(actor)` waits for terminal cleanup without
requesting a stop, and returns the `DownReason` the actor ended with. `stop`
and `terminate` return unit. All three are idempotent for an actor that is
already terminal (§4.10).

The same verbs apply to `self`. After `stop(self)`, the current handler runs to
completion before the actor drains its queue. After `terminate(self)`, the
current handler runs to its next suspension before cancellation. An actor
cannot wait on itself with `stopped(self)`. `stop` may be a receive-handler
name; the lifecycle operation is the free function `stop(actor)`.

**Builtin names yield to declarations (normative).** `stop`, `terminate`,
`stopped`, `restarted` and `shutdown` are builtin functions. A function with
one of these names that is visible at a call site by its bare name, declared
in the same module or brought in by an `import`, owns that call: the builtin
is not consulted. A call qualified by a module (`log.shutdown()`) names that
module's function and is never the builtin. A receive handler with one of these
names is a method call and does not collide.

An actor holds the program open while it has work; `#[background]` on an actor
declaration says it never does (§5.9.1), and `shutdown` ends the program in
order (§5.9.2).

Inside a named actor body, bare `self` is the actor's own handle, so
`registry.register(self)` passes that identity. `self.field` still accesses
actor state. `this` is not a receiver token.

Acceptance of a mailbox submission is not proof that its handler completed.
Stopping can discard queued work. Use a completion call when the caller needs
to know whether a handler finished; handle its failure envelope (§2.1.1).

### 2.1.1 Actor Message Protocol

Actors expose message handlers using `receive fn`. Named actor `receive fn` methods are callable directly — no `.send()` or `.ask()` required.

**An actor is the type of its handle (normative).** `spawn Orders { ... }` has
type `Orders`. A field, parameter, return, collection element or record field
that holds an actor is written with the actor's own name, `self` inside an
actor body is `Self` which is that actor, and a supervisor is addressed by its
own name the same way. There is no separate handle type to write and no second
surface handle for a remote actor: location is a runtime fact. An anonymous
actor's handle mirrors an `fn` type and is written `actor(M) -> R`.
A supervised reference also has type `A`; its runtime identity names a stable
role and re-resolves on every use (§5.6). Direct and imported references name an
exact incarnation. `is` compares the carried identity, so a role differs from
its occupant and remains equal to its aliases across replacement.

**Service interfaces.** An `interface` declares the public receive operations of
an actor handle. Each signature ends with a semicolon. A signature has no
body, default argument or scheduling attribute. Interface operations use the
wire data rules in §7. An interface cannot be spawned or used as a supervisor
child. A received handle supports ordinary completion calls.

```hew
interface Reader {
    receive fn get(key: string) -> string;
}

interface Store: Reader {
    receive fn put(key: string, value: string);
}

actor Cache: Store {
    var values: HashMap<string, string>;

    receive fn get(key: string) -> string {
        values.get(key) ?? ""
    }

    receive fn put(key: string, value: string) {
        values.insert(key, value);
    }

    receive fn reset() {
        values.clear();
    }
}
```

An interface may inherit operations from several interfaces separated by
`+`. Shared inherited signatures occur once. Cycles, conflicting operations
and missing implementations are errors. A provider names one interface
after `:` and supplies all its operations with matching parameter types in
order, return types and declared failure behaviour. The provider's other
handlers (such as `reset`) stay local. Composition leaves dispatch, ordering
and lifetime with one actor. A provider without a named interface exports
its `#[wire]` handlers. HEW-DIST-SPEC §7.1 specifies admission.

A service operation belongs to its interface name or, for an actor
exporting its own handlers, its checked declaration path. An interface can
declare that path explicitly with `#[wire(owner = "original.Worker")]`.
The attribute takes one string literal. The final segment must match the
interface name. Any preceding segments must be legal import path segments.
A bare name identifies a root owner. A duplicate owner or an owner on any
other declaration is an error. The owner applies to every operation,
including inherited ones, and to providers that implement this interface.
The owner is a wire identity. It does not import a module, change name
resolution or authorize a call.

**Completion calls.** A call on a `receive fn` through an actor handle waits
for the handler to finish, exactly as a call on a function does.
`<pid>.<method>(<args>)` has type `Result<R, ActorError<E, Req>>`, where `R` is
the handler's return type and `()` when it declares none, and `E` is its
declared `fails` type and `Never` when it declares none. Written bare,
`ActorError` means `ActorError<Never, Never>`. `ActorError<E>` defaults only
`Req` to `Never`. On a bare handle, `Req` is always `Never`. If there
is no place to wait, the caller receives `ActorError.Full` with outcome
`CallOutcome.NotRun`. Normal cleanup releases the payload (§6.1).
`fork <pid>.<method>(<args>)` starts the same call concurrently
as a `Task<Result<R, ActorError<E>>>` that `await` then joins. The call carries no
operator: an ordinary call waits, `fork` starts concurrent work, and `await`
joins a task. The handler does not run locally; the call returns when the
handler's turn has finished, which means processed, not durable.

One-way delivery is a separate, explicit surface: `mailbox(target)` yields a
view whose calls submit and return as soon as the message is accepted, with
the value `Result<Delivery, ActorError<Never, Req>>`. `Delivery` reports
`.Accepted`, or `.Discarded` for a loss chosen by the destination's declared
policy. A mailbox view cannot call a value-returning handler. The diagnostic
names `fork target.m(..)` for concurrency. A `fails` handler that returns no value
may be submitted this way: with no caller to receive its declared error, an
`Err(e)` becomes the actor's own fault, carrying the error's `Display` text
into the diagnostic and reaching its supervisor. The error type must therefore
render — `string`, or a type with an `impl Display` body — or the submission
is refused.

A completion call that must not wait for room uses the other view:
`policy(target, on_full: .Reject)` yields a view whose calls complete exactly
as a call on the handle does, with `Result<R, ActorError<E, Req>>`. A call on
the bare handle waits for room in a full mailbox if a waiter place is
available. The view refuses immediately and infers a concrete sealed
request type for `Req`. It returns `ActorError.Rejected(failure)` with
`failure.reason == SendError.Full`. The view also returns
`SendError.Restarting` while a supervised role is restarting (§5.6) or
`SendError.LocalShutdown` once a shutdown request refuses a call (§5.9.3).
The owned request remains in `failure.message`; `.retry()` consumes it and
resubmits to the original actor, while `.to(other)` consumes it and resubmits
to a compatible handler. Both return the handler completion result. The
checker requires the same handler name, parameter types and reply contract.
Dropping the request releases its payload. Rejection is the only outcome
that returns an unaccepted request for direct resubmission; `ActorError.Restarting`
also guarantees the handler did not run, so a caller may await `restarted(role)`
and repeat the call. Other variants do not return the request.

**Whether the delivery ran.** A call's outcome covers its whole delivery:
the interceptors it passes through (§2.1.4) and the handler.
`error.outcome()` names it for every variant, as a `CallOutcome`. `NotRun`
means the call was refused before any interceptor or handler code ran:
`Full`, `Rejected`, `Restarting` and `NodeNotRunning`. Repeating such a call cannot
duplicate its effect. `Ran` is `Refused`, `Failed` and `Trapped`: delivery
code ran, so an interceptor's effects, and the handler's up to its error or
fault, may have happened. An interceptor refusal never ran the handler, and
a trap may have struck in an interceptor before the handler started; neither
counts as `NotRun`. `Unknown` is every other variant: `TimedOut`, `Partition`,
`ConnectionDropped`, `Dead`, `RoutingFailed`, `EncodeFailed` and
`MessageTooLarge` can each follow a request that was delivered, so repeating
the call may duplicate work.

```hew
fn may_retry<E, Req>(error: ActorError<E, Req>) -> bool {
    match error.outcome() {
        CallOutcome.NotRun => true,
        CallOutcome.Ran | CallOutcome.Unknown => false,
    }
}
```

One view type per kind — `policy` completes, `mailbox` submits — and both are
immutable.

**Rejected requests.** A rejected completion through a policy view or
submission returns `ActorError.Rejected(SendFailure<Req>)`, which retains the unaccepted request
and exposes its `reason`. The payload stays sealed. Consuming retry resubmits
to the original target; consuming redirection checks the new target against
the request's handler and parameter types before resubmitting. A program
cannot manufacture or open a sealed request. This contract preserves an
affine payload on refusal. The request's type information survives storing
and later matching the failure, without relying on the original call site.

The outcome composes like any other `Result`: propagate with `?`, recover
with `handle` or `match`, or discard deliberately with `let _ = pid.m();`.
An accidentally discarded `Result` from any call is `E_RESULT_DROPPED`.
Neither an unbounded mailbox nor a unit-returning handler removes the
obligation to handle the outcome.

**Propagating a call's error.** `?` on a call result propagates the whole
`ActorError<E, Req>`, so a caller whose own error type is not `ActorError`
converts it first. `.map_err(..)` converts at one call site; an
`impl<Req> From<ActorError<E, Req>> for MyError` converts every `?` on such a call in
the program. Either way, match `ActorError.Failed(e)` to keep the handler's
declared error apart from delivery failures such as `Dead` or `Trapped`.

```hew
actor Store {
    var blocks: Vec<bytes> = [];

    receive fn put(block: bytes) {
        blocks.push(block);
    }

    receive fn read(index: i64) -> bytes fails string {
        match blocks.get(index) {
            .Some(block) => block,
            .None => return error f"no block {index}",
        }
    }
}

enum LoadError {
    Missing(string);
    Unavailable(string);
}

impl Display for LoadError {
    fn fmt(self) -> string {
        match self {
            LoadError.Missing(why) => f"missing: {why}",
            LoadError.Unavailable(why) => f"unavailable: {why}",
        }
    }
}

impl Error for LoadError {}

fn load(store: Store, index: i64) -> bytes fails LoadError {
    store.read(index).map_err(|error| match error {
        ActorError.Failed(why) => LoadError.Missing(why),
        _ => LoadError.Unavailable(f"{error}"),
    })?
}

fn main() {
    let store = spawn Store;
    store.put(b"\x01\x02").expect("put is delivered");
    match load(store, 0) {
        .Ok(block) => println(block.len()),
        .Err(error) => println(f"{error}"),
    }
    match load(store, 5) {
        .Ok(block) => println(block.len()),
        .Err(error) => println(f"{error}"),
    }
}
```

**Mailbox policy at the sender.** `mailbox(worker)` yields an immutable typed
one-way view of the same actor and mailbox; a receive call through that view
submits under the destination's declared admission. It mutates nothing and
grants no authority over other senders' work. Without `on_full`, the
submission follows the declaration. `overflow: fail;` refuses, `block` parks
the sender subject to the waiter bound (§6.1), and a discarding policy
discards. `on_full: .Reject` tightens that for this
sender: where the declaration would park it, the submission fails at once
instead (§6.2). A refusal hands the unaccepted payload back — transferred
resources included — so the caller can retry, redirect, or discard. No sender
view turns a refusal into waiting. Coalescing requires the actor's own
mailbox support for its key policy (§6.3). Capacity and queue-wide eviction
belong to the actor and its supervisor, never to a sender view.

The destination's declaration is the authority on a full queue: it answers
first, and the sender's view only decides whether this sender waits where
the declaration would let it. A declared
discarding policy — `drop_new`, `drop_old`, `coalesce(k)` — governs one-way
submission only. Completion calls and stream starts remain obligated work:
they wait for admission subject to the waiter bound, and `drop_old` never
evicts them. It refuses when there is no queued submission it may discard.
An actor may not declare a coalesce key on a value-returning or streaming
handler.

A submission the declaration discarded is gone: it reports
`Ok(Delivery.Discarded)` and carries no message back, so it is not retryable.
Replacing an older queued submission reports `Ok(Delivery.Accepted)` for the
incoming message; it does not promise that the handler will execute.
Only a refusal — `fail`, or `block` with a `.Reject` sender — returns the
unaccepted request.

No token marks an actor call site: an unmarked call on a handle waits for
completion, and the receiver type — handle or mailbox view — decides whether
the call waits or only submits. There is no actor-call operator or `send` keyword.

If the receiving handler faults before replying, the ask resolves to
`.Err(ActorError.Trapped(info))`. The crash hook and caller receive owned
`CrashInfo` values describing the same originating failure. `kind` is the
supervision class, `trap` is an optional known `TrapKind`, and `message` is the
diagnostic text. `site` is an optional `SourceLocation`; `trace` is an optional
vector of `StackFrame` values, each with a function name, optional source
location and count of consecutive identical frames. `stage` is an optional
`DeliveryStage` that says whether a trap during a delivery struck before, in
or after the handler (§2.1.4). `failure.backtrace(info)` returns the optional
trace. Source and trace data are absent when unavailable.
When a bounded actor cannot retain the complete diagnostic, it omits the trace
first, then the site, and finally uses an empty message if necessary. The kind
and known trap remain available.

The receiving actor retains its supervision policy; the caller may handle the
error and continue. Calling an actor does not join its lifetime to the caller's
task scope. Caller cancellation still follows the caller's own cancellation and
cleanup edges.

**Request deadlines.** A completion call inherits the earliest active scope
expiry and incoming request expiry, together with any explicit call timeout.
An untimed call remains untimed. Setup, encoding, mailbox admission and queue
waiting consume that budget; entering a handler or making a nested call never
restarts it. Expired work MUST NOT begin a handler. Before dispatch, abandoning
a call withdraws its queued request and releases its fields.

Once dispatch claims a request, the actor owns the handler and its effects.
Caller cancellation or expiry abandons the reply and does not cancel that
handler, and nothing outside the actor unwinds it. Its ordinary and forked
nested calls and its waiting I/O still inherit the incoming expiry; once the
budget is exhausted, each later call, send, stream read or I/O operation fails
with its visible deadline error — `ActorError.TimedOut` for a call — through
the ordinary `Result`, while a `sleep` still waits its full time (§4.5.1).
It does not cancel the handler's own scope. A reply that
already won completion remains selected; an unclaimed late reply is released
with its typed ownership. Required ownership cleanup does not inherit the
deadline being discharged; an explicit deadline established by cleanup itself
still applies. Later unrelated calls receive their own budgets.
A timeout or partition does not establish whether a remote effect happened,
and `outcome()` reports `Unknown` for both; applications use idempotency,
reconciliation or an explicit job protocol when that distinction matters. See HEW-DIST-SPEC §8 for relative wire budgets.

```hew
actor Counter {
    var count: i64 = 0;

    // No return type: the call still waits until the handler has finished
    receive fn increment(n: i64) {
        count += n;
    }

    // Request-response: has a return type, the call waits for the reply
    receive fn get() -> i64 {
        count
    }

    // Internal method - not accessible to other actors
    fn validate(n: i64) -> bool {
        n >= 0
    }
}
```

- `receive fn` declares a message handler (entry point for actor messages)
- `fn` declares a private internal method
- **`receive fn` without return type** → completion. The call waits for the handler to finish and produces `Result<(), ActorError<E>>`. Through a `mailbox(..)` view the same call submits instead, with the value `Result<Delivery, ActorError<Never, Req>>`.
- **`receive fn` with return type** → request-response. The call waits for the reply and produces `Result<R, ActorError<E>>`. Inside a `select` arm the call is the arm's source, so the arm's `from` clause is what waits.

**Calling named actors:**

```hew,ignore
let counter = spawn Counter { count: 0 };

// No return type: the call waits until the handler has finished
counter.increment(10)?;

// One-way: submit without waiting
mailbox(counter, on_full: .Reject).increment(10)?;

// Request-response: has return type, the call waits for the reply
let n = counter.get()?;
```

**Read after a write:** handle the write's successful completion before issuing
its dependent read:

```hew,ignore
counter.increment(10)?;
let n = counter.get()?;
```

The write has completed before this read starts. Other callers may still
change the actor between the two calls; return the needed value from the
write handler when the update and observation must be one turn. A successful
read does not confirm an earlier one-way submission that was discarded,
refused, cancelled or lost when the actor stopped. Neither completion nor a
read promises durable storage. A transport failure may leave the caller
uncertain whether a remote write completed, so retry policy belongs to the
application's operation.

**Sending messages:**

Lambda actors receive messages via call-syntax. Named actors expose typed receive methods:

```hew,ignore
// Lambda actor: call the handle directly
let worker = actor |msg: i64| { println(msg * 2); };
let _ = worker(42);             // wait for completion

// Named actor: the call waits, and the outcome is not discardable
let _ = counter.increment(10);
```

**Message payloads (normative):**

A `receive fn` parameter is a **value** (snapshotted on send, §3.4.4), a **pid
handle** (`A` — copied, both sides address the one actor), a lambda actor's
**`actor(M) -> R` handle**, a **closure**, or a **generator**. A lambda actor's
handle is a counted handle: rebinding it retains it, and sending it moves the
sender's reference, so a sender that keeps calling the actor sends a rebound
copy (`let kept = worker;`). A closure or generator is a local payload when
everything it captures is `Send`: its captures move or snapshot into the
receiver like any other payload, and a capture that is not `Send` refuses the
send. A `#[resource]` value transfers to the receiver like any affine owner,
but an `#[opaque]` handle is not a payload: a `receive fn` parameter whose type
holds one, even inside a `#[resource]` wrapper, is `E_OPAQUE_MESSAGE_PAYLOAD`
(§3.9.6). Such a handle may instead be an actor's init field, moved in at
`spawn` and closed by the actor's drop glue at stop, so one actor can own one
connection and serve many requests over it. `Rc` and `Weak` are never payloads,
because an actor's heap is its own, and a task cannot be named as a parameter
type at all (§4.1). Across nodes the rule is the wire rule: a remote payload
must be CBOR-serializable, so handles and callables never cross. A remote
payload is a scalar, a collection of such values, or a `#[wire]` type with
tagged fields; a plain record is refused at the remote call.

**Delivery outcomes (normative).**

A mailbox view returns `Result<Delivery, ActorError<Never, Req>>` for every
submission, whether the mailbox is bounded or unbounded. `Delivery.Accepted`
means the mailbox accepted responsibility for the message; it does not mean
that the handler has run. A declared policy that discards this submission
reports `Delivery.Discarded`. Refusal returns the unaccepted request and its
reason in `ActorError.Rejected` under the sealed-request contract above.
For an imported actor, success acknowledges admission at the authenticated
destination. Connection loss before that acknowledgement can leave delivery
uncertain; that error consumes the request and cannot be retried from its result.

A direct handle call or a completion-policy view returns the completion
envelope. A handler's `fails E` result maps to `ActorError.Failed(E)`; a
handler without `fails` cannot produce that variant. A terminal destination
reports a lifecycle failure, never a successful no-op. Capacity and overflow
policy do not change these result types (§6).

**Current implementation limitations (informative).**

The following are gaps in the current native cutover, not alternative
language contracts:

- There is no abandon or unjoin primitive. `fork orders.log(line)` without a
  later `await` is the one-shot send, and it still joins at the enclosing
  scope's exit like every fork. Whether Hew needs a true fire-and-forget send
  is an open question: it would make resources, cleanup and control flow less
  deterministic, and nothing in this specification promises it.
- Native supervision supports declared children and pools of them, with a checked
  runtime `count:` expression.
- Resource-close checking covers inherent methods; trait-method checking has
  not yet established the same blanket close rule in every form (§3.7.8).
- Captured WASI execution can still expose an internal trap tag as its exit
  status. This does not change the exit-1 rule for unrecovered faults (§5.8).

These limitations do not establish sandbox or cross-platform execution parity.

**Actor instantiation:**

Actors are instantiated with `spawn`. Like a record literal, a spawn names its keys in braces: the actor's state fields that `init` does not initialize, then its `init` parameters.

```hew
actor Counter {
    var count: i64;
    receive fn value() -> i64 {
        count
    }
}

actor WorkerActor {
    receive fn ping() {}
}

fn main() {
    // Spawn with keys, in braces like a record literal
    let counter = spawn Counter { count: 0 };
    // An actor with no keys to supply is spawned by its name alone
    let worker = spawn WorkerActor;
    stop(counter);
    stopped(counter);
    stop(worker);
    stopped(worker);
}
```

**Keyed construction (normative).** Parentheses hold positional arguments and
braces hold keyed ones, so a spawn takes its keys in braces and binds each by
name, never by position:

- The keys are the state fields that `init` does not initialize (D447) and the
  `init` parameters, which never share a name (D458). A field with a default
  may be omitted; every other key is required. A supervisor's keys are its
  header parameters.
- The values evaluate left to right as written; defaults follow. Shorthand
  (`spawn Pair { a, b }`) means `a: a, b: b`, as in a record literal.
- An unknown key is `E_SPAWN_ARG_UNKNOWN` and a repeated one
  `E_SPAWN_ARG_DUPLICATE`, both reported at the key; a field `init`
  initializes is `E_ACTOR_FIELD_DEFERRED`.
- A spawn with no keys is written `spawn Store`. `spawn Store {}` is refused
  (`E_EMPTY_KEY_BRACES`), and so is `..base` (`E_SPAWN_BASE`): an actor has no
  value to spread from.
- The retired parenthesised list `spawn Pair(a: 1, b: 2)` is refused with
  `E_SPAWN_PAREN_ARGS` and a fix-it.
- Where a block follows an expression, spawn braces follow the record-literal
  rule of the shorthand section: write `(spawn Gen { n })` there.

```hew
actor Pair {
    let a: i64;
    let b: i64;
    receive fn show() -> string {
        f"a={a} b={b}"
    }
}

fn main() {
    let a = 1;
    let b = 2;
    let same = spawn Pair { b, a }; // keyed, so order does not matter
    let swapped = spawn Pair { a: b, b: a };
    println(same.show().expect("show")); // a=1 b=2
    println(swapped.show().expect("show")); // a=2 b=1
}
```

A spawn is distinct from lambda actor syntax, which uses `actor |params| { body }`.

Actor behaviours can also be defined via traits:

```hew
trait Pingable {
    fn ping() -> string;
}

actor Pinger: Pingable {
    receive fn ping() -> string {
        "pong"
    }
}
```

### 2.1.2 Periodic Receive Handlers

Receive handlers can be annotated with `#[every(duration)]` to create periodic timers that fire automatically at a fixed interval:

```hew
actor HealthChecker {
    let endpoint: string;
    var failures: i64;

    #[every(5s)]
    receive fn check() {
        // Called automatically every 5 seconds
        failures = failures + 1;
    }

    receive fn get_failures() -> i64 {
        failures
    }
}
```

**Rules:**
- The `#[every]` attribute takes a single duration literal argument (e.g. `5s`, `100ms`, `1m`)
- Periodic handlers must not have parameters (they receive no message payload)
- Periodic handlers have unit success; the timer submits their turns without a reply consumer
- The timer starts when the actor is spawned and repeats until the actor stops
- Periodic handlers run within the actor's message loop, preserving single-threaded semantics
- At most one tick per handler is pending, either held for capacity or queued
  in the mailbox. Further ticks that come due while one is pending are dropped.
  Later ticks keep the original phase, at whole periods after spawn.

Periodic handlers keep ticking after `main` returns for as long as other work
holds the program open (§5.9). A tick between firings is not work, so an actor
with only `#[every]` handlers does not keep a program alive. When a shutdown
request closes admission (§5.9.3), pending periodic entries are cancelled,
including entries that are due but not yet claimed; those entries are not
delivered. A tick becomes live work only when it is claimed for callback
delivery, and a callback already claimed runs to completion.

**One-shot timers.** `mailbox(self, after: d).handler(args)` submits a message
to the actor itself once `d` has elapsed, and returns a `Timer`. A timer
targets only `self`: arming one for another actor is `E_TIMER_TARGET`, and a
handler that must reach another actor forwards the message from its own timer
handler. `timer.cancel()` withdraws the message until admission, including
while the timer holds it for capacity.
Dropping the `Timer` releases the handle without cancelling the delivery, so
implicit cleanup never acts on a timer. Stopping or restarting the owning
actor cancels its pending timers. A re-armed one-shot timer serves a period
that is not a literal, a backoff or a debounce:

```hew
actor Debounce {
    var fired: i64 = 0;
    var pending: Option<Timer> = .None;

    receive fn poke() {
        if let .Some(timer) = pending {
            timer.cancel();
        }
        pending = .Some(mailbox(self, after: 500ms).flush());
    }

    receive fn flush() { fired = fired + 1; }
}
```

**Timers outlive the request.** A one-shot timer, an `#[every]` handler and a
one-way send armed or submitted inside a handler belong to the actor, not to
the request being handled. They do not inherit the request's incoming
deadline (§4.5.1) and are not cancelled when it passes.

**Implementation:** The runtime uses a global timer wheel to schedule periodic self-sends. Each tick fires a zero-payload message to the actor's dispatch function at the handler's message index.

### 2.1.3 Lambda Actors

Lambda actors provide lightweight, inline actor definitions:

```hew
fn main() {
    // Basic lambda actor
    let worker = actor |msg: i64| {
        println(msg * 2);
    };

    // With state capture (move semantics)
    let factor = 2;
    let multiplier = actor move |x: i64| {
        println(x * factor);
    };

    stop(worker);
    stopped(worker);
    stop(multiplier);
    stopped(multiplier);
}
```

**Syntax:**

```ebnf
LambdaActorExpr = "actor" "move"? ( "|" LambdaParams? "|" | "||" ) RetType? Block ;
ActorSpawn      = "spawn" Path TypeArgs? [ "{" FieldInitList "}" ] ;  (* spawn Counter { count: 0 } *)
```

**Type system:**

A lambda actor expression evaluates to an `actor(M) -> R` handle — a PID-like
handle in the same family as `Pid` ("a pid you ask, `M` in →
`R` out"), where:

- `M` is the message type (from the parameter list: a single param's type, a
  tuple of the param types for multiple params, or `()` for no params)
- `R` is the reply type (from the `-> R` annotation, or `()` when omitted)

Both unit-returning and value-returning lambda actors use completion calls.
`handle(msg)` waits for the handler and yields the actor completion envelope
from §2.1.1. A unit-returning lambda can also receive one-way submissions via
`mailbox(handle, on_full: .Reject)(msg)`. `policy(handle, on_full: .Reject)(msg)`
selects completion admission. A lambda handle call such as `worker(msg)` waits
for completion and returns `Result<R, ActorError>`. A lambda
handle has no methods. Use `worker(msg)` for a completion call and
`mailbox(worker)(msg)` for a one-way submission to a lambda that does not
return a reply.

A lambda actor lowers to an ordinary actor declaration: captures become state
fields and its body becomes one receive handler. Its handle supports
`stop(handle)` and `stopped(handle)`. A handle can be stored in a record or
collection and called through that place; it cannot be split into pipe
halves. Copies retain the same actor identity rather than duplicating its state.
The body reads a capture that has no copy, and the payload of a captured enum,
where the state keeps it; taking either is rejected, as it is in a named actor
that does not store a replacement.

A lambda that names the binding holding its own handle is refused. Use a named
actor for recursive protocols, keeping actor state separate from the handle
that addresses it.

**Spawning:**

```hew
actor Counter {
    var count: i64;
    receive fn value() -> i64 {
        count
    }
}

fn main() {
    // Spawn a named actor
    let counter = spawn Counter { count: 0 };
    // A lambda actor expression has the type `actor(M) -> R`
    let worker: actor(i64) = actor |msg: i64| {
        println(msg);
    }; // unit reply
    let adder: actor(i64) -> i64 = actor |x: i64| -> i64 {
        x + 1
    }; // value reply
    stop(counter);
    stopped(counter);
    stop(worker);
    stopped(worker);
    stop(adder);
    stopped(adder);
}
```

**Capture semantics:**

Captures follow the value and transfer rules of §3.4.5. Ordinary data is
captured as an independent value; resource transfer consumes the source.
Captured values must satisfy the actor boundary's sendability requirements.
`move` requests transfer explicitly. It is not needed merely to capture a
string or another ordinary value.

Every capture initializes a private state field using those value and transfer
rules. The checker infers mutable fields from assignments and mutating calls in
the handler; each message observes the writes of earlier ones. The enclosing
binding is a separate value. It may be `let`, it is never changed, and the
handler's state is read back only through replies (§3.8.6).

```hew
enum Tally {
    Add(i64);
    Get;
}

fn main() {
    let count: i64 = 0;
    let tally = actor |m: Tally| -> i64 {
        match m {
            .Add(n) => {
                count += n;
                count
            }
            .Get => count,
        }
    };
    let _ = tally(Tally.Add(3));
    let _ = tally(Tally.Add(4));
    match tally(Tally.Get) {
        .Ok(n) => println(f"tally = {n}"), // tally = 7
        .Err(_) => println("tally is gone"),
    }
    println(count); // 0: the enclosing binding is unchanged
    stop(tally);
    stopped(tally);
}
```

**Operations:**

```hew
fn main() {
    let worker = actor |msg: i64| { println(msg); };
    let _ = worker(42);                              // wait for completion
    let _ = mailbox(worker, on_full: .Reject)(43);    // observe submission
    stop(worker);
    stopped(worker);                                  // wait for terminal cleanup
}
```

**Interaction with `scope`:**

An actor remains a separate failure domain. A lambda-actor fault does not
become a sibling task's fault merely because its handle was created in a
`scope`. A completion caller receives the actor error envelope. Structured
child tasks created with `fork` retain their own scope obligations.

Handles follow ordinary ownership cleanup. Use `stop(worker)` to request
termination and `stopped(worker)` when the code requires terminal cleanup to
complete; use `stopped(worker)` alone to observe an earlier stop request.

**Limitations:**

- Lambda actors handle a single message type (use full `actor` declaration for multiple)
- Lambda actors cannot implement traits
- Lambda actors cannot be named children in supervisor declarations

### 2.1.4 Actor Interceptors

Interceptors are experimental (§1.2). They are small guards that run inside
the receiving actor's turn, around a handler whose source does not show them.

An actor may declare one `#[intercept]` method around its receive handlers:

```hew
actor Store {
    #[intercept]
    fn guard(call: Call<Self>) -> Outcome<Self> {
        if call.handler_name() == "erase" {
            call.refuse("read-only store")
        } else {
            let outcome = call.proceed();
            match outcome.response {
                .Some(.read(value)) => println(value),
                _ => {}
            }
            outcome
        }
    }

    receive fn read() -> string { "stored value" }
    receive fn erase() {}
}
```

`Call<A>` owns one delivery. Its `request` field lends an `A.Request` enum,
with one record variant per handler named after that handler and containing
its parameters. `handler_name()` returns the handler's name. `caller()`
returns `Caller.Task`, `Caller.Actor(ActorId)`, `Caller.Timer` or
`Caller.Node(NodeId)` for an authenticated peer delivery. `ActorId` is an
opaque incarnation identity with equality, hashing and display; it does not
grant access to the actor. It displays as a number that each started actor or
supervisor takes in order and none reuses, which crash reports, wait-cycle
messages and `DownTarget.Local` also show.

The interceptor must consume its call exactly once with `proceed()` or
`refuse(reason)` and return the resulting `Outcome<A>`. Neither token may
escape into fields, collections, closures or messages. Interceptors inspect
requests and responses through borrows and cannot replace either value.

**An interceptor waits only through `proceed()` (normative).** `proceed()` runs
the inner layers and the handler, and it is the one wait an interceptor may
make. Any other wait in an interceptor body — a call to an actor, `sleep`,
I/O, a `select`, a `fork`, or a one-way send that waits for mailbox room — is
a compile-time error at the waiting call. An interceptor's wait would hold
the actor's turn for every handler it covers and add failures, such as a wait
cycle, that no handler's source shows. Reading and updating the actor's
state, refusing, logging and a one-way submission such as
`mailbox(target, on_full: .Reject).record(x)` do not wait and are allowed.
A completion call through `policy(target, on_full: .Reject)` still waits for
the reply. A policy that depends on another actor
is kept in this actor's state and updated by message:

```hew
actor Store {
    var allowed: Vec<string> = Vec.new();

    #[intercept]
    fn guard(call: Call<Self>) -> Outcome<Self> {
        let name = call.handler_name();
        if name == "set_policy" || allowed.contains(name) {
            call.proceed()
        } else {
            call.refuse("not permitted")
        }
    }

    receive fn set_policy(names: Vec<string>) { allowed = names; }
    receive fn bump() -> i64 { 1 }
}
```

**What an interceptor reads (normative).** Besides the request, handler
name and caller, an interceptor can inspect the delivery's incoming
deadline with `deadline_remaining()` (§4.5.1). It can refuse an expired
request before running the handler. It can also read the incoming trace
context. `call.trace()` returns a read-only `TraceContext` with opaque
identifiers `trace_id: TraceId`, `span_id: SpanId` and `parent_span_id: SpanId`.

```hew,ignore
let span = call.trace().span_id;
```

Its trace and span identifiers remain those sent with the message,
even when the receiving turn suspends and resumes or trace recording is
disabled. With recording disabled, sends forward these identifiers
unchanged. A send without an incoming context starts a fresh trace.

**Caller metadata (experimental, §1.2).** Declare each key once as a
constant, for example `const TENANT: MetaKey<i64> = MetaKey.new();`.
The prelude reserves `MetaKey`, `TraceContext`, `TraceId` and `SpanId`.
Only a constant declaration may construct a key, using `MetaKey.new()`.
The value type must be `Send` and wire-encodable. A key's identity combines
its package, module and declaration with its wire-schema fingerprint.
Two declarations with the same value type identify distinct keys. An imported
key such as `auth.REGION` keeps its identity. Incompatible schemas for the
same declaration are rejected.

A `with` expression requires a nonempty, parenthesized list of bindings.
Omitting the parentheses is a parse error (`E_META_PARENS`).
`with (TENANT: t, auth.REGION: r) { store.read() }` evaluates the values
once in written order and produces the block's result. Binding a key twice
in one list is an error. An inner `with` may override a key for its block.
Leaving the block restores the enclosing bindings.

Each binding, in written order, may leave at most 256 distinct keys and
1 MiB (1,048,576 bytes) in total CBOR-encoded values after replacement.
Exceeding either limit traps with `TrapKind.MetadataLimit` at the binding,
before the block runs, for both local and remote calls. A receiving node
rejects a frame before delivery if a known value fails to decode against
its declared schema.

Every actor call lexically inside the block carries the metadata, locally
or across nodes. A task forked there inherits the bindings at the fork.
A closure or inline `gen` block written there captures the bindings at
creation and keeps them when invoked or resumed outside the block.
Calling a separately declared function or advancing a separately declared
generator inside the block does not extend the lexical scope into its body.
Each supervisor and actor interceptor can read a value with
`call.meta(TENANT)`, which returns `Option<i64>` in this example. It returns
`.None` when the caller supplied no value for that key. Interceptors cannot
change the incoming metadata. Calls made by the receiving handler do not
implicitly carry it forward.

`proceed()` invokes the next interceptor and then the handler. The returned
outcome lends `response: Option<A.Response>`: `Some` contains the exact
handler variant and its result; `None` means a layer refused the delivery.
A stream start has a variant without a payload, even with `fails E`.
Its items and terminal error travel through the stream. An ordinary
`fails E` handler carries its complete `Result<R, E>`. A unit handler
without a failure edge has no payload. `failed()` reports that handler's
declared failure, while `refused()` reports an interceptor refusal. An
ordinary `Result`-valued handler does not count as a declared failure.

A supervisor may declare one stateless generic interceptor with the signature
`#[intercept] fn guard<A>(call: Call<A>) -> Outcome<A>`. Interceptors run in
tree order, one per level: delivery enters the outermost supervisor's
interceptor, each nested supervisor's, and then the actor's own. Completion
returns through these layers in reverse order. A member of a `children` set
(§5.1) is under its supervisor's interceptor exactly as a named child is. All
layers execute within the receiving actor's turn. Refusal skips all inner
layers.

A refused completion call returns `Err(ActorError.Refused)` without crashing
the actor. Its `outcome()` is `CallOutcome.Ran`: the refusing interceptor and
any outer layers ran, so their effects may have happened (§2.1.1). Mailbox acceptance remains an admission result; a later refusal
emits an `actor.delivery_refused` event and warning containing the reason.
A refused stream start delivers one `Err(ActorError.Refused)` followed by
end-of-stream and leaves the producer actor alive. A panic before or
after `proceed()` follows ordinary actor fault and supervision rules.

**Where a trap struck.** Once any interceptor has run, the call's `outcome()`
is `CallOutcome.Ran` (§2.1.1); `Refused` alone says the handler never ran. A
trap during a delivery records its stage in the `CrashInfo` the caller
receives with `ActorError.Trapped`: `info.stage` holds a `DeliveryStage`,
`BeforeHandler` for a trap in an interceptor before `proceed()` reached the
handler, `InHandler`, or `AfterHandler` for a trap in an interceptor after the
handler returned. A caller can therefore tell whether the handler started.

```hew,ignore
match store.bump() {
    .Err(.Trapped(info)) => match info.stage {
        .Some(DeliveryStage.BeforeHandler) => println("handler never started"),
        .Some(DeliveryStage.InHandler) | .Some(DeliveryStage.AfterHandler) => println("handler ran"),
        .None => {},
    },
    _ => {},
}
```

Interceptors cover receive deliveries, including stream starts and `#[every]`
ticks. Lifecycle hooks, system messages, replies and stream items do not
enter an interceptor.

### 2.2 Failure model

- Functions do not throw exceptions for control flow.
- Recoverable failure is a typed value `E` leaving a callable through its
  declared failure edge, `fails E`. A call of such a callable produces the
  ordinary value `Result<T, E>`.
- A bare expression statement whose value is `Result<T, E>` is
  `E_RESULT_DROPPED`. Use `?`, `match` or `handle` to deal with the error, or
  `let _ = call();` to record a deliberate discard. This applies to every
  Result, including actor delivery and standard-library calls. A Result that
  ends a block is the block's value. It is discarded when nothing uses that
  value: at the end of a loop body, or of a branch of an `if` or `match`
  statement, as in `if ready { save() }`, or as the action of a `defer`, as
  in `defer save();`.
- Unrecoverable failure is modelled as **trap** (panic). A trap:
  - terminates the current actor
  - is observed by its supervisor
  - may trigger restart per policy

A failure is never turned into a trap, nor a trap into a failure, except by
two deliberate acts: `expect(reason)` makes a failure a trap, and a `fails`
handler submitted one way, with no caller to receive its error, faults with
the error's text (§2.1.1).

Actors may declare `#[max_heap(N)]` to limit their owned managed payload to
`N` bytes. The budget covers actor state, collection storage, temporary owned
values and typed values retained by tasks, generators and streams. Collection
storage is charged by retained capacity, using compiler-defined payload sizes
that are the same on native and browser execution. Primitive stack locals and
runtime, allocator and foreign-resource bookkeeping are outside this budget,
so a bounded actor may hold any `#[opaque]` handle: a socket, file, pattern,
URL, child process, a `Publication<A>` lease or a package's own FFI type,
generic or not. What such a handle returns is an ordinary value and is charged
when the actor receives it. Use host process isolation for a total process
memory limit.

Two standard handles grow with what Hew code puts in them, and that growth is
charged. A `std.deque.Deque` is charged 8 bytes per slot of its ring, which
starts at 4 slots and doubles when full; a `std.encoding.protobuf.Message` is
charged 32 bytes per field plus the length of each string or bytes field. The
actor whose code grows the handle pays for its whole size, in state or in a
local, until the handle is freed, and a push or set it cannot hold faults it
with `HeapExceeded` and leaves the handle unchanged. The other foreign state a
bounded actor can reach is capped or fixed. A stream pair's queue is capped by
its item count, not by bytes, and a queued item is charged when the actor
receives it. A compiled `regex.Pattern` is fixed once compiled, though a short
source can compile to about 20 KB. An HTTP client `Response` body is held up to
the client's body limit. A `GlobResult`, an `xml` `Node` and the cluster
membership view are fixed when they are created.

Aliases within one actor share a backing-storage charge. If several actors
retain the same immutable backing, each actor pays for it. Suspended frames
retain their live owned values; moving a value into a frame does not add another
charge for the frame's physical slots. Values remain charged throughout their
cleanup, including suspended cleanup. A restarted actor receives a fresh budget
after the previous incarnation's terminal cleanup.

**Cleanup reserve (normative).** Cleanup after a fault has a reserve of 512
bytes, the same for every actor and every engine. The window opens when a
failure of any kind begins to leave a frame that charges the budget (a task in a
`scope` charges its actor's budget), or when the actor crashes. It closes when
the failure is settled: recovered by `handle failure`, before the recovery value
is created and the recovery body runs, or at the end of the incarnation's
terminal cleanup. While it is open the budget admits up to `N + 512` bytes. The
reserve is a cap, not a refill: further failures while it is open share it. An
allocation beyond it faults with `HeapExceeded` as a secondary failure, and the
remaining owners are still released. Outside the window the budget is `N`; an
actor that leaves the window above `N` admits nothing more until it falls below
`N`. Cleanup with no failure active is charged as usual: a `close` that exceeds
the budget there faults with `HeapExceeded`, and the reserve then covers the
rest of that cleanup. A cancellation, a select's cancelled arm and an expired
deadline open the window too, as they begin to leave a frame; it closes when
the cancelled frame's cleanup has ended, or at the end of terminal cleanup. They
share the same reserve under the same cap.

An operation that would exceed the budget faults the owning actor with
`CrashKind.HeapExceeded` (`TrapKind.HeapExceeded`) and the
`HEW_TRAP_HEAP_EXCEEDED` trap discriminator.
Restart, escalation and `#[on(crash)]` observation follow ordinary supervision.
Mailbox admission reserves the recipient's budget before transferring ownership;
a budget refusal faults the recipient and a waiting caller receives the existing
`ActorError.Trapped(info)`. Ordinary mailbox rejection keeps its existing
`ActorError.Rejected` request-recovery contract (§2.1.1).

```hew
#[max_heap(48)]
actor Buffer {
    var values: Vec<i64>;

    receive fn fill_four() -> i64 {
        for i in 0..4 { values.push(i); }
        values.len()
    }
}

fn main() {
    let buffer = spawn Buffer { values: Vec.new() };
    println(buffer.fill_four().expect("fill buffer"));
    stop(buffer);
    stopped(buffer);
}
```

This actor owns an eight-byte state slot and a 32-byte vector backing after the
four pushes. Its eight-byte reply fits the remaining budget. A fifth push would
require a 64-byte vector backing and fault before publishing that growth.

**Stack exhaustion (normative).** A call that finds its thread's stack
exhausted fails with the trap `StackOverflow` before the callee runs any of
its body. It is an ordinary trap, not a hardware fault:

- the callee's parameters and every caller's live values follow their usual
  cleanup, `defer` included, as the failure unwinds;
- in an actor it is a crash: the actor's supervisor rules on it (§5), and
  crash hooks, links and monitors observe it with the crash kind
  `CrashKind.StackOverflow`;
- in `main`, or anywhere no supervisor recovers it, it is an unrecovered fault:
  the process writes `hew: failure: StackOverflow (215)` and exits 1 (§5.8).

It is never a signal, an abort or memory corruption, on any engine. Other
actors, and the process, continue. Frames that are not calls of Hew functions,
and so are not checked, are described in §5.7.

The depth at which a stack is exhausted is a resource limit, like
`#[max_heap]`. It depends on the engine, the optimization level and the size
of each frame; optimization can remove a frame altogether, as when a call in
tail position becomes a loop. Every engine guarantees a floor: **10,000 nested
calls of an ordinary function** succeed in `main`, in an actor handler and in
a task, at every optimization level. An ordinary function here has up to eight
scalar parameters and locals, may build and pass strings and collections, and
holds no large fixed-size aggregate; the floor is measured with

```hew
fn walk(n: i64, label: string, values: Vec<i64>) -> i64 {
    if n == 0 {
        return values.len();
    }
    let a = n * 3;
    let b = a + 7;
    let c = b % 11;
    let d = if c > 5 { c - 5 } else { c + 5 };
    let e = f"{label}";
    let f = e.len() + d;
    let g = a - b + c * d;
    let below = walk(n - 1, label, values);
    below + f + g - g
}
```

called as `walk(10000, "x", [1, 2, 3])`. A recursion deeper than the floor
either completes or fails with `StackOverflow`. The floor counts calls, not
bytes, so it does not depend on how an engine lays out a frame; a function with
more live values or temporaries uses more stack per call and reaches the limit
sooner.

Each engine enforces the same rule at the same point, the entry of a Hew
function:

- **Native.** Each function that calls another compares its frame address
  with its thread's stack limit, which lies 256 KiB above the lowest usable
  address of the stack. A function that calls nothing cannot recurse; its
  frame, like the failing call's cleanup and the failure report, uses the
  space reserved below the limit. Hew code runs on a 16 MiB stack. On Linux,
  macOS and FreeBSD on x86-64 and AArch64, each scheduler turn and the body of
  `main` run on a stack of that size taken from a per-thread pool, whatever the
  size of the thread's own stack. Elsewhere, scheduler workers are created with
  it, Linux and FreeBSD let the main thread grow to it by raising the process's
  soft stack limit (a lower hard limit caps it, as `ulimit -Hs` does), and
  Windows executables link it in.
- **WASI.** The same functions perform the same check against the module's
  1 MiB linear-memory stack, where every checked frame occupies at least 16
  bytes so that recursion always reaches the limit. `hew run` lets the engine
  use up to 48 MiB of native stack, so the module's own check fails first.
- **Sandbox VM.** A call more than 20,000 frames below its task's root fails.

Code in foreign functions is not checked. Exhausting the stack inside an
`extern` call remains a hardware fault (§5.7).

> **Error propagation:** `Result<T, E>` and `Option<T>` are first-class values. `?` on a `Result` leaves through the enclosing callable's failure edge; `?` on an `Option` propagates absence only into an enclosing `Option` return (§2.2.1). Neither converts absence into an error or discards an error as absence.

### 2.2.1 Error Propagation

**Failure edges (normative).** A callable that can fail declares its edge:
`fn read() -> T fails E`, or `fn close() fails E` when it succeeds with unit.
Its body produces `T`: the tail and `return v` are the success value, and an
error leaves only through the edge, by `return error e` or by `?` on a
`Result`. A call of the callable produces `Result<T, E>`. One rule covers every
callable: functions, methods, trait methods, `receive fn` handlers, closures,
`gen fn` generators and fn types, which spell the edge the same way:
`fn(T) -> U fails E` and `fn(T) fails E`.

`error` remains an ordinary binding name. Member access, calls, indexing,
propagation and operators take priority after `return`: `return error.fmt();`
returns that method's result, and `return error + 1;` returns the sum. For an
ambiguous failure payload, use a named local or a block, such as
`return error { -1 };` or `return error { .Invalid };`.

```hew
fn pair() -> (i64, string) fails string {
    return (10, "hello");
}

fn unavailable() -> i64 fails string {
    return error "not available";
}

fn doubled(text: string) -> i64 fails string {
    let value = unavailable()?;
    value * 2
}
```

An error return targets its enclosing callable, not an enclosing handler.
Error returns do not trigger supervision or convert runtime faults and
cancellation into Results.

**Closures.** A closure declares its edge as a function does,
`|t| -> i64 fails string { .. }`. A closure with no declared return takes its
edge from its body. Checked against an expected `Result` return, a body that
uses `return error` or `?` fails through an edge with the expected error
type. Otherwise the edge opens at the body's first `?` whose operand is a
`Result`, or its first `return error`, with that exit's error type; until
then nothing about the closure fails. Two exits whose error types do not
convert refuse, naming both. A closure that opens no edge has none: a `?` on
an `Option` in it propagates absence into its `Option` result, as in
`xs.map(|o| wrap(o? + 1))`. In a closure that does open an edge, a `?` on an
`Option` is refused: absence has no `Option` return to leave through.

A failing closure's success is its tail and every `return v`. When that
success would itself be a `Result` whose error type is the edge's, the
closure is refused: `|| { let x = a()?; b() }` almost always means `b()?`.
Writing `b()?` propagates the error; declaring the return keeps the `Result`
as data, `|| -> Result<i64, string> fails string { .. }`.

```hew
fn try_map(items: Vec<string>, f: fn(string) -> i64 fails string) -> Vec<i64> fails string {
    var out: Vec<i64> = [];
    for item in items {
        out.push(f(item)?);
    }
    out
}

fn parse(text: string) -> i64 fails string {
    if text == "" {
        return error "empty";
    }
    1
}

fn main() {
    let doubled = try_map(["1", "2"], |text| parse(text)? * 2);
    println(f"{doubled:?}");
}
```

**`Result` as a value.** `Result<T, E>` is an ordinary enum: a field,
parameter, local, collection element, yielded item or reply can hold one, and
a callable may return one as data with `-> Result<T, E>`. Such a body has no
failure edge. It produces the `Result` itself, `.Ok(v)`, `.Err(e)` or another
`Result`, and `?` on a `Result` and `return error` are refused there with
`E_NO_FAILURE_EDGE`, whose fix-it declares the edge. `fn f() -> i64 fails E`
and `fn f() -> Result<i64, E>` have the same type, so callers and fn types
accept either and a trait method declared one way may be implemented the
other. The difference is observable in exactly two places: the body, and the
reply of a `receive fn` (below). A success value where a value return expects
its `Result` is a mismatch, never wrapped.

Both forms nest without ambiguity: in `-> Result<i64, E1> fails E2` the
success value is the `Result<i64, E1>`, so a tail `.Ok(x)` is that inner
value and `return error e` fails with `E2`.

**Failure-edge conversions (normative).** An error crosses an edge, by `?` or
`return error`, in this order; the first rule that applies is taken and none
chains:

1. **Same.** The error already has the edge's type.
2. **Erase.** The edge is `dyn Error` and the error type implements `Error`.
3. **Declared `From`.** An `impl From<E> for F` converts it.
4. **Single-payload variant.** `F` is an enum with exactly one variant whose
   sole payload is exactly `E` (after instantiation, and never one of `F`'s
   own type parameters): the edge constructs that variant. Two such variants
   refuse, naming both; a declared `From` chooses between them.
5. **Binder.** `F` is a type parameter bounded `F: From<E>`.

Otherwise the edge is `E_ERROR_NO_CONVERSION`. Only edges convert: a
`.Err(e)` built in a value body keeps its exact type.

```hew
enum ParseError {
    Empty;
}

impl Error for ParseError {}

enum AppError {
    Parse(ParseError);
    Code(i64);
}

impl Error for AppError {}

fn parse(text: string) -> i64 fails ParseError {
    if text == "" {
        return error .Empty;
    }
    1
}

fn load(text: string) -> i64 fails AppError {
    let value = parse(text)?;   // constructs AppError.Parse(e)
    if value < 0 {
        return error value;     // constructs AppError.Code(value)
    }
    value
}
```

**Local recovery.** `optional_value ?? fallback` evaluates its left operand
once. A present value supplies its payload; only absence evaluates `fallback`.
The fallback must have the payload type (or diverge). `??` accepts only
`Option`, never `Result`; it associates right and binds below logical operators.

**Optional chains.** `value?.member` requires an `Option` receiver and evaluates
it once. Absence skips the remaining postfix chain, including method arguments
and indexes. Presence reads through the payload using ordinary member rules.
The result is wrapped in `Some`, or flattened when the final member has an
`Option` type at the checking site. A generic type parameter does not flatten
based on a later instantiation. For example, `user?.address?.city.len() ?? 0`
returns zero when either optional receiver is absent.

Parentheses end the chain: `(value?).member` propagates absence before member
access, whereas `value?.member` recovers it locally. A trailing `?` propagates
the chain's final absence. `?.` does not accept `Result`, mutate a payload through
a `var self` method, or form an assignment target. Direct `?.[index]` and
`?.(arguments)` links are not admitted; use a named member such as `?.get(index)`.

`result_value handle problem { recovery }` evaluates its Result operand once.
Success supplies the success payload. Only an error runs the block, with
`problem` bound to the error payload. The block must produce the success
payload type or diverge. `handle` is contextual, and the error binder is
user-named and scoped to the block; `handle _ { recovery }` binds nothing when
the block does not need the error. It is not a surrounding exception handler:
an inner `?` in the operand retains its enclosing function's return edge.

Handler blocks are ordinary lexical blocks: `return`, `break`, `continue`,
`await`, captures and sends retain their usual contexts and contracts. There
is no implicit task, retry or asynchronous continuation. Errors produced in a
handler still require handling. Typed Result recovery does not intercept
runtime faults or clear cancellation. A handler attached directly to a scope
is the separate structured-failure boundary described in §4.2.

`let value = optional_value else { divergent_block };` requires a present
optional payload and binds it for the rest of the enclosing scope. A type
annotation describes that payload. The else block cannot see the new binding
and must diverge. Without `else`, an ordinary `let` preserves the Option value.
Explicit variant-pattern let-else remains available for other patterns.

A `receive fn ... -> T fails E` uses the same rules. A completion caller
receives `Failed(e)` in its actor envelope. If the handler's success type is
unit and it is submitted through a mailbox view, there is no reply consumer:
its declared failure becomes an actor fault with the error's `Display` text
(§2.1.1). A handler that returns `-> Result<T, E>` returns that Result as an
ordinary reply value, matched as `.Ok(.Err(e))`; it is not flattened or
logged.

**Failing generators.** A generator fails through its edge as a function
does: `gen fn lines(path: string) -> string fails IoError` yields
`Result<string, IoError>` items. `yield line` produces `.Ok(line)`, and
`return error e` or a failing `?` produces `.Err(e)` as the last item and
completes the generator (§4.12). The consumer takes each item with `?` or
`handle`:

```hew
gen fn numbers(limit: i64) -> i64 fails string {
    for i in 0..limit {
        if i == 3 {
            return error "three is not a number here";
        }
        yield i;
    }
}

fn total() -> i64 fails string {
    var sum = 0;
    for item in numbers(5) {
        sum = sum + item?;
    }
    sum
}
```

**`dyn Error` composes errors.** `Error` is a prelude trait declared in
`std/builtins.hew`:

```text
trait Error: Display {}
```

When the edge's error type is `dyn Error`, the erase rule applies the ordinary
`dyn Trait` coercion: the concrete error becomes the trait object. `dyn Error`
is the type a function names when it composes errors from several modules
without an enum of its own; `.context(doing)` erases with a description.

`Display` resolves through the supertrait on a `dyn Error` value, so
`f"{e}"` and `println(e)` work on one. Any supertrait method resolves through
a trait object the same way.

**Explicit conversion is a call.** A concrete error becomes another error, or
an absent value becomes an error, through methods the caller writes:

| Call | Meaning |
| --- | --- |
| `Result<T, E>.map_err(f)` | `f: fn(E) -> F` applied to the `Err` payload, yielding `Result<T, F>` |
| `Option<T>.ok_or(e)` | `Some(v)` becomes `Ok(v)`; `None` becomes `Err(e)` |
| `Result<T, E>.expect(reason)` | the `Ok` payload, or a trap carrying `reason` followed by the error's `Display` text; requires `E: Display`, and a call on an error type without one is a type error |

`expect(reason)` is the one deliberate crash-on-failure form. There is no
`unwrap()`: a crash whose message is the error text tells a reader what
happened but never why the author expected it not to. `expect` requires the
reason, so an invariant assertion is written as one.

**A failing `main`.** `fn main() fails E`, or the value form
`fn main() -> Result<(), E>`, requires `E: Error`. On a failure the runtime
writes `error: {e}` to stderr using the error's `Display` text and exits with
`user_code` 1 (§5.8). On success it exits 0.

---

## 3. Types, ownership, and sendability

### 3.1 Type categories

#### Product type declaration

`type` is Hew's sole product-type declaration keyword. A named product uses
`type Name { field: Type; ... }`; a positional product uses
`type Name(Type, ...);`. Product values are immutable after construction
unless their binding is declared with `var`, and retain the structural
equality, hashing, construction, pattern, and tuple-constructor capabilities
previously associated with the removed `record` keyword. `record` is not a
keyword or declaration form; source using it is rejected with a migration hint
to use `type`.

A named field is accessible wherever its record type is visible. Prefix a field
with `private` to restrict explicit access to the declaring module, including
its peer files. The restriction follows the field through generic instantiation,
type aliases and inference. It applies to projection, assignment, initialization
and pattern binding. Other modules may update public fields with `..base` and
match public fields with `..`. An update takes the remaining fields from its
base. A rest pattern leaves them subject to the ordinary ownership and cleanup
rules. The identifier `private` remains available: for
example, `private: i64;` declares an ordinary field named `private`.

- **Value types** (copy): integers, floats, bool, char, small fixed aggregates.
- **Owned heap types**: `string`, `bytes`, `Vec<T>`, `HashMap<K,V>`, `HashSet<T>`, user-defined types. Copies share storage until one of them is written (§3.4.3); sharing changes what a copy costs, never what it means, so there is no separate category of shared or immutable types.
- **Actor references**: an actor handle is sendable.
- **Pipe halves**: `Stream<T>` (readable) and `Sink<T>` (writable) — move-only handles, `Send` when `T` is (§6.4).

#### Tuples, fixed arrays and vectors (normative)

A tuple type lists two or more element types in parentheses, `(string, i64)`,
and a tuple value lists its elements the same way, `("width", 40)`. `t.0`
reads an element (§12), and a tuple pattern destructures one. There is no
one-element tuple: `(x)` is `x` in parentheses, and `(x,)`, in a type, value
or pattern, is an error. `()` is the unit type and its only value. Tuples
compare element by element, in order.

A fixed array `[T; N]` holds exactly `N` values of `T`; `N` is an integer
literal and part of the type. It is written `[a, b, c]` or `[seed; N]` where
the expected type is `[T; N]`. A bracket literal with no such expected type is
a `Vec<T>`, so `let xs = [1, 2, 3];` and `var ys = [0; 4];` are growable
vectors; the bare type spelling `[T]` is `Vec<T>` too (§3.3.1). A fixed array
has no `==` and no ordering: compare its elements one by one. A `Vec`
compares element by element with `==` and has no ordering either.

Indexing with `v[i]` reads element `i` of a `Vec`, fixed array, `bytes` or
`string`. An index is an `i64`; a narrower signed integer is accepted there
and widens, as an operand does (§12.1, Numeric conversions). The same holds for each bound of a
range selector `v[a..b]` and for the index argument of `get`, `set`, `remove`
and `swap`. An unsigned index needs `as i64`. An index outside `0`
to `len() - 1` faults with `IndexOutOfBounds` at run time; a constant negative
index on a `Vec`, `string`, `bytes`, slice or fixed array, or a constant
(`const` or literal) index outside a fixed array's length, is a compile-time
error (`E_INDEX_OUT_OF_RANGE`). On a `Vec`, `bytes` or `string`, `v.get(i)` is the non-faulting read
and returns an `Option`; check `i < a.len()` before indexing a fixed array.

```hew
fn sum3(cells: [i64; 3]) -> i64 {
    cells[0] + cells[1] + cells[2]
}

fn main() {
    let pair: (string, i64) = ("width", 40);
    let (name, value) = pair;
    var cells: [i64; 3] = [1, 2, 3];
    cells[1] = 20;
    var list = [1, 2, 3];
    list.push(4);
    println(f"{name} {value} {pair.1} {sum3(cells)} {list.len()}");
    println(list.get(9).is_none());
}
// Output:
// width 40 40 24 4
// true
```

#### Variant spelling (normative)

One spelling serves both positions and every enum. A variant is written
`.Variant` when the expected type selects the enum, and `Type.Variant`
otherwise. This holds in pattern position and in expression position alike,
for user-declared enums and for the prelude variants `Some`, `None`, `Ok`,
and `Err` — there is no prelude exception, because a prelude exception is a
second rule to teach where one does the work.

At a join — the branches of `if`/`else`, `if let`/`else` and the arms of
`match` — a branch whose value is `.Variant` with no expected type from the
surrounding context takes the type its typed sibling branches join to,
whichever position those siblings take:

```hew
type Problem { code: i64; }

fn validate(v: i64) -> Result<i64, i64> {
    .Ok(v)
}

fn join(fresh: bool, cached: Option<i64>, parsed: Result<i64, Problem>) {
    let low = if fresh { .None } else { cached };
    let out = match parsed {
        .Err(e) => .Err(e.code),
        .Ok(v) => validate(v),
    };
    println(low ?? 0);
    println(out handle problem { problem });
}
```

A join whose every branch is contextual, or whose only typed siblings
diverge, has no type to give and the variant is `E_CONTEXT_VARIANT_NO_TYPE`.

The bare spelling — a variant name with neither the leading dot nor a type
qualifier — is **not** part of edition 2026:

- In pattern position it is a hard error, `E_BARE_VARIANT_PATTERN`, for every
  enum including `Option` and `Result`.
- In expression position it is a hard error, `E_BARE_VARIANT_EXPR`, for
  every enum including `Option` and `Result`, whether the variant is called
  (`Some(x)`) or used as a value (`None`, `Red`), and whether or not an
  expected type is present.

Both diagnostics carry a machine-applicable fix-it that replaces `X` with
`.X` where the context selects the enum, and with `Type.X` where it does not.

State names inside a `machine` declaration are not variants at the surface,
and this rule does not reach them (§3.11.3). Outside the machine that declares
it, a state follows the variant spelling: `Door.Shut`, or `.Shut` where the
expected type is the machine. A bare state name there is `E_BARE_VARIANT_EXPR`
with the same fix-it.

#### Spread in literals (normative)

`..expr` inside a literal splices a value, and the spelling is the same
wherever splicing makes sense.

In a bracket literal, `..operand` contributes the operand's elements at the
position it is written. Each operand has type `Vec<T>` for the literal's
element type `T`, and the result is a `Vec<T>`:

```hew
fn main() {
    let low: Vec<i64> = [1, 2];
    let high: Vec<i64> = [8, 9];
    let all = [..low, 5, ..high];   // [1, 2, 5, 8, 9]
    println(all.len());
}
```

A fixed-size `[T; N]` literal takes no spread: `N` is part of the type and a
spread operand's length is a run-time value.

In a record literal, `..base` supplies every field the literal does not name.
`base` has the literal's own type, a literal takes at most one base, and a
named field takes precedence over the base regardless of where the base
appears in the field list. The base is evaluated first, before the fields,
wherever it appears (§12.11). The base written first is the taught spelling,
and `hew fmt` writes it there:

```hew
type Point {
    x: i64;
    y: i64;
    label: string;
}

fn main() {
    let origin = Point { x: 0, y: 0, label: "origin" };
    let shifted = Point { ..origin, x: 3 };
    println(shifted.label);
}
```

Spread reads its operand rather than consuming it, so the operand remains
usable afterwards; the ownership of each carried value is the ownership of
passing that value — a transfer at the operand's last use, a copy otherwise.
A `Vec` spread is therefore a retain plus the appended pushes.

Spread performs no effects of its own, so it is admitted anywhere a literal
is, including a machine transition body (§3.11.3).

The same dots spell the rest of a record pattern, `Point { x, .. }`: on the
pattern side they stand for the fields the pattern does not name, as on the
expression side they stand for the fields or elements the literal does not
write. A record or struct-variant pattern names every field or ends with `..`
(§12.12).

#### Field-init shorthand (normative)

In a named field list, a field written as a bare identifier takes the value
of the binding with that name: `name` means `name: name`. The rule is the same
wherever fields are named by an initializer — record literals, enum struct
variants (`Type.Variant { … }` and contextual `.Variant { … }`), record
update, `spawn` keys and supervisor child keys, and machine `emit` and
transition field lists — and
mirrors the field list of a pattern, where `.Circle { radius }` and
`Point { x, .. }` bind a field to a name of the same spelling. Bare and explicit fields mix in any
order, and a bare field is a named field: it overrides `..base` and counts
toward "names a field more than once".

```hew
type Endpoint {
    host: string;
    port: i64;
    secure: bool;
}

fn endpoint(host: string, port: i64) -> Endpoint {
    Endpoint { host, port, secure: port == 443 }
}

fn main() {
    let site = endpoint("hew.sh", 443);
    let port = 8443;
    let staging = Endpoint { ..site, port };
    println(f"{staging.host}:{staging.port}"); // hew.sh:8443
}
```

```ebnf
FieldInitList = FieldInit { "," FieldInit } [ "," ] ;
FieldInit     = Ident [ ":" Expr ] ;
RecordLit     = Path TypeArgs? "{" [ RecordItem { "," RecordItem } [ "," ] ] "}" ;
RecordItem    = FieldInit | ".." Expr ;
```

The shorthand is a spelling of the explicit form, not a separate construct:
the value is an ordinary read of the binding, so it moves, copies or borrows
exactly as `name: name` would, and the name resolves like any identifier
expression. A shorthand whose name has no binding is reported as
``cannot find `name` in scope (field shorthand for `name`)``; one that names no
field of the type is refused as any unknown field is. `hew fmt` keeps each
field as written.

Where an expression is followed by a block, a lone shorthand field does not
open a literal. In an `if`/`while` condition or a `match` scrutinee no bare
record literal opens at all. After an `if let` or `while let` scrutinee or a
`for` iterable, `{}` and `{ name }` are the body block, so `for x in xs {}`
loops with an empty body; a literal there with two or more fields, or any
explicit field, still reads as a literal, and an empty or one-field shorthand
literal is written in parentheses: `for x in (Window { end }) { … }`.
A machine transition body `{ name }` is the expression body (§3.11.3); a field
list there needs two fields or an explicit one.

Named call arguments (§12.7) take no shorthand: `f(name)` is a positional
argument. Keyed lists use braces and parentheses are positional, so a bare
name binds by name only inside braces.

#### Open enums (normative)

An enum declared `#[open]` may gain variants in later versions of its
package. Outside the declaring package, a `match` on an open enum must end
with a `_` arm; without one it is `E_NON_EXHAUSTIVE_MATCH`, with help naming
the enum as open. Inside the declaring package, matches stay exhaustive and
need no `_`. Adding a variant to an open enum is not a breaking change.
Removing or changing a variant still is. An enum without the attribute is
closed: its variants are fixed, a match may list them all, and adding one is a
breaking change.

```hew,ignore
#[open]
pub enum IoError {
    NotFound(i64);
    PermissionDenied(i64);
    TimedOut(i64);
}

fn describe(error: IoError) -> string {
    match error {
        IoError.NotFound(_) => "not found",
        IoError.TimedOut(_) => "timed out",
        _ => "other I/O error",
    }
}
```

An open enum needs no catch-all variant of its own: the `_` arm is the
catch-all, so an open enum does not declare an `Other` variant that overlaps
future ones. On the wire, an open `#[wire]` enum decodes a tag it does not know
into a built-in unknown-variant value that a wildcard or binding matches
(§7.3.1.3). A closed enum refuses an unknown tag.

The standard library's open enums include `TrapKind`, `CrashKind`,
`ActorError`, `SendError`, `OffloadError`, `StartError<A>`, `LookupError`,
`PublishError`, `LinkError`, `NodeError`, `IoError` and the transport error
enums. Its closed enums include `DownReason`, `CrashAction`, `LinkPartition`
and `CallOutcome`: they are the lifecycle model, and a new variant there is a
change to the model that every match must see.

### 3.2 Mutability

- Bindings are immutable by default: `let`.
- Mutable bindings: `var`.
- Type fields have no mutability qualifier. Field mutation is governed by the binding: a `var`-bound value allows `p.x = …`; a `let`-bound value rejects it. The same wall covers every place rooted at the binding — `p.x = …`, `v[0] = …`, `m["k"] = …`, and `t.0 = …` — and calling a method declared `var self` (§3.7.1), which is how a value-category type is mutated.

**Constants.** A module-level `const NAME: T = value;` declares a compile-time
value. Its initializer may contain scalar, record, enum, tuple, fixed array,
vector and map literals with constant leaves, including constant references,
record updates, vector spreads, fixed array repeats and compile-time inputs
(§12.8). Each operation has the type, range and overflow rules that it has in
a running program, and a constant is refused where the program would trap.
Ordinary function calls are not evaluated at compile time.
Constant references are independent of declaration order; cyclic initializers are rejected.
Each use materializes an independent value; consuming or mutating one use
does not change the declaration or another use.

**The binding wall (normative).** A `let` binding cannot be reassigned, and no
place rooted at it can be assigned. `p.x = …`, `v[0] = …`, `m["k"] = …`, and
`t.0 = …` on a `let` binding are all `E_NOT_MUTABLE` errors (User channel) carrying
the `let`→`var` fix-it. The wall is about the binding, not about the syntax
used to reach through it.

**Deferred local initialization (normative).** A single `let` or `var` binding
may omit its initializer when it has an explicit type: `let label: string;`.
The declaration creates no value and supplies no implicit zero. The first
whole-value assignment initializes it; a `let` permits exactly that one store.
A read, capture, compound assignment, field or indexed store requires a value
on every reaching path. A field or element cannot initialize part of a local.

Every reaching arm of a branch must agree on initialization, even when no
later read appears. Returning, breaking, continuing, propagating an error or
panicking leaves the immediate join. A loop, closure, generator, actor lambda
or deferred body cannot provide the first store of an outer binding. Bindings
declared inside those bodies follow the ordinary rule. Never-initialized locals
release nothing; initialized locals receive normal lifetime cleanup. The first
store of a `var` is initialization rather than mutation for the `use let` lint.
Deferred actor fields follow the same initialization rule (§3.4, D447).

```hew
fn classify(ready: bool) -> (string, bool) {
    let label: string;
    let retry: bool;
    if ready { label = "ready"; retry = false; }
    else { label = "waiting"; retry = true; }
    (label, retry)
}
```

Missing annotations and valueless patterns are `E_DEFERRED_DECL_TYPE` and
`E_DEFERRED_DECL_PATTERN`. Reading before assignment is
`E_LOCAL_UNINITIALIZED`; differing initialization at a join or a first store
inside a deferred body is `E_LOCAL_CONDITIONAL_INIT`. Where a mutable binding
has an obvious empty value, diagnostics suggest writing it explicitly.

**The mutating receiver.** A method that mutates its receiver declares
`var self` (§3.6). Calling one needs a `var` binding: `let p = Counter { n: 0 };
p.bump()` is refused with "requires a mutable binding receiver". The mutating
builtin collection methods are declared the same way —
`Vec.push`/`pop`/`set`/`insert`/`remove`/`clear`/`sort`/`reverse`/`truncate`/`swap`,
`HashMap.insert`/`remove`/`clear`, `HashSet.insert`/`remove`, and `bytes.push`
all take `var self` — so `let v: Vec<i64> = Vec.new(); v.push(1)` is refused
and `var v` accepts it. There is no separate "interior mutability" rule for
collections.

Handle operations act on a resource or actor identity (§3.4.3). Their
declared receiver still controls access: a borrowing method may use a `let`
handle, a `var self` method requires mutable access, and `consume self`
ends the owner's lifetime. Actor calls do not mutate the handle binding.

The "declared mutable but never reassigned" warning reads "declared `var` but
never mutated; use `let`" and counts a `var self` call as a mutation, so
`var v: Vec<i64> = Vec.new(); v.push(1)` warns nothing.

**Writes through places (normative).** A write through a place rooted at a
`var` binding — a field, an index, a map entry or a path of them, as in
`grid[i].push(x)`, `rows[i].vals.push(x)`, `m[k].push(x)` and `m[k] += 1` —
means: build the new value of the place and store it back. No other binding,
capture, pending message, iterator or loop snapshot observes the write. The
write happens in place: the compiler takes the value out of the place, writes
it and puts it back, so the value is not shared merely because the place still
names it. At each level of the path the write checks the buffer's reference
count; a buffer with one holder is written directly, and a shared one is
detached first (§3.4.3). These writes are refused on a `let` binding, as every
place write is.

`HashMap.update(key, f)` takes `f: fn(consume V) -> V`. It moves the entry's
value into `f` and stores the result back, so `f` receives a value no one else
holds and may change it in place:

```hew,ignore
var index: HashMap<string, Vec<i64>> = HashMap.new();
index.insert("even", Vec.new());
let _ = index.update("even", |consume list| {
    var grown = list;   // takes the only reference; no copy
    grown.push(2);
    grown
});
```

`update` requires `V: Clone` and returns `Option<V>`. If the key is absent,
it returns `.None` without calling `f`. On success it keeps the replacement
in the map and returns `.Some` of the replacement. A failure before ownership
passes to `f` leaves the map unchanged. If `f` faults after taking the value,
the key is absent when the caller recovers (D661).

A vector can own elements that have no copy operation, including generators.
`push` and `set` copy copyable elements and consume non-copyable elements.
`pop` transfers an element out. Indexing and `get` copy a cloneable element
or borrow a clone-free element; a borrowed read does not grant ownership.
A vector of non-copyable elements cannot itself be copied, and `append`,
which copies its argument's elements, is refused for one (`E_ELEMENT_NO_COPY`);
`for item in other.into_iter() { v.push(item); }` moves them instead. Generic unbounded
elements are always borrowed (§3.8.1).

Replacing, clearing or dropping elements completes their cleanup before
execution continues. A failed bounds check leaves the receiver and any new
element owned by the caller's fault-cleanup path; neither is lost or transferred
into an invalid slot.

### 3.3 Sendability / isolation rule

A value may cross an actor boundary only if it satisfies **Send**.

`Send` is satisfied if one of the following holds:

- the value is a value type (integers, floats, bool, char), or
- the value is **owned** and transferred (move) with no remaining aliases, or
- the value is ordinary data whose parts are all `Send`: copies share its
  storage, and shared storage is detached before any holder writes it
  (§3.4.3), so no holder ever sees another's write, or
- the value is an actor reference

`Send` is the only marker for crossing an actor or task boundary. There is no
separate marker for deeply immutable types: under value semantics every value
that is not a resource is safe to share, and what sharing costs is stated in
the cost model (§1.3), not in the type.

This is the central compile-time guarantee: **no data races without locks**, aligning with capability-based actor safety in Pony. ([tutorial.ponylang.io][1])

#### 3.3.1 Automatic Derivation Rules

The compiler automatically determines `Send` and `Sync` for user-defined types. Users do NOT implement them: a written `impl Send` or `impl Sync` is refused (`E_DERIVED_PREDICATE_IMPL`).

**Send derivation:**

| Type                               | `Send` if...                               |
| ---------------------------------- | ------------------------------------------ |
| Value types (i32, f64, bool, char, isize, usize) | Always `Send`                |
| `string`, `bytes`                  | Always `Send` (shared by retain on send; no byte is copied) |
| an actor handle               | Always `Send`                              |
| `type S { f1: T1; f2: T2; ... }`   | All fields are `Send`                      |
| `enum E { V1(T1), V2(T2), ... }`   | All variant payloads are `Send`            |
| `Vec<T>`                           | `T` is `Send`                              |
| `HashMap<K, V>`                    | `K` and `V` are both `Send`                |
| `HashSet<T>`                       | `T` is `Send`                              |
| `Option<T>`                        | `T` is `Send`                              |
| `Result<T, E>`                     | `T` and `E` are both `Send`                |
| `(T1, T2, ...)`                    | All elements are `Send`                    |
| `[T; N]`                           | `T` is `Send`                              |

> **Note on array annotations:** `[T; N]` is a fixed-size array. The bare
> `[T]` spelling is accepted and is a synonym for `Vec<T>` — `let xs: [T] = ...`
> and `fn f(xs: [T])` both type-check and lower as `Vec<T>`, so an `[T; N]`
> value does not satisfy an `[T]` annotation (``expected `Vec<i64>`, found
> `[i64; 3]` ``). Prefer the explicit `Vec<T>` spelling for dynamically-sized
> sequences. Fixed arrays support `.len()`, indexing and replacement through a
> mutable binding. Their length remains part of the type through calls, returns
> and nested values. The compiler chooses storage; the source type does not
> promise stack allocation. `[seed; N]` evaluates `seed` once, even when `N` is
> zero, and requires a cloneable element when `N` exceeds one.

> **Soundness requirement:** The compiler MUST reject as non-`Send` any type whose `Send` status cannot be determined. Foreign types are non-`Send`. A user `#[opaque]` handle has one owner at a time (§3.9.6): it may move into an actor at `spawn`, but it is not `Send`. No attribute or marker declares a foreign type `Send`.

### 3.3.2 The `bytes` Type

`bytes` is a built-in compiler type with stdlib-registered methods: a growable,
heap-allocated byte buffer — semantically a `Vec<u8>` — with its own type name
and value semantics. It holds any sequence of bytes, including `0` and bytes
that are not valid UTF-8: `b"a\x00\xff"` has length 3. A `string` is always
valid UTF-8 and may also contain `\0`.

```hew
fn main() {
    var buf: bytes = bytes.new();
    buf.push(0x48);     // append one u8
    buf.push(72);       // same as 'H' in ASCII
    let n = buf.len();  // i64
    let b = buf.get(0); // Option<u8>: first byte, or None when out of range
    buf.set(1, 0xFF);   // overwrite byte at index 1
    let last = buf.pop(); // Option<u8>: removes the last byte, None when empty
    println(buf.is_empty());
    println(buf.contains(72)); // linear scan for one byte
    println(n);
    println(last ?? 0);
    println(b ?? 0);
}
```

**Construction.** A `bytes` value comes from a byte-string literal
`b"\x01\x02"`, from `bytes.new()`, from `s.to_bytes()` (the UTF-8 encoding of a
`string`), or from a list literal where `bytes` is expected: an annotated
binding, a parameter, a return, either side of a `+` whose other side is
`bytes`, and both sides of a `+` that is itself expected to be `bytes`. Each
element of that list is checked as a `u8`, so a literal outside `0..=255` is
refused at compile time, and a spread is refused: join buffers with `+`.

```hew
fn checksum(frame: bytes) -> u8 {
    var sum: u8 = 0;
    for byte in frame {
        sum = sum.wrapping_add(byte);
    }
    sum
}

fn main() {
    let tag: u8 = 0x2a;
    let header: bytes = [0x48, 0x45, 0x57, tag];
    let frame = header + b"\x00\x01";
    println(frame.len());
    println(checksum(frame));
}
```

**Operators.**

- `a == b` and `a != b` compare contents: two values are equal when they hold
  the same bytes in the same order, whatever buffers back them. A slice equals
  a fresh buffer with the same contents.
- `a + b` is a fresh buffer holding the bytes of `a` followed by those of `b`;
  both operands are unchanged. `buf += more` replaces `buf` with that result;
  `+=` is the only compound assignment on `bytes`.
  `buf.append(more)` extends `buf` in place, which is the cheaper way to grow a
  buffer one piece at a time.
- `b[i]` is the `u8` at index `i`, and an index outside `0..b.len()` faults with
  `IndexOutOfBounds`. `b.get(i)` is the non-faulting read.
- `b[a..c]`, `b[a..]`, `b[..c]` and `b[..]` are the bytes in that range as a
  `bytes` value. A range shares the buffer, so it takes constant time
  whatever its length; it is still an independent value, because a later write
  through either side copies the shared bytes first. A range outside
  `0..=b.len()`, or one that starts after it ends, faults with
  `IndexOutOfBounds`.

```hew
fn main() {
    let packet = b"\x02\x01\x02\x03\xff";
    let body = packet[1..4];
    var copy = body;
    copy.push(9);
    println(body == b"\x01\x02\x03");
    println(copy.len());
    println(packet.starts_with(b"\x02") && packet.ends_with(b"\xff"));
}
```

**Methods on `bytes`:**

| Method | Signature | Description |
| --- | --- | --- |
| `bytes.new()` | `() -> bytes` | An empty buffer |
| `.len()` | `() -> i64` | Number of bytes |
| `.is_empty()` | `() -> bool` | True if `len()` is 0 |
| `.get(i)` | `(i64) -> Option<u8>` | Byte at index `i`; `None` out of range |
| `.contains(b)` | `(u8) -> bool` | True if the buffer holds the byte `b` |
| `.starts_with(p)` | `(bytes) -> bool` | True if the buffer begins with the run `p` |
| `.ends_with(s)` | `(bytes) -> bool` | True if the buffer ends with the run `s` |
| `.push(b)` | `(u8) -> ()` | Append one byte |
| `.pop()` | `() -> Option<u8>` | Remove and return the last byte; `None` when empty |
| `.set(i, b)` | `(i64, u8) -> ()` | Overwrite the byte at index `i`; faults out of range |
| `.append(other)` | `(bytes) -> ()` | Append a copy of `other` |
| `.clear()` | `() -> ()` | Remove every byte |

Decode text with `std.encoding.utf8.decode`, which returns a `Result`, or
`decode_lossy`, which replaces invalid sequences with U+FFFD.

`bytes` is an owned heap type and follows the same ownership rules as `Vec<T>` — it is automatically freed when it goes out of scope. It satisfies `Send`. At the runtime level, owned `bytes` values are treated as **immutable-shareable**: the runtime alias-shares them by refcount retain rather than deep-copying on send. A COW write-barrier (`ensure_unique`) forks the backing buffer before any in-place mutation when the refcount is greater than one, so actor isolation is preserved even when two actors hold retained references to the same buffer. The C layout of a `bytes` value at a foreign call is in §3.9.3.

### 3.4 Ownership and References

**Design Decision: No Intra-Actor Borrow Checker**

Hew does **not** have a borrow checker within an actor. This is a deliberate design choice, not a simplification to be added later.

#### 3.4.1 Rationale

The Rust borrow checker exists to prevent data races in concurrent code. Data races require:

1. Two or more threads accessing the same memory
2. At least one thread writing
3. No synchronization

In Hew, actors are **single-threaded** and process **one message at a time**. This means:

- There is only ever one thread of execution within an actor
- Mutable aliasing cannot cause data races
- Mutation through an actor's `var` state remains serialized

Therefore, within an actor, values behave like a normal single-threaded
language (Python, JavaScript, single-threaded C). Actor state can be updated
through `var` bindings without reference or lifetime annotations.

#### 3.4.2 Comparison to Other Languages

| Language         | Approach                                                   | Why                                            |
| ---------------- | ---------------------------------------------------------- | ---------------------------------------------- |
| **Rust**         | Full borrow checker everywhere                             | Prevents races in arbitrary threaded code      |
| **Pony**         | Capability system (iso, ref, val, etc.)                    | Fine-grained control for lock-free concurrency |
| **Swift actors** | No borrow checker within actor, `Sendable` for cross-actor | Same rationale as Hew                          |
| **Hew**          | No borrow checker within actor, `Send` for cross-actor     | Single-threaded actors make it unnecessary     |

Rust's approach is overkill for single-threaded code. Pony's capability system is powerful but adds complexity that provides no benefit when each actor is single-threaded. Hew follows Swift's pragmatic approach: enforce safety only where it matters (actor boundaries).

##### Hew vs Rust Ownership

| Scenario                         | Rust                             | Hew                               |
| -------------------------------- | -------------------------------- | --------------------------------- |
| Aliasing mutable data            | `&mut` exclusivity is checked    | Value/COW semantics; no refs      |
| Send non-Send across threads     | ❌ Compile error                 | ❌ Compile error (actor boundary) |
| Borrow checker overhead          | Always on                        | No ordinary borrow checker        |
| Lifetime annotations             | Required                         | Never needed                      |
| Passing state to a helper fn     | Reference rules may be required  | Ordinary value parameter          |
| Keeping state-derived local data | Lifetime constraints may apply   | Owned/inferred value              |

#### 3.4.3 Binding vs. Ownership

`let` and `var` are **binding modes**, not ownership annotations:

```hew
fn main() {
    let x = 5;       // immutable binding - cannot reassign x
    var y = 5;       // mutable binding - can reassign y
    y = 10;          // ok
    // x = 10;       // compile error: cannot reassign immutable binding
    println(f"{x} {y}");
}
```

The closest analogue is Swift's `let`/`var` paired with `mutating func`: the
binding mode controls both reassignment of the _binding_ and whether a mutating
method (`var self`, §3.6) may be called on it. It is not JavaScript's
`const`/`let`, which says nothing about the value's own methods.

For type fields:

```hew
type Point {
    x: i64;
    y: i64;
}

fn main() {
    var p = Point { x: 0, y: 0 };
    p.x = 10; // OK — p is var-bound, so field mutation is allowed
    let q = Point { x: 0, y: 0 };
    // q.x = 10;     // compile error — q is let-bound
    println(f"{p.x} {q.x}");
}
```

**Collections are values (normative).** A `Vec`, `HashMap`, `HashSet`,
`string`, `bytes`, record or enum passed to a function, assigned to another
binding or stored in a field is an independent value. A `var` parameter is the
callee's own copy, so changing it never changes the caller's value; a function
that changes a collection for its caller returns the new value. Copies share
storage until one side writes, so passing a collection does not copy its
elements.

**Shared storage and uniqueness (normative).** Every collection — `string`,
`bytes`, `Vec`, `HashMap` and `HashSet` — keeps its elements in one
reference-counted buffer; records, tuples and enums hold their fields directly.
Copying a value, whether by binding, passing, returning, capturing, iterating
or sending it, retains its buffers and copies no element. Every holder counts:
a binding, a closure or generator capture, a pending message, an iterator and
a loop snapshot each hold a reference. A write checks the reference count of
the buffer it changes. A buffer with one holder is written in place. A shared
buffer is first detached: the writer gets a new buffer for that one level, with
the elements retained rather than copied, so a nested collection stays shared
until it is written in turn. A collection never changes representation behind
the program's back; a persistent collection that stays cheap while many
versions of it are alive is an explicit standard-library or package type. The
cost of each operation is stated in §1.3.

**Parameter passing (normative).** On a direct call of a named function,
method or receive handler, the compiler infers for each parameter of ordinary
data whether the callee borrows the argument or receives the caller's
reference. At the caller's last use of a value, an argument for a parameter
that the callee changes, stores or returns hands its reference over, so
`v = add(v, x)` writes in place inside `add` when `v` was unique, exactly as a
`consume` parameter would. Inference never lends a value that escapes the call:
a parameter the callee stores, returns, captures or sends receives a reference
of its own. The inferred convention changes cost only. A parameter whose type
runs an authored `Clone` when copied, directly or through a field, variant,
tuple or array element or closure capture, keeps its declared convention, so
the `Clone` runs exactly where the body copies; declare it `consume` to take
the caller's value instead. A receive handler already owns the copy of the
message it was sent, so its body moves its parameters without a `Clone`;
sending a value the caller keeps runs that `Clone` once, at the send. For
such a type the in-place `v = add(v, x)` above therefore holds only when the
parameter is declared `consume`; a borrowed one copies on every call. This
exact placement applies to a value whose static type runs an authored `Clone`.
A repeat `[x; n]` runs an authored `Clone` once for each element, or one time
fewer where `x` moves into an element at its last use. Whether an element is
copied from `x` or from another element is not specified.
A value held in a copy-on-write container or shared box (`Vec`, `HashMap`,
`dyn (Trait + Clone)`) is copied with its holder: a copy of the
holder, including a collection's own `.clone()`, shares the storage, and each
held value's `Clone` runs once, when a write or consuming call detaches that
copy. A `VecIter` copies only the items it yields: while another holder is
alive, each yielded item's `Clone` runs when it is yielded, and items never
taken are not copied (§3.8.1). An explicit `.clone()` of a
`dyn (Trait + Clone)` is the one exception: it runs the implementor's `Clone`
at the call (§3.8.2), wherever the `dyn` value is reached, so `r.d.clone()`,
`v[0].clone()` and a `.clone()` of the value `m.get(k)` yields each run it. A copy of a holder still shares: a
derived `r.clone()`, `v.clone()` of a `Vec<dyn (Trait + Clone)>` and
`.clone()` of an `Option<dyn (Trait + Clone)>` share the box. A
parameter's declared contract, borrowed or `consume`, is what callers and
callable types see, and inference never changes it (§3.7.2).

```hew
fn add(items: Vec<i64>, item: i64) -> Vec<i64> {
    var grown = items;
    grown.push(item);
    grown
}

fn main() {
    var v: Vec<i64> = Vec.new();
    for i in 0..1000 { v = add(v, i); }
    println(v.len());
}
// Output:
// 1000
```

**Copies a program asks for.** Some programs keep two versions of a value
alive and change one of them, so every such write must detach: a loop that
binds `let before = v;`, writes `v` and then reads `before`, or one that reads
a value out of a map, changes the copy and inserts it back. The meaning of
these programs is two values, and the cost model counts the detach on every
iteration. The compiler warns when a loop repeats such a write, and the
warning carries a fix a tool can apply where an in-place form exists, such as
`m[k].push(x)` in place of a read, change and insert.

```hew
fn with_item(var items: Vec<i64>, item: i64) -> Vec<i64> {
    items.push(item);
    items
}

fn main() {
    let original = [1, 2, 3];
    let grown = with_item(original, 4);
    var copy = original;
    copy[0] = 100;
    println(f"{original.len()} {grown.len()} {original[0]} {copy[0]}");
}
// Output:
// 3 4 1 100
```

**Type field syntax:**

Type fields do NOT require a `let`/`var` prefix. Semicolons end the fields:

```hew
type Point {
    x: f64;          // field declaration
    y: f64;          // field declaration
    label: string;   // field declaration
}
```

**Actor field syntax:**

Actor fields use `let` or `var` to distinguish immutable and mutable state.
Semicolons end these members, just as in a type declaration:

```hew
actor Counter {
    var count: i64 = 0;     // mutable field with default
    let name: string;       // immutable field, set by init
}
```

A `let` (or bare) actor field is immutable after construction: it may be assigned only inside the `init(...) { ... }` block, where its initial value is established. Any assignment to a `let` field from a `receive fn`, a plain actor method, or a lifecycle hook is rejected at check time with a diagnostic that names the field and suggests declaring it with `var`. A `var` field is mutable and may be assigned anywhere in the actor body.

**The `init` block.** An actor's constructor is written `init(params) { body }`.
The parameter list is required, and empty when the constructor takes none;
`init { .. }` without it is refused with a fix-it to `init() { .. }`.

```hew
actor Outbox {
    let capacity: i64;
    var closed: bool = false;

    init() {
        if capacity < 1 {
            closed = true;
        }
    }

    receive fn is_closed() -> bool {
        closed
    }
}

fn main() {
    let outbox = spawn Outbox { capacity: 0 };
    println(outbox.is_closed().expect("outbox replies"));
}
```

**Who initializes a field (normative, D447).** Each state field has exactly one initializer, fixed at the declaration. A field with a default is initialized by that default, and `init` may replace it. A field without a default that `init` assigns is deferred to `init`: a `spawn` cannot name it, `init` must assign it on every path before it finishes (including every `return`), `init` may read it or call an actor method only after that assignment, and a branch that assigns it must do so in every arm (a loop body cannot be its first store). Every other field without a default is a required `spawn` argument. An `init` parameter follows the actor-field shadowing rule of the variables section: a parameter with a field's name is rejected, not bound over it. A fault inside `init` releases the deferred fields it has stored and the init arguments; the spawn releases the spawn-supplied fields and the unpublished state, and no handler or hook ever observes partial state.

This distinction exists because actor fields are stateful (they change over the actor's lifetime) and use initialization syntax similar to variable declarations, while type fields are data layout declarations.

**Value, handle, and callable categories (normative).**

Every type belongs to exactly one of the categories below. The category — not
the binding mode and not the spelling of the type — decides what a second
binding means, what a send does, whether `is` admits the type, and how the
value closes.

| Category | Examples | A second binding | Actor boundary | Cleanup |
| --- | --- | --- | --- | --- |
| ordinary data | scalars, strings, bytes, cloneable records/enums and collections | an independent logical value | snapshot when sendable | automatic recursive release |
| affine composite | an aggregate containing a non-copyable owner, or a plain `dyn Trait` (a `dyn (Trait + Clone)` copies by sharing) | transfers ownership | requires a valid transfer contract | automatic release of owned members |
| linear value | a type marked `#[linear]` | transfers ownership | transfers ownership when sendable | must be explicitly consumed |
| actor reference | the actor's own type | names the same actor or role | copies the identity | use `stop` to request actor termination |
| counted handle | `Rc`, `Weak`, `actor(M) -> R` | retains the same identity | subject to handle-specific sendability rules | releases a reference |
| opaque/resource handle | pipe halves, sockets, user `#[resource]` types | transfers ownership | local transfer where admitted; no wire serialization | declared consuming close |
| callable | closure | copies independent state or transfers affine captures, according to its capabilities | subject to callable boundary restrictions | releases captures |
| task/generator | `Task<T>`, `Generator<Y, R>` | transfers ownership | a task is never a payload; a generator is a local payload when its captures are `Send` | structured completion or cooperative close |

A lambda handle retains the same synthesized actor; its capture storage follows
the ordinary actor lifetime. It is not a separate closure-runtime ownership
mechanism.

`#[resource]` and `#[linear]` are two disciplines, affine and linear, and both
stay (§3.7.8): a resource may be dropped and its drop glue closes it; a linear
value may not be dropped. `resource` is an ordinary identifier and never was a
token.

`is` admits handles only. It answers "are these two names the same actor,
count, or resource?" — see §12.2. There is no `expr is TypeName` form.

Ordinary data copies preserve both bindings. If a value contains an affine
owner without a copy contract, it must be transferred instead. Loans inferred
for collection reads prevent mutation or transfer of the borrowed owner while
the read remains live; no lifetime syntax is required.

#### 3.4.4 The Boundary Rule: Snapshot on Send

When ordinary data crosses an actor boundary through a completion call or
mailbox submission, the receiver observes a **logical snapshot** — an
independent value — and the sender's binding stays valid. An affine resource
instead transfers its sole ownership and cannot be reused by the sender:

```hew,ignore
type Message {
    body: string;
}

actor Handler {
    receive fn process(message: Message) {
        println(message.body);
    }
}

actor Forwarder {
    receive fn forward(message: Message, target: Handler) {
        let _ = target.process(message); // target receives a snapshot of message
    }
}

fn main() {
    let handler = spawn Handler;
    let forwarder = spawn Forwarder;
    let _ = forwarder.forward(Message { body: "hello" }, handler);
}
```

Throughout this specification, sending describes transport across an actor
boundary. It is not a source keyword. Named actors use receive-method calls;
lambda actors use handle calls. A `mailbox(...)` view selects submission.

A send retains the value's buffers, or transfers them when the sender does
not use the value again; it never copies elements (§1.3). Either side that
writes afterwards detaches its own copy first, so the receiver never observes
the sender's later writes. These choices do not change an ordinary argument
into a consuming one.
Affine resources and explicitly consumed values follow their transfer contract.
Foreign views cannot escape in ordinary message payloads.

**Why snapshot semantics?**

- The receiving actor may be on a different thread (in the runtime)
- Two actors cannot share mutable state (this is the core safety guarantee)
- The snapshot gives the receiver an independent value while the sender keeps its own — actor isolation without a use-after-send rule to reason about

**Duplication syntax:**

Hew provides two syntactic forms for duplication:

- `val.clone()` — method call form; equivalent to invoking the `Clone` trait.
- `clone val` — prefix expression form; contextual keyword at unary precedence.
  Binds tighter than binary operators: `clone a + b` is `(clone a) + b`.
  Only acts as a prefix when followed by an operand token (identifier or
  literal); otherwise `clone` is a plain identifier, so `clone(args)` and
  `x.clone()` are unaffected.

Cloning is not required to keep using ordinary sendable data after a call or
submission. Fan-out to multiple receivers is ordinary code:

```hew,ignore
type Message {
    body: string;
}

actor Handler {
    receive fn process(message: Message) {
        println(message.body);
    }
}

actor Broadcaster {
    receive fn broadcast(message: Message, first: Handler, second: Handler) {
        let _ = first.process(message);
        let _ = second.process(message); // message still valid — each send snapshots
    }
}

fn main() {
    let first = spawn Handler;
    let second = spawn Handler;
    let broadcaster = spawn Broadcaster;
    let _ = broadcaster.broadcast(Message { body: "hello" }, first, second);
}

// Lambda handle calls use the same message value rules.
```

#### 3.4.5 Capturing Values in Lambda Actors

A lambda actor acquires its captures before it starts. Ordinary data is an
independent snapshot; capturing an affine resource transfers its owner. An
explicit `move` requests transfer. The parent cannot reuse a transferred
resource, and no capture creates shared mutable actor state.

```hew
fn main() {
    let prefix = "received: ";
    let worker = actor |message: string| {
        println(prefix + message);
    };
    println(prefix);                 // the ordinary value remains usable
    let _ = worker("hello");
    stop(worker);
    stopped(worker);
}
```

Captured types must satisfy the actor boundary's sendability rules. A borrowed
view cannot outlive its owner by being captured. Writes to a capture make it a
mutable state field of the actor alone (§2.1.3); the enclosing binding never changes.
The body may take a capture that has no copy, or the payload of a captured
enum, only if it stores a replacement before every exit, as for a named actor's
state field; otherwise it is `E_USE_AFTER_CONSUME` where the value is given
away. See §3.8.6 for
ordinary closure capabilities and private mutable captures.

#### 3.4.6 What IS Allowed (Within an Actor)

```hew
fn process(items: Vec<i64>) {
    let _ = items.len();
}

actor Example {
    var data: Vec<i64> = Vec.new();

    receive fn demo(incoming: Vec<i64>) {
        // Mutating the actor's own state - ALLOWED, no locks, no ceremony
        data.push(1);
        data.push(2);

        // A `var` local mutates in place; a `let` local does not (§3.2)
        var scratch: Vec<i64> = Vec.new();
        scratch.push(3);

        // Passing a value to a function borrows it - the binding stays valid
        process(incoming);
        process(incoming); // ok - calls borrow, they do not consume
    }
}
```

A second binding of a value-category type is a **copy**, not an alias:
`var copy = incoming;` gives two independent values, and pushing to one does not
change the other (§3.4.3). There is no way to obtain two mutable names for one
value, so the question of aliased mutation does not arise; ordinary borrowing calls preserve their arguments. Consuming calls and live
collection loans still enforce ownership boundaries. Mutation uses `var`.

#### 3.4.7 What is NOT Allowed

```hew,ignore
actor Example {
    receive fn bad_examples(other: Other) {
        // Sending a non-Send value - ERROR
        let local_handle: RawPointer = get_handle();
        let _ = other.process(local_handle);  // compile error: RawPointer is not Send

        // Capturing non-Send value - ERROR
        let worker = actor |x: i64| {
            use(local_handle);  // compile error: RawPointer is not Send
        };
    }
}
```

Sending a non-`Send` value — `Rc<T>`, `Weak<T>`, raw handles, or any type
containing one — is a fail-closed compile error, never a silent copy.

#### 3.4.8 Summary

| Context       | Aliasing                        | Mutation                          | Boundary rule    |
| ------------- | ------------------------------- | --------------------------------- | ---------------- |
| Within actor  | Values copy; handles alias      | Through a `var` binding or `var self` | None         |
| Across actors | Not allowed                     | N/A                               | Snapshot on send |

**Hew's guarantee:** No data races between actors, enforced at compile time through `Send` and snapshot-on-send semantics. The compiler infers local loans and enforces their lifetime without source lifetime annotations.

---

### 3.5 Module System

Hew uses a file-based module system inspired by Rust:

- **File = module**: Each `.hew` file is a module. The file name is the module name.
- **Directory = namespace**: Directories create nested namespaces. Inside a
  package, a directory `D` holding `D/D.hew` is one module spread over its
  files (§3.5.1).
- **Visibility**: All declarations are private by default. Use `pub` to export.
- **Imports form a DAG (normative)**: a module may not import itself, directly or through other modules, whatever the imported declarations are. The compiler reports the cycle with every import on its path; break it by moving the shared declarations into a module both sides import.

```hew
// network/tcp.hew
// This is module network.tcp

pub type Connection {
    address: string; // public fields via pub keyword on type
    internal_state: i64; // named fields end with semicolons
}

pub enum ConnectError {
    Refused;
    TimedOut;
}

pub fn connect(addr: string) -> Result<Connection, ConnectError> {
    .Ok(Connection { address: addr, internal_state: 0 })
}

fn helper() { // private to this module
}
```

**Import syntax:**

```hew
import std.net;                    // Import module
import std.net.{Connection};        // Import specific symbol
import std.net.{Connection, connect};  // Import multiple
```

A selective import also binds the final path segment as a module qualifier.
An explicit `self` in the selection names that same qualifier once.
For example, `import std.net.{self, Connection};` binds `net` and `Connection`.
Selecting `self` from a different module binds its own qualifier.

Glob imports are rejected. Import the specific symbols required by the module
instead.

A quoted path (`import "helpers.hew";`) imports a source file named relative to
the importing file. The file is its own module: its `pub` items are bound
unqualified in the importing file, under the same collision rules as a
selective import, and its private items stay private to it. A `fn main` in an
imported file is one of those private items; only the root file's `main` is the
program entry. The file is also reachable as a module named by its file stem
(`helpers.name`).

The path is a string literal: `"..."` with the escapes listed under *Lexical
structure* (§12), or `r"..."` taken as written. `/` separates directories on
every platform, so `import "codecs/huffman.hew";` names the same file on
Linux, macOS and Windows. A `\` in the path is refused with
`E_IMPORT_PATH_SEPARATOR`, whose message gives the `/` spelling.

An aliased quoted import (`import "codecs/huffman.hew" as huffman;`) binds the
file only as the module `huffman`, like `import path as alias;`; none of its
items are bound unqualified. Two files that publish the same name can then be
imported side by side and reached as `huffman.encode` and `rle.encode`.

**Module dot-syntax for standard library:**

When importing a standard library module, the **last segment** of the module path becomes the local alias for the module. All access uses this short name, not the full path:

```hew,no_run
import std.net.http.server as http; // Available as "http", not "std.net.http"
import std.fs; // Available as "fs"
import std.io; // Available as "io"
import std.text.regex; // Available as "regex"

fn main() {
    // Call module functions with dot-syntax: module.function(args)
    match http.listen("127.0.0.1:0") { // Returns Result<Server, NetError>
        .Ok(server) => {
            println(f"HTTP server listening on port {server.port()}");
            server.close(); // Explicitly release the listener on every success path.
        }
        .Err(error) => println(error),
    }
    let content = fs.read("config.toml").expect("config.toml must be readable");
    let exists = fs.exists("output.txt"); // Returns bool
    let line = io.read_line(); // Preferred stdin surface
    let re = regex.new("[a-z]+").expect("valid pattern");
    let matched = re.is_match("example"); // Returns bool
    re.close();
}
```

This provides clean, namespaced access to stdlib functionality. The module name acts as a qualifier, avoiding verbose function names like `hew_http_server_new()`.

| Module             | Example functions                                                                                                                                            |
| ------------------ | ------------------------------------------------------------------------------------------------------------------------------------------------------------ |
| `std.net.http.server` | `http.listen`, `http.listen_with`, server `.incoming()`/`.accept()`/`.port()`, `.stop_accepting()`, `.cancel_connections()`, request accessors and consuming `.respond*()` methods |
| `std.fs`           | `fs.read`, `fs.write`, `fs.append`, `fs.exists`, `fs.delete`, `fs.size`                                                                                     |
| `std.io`           | `io.read_line`, `io.lines`, `io.write`, `io.write_err`, `io.read_all`                                                                                       |
| `std.os`           | `os.args_count`, `os.args`, `os.env`, `os.set_env`, `os.has_env`, `os.cwd`, `os.home_dir`, `os.hostname`, `os.pid`                                          |
| `std.net`          | `net.listen`, `net.connect`, `net.connect_timeout`, `net.parse_endpoint`; `Connection.recv/send/finish/split/close` (§6.4.7)                               |
| `std.text.regex`   | `regex.new`, `regex.is_match`, `regex.find`, `regex.replace`                                                                                                |
| `std.net.mime`     | `mime.from_path`, `mime.from_ext`, `mime.is_text`                                                                                                           |
| `std.process`      | `process.run`, `process.run_argv`, `process.command`, `process.start`                                                                                        |

Predicate functions (`fs.exists`, `path.exists`, `regex.is_match`, `os.has_env`, `mime.is_text`) return `bool`.

**Visibility modifiers:**

Three-tier model — written as a prefix keyword before the item keyword:

| Syntax              | Meaning                                    |
|---------------------|--------------------------------------------|
| `fn foo()`          | Private — visible only within this module  |
| `package fn foo()`  | Package — visible within the same package  |
| `pub fn foo()`      | Public — visible to all modules            |

The same prefix applies to any item kind: `package type`, `package const`, `package actor`, etc.

Inherent methods, including associated functions, follow the visibility of their
own declaration. A bare `fn` is callable inside its declaring module, including
from peer files. `package fn` also admits other modules in the same package.
Mark a method `pub fn` to expose it through a public type to other packages.
A visible associated function can be passed as a callable, as in
`issue(model.Card.make)`. An explicit owner such as `Holder<i64>.make` fixes
the owner type arguments. Method type arguments can be inferred or supplied
separately, as in `Holder<i64>.pair<string>`.
Selecting a private or package method from outside that boundary produces
`E_VISIBILITY_PRIVATE` or `E_VISIBILITY_PACKAGE`. Trait methods keep the
visibility of the trait contract, whether the call goes through a value, a
generic bound or a trait object. When several traits provide the name, those
the calling file cannot see are set aside before the call is ambiguous.

#### 3.5.1 Directory-form modules (peer-file composition)

A module may span multiple files inside a dedicated directory. Which module a
file belongs to depends only on where it sits relative to its **anchor**, a
directory the code carries with it:

- the standard-library root, for a file under `<std root>/std/`;
- otherwise the nearest directory at or above the file holding `hew.toml`,
  if that manifest declares `[package]` (the file's package); a virtual
  workspace manifest is a search boundary, not a package anchor;
- otherwise nothing: the file is **loose**.

The anchor directory's own name is never read. Renaming a checkout, installing
a package from the registry or linking it as a path dependency gives every
file the same module.

A directory `D` strictly below an anchor that contains `D/D.hew` is a
**directory module**. `D/D.hew` is its **entry file**, and every other `.hew`
file at the top level of `D`, except `*_test.hew` test files, is a **peer
file**. The compiler parses the entry and its peers and merges their items
into one module namespace, in deterministic (sorted) order.

```
myapp/
├── hew.toml           ← [package] name = "myapp"
├── main.hew           ← import greeting;
└── greeting/
    ├── greeting.hew         ← entry (dir name == file stem)
    └── greeting_helpers.hew ← peer (merged automatically)
```

`main.hew`:

<!-- Requires the sibling `greeting/` directory module shown below. -->

```hew,ignore
import greeting;

fn main() {
    println(greeting.hello() + " " + greeting.target());
}
```

`greeting/greeting.hew` (entry):

```hew
pub fn hello() -> string {
    "Hello"
}
```

`greeting/greeting_helpers.hew` (peer):

```hew
pub fn target() -> string {
    "from a merged directory module!"
}
```

Because both files are merged into the `greeting` namespace, `greeting.hello()`
and `greeting.target()` are both reachable without any extra re-export
statements.

**Rules:**

- A package's **root module** is the single file `<leaf>.hew` in the package
  directory, where `<leaf>` is the last segment of `[package] name`: package
  `acme.http` has its root module in `http.hew`. Every other top-level file of
  the package is a module of its own (`client.hew` is `acme.http.client`). A
  multi-file module is always a named subdirectory.
- Loose files never form directory modules; their directories are only
  namespaces, so `import meshproto.radio` still finds `meshproto/radio.hew`.
  A multi-file module needs a package (`hew init`).
- The directory is the module's only import spelling. The entry file
  (`import greeting.greeting;`) is refused as `E_ENTRY_FILE_IMPORT`; a user
  package's peer file imported directly is refused as `E_PEER_IMPORT`. Both
  name `greeting` as the fix. A standard-library peer stays importable by file
  (`std.net.http.codec.request`) and loads the whole directory module.
- Sub-directories are not automatically included; they must be imported
  explicitly.
- Peer files are merged in sorted filename order (deterministic across
  platforms).
- A peer file may itself contain `import` statements; those imports are
  resolved recursively.
- Duplicate `pub` names across the entry and its peers are a **compile error**
  that names both files. Each public symbol must have a unique name within the
  merged module.
- Peer files participate in the same module body. Private items remain private
  to the merged module from outside imports, but peer files are not isolated
  from one another.
- A test file `foo_test.hew` compiles with the directory module it sits in, or
  else with `foo.hew` beside it: it sees that module's `pub` items without an
  import. Importing that module by name as well is allowed and adds nothing. An
  import that renames it, or names its file, alone decides which names the test
  binds.
- `hew check`, the language server, `hew test`, `hew build` and migration all
  assign each file to the same module. Checking an entry or a peer checks the
  whole directory module, and checking a package's root module checks it as
  its importers see it.

A working example is at
[`examples/directory_module_demo/`](../../examples/directory_module_demo/README.md).

#### 3.5.2 Module search-path resolution

Every `std.*` module, including the implicit prelude, resolves from one
standard-library root:

1. `HEW_STD` — a direct path to a `std/` directory; Hew uses its parent as the
   root.
2. Otherwise the std shipped with the running `hew` binary, found from the
   binary's own canonical path, first match wins:
   1. `<exe_dir>/../share/hew/std` — FHS packages, Homebrew, the Docker image;
   2. `<exe_dir>/../std` — the release tarball and the Windows zip;
   3. the checkout a development binary was built from, only while the binary
      is still inside that build's output directory.

   When none holds `std/builtins.hew`, compilation stops with a "std not
   found" error naming the directories tried.

A `std/` directory beside the source file, in the working directory or in a
project is never the standard library, so a program cannot replace
`Option`, `Result` or any other std module by sitting next to a lookalike.
`HEW_STD` is the one supported override. `hew.toml` does not configure it.

For stdlib discovery, the recommended workflow is to generate docs for the
stdlib tree itself:

```sh
hew doc std/
```

This produces an index plus per-module pages for the shipped `std/` sources.

#### 3.5.3 Anchors and search roots

A dotted import `a.b.c` written in file `F` is looked for in four places, in
order:

1. `std.*` resolves from the standard-library root only (§3.5.2).
2. A path that starts with the whole dotted name of `F`'s package resolves
   inside the package directory: the bare package name is its root module
   (`<leaf>.hew`), and `acme.http.client` is `client.hew` in package
   `acme.http`. Tests and examples in a package import it this way, whatever
   directory they sit in.
3. Paths relative to `F`'s directory: the flat form `a/b/c.hew`, and the
   directory form `a/b/c/c.hew` when that file roots a module — a directory
   module's entry, or the `c.hew` of a package whose `hew.toml` sits in
   `a/b/c/`. A loose `a/b/c/c.hew` is reached only by its flat spelling
   `a.b.c.c`. A file below its package's root also reaches the package's
   modules by their path from the root: `import wire;` in
   `meshproto/radio.hew` finds the package's `wire.hew`.
4. Dependencies: the packages installed under the project's
   `.hew/packages/`, then the `--pkg-path`, `hew.` and `ecosystem.` roots.

The working directory is never searched, and neither is the
standard-library root for a module outside `std`. When two different files
answer one import, it is refused as ambiguous. Inside a package, an import
that resolves from the standard library, from the package's own name, from the
package root or beside the importing file needs no `[dependencies]` entry;
anything else must be a
declared dependency.

#### 3.5.4 Per-module type namespacing

Types defined in different modules are distinct even if they share a name. A
`Point` defined in `geometry` and a `Point` defined in `graphics` are unrelated
types; the qualified names `geometry.Point` and `graphics.Point` disambiguate
them everywhere — in type annotations, `match` patterns, and aggregate literals.

<!-- `geometry` and `graphics` are illustrative modules outside this standalone fence. -->

```hew,ignore
import geometry;
import graphics;

let gp: geometry.Point = geometry.Point { x: 0.0, y: 0.0 };
let sp: graphics.Point = graphics.Point { x: 0,   y: 0   };
```

**Import aliasing** resolves ambiguity at the module level:

<!-- `geometry` and `graphics` are illustrative modules outside this standalone fence. -->

```hew,ignore
import geometry as geo;
import graphics  as gfx;

let p1: geo.Point = geo.Point { x: 1.0, y: 2.0 };
let p2: gfx.Point = gfx.Point { x: 10, y: 20 };
```

Within a module, all locally-defined types are in scope unqualified. The
compiler rejects ambiguous unqualified references when two imports export the
same name; qualifying with the module (or alias) resolves the conflict.

---

### 3.6 Trait System

Names resolve in lexical scope: a local callable shadows an enclosing actor's
method, which shadows a module function, and module declarations and imports
take precedence over prelude functions.
Protected prelude type and trait declarations cannot be redeclared. Compiler
predicate spellings such as `Clone` and `Send` may name user traits; those
traits impose their declared methods and do not acquire compiler predicate
semantics from their spelling.

For `value.method()`, an inherent method takes precedence. Otherwise exactly
one applicable trait method must be available; multiple candidates are an
ambiguity error. `Trait.method(value, ...)` names the trait and means the same
call restricted to that trait's method, so it also reaches a trait method behind
an inherent one. The value is the method's receiver and follows its mode: a
`var self` method needs a `var` binding and a `consume self` method takes the
value. A call through a generic trait bound or `dyn Trait` uses that
trait's method identity. Structural trait satisfaction selects an inherent
method first, then a unique compatible trait implementation; it must not choose
between multiple witnesses by declaration order. Distinct traits retain their
own method identities and vtable order even when their names or signatures
match.

Traits define shared behaviour that types can implement. Hew has built-in marker traits and supports user-defined traits.

An explicit trait impl must belong to the package defining the trait or the
outer receiver type. An impl for a function type, `()`, `dyn Trait`, or a type that is or holds an `instant` is not supported yet and
is refused with `E_IMPL_RECEIVER`; a named record holding the value can have
one. A local type argument does not
make a foreign receiver local: `Vec<Local>` still belongs to the standard
library. Package identity is the canonical `hew.toml` anchor, independent of
module depth or import aliases; sources without a manifest share the
compilation package. The authenticated standard library is a distinct package.
Explicit replacements of implicit prelude impls retain their existing override
behaviour.

Two impl heads for the same trait must not overlap.
The checker freshens their generic parameters and compares both receiver and
trait arguments by unification. Bounds do not establish disjointness. Thus
`impl<T> Render for Wrapped<T>` conflicts with `impl Render for Wrapped<i64>`,
while `impl Render for Wrapped<i64>` and `impl Render for Wrapped<string>` are
permitted. Trait arguments that differ only in `instant` and `i64` overlap,
because impl selection treats the two as the same type. An impl for `i64` does
not serve an `instant`: a bound that only such an impl could meet is refused
with `E_TRAIT_BOUND`. Hew has no specialization or declaration-order tie
breaker.
An impl's receiver must name a type: `impl<T> Trait for T` and `impl<T> T`
are refused (`E_BLANKET_IMPL`), since a method call selects its impl by the
receiver's type.

**Tuples and fixed arrays.** A trait may be implemented for a tuple type or a
fixed array type, whose element types may be the impl's own parameters. The
arity and the length are part of the head, so `(A, B)`, `(A, B, C)` and
`[T; 2]` are three disjoint receivers. The impl's bounds decide which values
have the trait:

```hew
trait Encode {
    fn encode(self) -> string;
}

impl Encode for i64 {
    fn encode(self) -> string { f"{self}" }
}

impl<A: Encode, B: Encode> Encode for (A, B) {
    fn encode(self) -> string { f"({self.0.encode()} {self.1.encode()})" }
}

fn main() {
    println((1, (2, 3)).encode()); // (1 (2 3))
}
```

No package owns a tuple or an array, whatever its elements. Three rules follow:

- Only the package that defines the trait may implement it for one
  (`E_ORPHAN_IMPL` otherwise). Every program therefore sees the same impls, and
  overlapping heads are found where they are written.
- An inherent `impl` on one is `E_ORPHAN_IMPL`. Methods come from a trait.
- A dot call sees the traits of its own package, of the standard library, and
  those its file imports by name or through their module. A trait private to a
  module adds no methods outside it, and a trait reached only through a
  dependency adds none until it is imported. When two visible traits provide
  the name, the call is `E_AMBIGUOUS_METHOD`; `Trait.method(value)` or a
  generic bound chooses.

**Aliases.** A value declared with a type alias has the target's impls as well
as those written on the alias:

```hew
type Point = (i64, i64);

trait Named {
    fn name(self) -> string;
}

impl Named for (i64, i64) {
    fn name(self) -> string { f"{self.0}, {self.1}" }
}

fn main() {
    let p: Point = (1, 2);
    println(p.name()); // 1, 2
}
```

An impl written on the alias itself answers method calls on values declared with
the alias, ahead of the target's method of the same name. It does not apply to the target type, and it does not satisfy a bound
or a `dyn Trait` conversion, because both see the target. An alias and its target
are one type, so implementing a trait for both is `E_CONFLICTING_IMPL`. Write the
impl on the target unless only the alias should have the methods.

**Trait declaration:**

```hew
trait Renderable {
    fn fmt(self) -> string;
}

trait Sequence {
    type Item;
    fn next(var self) -> Option<Self.Item>;
}

trait Duplicable {
    fn clone(self) -> Self;
}
```

**Trait implementation:**

```hew
trait PointRenderer {
    fn fmt(self) -> string;
}

type Point {
    x: f64;
    y: f64;
}

impl PointRenderer for Point {
    fn fmt(self) -> string {
        f"({self.x}, {self.y})"
    }
}
```

**Built-in marker traits:**

- `Send` - Type can safely cross actor boundaries. Satisfied by:
  - Value types (integers, floats, bool, char)
  - Owned types transferred by move
  - Ordinary data whose parts are all `Send` (§3.3)
  - an actor handle

- `Sync` - Type is safe to share across concurrent actors without synchronisation. Derived structurally from field types; the compiler determines this automatically. A type is `Sync` if all its fields are `Sync`. Value types are always `Sync`; mutable containers (`Vec<T>`, `HashMap<K,V>`) are not.

- `Copy` - Type is copied on assignment rather than moved.
  - Only value types (integers, floats, bool, char)
  - Small fixed-size aggregates

**Comparison and hashing traits (normative):**

`Eq`, `Ord`, `PartialOrd`, and `Hash` are **derived by default**, and a user
`impl` is allowed and is what `==`, the ordering operators, and hashing dispatch
to for that type.

An `Eq` override supplies `eq` with `(self, other: Self) -> bool`, and a `Hash`
override supplies `hash` with `(self) -> i64`. Another signature is refused with
`E_TRAIT_IMPL_SIGNATURE`.

An `Ord` or `PartialOrd` override supplies `lt`, `le`, `gt`, and `ge`, each
with `(self, other: Self) -> bool`. Keeping the four predicates explicit lets a
partial order preserve incomparability instead of defining a non-strict result
by negating the reverse strict comparison.

- Records and enums are `Eq` structurally: field by field, variant by variant,
  with no declaration. Two enum values are equal when they are the same variant
  and their payloads are equal: `.Circle(1.5) == .Circle(1.5)`, while
  `.Circle(1.5) != .Circle(2.0)` and no `Circle` equals a `Rect`.
- Records and enums, `Option` and `Result` included, are `Hash` structurally
  when every field and payload is `Hash`, so they can be `HashMap` keys and
  `HashSet` elements. A record hashes its fields in declaration order. An enum
  hashes its variant's tag first, then that variant's payload fields in order,
  so equal values hash equally and `.Some(1)` and `.Ok(1)` stay distinct keys.
  An enum without payloads hashes by its tag alone, which gives each variant
  its own slot in any table with at least as many slots as variants. A
  recursive (indirect) enum is neither `Eq` nor `Hash`. An explicit `impl Hash`
  on a record or enum replaces the derived hash and must agree with its `Eq`.
- `bytes` is ordinary data and carries `Eq` and `Hash` like `string` (D451):
  both are valid `HashMap` keys on their own, and a record or enum with a
  `bytes` field derives `Eq`/`Hash` over it structurally like any other field.
  A user alias over a primitive (`type Name = string;`) accepts trait `impl`s
  written on the alias, and those impls may still call the primitive's own
  methods.
- `Ord` and `PartialOrd` are derived lexicographically by field order when every
  field is itself ordered. Primitive numeric types (`i8`–`i64`, `u8`–`u64`,
  `f32`, `f64`, `isize`, `usize`, `char`) are ordered. A recursive (indirect)
  enum derives neither; an `impl` orders it, and every value that holds it.
- Writing `impl Eq for T { … }` (likewise `Ord`, `PartialOrd`, `Hash`) is legal
  and **overrides** the derived implementation for `T`. A type with a real
  invariant — a case-insensitive key, a tolerance-based float comparison — states
  its own rule rather than being walled off from the operators. There is no
  `E_DERIVED_TRAIT_IMPL`: an `impl` body for these traits is never refused for
  being an "implementation of a derived trait".
- Derived comparison is structural, so it never observes handle identity; `is`
  is the operator that does (§12.2).

Records, enums, tuples, `Option` and `Result` compare lexicographically when
their members derive ordering. `string` orders by code point and `bool` with
`false` before `true`. A `Vec`, a fixed array, `bytes`, a `HashMap` and a
`HashSet` have no ordering: `<`, `<=`, `>` and `>=` on one are refused at
compile time; compare the elements one by one. Every predicate preserves partial-order
incomparability; in particular, a NaN member makes `<`, `<=`, `>` and `>=`
false at the first field where it is encountered.

**Hooks the runtime calls never suspend (normative).** An implementation of
`Hash`, `Eq`, `Ord`, `PartialOrd`, `Display` or `Clone`, and a codec's
encode or decode hook, is called by the runtime and the standard library at
points the caller does not write: a table lookup, an interpolation, a copy
before a send, a message encode. Such a method may not suspend. An impl whose
body calls an actor, awaits a task, waits on I/O or calls anything inferred
as suspending (§4.0) is refused at the impl, with the suspending call named in
the diagnostic. The same rule holds for the arithmetic traits below.

On WASI a `clone` that the runtime calls runs to its end before anything else
in the program does. A loop in it observes the cancellation of the code that
asked for the copy, but other actors and deadlines wait for it.

**Arithmetic traits (normative, experimental).** `+`, binary `-`, unary `-`,
`*`, `/` and `%` dispatch to the traits `Add`, `Sub`, `Neg`, `Mul`, `Div` and
`Rem`. This surface is experimental (§1.2) until a real numeric package, such
as a decimal or money type, depends on it.

```hew,ignore
trait Add { fn add(self, other: Self) -> Self; }
trait Sub { fn sub(self, other: Self) -> Self; }
trait Neg { fn neg(self) -> Self; }
trait Mul { fn mul(self, other: Self) -> Self; }
trait Div { fn div(self, other: Self) -> Self; }
trait Rem { fn rem(self, other: Self) -> Self; }
trait MulBy<N> { fn mul_by(self, n: N) -> Self; }
trait DivBy<N> { fn div_by(self, n: N) -> Self; }
```

- **Closed set.** These are the only arithmetic operators a user type may give
  a meaning (comparison and indexing dispatch through `Eq`, `PartialOrd`, `Ord`
  and `Index`). Bitwise operators, shifts, `&&`, `||`, `??`, ranges, `is` and
  the wrapping operators stay built in, and no declaration changes an
  operator's precedence (§12.2).
- **Same type in and out.** Each binary trait takes and returns `Self`. The
  one exception is scaling: `impl MulBy<N> for T` gives `x * n` and `n * x`,
  and `impl DivBy<N> for T` gives `x / n`, where `N` is a built-in integer or
  float type and the result is `T`. When scaling by an unsuffixed numeric
  literal in either operand position, the checker prefers the literal's default
  width (`i64` for integers, `f64` for floats) if the receiver implements the
  trait for that width; otherwise, if exactly one applicable `MulBy<N>` or
  `DivBy<N>` implementation matches the literal's integer or float kind, that
  width is selected, and multiple matching widths are refused as ambiguous.
- **Nominal opt-in.** A type gains an operator only through an explicit
  `impl Add for T` (and likewise for the others). A method named `add` with a
  matching signature does not satisfy the trait structurally and never grants
  `+`.
- **Never suspends.** An arithmetic impl follows the hook rule above. It may
  allocate and may fault, as built-in `+` traps on overflow.
- **Compound assignment.** `a += b` evaluates the place `a` once, and may
  update its storage in place when no other copy shares it; the result is the
  value `a + b` would give. The same holds for `-=`, `*=`, `/=` and `%=`.
- **Built-in numbers implement them.** Every built-in integer and float type
  implements `Add`, `Sub`, `Neg` (signed and float types), `Mul`, `Div` and
  `Rem`, so `fn total<T: Add>(xs: Vec<T>, zero: T) -> T` works over `i64`,
  `f64` and a user type alike. `duration` keeps its built-in scaling algebra.
- **Concatenation is unchanged.** `+` on `string` and `bytes` concatenates,
  as a built-in rule rather than through `Add`.

```hew,ignore
type Money { cents: i64; }

impl Add for Money {
    fn add(self, other: Money) -> Money { Money { cents: self.cents + other.cents } }
}

impl MulBy<i64> for Money {
    fn mul_by(self, n: i64) -> Money { Money { cents: self.cents * n } }
}

fn subtotal(price: Money, qty: i64, shipping: Money) -> Money {
    price * qty + shipping
}
```

**The three receivers (normative):**

A method's receiver is written `self`, and the receiver token set is fixed at
one member each:

| Receiver | Meaning | Caller's binding |
| --- | --- | --- |
| `self` | borrows the receiver | stays valid and unchanged |
| `var self` | mutates the receiver in place | must be declared `var` |
| `consume self` | accepts an owned receiver | ordinary values stay usable; affine values move |

```hew
type Point {
    x: f64;
    y: f64;
}

trait Formattable {
    fn fmt(self) -> string;
}

impl Formattable for Point {
    fn fmt(self) -> string {
        f"({self.x}, {self.y})"
    }
}
```

`self` is the receiver's name inside the body; its type is the implementing type
(or `Self` in a trait declaration). There is no `&self` or `&mut self` — Hew has
no references in its surface syntax (§3.4.1) — and there is no implicit receiver
anywhere else in the language.

Only the `self` token declares a receiver. A function in an `impl` block or a
trait whose first parameter is written with a name, even when typed as the
target (`fn same(p: Point, q: Point)`, the trait declaration
`fn zero(value: Self)`), is an **associated function**: it is called through
its type (`Point.same(a, b)`), and a dot call on a value never reaches it
(`a.same(b)` is rejected with the hint "add a `self` receiver"). A trait that
declares an associated function is not object-safe.

**Calling methods:**

```hew
type Point {
    x: f64;
    y: f64;
}

trait Formattable {
    fn fmt(self) -> string;
}

impl Formattable for Point {
    fn fmt(self) -> string {
        f"({self.x}, {self.y})"
    }
}

fn main() {
    let p = Point { x: 1.0, y: 2.0 };
    p.fmt(); // `self` borrows: p is still valid
    p.fmt(); // and may be called again
}
```

A `var self` method needs a `var` binding. `let c = Counter { n: 0 }; c.bump()`
is refused with "requires a mutable binding receiver" and the `let`→`var`
fix-it (§3.2). A `consume self` method accepts an owned value, using the same
acquisition rule as a `consume` parameter (§3.7.2). An ordinary value is copied
when the caller needs it again; an affine value moves, and a later use of its
binding is a use-after-consume diagnostic.

**Affine consumption is per path, and the next iteration is a path (normative).** A
consume ends an affine owner on the path that runs it. Branches that each consume
once are accepted; a use after a join that any reaching path consumed is
refused. A loop body runs again from the state its end and every `continue`
leave, so a value declared outside the loop that the body consumes is refused
with `use of moved value` at the use the next iteration makes. The iteration
that consumes the value must leave the loop (`break` or `return`), or the
value must be re-initialized (`t = ...`) before that use. The rule is the same
for every consuming use: `close`, a `consume` parameter, a `fork` argument,
`await` and a winning `select` task arm (§4.11.1).

```hew
#[resource]
type Ticket {
    id: i64;
}

impl Ticket {
    fn close(consume self) {
        println(f"closed {self.id}");
    }
}

fn main() {
    // Refused: the second iteration closes the ticket the first one closed.
    //     let t = Ticket { id: 1 };
    //     for i in 0..2 {
    //         t.close();
    //     }
    let first = Ticket { id: 1 };
    for i in 0..3 {
        if i == 1 {
            first.close(); // leaves the loop, so no later iteration sees it
            break;
        }
    }
    var current = Ticket { id: 10 };
    for i in 0..2 {
        current.close();
        current = Ticket { id: 11 + i }; // the next iteration owns a new ticket
    }
}
```

A `var self` method that fails leaves the receiver, as last written, in the
caller's binding, field, capture or actor state field, whatever its type; the
place is never left empty. A receiver that is a collection element, as in
`points[0].bump()`, is read out of the collection and written back through the
index when the call returns and when it fails, as last written. If that write
fails, the collection keeps its value from before the call and the original
failure continues.
The method must therefore keep `self` whole wherever it can fail. While a field
of `self` is moved out, a step that can fail is refused with
`E_OWN_RECEIVER_HOLE` at that step: a source call, checked arithmetic, an
index, or releasing a value with a `close`. The compiler decides which steps
can fail where it lowers the failure edge, so a generic method is refused for
each instantiation whose operations can fail, and every non-generic method is
checked whether or not it is called. Call the field's own methods in place,
move it out of an `Option` field with `take()`, or assign a replacement to the
field before anything that can fail.

The consuming receiver is spelled `consume self`, matching a consuming
parameter such as `consume value: T`. Both inherent and trait methods use the
same borrowing, mutable and consuming receiver contracts.

**In actor bodies (bare fields, `self` is the handle):**

An actor's own state is reached by **bare field name** — no prefix, no receiver
parameter — and the actor persists across handler invocations:

```hew
actor Counter {
    var count: i64 = 0;
    receive fn increment() {
        count += 1; // bare field access — actor persists after handler returns
    }
}
```

Inside an actor body, `self` is the **actor handle**: a read-only value of type
`Self` naming the enclosing actor (the actor's own type on the current
native surface). A projection such as `self.count` still names the actor's
state field; bare `count` is the same state access.

- Available in `receive fn` and `fn` methods and in lifecycle hooks
- Sendable: it may be passed as a message argument or stored in a field
- Read-only: assignment to `self` is rejected at check time
- Actor termination uses the stop/stopped contract (§4.10); a completion
  call that waits on its own handler is a wait cycle (§5.7), not a stop
  primitive.

`this` is not a keyword and carries no actor meaning; the handle is `self`
everywhere.

A plain `fn` in an actor body is an **actor method**. It can access the
actor's fields by bare name and can be called by bare name from that actor's
handlers, lifecycle hooks, `init` and sibling methods. From outside the actor,
send a message through a handle. Naming a private method there, for example
`Counter.next()`, gives `E_ACTOR_METHOD_OUTSIDE`.

A callback passed to a call may invoke an actor method when the compiler can
prove that the callback completes on the owning actor's turn. This includes
forwarding the callback to a synchronous consumer. The method and the sibling
methods it calls must preserve actor state and complete without suspension.
A fork, generator, lambda actor or `select` source has its own
execution boundary. Each refuses calls to an enclosing actor method.

A method reads its inputs after evaluation of its arguments. A direct call
that accesses a field already moved out of the actor is refused until the
field is re-initialized.

Inside those bodies the bare name denotes the method even when the module
declares or imports a function of the same spelling. A method is not a value.
A field default runs before the state exists and names module items only.

Fields and methods are both bare names in an actor's bodies, so a method may
not take a field's name. Methods, handlers and hooks declare each name once. A
handler is reached through a handle and a hook is entered by the runtime, so
either may share a field's name.

```hew
actor Counter {
    var count: i64 = 0;
    fn next() -> i64 {
        count + 1
    }
    receive fn increment() {
        count = next();
    }
}
```

**Variable shadowing:**

Hew distinguishes three cases of variable shadowing:

- **Same-scope rebinding** — a **hard error**. Declaring a name that is already bound in the same scope is rejected outright:

  ```hew,ignore
  fn main() {
      let x = 1;
      let x = 2;  // compile error: variable `x` is already defined in this scope
  }
  ```

- **Outer-scope shadowing of an actor field** — a **hard error**. Actor fields must have unambiguous bare names; a parameter, local variable, or loop variable that shadows a field is rejected:

  ```hew,ignore
actor Example {
    var count: i64 = 0;

    receive fn update(count: i64) {
        // compile error: variable `count` shadows a binding in an outer scope
    }
}
  ```

- **Outer-scope shadowing of a local variable** — a **warning**. Reusing a name in a nested block is confusing but not ambiguous. The compiler emits a warning and the programmer is encouraged to choose a more descriptive name or prefix the new binding with `_` to suppress the diagnostic:

  ```hew
  fn main() {
      let x = 1;
      if true {
          let x = 2;  // warning: variable `x` shadows a binding in an outer scope
          println(x);
      }
      println(x);  // still refers to the outer x
  }
  ```

**Shadowing exemptions:** Bindings whose name starts with `_` are silently exempt from all shadowing diagnostics, and so are for-loop induction variables — except over an actor field. A field is in scope under its bare name for the whole actor body, and `self.count` is that same binding spelled through the receiver, so a loop variable that takes the field's name is rejected exactly as a parameter or a local is. Every other name a loop variable may shadow stays exempt.

**Trait bounds on generics:**

```hew,ignore
type Message {
    body: string;
}

actor Receiver {
    receive fn accept(message: Message) {
        println(message.body);
    }
}

actor Broadcaster {
    receive fn broadcast(message: Message, first: Receiver, second: Receiver) {
        let _ = first.accept(message.clone());
        let _ = second.accept(message.clone());
    }
}

fn main() {
    let first = spawn Receiver;
    let second = spawn Receiver;
    let broadcaster = spawn Broadcaster;
    let _ = broadcaster.broadcast(Message { body: "hello" }, first, second);
}
```

**Trait objects (`dyn Trait`):**

`dyn Trait` supports checked instance-method dispatch, associated-type
bindings such as `dyn Iterator<Item = i64>`, and combined bounds such as
`dyn (Gauge + Send + Sync)`. The checker validates dynamic method eligibility
and requires associated types to be bound. See §3.8.2 for ownership and
dispatch rules.

---

### 3.7 Memory Management

Hew uses **per-actor ownership** with RAII-style deterministic destruction. There is **no garbage collector** — no tracing GC, no generational GC, no GC pauses. Memory is managed through ownership, scopes, and reference counting.

#### 3.7.1 Ownership Model

**Principle 1: Actors own their heaps.**
Each actor owns its mutable state. Immutable backing storage may be shared
by reference count without sharing mutation. Terminal cleanup releases owned
resources and state before reclaiming their storage.

**Principle 2: Ownership within actors.**
Within an actor, values follow Hew ownership semantics:

- Each value has exactly one owner
- When the owner goes out of scope, heap memory is freed automatically
- User-defined `impl Drop` is **not supported** — external-resource cleanup
  uses `#[resource]` + `close()` (see §3.7.3 and §3.7.8)

```hew
#[resource]
type Connection {
    fd: i64;
}

impl Connection {
    fn open(host: string) -> Connection {
        Connection { fd: 0 }
    }
    fn close(consume self) {}
}

fn main() {
    let conn = Connection { fd: 0 };
    // ... use conn ...
} // conn.close() runs here automatically (implicit #[resource] drop)
```

**Principle 3: No garbage collection.**
Hew guarantees no GC pauses. Memory reclamation is entirely deterministic:

- Scope exit triggers drops
- Reference count reaching zero triggers drops
- Actor termination frees the actor's heap

#### 3.7.2 Message Passing Semantics

Message calls and mailbox submissions obey §3.4.4. Ordinary data arrives as
an independent logical value; affine resource payloads transfer ownership.
Actor identities still name the same destination. Physical copying, retaining
or moving is the runtime's concern and must preserve these contracts.

**The `Send` trait:**

`Send` is a **marker trait** — it has no methods. A type is `Send` if it is **send-admissible** (can safely cross actor boundaries). The compiler verifies `Send` bounds at compile time.

```hew
trait Send {}  // Marker trait — no methods
```

`Send` is satisfied if one of the following holds (see §3.3):

- The value is a value type (integers, floats, bool, char)
- The value is owned and transferred by move with no remaining aliases
- The value is an actor handle
- The value is a type/enum where all fields/variants satisfy `Send`

`Send` describes whether a boundary is safe; it does not prescribe a copy
strategy. The compiler derives it from the type's fields and capabilities.

**Local value transfer:**

```hew
fn process(data: Vec<u8>) {
    let independent = data;     // ordinary value copy
    println(data.len());       // the borrowed argument is still usable
    println(independent.len());
}
```

A parameter declared `consume` instead accepts ownership. The caller acquires
that owner using ordinary value semantics: a non-affine value is copied when
it is needed again, and may move at its last use. Copy-on-write may share its
storage while preserving independent values. An affine value can only move,
never be implicitly duplicated. This rule applies equally to `consume`
parameters, `consume self` receivers and calls to `fn[once, clone]` values.
A `fn[once]` without a copy operation remains affine.

```hew
fn append(consume values: Vec<string>, text: string) -> Vec<string> {
    var result = values;
    result.push(text);
    result
}

fn forward(values: Vec<string>) -> Vec<string> {
    append(values, "last") // copies the borrowed ordinary value
}

fn main() {
    let original = ["first"];
    let extended = forward(original);
    assert(original == ["first"]);
    assert(extended == ["first", "last"]);
}
```

**`consume` on copyable values (normative).** For an integer, float, `bool`
or `char`, and for any other value that is not affine, `consume` changes
nothing a caller can observe: the callee receives its own value and the
caller's binding stays usable. The mode remains part of the function's type,
so a function taking `consume n: i64` has the callable type
`fn(consume i64) -> R`, which is not a `fn(i64) -> R`. Like any parameter, a
`consume` parameter is immutable; `consume var n: i64` lets the body assign
to it.

```hew
fn doubled(consume n: i64) -> i64 { n * 2 }

fn bumped(consume var n: i64) -> i64 {
    n += 1;
    n
}

fn main() {
    let x = 5;
    println(f"{doubled(x)} {bumped(x)} {x}");
}
// Output:
// 10 6 5
```

**Owning access is declared, never inferred (normative).** The checker never
changes a parameter's contract because of how its body uses it. Only the
physical passing convention of ordinary data is inferred (§3.4.3), and it
changes cost, never what a caller may do with its value. Passing an
affine value reached through a borrowed (non-`consume`) parameter to an owning
callee is `E_OWN_CONSUME_BORROWED`; declare the forwarding parameter `consume`
too. Ordinary values have a copy operation, so borrowed forwarding can acquire
an independent owner without changing the parameter's contract. The same rule
covers record storage, escaping closure and generator captures, and returns.
A callable's `clone` capability supplies its copy operation.

#### 3.7.3 Deterministic Cleanup

User-defined `impl Drop` is **not supported** and is rejected at compile time.
The checker emits a spanned error on any `impl Drop for T` block:

```
error: `impl Drop` is not supported (its `drop` method would not run);
       use `#[resource]` with a `close()` method for deterministic cleanup,
       or rely on automatic field-wise drop
```

Deterministic cleanup is provided by two mechanisms.

**`#[resource]` + `close()`** — for types that own an external resource and
require explicit release (file descriptors, network sockets, child processes,
etc.):

```hew
#[resource]
type FileHandle {
    fd: i32;
}

impl FileHandle {
    fn close(consume self) {
        // release the file descriptor
    }
}
```

The `#[resource]` annotation marks the type as an owned handle. The compiler
calls `close()` at scope exit as the single release path, guaranteeing that the
resource is released exactly once.

**Automatic field-wise drop** — for plain data types, the compiler emits a
release that walks the whole value and frees its heap storage (strings,
`Vec`, `HashMap`, nested types) in **reverse declaration order (LIFO)**. No
annotation or `impl` is needed.

**Cleanup guarantees:**

- `close()` (resource types) or field-wise drop runs exactly once per value
- Cleanup runs at a predictable point (scope exit)
- Drop order: fields are released in reverse declaration order (LIFO) — last declared, first dropped
- Nested types are recursively dropped
- `Rc<T>` payloads are released when the refcount reaches zero; unsupported `Rc<T>` payload types are rejected during checking
- All owned values in an actor are cleaned up when the actor terminates; heap is freed after the last field

#### 3.7.4 Indirect Enums (Recursive Data Types)

Enum types cannot normally reference themselves because inline storage would require infinite size. The `indirect` modifier enables recursive data types by heap-allocating enum values behind a pointer.

```hew
indirect enum Expr {
    Lit(i64);
    Add(Expr, Expr);
    Neg(Expr);
}
```

**Semantics:**

- `indirect` applies to the entire enum declaration (not individual variants)
- All variant payloads are heap-allocated; the enum value itself is a pointer
- Construction and pattern matching syntax are identical to regular enums
- Memory is automatically freed when the value goes out of scope (RAII)
- The compiler generates a drop function that walks the data structure

**Construction** works identically to regular enums:

```hew
indirect enum Expr {
    Lit(i64);
    Add(Expr, Expr);
    Neg(Expr);
}

fn main() {
    let e = Expr.Add(Expr.Lit(1), Expr.Neg(Expr.Lit(2)));
    let _ = e;
}
```

**Pattern matching** works identically to regular enums:

```hew
indirect enum Expr {
    Lit(i64);
    Add(Expr, Expr);
    Neg(Expr);
}

fn eval(e: Expr) -> i64 {
    match e {
        .Lit(n) => n,
        .Add(l, r) => eval(l) + eval(r),
        .Neg(inner) => 0 - eval(inner),
    }
}
```

**Restrictions:**

- `indirect` can only be used with `enum` declarations, not `type` declarations
- Only enums that contain self-referential variants benefit from `indirect`

#### 3.7.5 Reference Counting (Rc and Weak)

**`Rc<T>` — single-actor reference counting:**

- Non-atomic refcount (fast, single-threaded)
- Cannot cross actor boundaries (does not implement `Send`)
- Use for shared ownership within one actor
- `Rc.new(value)` takes ownership of `value`: an affine payload moves, and a
  payload with a copy recipe is retained, so the caller's binding stays valid.
  `.clone()` creates another strong owner
- `.get()` copies the payload and therefore requires `T: Copy`
- `.set(value)` takes ownership of `value` the same way and replaces the entire
  shared payload; every strong alias observes the replacement, and the displaced
  payload is released
- `.downgrade()` creates a `Weak<T>`; `.strong_count()`, `.weak_count()`, and `.is_unique()` inspect the allocation
- Supported payloads include scalars, `string`, `bytes`, `Rc`, `Weak`, tuples,
  arrays, `Option`, `Result`, records, enums, `#[resource]` values, and supported
  owned collections; clone/drop synthesis recursively follows aggregate fields.
  A `#[resource]` payload releases through its own `close`, which the allocation
  installs as its destructor. `#[linear]` payloads are refused: a shared handle
  can outlive every path that would consume one
- `Vec<Rc<T>>`, `Vec<Weak<T>>`, and records, tuples and map values containing
  these handles use semantic field clone/drop operations: ingress retains and
  the composite drop releases, so cloning such an aggregate is balanced. Map and
  set shapes retain their own independent key, value, `Eq`, `Hash`, and ABI
  restrictions
- A copy of a value that holds `Rc` or `Weak` handles, with no authored
  `Clone` on the way, is a holder the counts see. When a body binds such a
  copy, as in `let b = a;`, `a` keeps its own until its scope ends, even if it
  is never read again, so `strong_count()` counts both and `Weak.upgrade()`
  still finds the payload. A last use that hands the value over moves it
  instead: an argument for a `consume` parameter, a value pushed or inserted
  into a collection, a message, a return, a `match` on its enum variant, or
  an assignment back to the same variable as in `x = f(x)`. A tuple, record,
  nested-payload or `let` pattern copies the parts it binds, and the
  variable keeps its value until its scope ends. A value whose copy runs an
  authored `Clone` moves at its last use without running it (§3.7)

```hew
fn main() {
    let data: Rc<string> = Rc.new("shared data".to_upper());
    let alias = data.clone();
    assert(data.strong_count() == 2);
    println(alias.strong_count());
}
```

**`Weak<T>` — non-owning cycle-breaking handle:**

- `rc.downgrade()` is the only constructor; there is no empty `Weak.new()`
- `weak.clone()` creates another weak owner
- `weak.upgrade()` returns exactly `Some(Rc<T>)` while a strong owner exists,
  and exactly `None` after the last strong owner is released
- Rebinding a `Weak<T>` retains it, the way rebinding an `Rc<T>` does; it is
  neither `Send` nor `Sync`
- A weak handle keeps the allocation header alive but does not keep its payload alive

```hew
type Node {
    label: string;
    parent: Option<Weak<Node>>;
}

fn main() {
    let root = Rc.new(Node { label: "root", parent: .None });
    let weak = root.downgrade();
    root.set(Node { label: "child", parent: .Some(weak.clone()) });
}
```

**Field reads through an `Rc`.** `rc.field` is refused: an `Rc<T>` has no
fields of its own, and dereference or borrow access to its payload is not
part of edition 2026 (below). For a `T: Copy` payload, `.get()` copies the
value out and the copy's fields read normally: `rc.get().count`.

**Actor-terminal survivors.** Each actor owns the Rc allocations it creates,
including allocations in ordinary helpers, callbacks and scoped tasks. Explicit
spawn arguments evaluate in the caller; field defaults, `init` and `on(start)`
share one construction owner that transfers to the child on successful spawn.
Failed construction releases that owner's survivors before reporting failure.

After ordinary turns, scoped tasks and state cleanup have finished, actor exit
consumes every surviving allocation through the normal release walker. Every
block in a detached wave is marked dying before any payload is closed. Marking
and release advance in bounded polls through that same walker. Strong
backedge releases then do nothing, weak upgrades return `None`, and each payload
closes exactly once. A close may create new Rc values; subsequent
waves drain them before terminal completion. Cleanup faults are reported through
the ordinary failure path while remaining payloads still close.

Access to a dying Rc payload fails with `Rc payload is being released`, including
explicit clone, downgrade, get, set and count operations. Infallible descriptor
copies during terminal cleanup may carry an internal inert dead handle; it has
no strong owner, cannot resurrect storage, and every authored Rc operation on it
fails before accessing storage. Dropping it is safe. This is not a source-visible
handle mode.

The `StrongRcCycle` warning identifies payload types with strong-only self-reach
and suggests a `Weak<T>` backedge. Weak backedges allow prompt release rather
than retaining a cycle until actor exit. Observe emits `actor.rc_sweep` with the
reclaimed count and counts by payload type. Allocations belonging to another
creator are not reclaimed by this actor's exit. Strong cycles outside an actor
still require weak backedges; Hew does not run a tracing collector.

Observe's memory response also reports live Rc blocks by payload type. These
are allocation counts: a weak-only header remains live until its final weak
owner is released. Counts change only at allocation and final header free.
Orderly shutdown includes it in the existing `HEW_PROF_OUTPUT=flat` report, and pprof
profiles include it as informational comments. A root-owned cycle remains
visible there; it is not reclaimed by an actor's terminal sweep.

`Rc.new_cyclic`, dereference/borrow access to an Rc payload, and cross-actor
transfer are not supported in edition 2026.

Ordinary values use the shared-buffer rule of §3.4.3, within an actor and
across actors alike: a send retains the value's buffers, and a buffer is
detached before any holder writes it. Explicit `Rc` retains its observable
within-actor aliasing contract.

**When to use which:**
| Type | Cross-actor? | Send mechanism | Use case |
|------|--------------|----------------|----------|
| Ordinary data `T` (`string`, `bytes`, `Vec`, `HashMap`, `HashSet`, records and enums of them) | Yes | Shared by retain; detached before either side writes | Receiver gets an independent value; no element is copied on send |
| admitted affine/linear `T` | by its transfer contract | ownership move | the sender cannot reuse the consumed owner |
| `Rc<T>` | No | N/A | Shared within actor only |

#### 3.7.6 Compiler Optimizations (Implementation Details)

The compiler may apply memory optimizations that are **invisible to user
semantics**. Users always see RAII behaviour; optimizations affect only
performance.

- **Copy elision.** When sending messages, the compiler may optimise away
  copies if the sender provably does not use the value after send.
- **Escape analysis.** Values that do not escape their scope may be stack-
  allocated rather than heap-allocated.

These optimisations do not change program behaviour. A correct program
produces identical results with or without them.

#### 3.7.7 Memory Safety Guarantees

| Guarantee         | How Hew ensures it                                             |
| ----------------- | -------------------------------------------------------------- |
| No use-after-free | Ownership + move semantics; compiler rejects use after move    |
| No double-free    | Single ownership; `drop()` runs exactly once                   |
| No data races     | No storage is written while another holder can read it: shared buffers detach before a write, and `Send` admits only sendable parts |
| No GC pauses      | No tracing GC; deterministic refcounting and scope-based drops |
| Finite actor cleanup | RAII and actor-terminal Rc survivor reclamation consume owned payloads once |

Strong cycles retain payloads until actor exit; cycles outside actors still need
`Weak<T>` backedges. Nonterminating authored cleanup remains nonterminating.
There is deliberately no empty `Weak.new()` constructor.

#### 3.7.8 Resource markers (`#[resource]` and `#[linear]`)

Hew provides two type annotations for resources whose lifecycle must be
visible in the type system. Both are single-owner; both interact with the
move-checker so use-after-consume becomes a compile-time error. They
differ in whether dropping the value at scope exit is an implicit,
infallible action.

##### 3.7.8.1 `#[resource]` — single-owner with drop side effect

`#[resource]` marks a type that carries an external resource (file
descriptor, socket, allocator handle, GPU context, libc pointer) and
**must** declare a `close` method in a sibling `impl` block:

```hew
#[resource]
type File {
    fd: i64;
}

impl File {
    fn close(consume self) {} // consuming receiver, unit return, sibling impl
}
```

Semantics:

1. **One consuming close.** A resource declares `fn close(consume self)` in
   an inherent `impl`. The return type is unit; a borrowing receiver or
   fallible return is rejected (§3.7.8.5).
2. **Automatic cleanup.** Scope exit calls close if the owner is still live.
   Normal return, structured cancellation and recoverable fault cleanup use
   the same obligation. Explicit process exit is different (§5.8).
   Implicit cleanup never waits (§1.1): a resource's `close` may not suspend,
   and a `close` body that reaches a suspending call is refused at the
   declaration, naming that call.
3. **Early close.** `resource.close();` consumes the owner. There is no `?`
   on this unit result, and a later use of the resource is a compile error.
4. **Fallible completion is separate.** A resource may expose a `finish`,
   `flush` or `commit` operation returning `Result`. Call it explicitly when
   its outcome matters. Cleanup does not manufacture or silently discard a
   fallible completion result. A type whose cleanup must flush, wait for a
   peer or otherwise suspend is not a `#[resource]`: it is `#[linear]`
   (§3.7.8.2), so the owner closes it explicitly, where the wait is visible.

```hew
#[resource]
type Session {
    label: string;
}

impl Session {
    fn close(consume self) {
        println("closing " + self.label);
    }
}

fn main() {
    let session = Session { label: "example" };
    session.close(); // early release; no second close at scope exit
}
```

For example, a file-like resource may have `finish() -> Result<(), E>` to
report a failed flush and a unit-returning close to release its descriptor.
That is a resource API contract, not a second language cleanup mechanism.

Field-bearing resource declarations may have type parameters. Each concrete
instance uses its specialized consuming `close` and ordinary ownership rules
for its payload. Returning or passing the wrapper to a `consume` parameter transfers
that same cleanup obligation, including across imported modules. After the
close body finishes, its remaining owned fields are released once.

Generic opaque FFI resources are not yet admitted: each concrete instance
needs a release ABI. The compiler reports `ResourceGenericUnsupported` for
that boundary.

```hew
#[resource]
type Wrapper<T> {
    payload: T;
}

impl<T> Wrapper<T> {
    fn close(consume self) {}
}
```

##### 3.7.8.2 `#[linear]` — single-owner with an abandonment action

`#[linear]` marks a record type that **must be consumed** by one of its
declared consuming methods on every normal exit. The type also names one
**abandonment action**: the method that runs when the value is released
without such a call, because a fault, a cancellation or a runtime refusal
ended the code that held it.

```hew
#[linear]
type Transaction {
    id: i64;
}

impl Transaction {
    fn commit(consume self) {
        println(f"commit {self.id}");
    }

    #[on(abandon)]
    fn rollback(consume self) {
        println(f"rollback {self.id}");
    }
}
```

Semantics:

1. **One abandonment action.** A `#[linear]` type marks exactly one inherent
   method `#[on(abandon)] fn name(consume self)`. It takes no other
   parameters or type parameters, returns unit and has no `fails` clause.
   A missing action is `E_LINEAR_MISSING_ABANDON`, a second one
   `E_LINEAR_DUPLICATE_ABANDON` and any other shape `E_ABANDON_SIGNATURE`.
   `#[on(abandon)]` anywhere else (a trait method, a method of a type that is
   not `#[linear]`, an actor member) is `E_ABANDON_NOT_LINEAR`, as is any
   other `#[on(..)]` kind on an impl method. Only a record can be linear: an
   enum or an `#[opaque]` type is `E_LINEAR_NOT_RECORD`. Because abandonment
   runs implicitly on fault or cancellation unwind, an `#[on(abandon)]` body
   may not suspend (§1.1, §3.7.8.5). The action is an ordinary method, so code
   may also call it to consume the value.
2. **`Call` and `Outcome` abandon in the runtime.** The built-in interceptor
   tokens (§2.1.4) declare no action. A fault that releases a live `Call`
   abandons its delivery: the handler does not run, the delivery's owned
   arguments are released by these rules, and the caller's completion call
   reports the actor's crash. A fault that releases a live `Outcome` discards
   the handler's response, and the caller receives the crash instead.
3. **Every implicit release runs the action once.** A trap, a cancelled task,
   a deadline, a losing `select` arm, actor termination, a crashed or
   restarted actor's state, a message that is never delivered (sent to a
   stopped actor, refused by an interceptor, or still queued when its actor
   terminates), a reply to a caller that has gone and an abandoned generator
   each release their live linear values by running the action. A send that
   reports its failure as a value, such as a rejected `mailbox` send, returns
   the payload in that failure instead, for the caller to consume or abandon. Each value is abandoned at most once;
   after the action returns, the value's remaining owned fields are released
   as an ordinary record's are.
4. **Normal exits still consume.** On a normal exit, including `return`,
   `break` and `?`, every live linear value must already be consumed:
   leaving one live is `E_MUST_CONSUME` (`MustConsumeAtScopeExit`). The
   action is never a silent substitute for a consuming call. A
   consuming method, the abandonment action and a resource's `close` each
   consume every linear field of their receiver before they return, by a
   consuming call, by destructuring, or with `abandon(self.field)`; a field
   left live is `E_MUST_CONSUME` naming the field, the type (as
   instantiated, for a generic type) and the method. A generic type is
   checked per instantiation, so an action that ignores a `T` field is
   accepted while every `T` is non-linear. A `#[resource]` with a linear
   field must author its `close`.
5. **A consuming method finishes its receiver.** Inside a method that takes
   `consume self` of its own linear type, an inherent method or a trait
   impl's, the receiver is already being consumed. A trait default is written
   for any type, so for a linear one it must itself consume `self`, as by a
   call of a required `consume self` method; a program that calls one that
   does not is refused with `E_MUST_CONSUME`. While the method's own frame
   holds the receiver itself, in `self` or another local it was moved to, a
   fault or cancellation inside the method, the abandonment action included,
   releases the receiver's fields without abandoning it a second time.
   `abandon(self)` in an ordinary consuming method runs the action, as it
   does anywhere else. The abandonment action may borrow, rebind or
   destructure `self` but may not move it whole, into a call, another value,
   another consuming method or `abandon`: that is `E_ABANDON_MOVES_SELF`,
   since the moved receiver would be abandoned again by the action it is
   running. Fields destructured from the receiver are ordinary values.
   A receiver the method passes on, as an argument (`finalize(self)`,
   `v.push(self)`) or a return value, or stores in any other value (a tuple,
   an `Option` or other variant, a record, a closure or a vector), is an
   ordinary linear value from that point: if a fault then releases it, in the
   method or in a callee, its abandonment action runs. A binding that may
   hold either the receiver or another linear value where it may be released
   implicitly is refused with `E_RECEIVER_AMBIGUOUS`, since one release
   cannot both spare the one and abandon the other. Other live linear values
   in the method are abandoned as usual.
6. **Aggregates release their members.** A `Vec`, `Option`, enum payload,
   tuple, record field or `move` closure capture that holds a linear value
   releases it by these rules when the container is implicitly released.
   Normal exits treat the container as linear: it must be consumed, taken
   apart, or passed to `abandon`. A container operation that would release a
   linear element on a normal path is refused with `E_OWN_ELEMENT_RELEASE`:
   assigning a `Vec` or fixed-array element, `Vec.clear()`,
   `HashMap.clear()`, and `HashMap.insert`, `m[k] = v` or a map literal
   whose value type is linear. `pop`, `remove` and `swap` hand the elements
   back instead, and `HashMap.replace(key, value)` stores a value and returns
   the one it displaces as an `Option`. A linear type is never a `HashMap` key
   or `HashSet` element, since an equal key would be released: the type is
   refused where it is written, and a generic instantiation that stores one
   is refused with `E_OWN_ELEMENT_RELEASE`. A linear value never becomes a
   trait object, whose drop would release it: erasing one into `dyn Trait`
   at a binding, argument, return, collection element, or an error raised
   into `fails dyn Error`, is refused with `E_OWN_LINEAR_ERASURE`, in each
   generic instantiation too. A `Stream` of linear elements is itself linear; a `for` loop
   that reads it to its end consumes it, and an early exit from that loop
   leaves it to be consumed. The same holds for `for item in v.into_iter()`
   over a `Vec` of linear elements: the cursor is settled when it reports its
   end, and `break`, `return` or `?` out of the loop is refused while it may
   still hold elements. A user-written iterator's `None` proves nothing about
   what it still holds, so a `for` loop over a linear one is refused; drive
   it with `next` and consume it after the loop. A `for` loop over a type
   parameter is judged per instantiation by the same rules, and a refusal in
   a library body is reported at the program's call that instantiated it.
   A generator whose frame can
   hold a linear value is linear as well: a parameter or capture, a local
   still live at a `yield`, the cursor of a loop around a `yield`, or an
   operand evaluated before a `yield` nested inside a larger expression. A
   `for` loop that runs it to its end consumes it, and `abandon` consumes it
   explicitly; dropping it unfinished is `E_MUST_CONSUME`, and destroying it
   on a fault or cancellation abandons what its frame holds. Neither it nor a
   closure that captures a linear value becomes a plain `Generator<Y, R>` or
   function type, which would release it (`E_OWN_LINEAR_ERASURE`). A task
   with a linear result is linear as well: awaiting it or passing it to
   `abandon` consumes it. Assigning an actor state field releases what it
   holds, so a field whose type is linear may be assigned only where it was
   taken on every path, by a `match` or `if let` that moves its payload out
   or by moving the field itself; otherwise the assignment is
   `E_MUST_CONSUME`. A `match` that takes
   a linear payload in one arm consumes the scrutinee in every arm whose
   variant holds no linear payload, such as `None` or the implicit `else` of
   an `if let`, since nothing is left to consume.
7. **`abandon(value)` releases now.** The prelude function
   `abandon<T>(consume value: T)` consumes any owned value and releases it
   immediately: linear values inside it run their action and resources close.
   It is the explicit way to discard a linear value on a normal path, such as
   the payload a failed send hands back:

   ```hew,ignore
   match mailbox(ledger, on_full: .Reject).apply(txn) {
       .Ok(_) => {}
       .Err(failure) => abandon(failure), // runs `rollback` on the returned txn
   }
   ```

8. **A failing action is a cleanup fault.** A trap inside the action behaves
   like a trap inside a resource's `close` (§3.7.8.4): it is reported as a
   secondary failure when a primary one is already unwinding, the value's
   remaining fields are still released, and release of the other owners
   continues.
9. **`fork` may take a linear value.** `fork f(value)` moves the value into
   the task. The task's body owns its consumption; if the task is cancelled
   or traps first, the value is abandoned there.

Field-bearing linear declarations may have type parameters. Their consuming
methods and abandonment action specialize for the concrete receiver.

A correct use (illustrative — `Database` and `Transaction` are hypothetical
types showing the `#[linear]` pattern):

```hew,ignore
fn transfer(db: Database, from: AccountId, to: AccountId, amount: Money)
    fails DbError
{
    let tx = db.begin_transaction()?;
    // If either step traps, `tx` is rolled back by its abandonment action.
    tx.debit(from, amount);
    tx.credit(to, amount);
    tx.commit()?                // tx is consumed here.
}
```

The compile error for forgetting to consume (illustrative):

```hew,ignore
fn forgot_to_commit(db: Database) fails DbError {
    let tx = db.begin_transaction()?;
    tx.debit(account, money)?;
    // ERROR: `tx` of type Transaction (#[linear]) is not consumed at scope exit.
}
```

##### 3.7.8.3 Choosing between `#[resource]` and `#[linear]`

| Question                                                          | Pick           |
| ----------------------------------------------------------------- | -------------- |
| Can a unit-returning close release the resource at scope exit? | `#[resource]` |
| Must the caller surface the cleanup result, every time?            | `#[linear]`   |
| Are there multiple distinct ways to consume (commit / rollback / ...)? | `#[linear]`   |
| Is there one automatic release obligation?                         | `#[resource]` |

File descriptors, sockets, allocator handles, regex compiled patterns,
HTTP server/request handles — `#[resource]`. Database transactions,
capability tokens, response-body finish protocols where the success path
must be acknowledged, GPU command buffers — `#[linear]`.

##### 3.7.8.4 Interaction with cancellation and supervision

Structured cleanup ends users of a resource before releasing it. Normal scope
exit waits for children; fault and cancellation paths cancel and drain them
before releasing parent-owned state. A resource transferred to a child is
released by that child, including when cancellation prevents an explicit close.

Graceful actor termination runs its stop hook before releasing live state
fields. A fault may bypass the stop hook, but does not turn resource ownership
into a second close obligation. Field and local cleanup follow the same
exactly-once rules as ordinary execution.

A linear value requires an explicit consuming operation on every normal exit.
Cancellation, faults and runtime refusal release it through its abandonment
action instead (§3.7.8.2), in the same order and with the same exactly-once
rule as a resource's `close`, including when it was transferred into
cancellable work. `#[resource]` supplies automatic release on every exit when
that is the intended lifetime contract.

Deferred cleanup is block-scoped and LIFO, including each loop iteration. A
deferred action cannot escape with `return` or `?` or suspend. It may inspect a
fallible operation locally, but a result that must reach the caller belongs in
an explicit completion operation before cleanup. A secondary cleanup fault
must not replace the primary fault. A cancellation or an expired deadline of its
function does not cut a deferred action short or refuse what it submits to an
actor.

A deferred action runs at every exit of its scope, a failure included. When
a step that can fail runs while a value is moved out, after the move and
before the body assigns it again, its failure would run the action on the
empty value, so a deferred action that reads the value is refused at that
step. A move followed straight away by its refill, with nothing between
them that can fail, keeps the action valid. A deferred action that assigns
the value restores it whether the exit came before or after the move: it
fills a moved place and replaces a live one. Deferred
actions run in LIFO order, each from the state the previous one left. A
`var self` method's deferred actions run before its receiver returns to the
caller, on return and when the method fails, so the caller sees what they
write.

A value must be settled wherever a later step uses it: full on every path
that reaches the step, or empty on every path. A deferred action that can
fail after moving a local, an actor state field or a field of a `var self`
receiver, and before refilling it, leaves the value full on the paths that
completed and empty on the path that failed, so a later action that uses it
is refused, a read through one of the actor's own methods included. A
`scope ... handle` that recovers a failure that struck while the value was
moved out leaves it unsettled the same way for the code after the scope.
A call to one of the actor's own methods counts as that failure when the
method, or one it calls, can fail with the field moved out.
Preparing the refill value before the move keeps each step between the move
and the refill from failing. Assigning an unsettled value refills it on
every path.

`defer err { body }` shares that LIFO stack but runs only when its scope exits
through a declared `fails` edge, a fault or cancellation. Ordinary returned
`Result.Err` and `Option.None` values do not trigger it. Neither normal scope
completion nor an ordinary `return`, `break` or `continue` triggers it. It binds
no error. A fault raised by another deferred action activates remaining
failure-only actions while preserving the primary fault.

Once a resource's `close` starts, cancellation does not abandon its release
obligation. Explicit and automatic close use the same protected cleanup
ancestry. A close never suspends, so it finishes without yielding to other
work; a failure in the close still follows ordinary cleanup rules. The
explicit consuming methods of a `#[linear]` type may suspend, because the
owner calls them where it can wait; its `#[on(abandon)]` action, which runs
implicitly, may not.

A `close` that fails on a cancellation edge is not discarded. Cancellation
marks a frame's fault rather than being a failure of its own, so the first real
failure raised while unwinding a cancelled frame becomes that frame's outcome
and the cancellation marker is dropped. A program cancelled partway through a
release therefore reports the failing `close`.

Explicit `exit(code)` and process abort are not graceful cleanup paths. They
do not promise deferred actions, consuming methods or actor stop hooks (§5.8).

##### 3.7.8.5 `#[resource]` close discipline

The resource close contract has five requirements:

1. **Inherent-impl-only `close` body.** The body of `close` on a
   `#[resource]` type must be declared in a sibling inherent `impl`
   block:

   ```hew
#[resource]
type Conn {
    fd: i64;
}

impl Conn {
    fn close(consume self) { /* release fd */
    }
}
   ```

   Methods belong in `impl` blocks. Declaring `close` inside the type body
   is a parse error that directs the programmer to `impl Conn { ... }`.

2. **Unit return required.** The inherent-impl `close` body must return
   unit. A `close` declared to return `Result<(), E>` (or any non-unit
   type) is rejected at HIR with `ResourceCloseMustReturnUnit`. The
   implicit drop contract dispatches `close` on every scope-exit path
   including `Trap` and `Cancel`; propagating a value off those edges has
   no defined semantics. Report fallible completion separately before cleanup;
   a deferred body cannot propagate with `?`.

3. **Consuming receiver.** `close` on a `#[resource]` or `#[opaque]` type
   declares `consume self`. This ends its ownership exactly once; a borrowing
   `close(self)` is not the cleanup contract.

4. **`close` is the inherent cleanup only.** On a `#[resource]`, `#[opaque]`
   or `#[linear]` type, a method named `close` is the type's inherent cleanup
   and nothing else. A trait impl for such a type that supplies a method named
   `close` is refused, so a call `value.close()` always means the one cleanup
   the type declared, never a trait method that happens to share its name.

5. **Never suspends.** The compiler calls `close` implicitly at scope exit,
   and implicit cleanup never waits (§3.7.8.1). A `close` body that reaches a
   suspending call is refused.

A `#[resource]` declaration with no inherent-impl `close` is rejected at
HIR with `ResourceMissingClose` — the implicit drop contract has no method
to dispatch.

Ownership SIR records the release obligation and cleanup edges. Physical MIR
and codegen realize that checked contract. A consuming close body releases any
members it has not transferred; its caller must not release those members again.

**Release is a fallible edge (normative).** `close` returns unit, but it can
fail: a panic or an unrecovered fault inside a `close` body is a failure of the
release, not of the value's owner. A release that fails fills the frame's fault
slot and the frame goes on releasing every remaining owner in the order below;
the fault leaves the frame only once it owns nothing further. On a normal exit
the first failing `close` is the frame's fault and terminates it, and a later
`close` failure in the same frame is reported as a `hew: secondary failure:`
line without replacing it. Under a frame that is already faulting, every
`close` failure is a secondary line and the primary is untouched. Supervision
rules on the resulting trap code exactly as it does for any other crash
(§9.2).

**Release order (normative).** Within one frame, owners are released in this
order:

1. deferred actions, innermost block first and LIFO within a block, before
   that scope's owned releases;
2. locals, innermost scope first and in reverse binding order within a scope;
3. a collection's elements in index order, then the collection's own storage;
4. a record's or an enum payload's fields in reverse declaration order.

The last strong owner of an `Rc` releases its payload in that owner's place in
this order. Everything a `close` body drops is released before that body
goes on. Because this order is observable, releasing values nested in one another
may use stack for each level whose release runs a `close`. Vectors, maps, sets,
`indirect enum` nodes, `Rc` payloads, `dyn` values and closures that run none
may nest to any depth.

A temporary that a statement creates without naming it, such as the value
of `issue(1)` in `let n = issue(1).id;`, ends with that statement in every
block and function body: it is released before the next statement runs. Only
the value the statement binds, assigns or returns survives it. A temporary
that a block's result expression creates, as in `scope { issue(1).id }`,
ends with the block: it is released after the block's locals and before the
statement that used the block moves on. A temporary that a binding still
borrows, such as the vector in `let first = tickets()[0];`, ends with the
binding's block instead.

Temporaries end in reverse order of creation. A call, an f-string piece or a
collection literal does not end its temporaries early: in
`let s = sum(issue(3).id, 0) + issue(4).id;` the value of `issue(4)` is
released before the value of `issue(3)`, and in
`let v = [issue(3).id, issue(4).id];` `issue(4)` is released before
`issue(3)`. The condition of an `if` or a
`while` and a `match` guard end their temporaries before the branch they
choose, on each evaluation. A temporary created on one side of `&&`, `||`, a conditional
expression or a `match` arm ends where the paths meet.

An actor's terminal sequence is §9 item 9. This order is observable, because a
`close` body may run user code, and a failing `close` does not stop the
releases behind it.

Replacing, removing or clearing owned contents follows the same rule. This
includes `Rc.set`, collection insertion and removal, indexed assignment, and
discarding an incoming duplicate during set insertion. A `close` that fails
inside the operation fills the caller's fault record, and the frame goes on
releasing what it still owns. A hash or equality callback failure remains
primary over subsequent cleanup failures.

---

### 3.8 Generics and Monomorphization

Hew uses **monomorphization** as its primary strategy for generics, generating specialized code for each type instantiation (like Rust). This ensures zero runtime overhead for generic code while enabling compile-time verification of `Send` constraints.

#### 3.8.1 Monomorphization Strategy

Generic functions and types are compiled to specialized versions at each call site:

```hew
fn max<T: Ord>(a: T, b: T) -> T {
    if a > b { a } else { b }
}

fn main() {
    // Each call generates distinct machine code:
    max(42, 17);           // max$i64
    max("hello", "world"); // max$string
    max(true, false);      // max$bool
}
```

**Benefits:**

- Zero runtime overhead (no vtable dispatch)
- Full inlining and optimization per instantiation
- Compile-time verification of trait bounds

**Trade-offs:**

- Increased binary size (N instantiations → N copies)
- Longer compile times for heavily generic code

**Generic collection elements.** In an unbounded generic `Vec<T>` body,
`for element in values` and `values[index]` borrow each element at every
instantiation. The body cannot move such a loan out, mutate its owner while
the loan is live, or assume an implicit clone merely because one particular
instantiation is copyable. An operation that copies the whole collection, such
as `values.clone()`, `values.filter(...)` or `map.keys()`, needs an element copy
at each instantiation; one whose element or key type has none is rejected at the
call that supplies the type.

Ownership is obtained through `into_iter()` or an explicit `clone` under
`T: Clone`. `into_iter()` acquires an owned vector using ordinary value
semantics: a copyable vector stays usable when needed again, while a vector
of affine elements moves. The iterator owns its remaining elements, including
cleanup on early termination. `VecIter` takes ownership of the vector's live
range in O(1) time without an additional element buffer. Either end advances
in O(1) time. While the cursor is the only holder, either end moves the item
without cloning it. While another holder is alive, the yielded item is a copy,
and an authored `Clone` runs once for each item yielded, when it is yielded.
Copying a source or cursor retains its buffer and copies no element (§3.4.3).
Taking an end element changes only the cursor's header; writing shared storage
detaches it as needed.
Untaken elements are released in their original index order. A `Clone` bound
also permits copying element reads (§2.1.1).

A copy-requiring operation on a value of a type parameter - `clone()`, `m[k]`,
`get`, `append`, a range slice, an array repeat or a spread - is refused where it is
written when that parameter carries no `Clone` bound (`E_ELEMENT_NO_COPY`).
A generator needs an independent copy to capture a borrowed value. Each
demanded instance whose borrowed capture cannot be copied is refused at the
capture (`E_OWN_CONSUME_BORROWED`).

Borrowed `get` returns an optional loan. Let-bound reads keep the source
borrowed until their last permitted use. Loan ending is conservative across
branches and loops; mutation or draining is refused when the compiler cannot
prove the loan has ended. HashMap `get` similarly borrows clone-free values;
`remove` transfers a value out.

Plain iteration over a concrete copyable `Vec`, `HashMap`, or `HashSet` reads a
point-in-time logical snapshot. Mutating the source collection during the loop
is permitted, but copy-on-write detaches that mutation: replacement, element
assignment, insertion, removal, `push`, and `clear` do not change the active
cursor. This snapshot contract is distinct from the clone-free generic path
above, whose element loans keep their source borrowed.

#### 3.8.2 Type-Erased Dispatch with `dyn Trait`

Trait-object dispatch supports single-trait `dyn Trait` and combined bounds
`dyn (Trait1 + Trait2)`. A concrete value whose type implements the required
trait(s) can be passed to a `dyn` parameter, where calls to the trait's
instance methods dispatch through the runtime vtable. See
[`examples/types_and_traits.hew`](../../examples/types_and_traits.hew) for a
runnable example.

Through a trait object a method may wait only when the trait declares it
`fn[suspends]` (§4.0). An implementation that does not wait fills either kind
of slot; one that waits cannot fill a slot the trait declares non-waiting,
even though the same implementation may wait when it is called directly or
through a generic bound. Mutable receiver handback remains intact on success,
failure and cancellation.

Associated types are specified at the object boundary, for example
`dyn Index<string, Output = i64>`. Combined bounds use parentheses:
`dyn (Alpha + Beta + Scaled)`. Dispatch includes inherited methods and shares
their canonical trait slots across a diamond of supertraits. Dynamic methods
must have an instance receiver and cannot introduce their own type parameters
or return an unconstrained `Self`. Higher-ranked trait bounds are outside
this supported surface.

`dyn Trait` works as a function parameter and as a `Vec` element. A
`Vec<dyn Trait>` type-checks, accepts `push` of any concrete implementor
(including a heterogeneous mix), and dispatches through the runtime vtable
when the elements are drained with `into_iter()`. Because a plain trait object
has no clone path, it cannot use a copying `iter()` snapshot. Borrowed reads and
plain iteration follow the clone-free element contract (§3.8.1); `into_iter()`
provides owning extraction. An enum of concrete variants, such as
`enum Shape { Circle(Circle); Square(Square); }`, is an alternative when the
program needs an exhaustive set of concrete cases.

**Owned and shared trait objects (normative).** Plain `dyn Trait` is an owned
box: it has one owner, assigning or passing it transfers that owner, and it
is never copied implicitly. Any implementor can be boxed this way, including
generators, tasks and once-callables that have no copy. `dyn (Trait + Clone)`
is the shared form: copies of it share one reference-counted value, reads
borrow that value without copying it, and a write through one copy first
gives that copy its own value through the implementor's `Clone`, exactly as
other copy-on-write values behave. An explicit `.clone()` is not a sharing
copy: it runs the implementor's `Clone` at the call and gives the result a
value of its own. §3.4.3 states where a held value's `Clone` runs. Only an implementor that is `Clone` can become a
`dyn (Trait + Clone)`.

```hew,ignore
fn render_all(shapes: Vec<dyn (Shape + Clone)>) {
    let snapshot = shapes;         // shares the values; nothing is cloned
    for shape in snapshot.iter() { println(shape.describe()); }
}
```

Trait satisfaction is structural, with one exception: the arithmetic traits
(§3.6) are satisfied only by an explicit `impl`. Otherwise a type satisfies a
trait when it declares every method the trait declares, with the trait's
signature and receiver (`self`, `var self` or `consume self`), whether those
declarations come from an `impl Trait for T` block or from an inherent
`impl T` block. A default is inherited only through `impl Trait for T`, so a
type that declares only the required methods does not satisfy the trait. An
actor's `receive fn` is a message handler, and the runtime supplies a built-in
method such as `Vec.len`, so neither satisfies a trait method. A
`dyn Trait` slot names the declaration that satisfies it,
so an inherent method fills the slot exactly as an `impl Trait for T` method
does. A trait with no required method of its own - a marker trait, or one
whose methods all carry defaults - is not satisfied structurally and still
needs an explicit `impl Trait for T` block.

Trait arguments compose through inherited bounds. For `trait Child<U>:
Parent<U>`, a `Child<i64>` bound provides `Parent<i64>`. Inherited method
signatures use those arguments for structural satisfaction, generic calls
and dynamic dispatch.

A default method may use what its trait declares of an abstract type: the
bounds on the trait's own parameters (`trait Holder<K: Clone>`), on an
associated type (`type Item: Display`) and on `Self` through supertraits. An
impl whose trait arguments do not meet the parameter bounds is refused.
Equality needs no declared bound in a default, as in any generic body: each
impl that inherits a default using `==` or `!=` on an abstract type must supply
a type with `Eq`, and is refused otherwise.

A `where` clause on a trait method can ask more of `Self`, of an associated type
or of the trait's own parameters
(`fn less(self, other: Self) -> bool where Self: PartialOrd`). The clause holds
of every receiver the method is called on and of every type coerced to a `dyn` of
the trait, whether the impl inherits the trait's body or writes its own. An
impl's body is checked without the clause, so it can rely only on what the
impl's own bounds give it. A call through a type parameter, or from another default, needs the
bound where the call is written: `fn f<T: Compare + PartialOrd>(a: T, b: T)` may
call `a.less(b)`, and `fn f<T: Compare>(a: T, b: T)` may not. A type that does
not satisfy the clause still implements the trait's other methods.

An impl's bounds on its own parameters hold in every body it encloses, trait
defaults it inherits included, so `impl<T: Display> Show for Wrap<T>` renders
`self` through `impl<T: Display> Display for Wrap<T>`. A type with its own impl
of a trait satisfies the trait only through that impl, never through an impl of
a subtrait: with `trait Shown: Display` and `impl<T> Shown for Wrap<T>`,
`Wrap<T>` is `Display` only where `impl<T: Display> Display for Wrap<T>`
applies. A type is a `Shown` only where each supertrait impl of its own applies
too: passing `Wrap<Plain>` to `fn g<U: Shown>`, coercing it to `dyn Shown`, or
calling a `Shown` default on it, whose body assumes `Self: Display`, is refused
(`E_TRAIT_BOUND`). A generic caller that does so with `Wrap<T>` is checked at
each of its instances, and `Wrap<i64>` is accepted. A concrete `Wrap<Plain>`
does not meet an impl condition `U: Shown`, so `Holder<Wrap<Plain>>` is not
`Display` under `impl<U: Shown> Display for Holder<U>`.

Supertraits form no cycle. A trait that is its own supertrait, directly as in
`trait A: A` or through others as in `trait A: B` with `trait B: A`, is
refused (`E_SUPERTRAIT_CYCLE`). Each group of traits that reach one another
is reported once, at its earliest-declared member, and the error names a
cycle through that member in order (`A → B → A`). Trait arguments do not break a cycle:
`trait A<T>: B<T>` with `trait B<T>: A<T>` is refused the same way.

#### 3.8.3 Trait Bounds

**Inline bounds:**

```hew,ignore
type Message {
    body: string;
}

actor Receiver {
    receive fn accept(message: Message) {
        println(message.body);
    }
}

actor Broadcaster {
    receive fn broadcast(message: Message, first: Receiver, second: Receiver) {
        let _ = first.accept(message.clone());
        let _ = second.accept(message.clone());
    }
}

fn main() {
    let first = spawn Receiver;
    let second = spawn Receiver;
    let broadcaster = spawn Broadcaster;
    let _ = broadcaster.broadcast(Message { body: "hello" }, first, second);
}
```

**Where clauses for complex bounds:**

```hew
fn merge<K, V>(a: HashMap<K, V>, b: HashMap<K, V>) -> HashMap<K, V>
where
    K: Hash + Eq + Send,
    V: Clone + Send,
{
    var result = a;
    for k in b.keys() {
        result.insert(k, b.get(k).expect("key from keys() is present"));
    }
    result
}
```

**Associated type bounds:**

An associated-type bound in a `where` clause constrains the projected type:

```hew
fn first_label<I: Iterator>(var items: I) -> string
where I.Item: Display {
    match items.next() {
        .Some(item) => item.fmt(),
        .None => "empty",
    }
}
```

The bound participates in method resolution within the generic body and is
checked against the actual associated type at each call. It remains attached
to the declaring type parameter across imports and specialization. Equality
bindings such as `I: Iterator<Item = T>` compose with projection bounds: in
that case `where I.Item: Display` requires `T: Display`. In a bound's argument
list the type arguments come first and the `Name = Type` bindings after them:
`Convert<Text, Output = i64>` is accepted and `Convert<Output = i64, Text>` is
an error.

#### 3.8.4 Associated Types in Traits

Traits can declare associated types that implementors must specify:

```hew
trait Sequence {
    type Item;
    fn next(var self) -> Option<Self.Item>;
}

type RangeIter {
    current: i32;
    end: i32;
}

impl Sequence for RangeIter {
    type Item = i32;

    fn next(var self) -> Option<i32> {
        if self.current < self.end {
            let value = self.current;
            self.current = self.current + 1;
            .Some(value)
        } else {
            .None
        }
    }
}
```

Traits with associated types do not participate in structural trait satisfaction checks (the "E1 guard"). A type can only satisfy a trait with associated types through an explicit `impl` block that provides each required associated type. Equality bindings (`where T: Iterator<Item = i64>`) and projection bounds (`where T.Item: Display`) are supported.

#### 3.8.5 Send Specialization for Actors

The `Send` marker trait has special rules for generic types:

**Automatic derivation:**

```hew
// Compiler derives: Point is Send + Copy (all fields are)
type Point {
    x: f64;
    y: f64;
}

// Compiler derives: Container<T> is Send if T is Send
type Container<T> {
    value: T;
}

// MutableContainer has a mutable binding semantics determined by usage
type MutableContainer<T> {
    value: T;
}
```

**Conditional implementations:**

`Vec<T>` is `Send` when `T` is `Send`.
These implementations belong to the standard library; application code cannot
redeclare an implementation of a foreign trait for a foreign type.

Internal atomic reference counts do not introduce another source type or relax
the checked `Send` rule.

**Actor boundary enforcement:**

```hew,ignore
// Error: T might not be Send
fn forward_unsafe<T>(message: T, target: Handler<T>) {
    let _ = target.process(message);    // Compile error: T not bounded by Send
}

// Correct: T is bounded by Send
fn forward<T: Send>(message: T, target: Handler<T>) {
    let _ = target.process(message);    // OK: T: Send verified at instantiation
}
```

#### 3.8.6 Type Inference

Hew employs **bidirectional type inference** to minimize explicit type annotations while maintaining compile-time type safety. Types flow from calling contexts into lambda expressions, making generic code elegant and natural to write.

**Core principle**: Hew remains **strongly typed** — all types are known at compile time. Inference simply reduces the annotation burden without sacrificing safety.

**Bidirectional inference strategy:**

- **Context flows inward**: Function signatures and explicit annotations provide typing context
- **Lambda parameters infer from context**: When a lambda appears where a specific function type is expected, parameter types are inferred
- **Explicit annotations when ambiguous**: If types cannot be inferred, the compiler requires explicit annotations

Write `-> _` to infer a function’s result from its body. A generic result can
refer to the function’s own type parameters. Each call substitutes its own
argument types, including calls written before the declaration. If the body
returns an open numeric literal, callers can constrain its type. A non-generic
function has one result type shared by every caller.

```hew
fn first<T>(left: T, right: T) -> _ { left }
fn countdown(n: i64) -> _ {
    if n == 0 { "done" } else { countdown(n - 1) }
}
```

Recursive and mutually recursive functions can infer their results when
their bodies determine a type. When every path calls back into the same
cycle, write an explicit result on one function. An unconstrained value
such as `Option.None` also needs a result type such as `Option<string>`.

**Lambda inference examples:**

```hew
fn apply(f: fn(i64, i64) -> i64, a: i64, b: i64) -> i64 { f(a, b) }

fn main() {
    // Closure parameters infer i64 from apply's signature
    let sum = apply(|x, y| x + y, 3, 4);      // x: i64, y: i64 inferred
    let product = apply(|x, y| x * y, 3, 4);  // types flow from apply's signature

    // Method chaining with inference
    let numbers: Vec<i64> = [-2, -1, 1, 2, 3];
    let total = numbers
        .filter(|x| x > 0)              // x: i64 inferred from Vec<i64>
        .map(|x| x * 2)                 // x: i64, result: i64
        .reduce(|a, b| a + b, 0);       // a: i64 (accumulator), b: i64 (element); seed last
    println(f"{sum} {product} {total}");
}
```

`Vec.reduce` takes the combining closure first and the seed second
(`numbers.reduce(|acc, x| acc + x, 0)`). It is `fold` with the argument
order flipped for chain readability — `fold` takes the seed first
(`numbers.fold(0, |acc, x| acc + x)`); both fold left over the elements
with an explicit seed. A seedless `reduce` (first element as the
accumulator) is not provided: it would need an empty-vector answer, and
Hew refuses to invent one.

**Closure syntax:**

Hew uses pipe-delimited closure syntax for first-class function values:

```hew
fn transform(f: fn(i64) -> i64, x: i64) -> i64 { f(x) }

fn main() {
    let numbers: Vec<i64> = [1, 2, 3];
    let doubled = transform(|x| x * 2, 21);
    let sum = numbers.reduce(|a, b| a + b, 0);
    let checked = |x: i64| -> i64 { x + 1 };
    println(f"{doubled} {sum} {checked(1)}");
}
```

An ordinary closure takes independent snapshots of captured values. In an
actor this includes fields named directly, whether bare or through `self`,
and fields read through a method such as `price` in `items.map(|x| price(x))`.
Each captured field needs an independent snapshot operation. A generic field
can use its `Clone` bound when the concrete instance supports that operation.

In a `move` closure, a field used only through an actor method still needs a
snapshot. Naming the field directly in that closure gives it the usual
explicit move semantics, including when the method reads the same field.
A `Copy` field keeps its value in the actor. Moving an owned field requires
the actor to re-initialize it on every exit, including a failure propagated
by `?`. A later fallible argument can take that exit before the call begins.
Inside the handler the field may be empty on some paths and full on others,
as a local may: reading it there is a use of a moved value, and assigning it
releases the old value only where one is present.

A lazy iterator adapter retains its callback until the iterator is driven.
An inline chain or an iterator held in a local binding can call an actor
method when the compiler proves consumption on the turn. Actor state must
remain stable from creation of the callback until the consuming call
finishes. A later argument that mutates state or suspends can invalidate
that proof. Assigning the completed call's result to a state field is
permitted because the store happens after the callback finishes.
Storing, returning or sending the closure itself is refused.

Assignments and mutating calls in the body infer mutable private capture state:

```hew
fn main() {
    let count: i64 = 0;
    var next = || { count = count + 1; count };
    var independent = next;
    println(f"{next()} {independent()}");
}
```

The original binding may be immutable. Mutation affects only the closure's
private field; invoking a mutable closure requires a mutable callable place.
Copies have independent logical state. The retired `capture(var ...)` prefix
is rejected with a diagnostic that removes it.

`move` precedes the opening pipe (`move || ...`) and transfers captured
ownership. It does not itself require mutation or
call-once invocation. A capture without an independent snapshot operation
requires `move`. Consuming a captured owner during invocation, including
returning it, transferring it into another value or binding it by name in a
pattern, requires call-once. An enum lends its payload instead: a name an arm
binds out of a captured enum reads the capture in place, and only an arm that
transfers that name on some path takes the enum. The rest of the block after a
`let ... else` is that pattern's arm, though it opens no block: its defers run
with the enclosing block's, before any local of either is released. A pattern
that binds only values with a snapshot operation leaves the capture whole, so
the closure stays repeatable; `_` and a field `..` leaves out take nothing.

`_` binds nothing, in a capture or any other place. `let _ = value`, a `_` arm
and a `_` inside a pattern neither move nor copy the place they are given. Its
owner keeps it: later code can use it, a `#[resource]` closes when that owner
goes, and a `#[linear]` value must still be consumed. A temporary that `_`
discards is cleaned up at the end of the statement, after the body that
`match`, `if let` or `while let` chose; a linear temporary is rejected. A
discarded task still joins at the end of its scope, like any other fork.

A repeatable closure may take a captured value of a generic type, which leaves
a copy behind for the next call. The enclosing body then requires a copy
operation of that type at each instantiation, whether a call, a trait bound or
a trait object supplies the type arguments. An instantiation whose type has
none is rejected there. A closure whose type is `fn[once]`, by annotation, by
its destination or because it also consumes an owner with no copy, moves the
value out and has no such requirement. A generic body that is never
instantiated has nothing to check.

Callable parameters carry the same ownership contract as named function
parameters. `fn(T) -> U` borrows its argument; `fn(consume T) -> U` receives an
owned argument. These parameter contracts must match exactly when a callable
is assigned, passed or returned. The compiler does not insert an adapter that
changes a borrowed argument into an owned one.

A closure can declare `|consume item: T| ...`. When its parameter mode is
omitted, a checked expected callable signature supplies the mode; without
such a signature, the parameter is borrowed. Anonymous actor handler
parameters use the same explicit `consume` spelling as named receive methods.
Consuming a parameter does not consume the callable or its captures: a
read-only callable may accept and return a fresh owned input on every call.

```hew
fn forward(consume text: string) -> string { text }

fn main() {
    let explicit: fn(consume string) -> string = forward;
    let inferred: fn(consume string) -> string = |text| text;
    println(explicit("first"));
    println(inferred("second"));
}
```

Written function types specify invocation and duplication guarantees:

| Type | Invocation | Independent copies |
|---|---|---|
| `fn(...) -> T` | Repeated, read-only | Not guaranteed |
| `fn[clone](...) -> T` | Repeated, read-only | Guaranteed |
| `fn[var](...) -> T` | Repeated, mutable place | Not guaranteed |
| `fn[var, clone](...) -> T` | Repeated, mutable place | Guaranteed |
| `fn[once](...) -> T` | Consumes the callable | Not guaranteed |
| `fn[once, clone](...) -> T` | Each copy is consumed by its call | Guaranteed |

`suspends`, `nowait` and `send` occupy the same bracket. A stored callable
type is non-waiting unless it carries `suspends`: `fn[suspends](...) -> T`
accepts a callable whose body may wait, and `fn[once, suspends](...) -> T`
combines the two. Waiting is inferred, never declared, on a named function or
a closure literal; the bracket exists so a data boundary — a return type, a
field, an element type, an annotated binding — can state the fact. On a
parameter, waiting is transparent: `suspends` is optional there, and
`fn[nowait](...) -> T` forbids a waiting argument. `suspends` and `nowait`
cannot be combined. The rules are §4.0.

**Sendability is part of a callable's type.** A closure is `Send` exactly when
every value it captures is `Send`, and the compiler infers this from its
captures; nothing is written on the closure. A function value with no
captures is `Send`. A written callable type is `Send` only when it says so
with the `send` qualifier: `fn[send](...) -> T`, `fn[send, suspends](...) -> T`,
in the same way as `dyn (Trait + Send)` and `T: Send`. A `fn[send]` slot
accepts only a sendable callable; coercion may forget `send` but never invents
it. Forking a callable or sending it to an actor requires a sendable type, so
a helper that forks its callable parameter declares that parameter
`fn[send]`, and a closure that captures a non-`Send` value, such as an `Rc`,
is refused at the caller, where the closure is written, rather than inside the
helper. The same closure is refused wherever else a `Send` value is required:
as a message argument, an actor field or a `T: Send` type argument.

```hew,ignore
fn first_ok<T: Send, E: Send>(consume calls: Vec<fn[send, suspends]() -> Result<T, E>>) -> Result<T, Vec<E>> {
    // forks each call; accepted because every element is `fn[send]`
}
```

Qualifiers are lowercase. `clone` refers to independent logical duplication,
not bitwise copying or shared mutable state. Resource-bearing captures cannot
claim it. Value coercion may weaken read-only invocation to mutable invocation
to consuming invocation, and may forget `clone`; it cannot invent guarantees.
A non-suspending callable coerces into a `fn[suspends]` slot. A callable whose
body suspends does not coerce into a stored slot written without the
qualifier, nor into a `fn[nowait]` parameter; a parameter written without
either qualifier is transparent and accepts it (§4.0). The error is reported
at the site that supplies the value, naming the call in the body that
suspends.
Parameter and result signatures remain invariant, and coercion cannot erase
linear ownership duties. Unannotated expressions retain proved guarantees.
Explicit annotations, assignments, arguments, returns and conditional joins
use the same directional rules, including nested `Option` and `Result` types.

Calling an affine once callable stored in an owned plain-record or tuple field
consumes that field and preserves its siblings. A cloneable once callable
instead supplies an independent owner when the field is reused. The same partial transfer applies to
other non-copyable fields. Remaining fields retain their usual cleanup rules:
automatic cleanup releases initialized contents, and linear fields retain their
explicit-consumption duties. A consumed field cannot be read again until assigned
a replacement through a mutable binding. Whole-value uses require every field to be initialized. Nested partial
moves may cross plain record and tuple fields, but not resource, linear or opaque
declaration boundaries. Borrowed aggregate parameters cannot supply an affine
consuming field; use an explicit `consume` parameter to acquire the owner.

Generic function declarations can be used as values with explicit type
arguments (`identity<i64>`) or arguments inferred from an expected function
type or a later call through the binding. Each reference is instantiated
independently and must satisfy the declaration's generic bounds. Function
values retain the read and clone guarantees of the selected declaration.

**Untyped parameters when context provides types:**

```hew
fn map<T: Clone, U>(items: Vec<T>, transform: fn(T) -> U) -> Vec<U> {
    var result: Vec<U> = Vec.new();
    for item in items {
        result.push(transform(item.clone()));
    }
    result
}

fn main() {
    // T=i64, U=string inferred from usage
    let strings = map([1, 2, 3], |x| f"{x}");  // x: i64 inferred
    println(f"{strings.len()}");
}
```

**Actor message type inference:**

Actor message handlers provide rich typing context:

```hew
actor Calculator {
    var result: i64 = 0;

    // The callback crosses an actor boundary, so it must be sendable.
    receive fn apply_operation(op: fn[send](i64, i64) -> i64, value: i64) {
        result = op(result, value);
    }

    receive fn value() -> i64 {
        result
    }
}

fn main() {
    let calc = spawn Calculator;
    // Lambda parameter types are inferred from the handler signature.
    calc.apply_operation(|a, b| a + b, 10).expect("add");
    calc.apply_operation(|a, b| a * b, 5).expect("multiply");
    assert(calc.value().expect("read result") == 50);
    stop(calc);
    stopped(calc);
}
```

**Generic closures:**

A closure literal bound directly by an unannotated `let` or `var` can infer a
generic signature. After checking its body, unresolved parameter and result
types become type parameters when they do not belong to an outer binding.
Each call chooses its own concrete types:

```hew
fn make_identity() -> fn<T>(T) -> T {
    |value| value
}

fn main() {
    let identity = |value| value;
    assert(identity(41) == 41);
    assert(identity("hello") == "hello");
    let returned = make_identity();
    assert(returned(true));
    let equal = |left, right| left == right;
    assert(equal(7, 7) && equal("same", "same"));
    let pair: fn[clone]<T, U>(T, U) -> (T, U) =
        |first, second| (first, second);
    assert(pair(1, "one") == (1, "one"));
}
```

An expected quantified function type also supplies fresh type parameters to a
literal, as in `make_identity` and `pair`. The body must work for every type
permitted by that signature. A literal that only accepts `i64` cannot fill a
`fn<T>(T) -> T` slot. Reassigning an inferred generic `var` preserves its
universal signature.

Inference carries unambiguous trait requirements from the body: `equal`
requires `Eq`, and passing a parameter to a function requiring `Display`
adds that requirement. A parameter or result written as `_` follows the same
inference rules. Calls and other arbitrary initializer expressions do not
introduce new type parameters through this literal-generalization rule.

Explicit type parameters remain useful when a signature needs named types or
bounds. They go immediately after the opening pipe:
`|<T: Eq> left: T, right: T| -> bool { left == right }`.
A quantified function type writes its binders after the callable qualifiers:
`fn[clone]<T: Eq>(T, T) -> bool`. Such values can be stored, passed and returned.
Calls may supply explicit arguments, as in `identity<string>("hello")`.

All instantiations use the same captured environment. A mutable generic
closure requires a mutable callable place, and calling a
`fn[once]<T>(T) -> T` consumes that value across all instantiations. `move`
precedes the pipe, including an explicitly generic literal:
`move |<T> value: T| -> T { value }`.

Captured storage keeps one type across calls. Type variables belonging to an
outer binding are excluded from generalization; a fresh type parameter cannot
escape into that storage. For example, assigning an argument into a captured
`Option<i64>` constrains that argument to `i64`, even when unrelated arguments
remain generic. Give shared storage a concrete annotation when its intended
type is unclear.

**Ambiguous cases require annotations:**

Arithmetic with two unconstrained operands does not select one generic
operation. Choose a concrete parameter type or provide a callable context:

```hew
fn main() {
    let add: fn(i64, i64) -> i64 = |left, right| left + right;
    let subtract = |left: i64, right: i64| left - right;
    assert(add(8, 3) == 11 && subtract(8, 3) == 5);
}
```

Similarly, `let same = |left, right| left is right;` needs a concrete actor
reference type: identity comparison has no universal value-type contract.
A context such as `fn(Worker, Worker) -> bool` lets the literal infer its
parameters. The retired `<T>(params) => body` spelling remains invalid.

**Constraint solving for complex bounds:**

The type system generates and solves constraints for complex generic hierarchies:

```hew
fn process<T: Send + Clone>(items: Vec<T>, transform: fn(T) -> T) -> Vec<T>
where
    T: Display,
{
    var result: Vec<T> = Vec.new();
    for item in items {
        result.push(transform(item.clone()));
    }
    result
}

fn main() {
    // All constraints automatically verified:
    // - i64: Send ✓, Clone ✓, Display ✓
    let results = process([1, 2, 3], |x| {
        print(f"Processing: {x}");  // Display bound allows this
        x * 2
    });
    println(f"{results.len()}");
}
```

**Error messages with inference context:**

When inference fails, the compiler provides clear, actionable errors:

```text
main.hew:2:20: error[E_TYPE_ANNOTATION_NEEDED]: this operation does not determine a unique generic parameter type
 2 |     let f = |x, y| x + y;
   |                    ^^^^^
  = help: annotate the closure parameter with the intended concrete type
```

**Practical elegance**: This system achieves the design goal of "elegant simplicity" — minimal annotations paired with maximum type safety. Types propagate naturally from function signatures and calling contexts, while the monomorphization backend generates specialized, optimized code for each concrete instantiation.

---

#### 3.8.7 Generic Actors and Supervisors

Actors and supervisors take type parameters like records. An instantiation is
keyed by its concrete type arguments: state layout, `init`, handlers, hooks,
methods, mailbox message types and reply types are monomorphized per
instantiation, and `Latest<i64>` and `Latest<string>` are
distinct handle types. Two instantiations never share a dispatch table, a
mailbox protocol or a restart budget.

```hew
actor Latest<T> {
    var value: Option<T> = .None;
    receive fn put(next: T) {
        value = .Some(next);
    }
    receive fn get() -> Option<T> {
        value
    }
}

fn main() {
    let numbers = spawn Latest<i64>;
    let names = spawn Latest<string>;
    numbers.put(41).expect("put succeeds");
    names.put("hew").expect("put succeeds");
    println(f"{numbers.get().expect("get succeeds").expect("set")} {names.get().expect("get succeeds").expect("set")}");
    stop(numbers);
    stopped(numbers);
    stop(names);
    stopped(names);
}
```

`spawn Latest<i64>` instantiates explicitly. When the init arguments fix the
parameters, they are inferred the way record type arguments are:

```hew
actor Cache<K: Hash + Eq, V: Clone> {
    var entries: HashMap<K, V>;
    var hits: i64 = 0;
    receive fn insert(key: K, value: V) {
        entries.insert(key, value);
    }
    receive fn lookup(key: K) -> Option<V> {
        let found = entries.get(key);
        if found.is_some() {
            hits = hits + 1;
        }
        found
    }
}

fn main() {
    var seed: HashMap<string, i64> = HashMap.new();
    seed.insert("answer", 42);
    let cache = spawn Cache { entries: seed }; // K = string, V = i64
    let found = cache.lookup("answer") handle error {
        .None
    };
    match found {
        .Some(v) => println(v),
        .None => println("miss"),
    }
    stop(cache);
    stopped(cache);
}
```

Bounds on actor parameters are ordinary bounds. A type argument that cannot
cross an actor boundary (an `Rc<T>`, a borrowed view) is refused at the
instantiation site, naming the argument and the bound it fails, never at a
later send. A message to the wrong instantiation is a type error at the send
or ask site.

A generic supervisor's child specs name the instantiated actor, so a restarted
child has the same instantiation and `workers.worker` has type
`Worker<Job>`. Construction arguments can infer the supervisor's type
arguments and the type arguments of its children. Each instance retains its own
typed configuration and restart budget:

```hew
actor Worker<Job: Send> {
    var done: i64 = 0;
    receive fn run(job: Job) -> i64 {
        done = done + 1;
        done
    }
}

supervisor Pool<Job: Send> {
    strategy: one_for_one;
    intensity: 3 within 10s;
    child worker: Worker<Job> { done: 0 };
}

fn main() {
    let workers = spawn Pool<string>;
    let completed = workers.worker.run("parse").expect("the example worker completes");
    println(completed);
    stop(workers);
    stopped(workers);
}
```

### 3.9 Foreign Function Interface (FFI)

Hew programs can call C functions, export ordinary Hew functions with C
signatures and pass explicitly laid-out records by value. A package can supply
its own native code (§3.9.7), or the caller can link an archive with
`hew build --link-lib`.

#### 3.9.1 Extern Function Declaration

External C functions are declared in `extern` blocks:

```hew,ignore
extern "C" {
    fn malloc(size: usize) -> *mut u8;
    fn free(ptr: *mut u8);
    fn printf(fmt: *const u8, ...) -> i32;
    fn open(path: *const u8, flags: i32) -> i32;
    fn read(fd: i32, buf: *mut u8, count: usize) -> isize;
    fn write(fd: i32, buf: *const u8, count: usize) -> isize;
    fn close(fd: i32) -> i32;
}
```

**Calling convention:**

- `extern "C"` specifies the C calling convention (default)
- Future: `extern "stdcall"`, `extern "fastcall"` for platform-specific conventions

**Variadic functions:** a C function that takes a variable argument list is
declared with C's `...` as the last entry of its parameter list, after a comma
and at least one named parameter: `fn printf(fmt: *const u8, ...) -> i32;`.
The marker is legal only in an `extern` block. A declaration without a named
parameter before `...`, a `...` without its comma, and the retired `..` marker
are parse errors whose fix writes `, ...`.

A call supplies every named parameter positionally, then zero or more further
arguments; supplying fewer than the named parameters is `E_ARGUMENT_COUNT`, and
a variadic call takes no named arguments. Each further argument must be an
integer, a floating-point number, a `bool`, a raw pointer or an `#[opaque]`
handle, and is passed with C's default argument promotions: `bool`, `i8`,
`i16`, `u8` and `u16` widen to `i32` (C `int`) and `f32` widens to `f64` (C
`double`); other admitted types pass as written. Any other type, including
`char`, `string`, `bytes`, records and collections, is refused with
`E_VARIADIC_ARGUMENT`. An integer literal with no other context has its
ordinary type `i64`, which matches a `%lld` conversion; write `5 as i32` for
`%d`. A variadic call requires `unsafe` like any other `extern` call. A
variadic function cannot be used as a function value or declared
`#[offload]`.

**Symbol uniqueness:** an `extern "C"` symbol name is one C symbol program-wide,
across every module and file that declares it. The linker binds every call
site to the one implementation behind that symbol, so a second declaration of
the same symbol must repeat its established parameter types, return type,
variadic shape, and ownership (`consume`) modes exactly — one C symbol means
one ABI contract. This holds even if the conflicting declaration is never
called: the compiler rejects the drift at declaration time, not at the call
site. Identical re-declarations (for example, the same C header imported by
two modules) are accepted and resolve to the one established contract.

**Reserved prefix:** C symbols beginning with `hew_` belong to the Hew runtime
and its standard library. A program may declare and call them, as the standard
library does, but package native code may not define them: a C or C++ source or
a `[native]` Rust crate that defines a global `hew_` symbol is refused with
`E_RESERVED_NATIVE_SYMBOL`, and the diagnostic proposes the name under the
package's own prefix (§3.9.7). Packages in the `hew.` namespace are exempt, and
libraries named by `--link-lib` are not inspected.

An `extern` callee consumes only the parameters its declaration marks
`consume`; every other parameter is borrowed for the call, exactly as for a
Hew function (D450). Forwarding a value reached through one of the current
function's own borrowed parameters into an `extern` call that consumes it
acquires an independent owner for an ordinary value. An affine borrowed value
has no copy operation and produces the same `E_OWN_CONSUME_BORROWED` diagnosis,
fixed by declaring the forwarding parameter `consume`.

A symbol the Hew runtime exports has a recorded ownership contract, and a
declaration must agree with it: `consume` exactly where the runtime takes the
value, and no owned result where the runtime hands none over. Calling through a
declaration that disagrees produces `E_EXTERN_OWNERSHIP`.

**Blocking calls (`#[offload]`).** A C function that can block in the
operating system, with no readiness to wait on, is declared `#[offload]`. A
call still reads as an ordinary call; it parks the calling task while the
function runs on the runtime's blocking pool, so the worker keeps running other
tasks and actors (§4.7). A declaration returning `T` gives the caller
`Result<T, OffloadError>`. The earlier of the ambient deadline and the
optional `timeout:` applies. Expiry gives `OffloadError.TimedOut` and a
submission failure gives `OffloadError.Failed`.

```hew,ignore
extern "C" {
    #[offload]
    fn sqlite_exec_text(path: string, sql: string) -> string;
}

fn report(path: string) -> string fails OffloadError {
    (unsafe { sqlite_exec_text(path, "select count(*) from orders", timeout: 2s) })?
}
```

The pool job owns a copy of every argument and its result until it finishes.
Cancelling the caller, for example by a `scope within` deadline, resumes it at
once; the call already running in C finishes on the pool, and its result is
released there. Cancellation abandons the result, not the effect. Because the
job must own its inputs and uses them on another thread, every parameter and
the result must be `Send` (§3.6) and a value the compiler can copy into the
job: scalars, `string`, `bytes`, and collections and records of those.
`consume` parameters, variadic functions, single-owner types, types that are
not `Send` such as `Rc<T>` and `Weak<T>` (§3.7.5), and `#[opaque]` handles and raw
pointers, including those held inside a record, enum, tuple or collection, are
refused with `E_OFFLOAD_SIGNATURE`. The runtime's
I/O error slot set by the function travels back to the caller with the result;
other thread-local state of the C library does not.

**Blocking calls on a borrowed resource (`#[blocking_on]`).** An
`extern "C"` function marked `#[blocking_on(conn)]` or
`#[blocking_on(conn, interrupt: hook)]` borrows exactly one parameter by
name. Its type must be a single-owner `#[opaque] #[resource]` handle. All
other parameters and the result follow the copy rules of `#[offload]`.
No parameter may be `consume`. Variadics, a second blocking attribute and
any other handle, including a nested one, are errors
(`E_BLOCKING_ON_SIGNATURE`).

The loan is exclusive. The owner stays in the parked caller, which cannot
use, move or close the resource while the call is outstanding. The runtime
marks the resource busy when the job claims the loan. No second job can
obtain that loan. Native calls run on a separate bounded pool, independent
of file and DNS work. `HEW_BLOCKING_ON_THREADS` sets its thread limit
(1 to 64, default 64). Interrupts run on their own pool with the same
limit, so a saturated call pool cannot delay them. All three pools use
`HEW_POOL_IDLE_MS` for idle retirement. An interruptible call reserves
an interrupt worker before entry, keeping at least one available.

The call yields the same `Result<T, OffloadError>` and honours the same
deadlines as `#[offload]`. Cancellation before admission prevents C entry.
After admission, expiry, a losing select invocation or cancellation of an
actor turn leaves the caller parked until C returns. If an interrupt is
declared, the runtime invokes `hook(conn)` once on another thread as soon
as it observes cancellation. The hook must be a plain `extern "C"` function
taking exactly one borrowed parameter of the same type and returning unit.
It must be safe to race the call, return promptly and neither retain nor
release the handle. Only after both have returned may the caller observe
`OffloadError.TimedOut` or run cancellation cleanup and reuse or close the
resource. A deadline cannot force a foreign function to return.

WASI preview1 uses the synchronous `#[offload]` path for linked functions.
It checks expiry before entry and cannot interrupt a running call. The
browser VM runs registered synchronous operations under the same rules
and refuses the `blocking-on` capability for other endpoints before execution.

#### 3.9.2 C-Compatible Struct Layout

Mark a non-empty named record with `#[repr(C)]` to use the target C
compiler's natural field alignment, declaration order and tail padding.

```hew
#[repr(C)]
type Reading {
    station: i32;
    value: f64;
}
```

The corresponding C declaration is `typedef struct { int32_t station; double
value; } Reading;`. Each field must be an integer, floating-point value,
Boolean, raw pointer to a C-compatible type, or another `#[repr(C)]` record.
A raw pointer to unit represents a C `void *`. The checker rejects managed
fields, generic records, enums, ownership markers and custom packing or
alignment. C callers and Hew code can pass and return these records by value.

#### 3.9.3 Type Mapping: Hew ↔ C

Primitive and raw pointer mappings below apply to both directions. Foreign
declarations also support the documented runtime-owned adapters.

| Hew Type                  | C Type                      | Notes                      |
| ------------------------- | --------------------------- | -------------------------- |
| `i8`, `i16`, `i32`, `i64` | `int8_t`, `int16_t`, etc.   | Exact size match           |
| `u8`, `u16`, `u32`, `u64` | `uint8_t`, `uint16_t`, etc. | Exact size match           |
| `isize`                   | `intptr_t` / `ssize_t`      | Platform-dependent         |
| `usize`                   | `uintptr_t` / `size_t`      | Platform-dependent         |
| `f32`, `f64`              | `float`, `double`           | IEEE 754                   |
| `bool`                    | `_Bool` / `bool`            | C99 bool                   |
| `&T`                      | `const T*`                  | Non-owning immutable view  |
| `*const T`                | `const T*`                  | Immutable raw pointer      |
| `*mut T`                  | `T*`                        | Mutable raw pointer        |
| `*const u8`               | `const char*`               | C string (null-terminated) |
| `fn(...) -> T`            | Function pointer            | C function pointer         |
| `bytes` parameter         | `const HewBytes *`          | Borrowed view; see below   |
| `bytes` result            | `HewBytes` by value         | Transfers one reference    |
| `string` parameter        | `const HewString *`         | Opaque, borrowed           |

`&T` is legal only within an `extern` function's parameter or return type
tree. It is immutable, non-owning, and represented by one pointer. Foreign code
owns the pointee and guarantees its lifetime; Hew never retains or drops it.
Ordinary Hew declarations use `T`, and mutable foreign access uses `*mut T`.

**`bytes` and `string` at the boundary (normative).** The public header
`hew.h`, shipped in a release's `include/` directory, declares these types.

- A `bytes` value is the triple `HewBytes { uint8_t *ptr; uint32_t offset;
  uint32_t len; }`: `len` bytes starting `offset` bytes into a
  reference-counted buffer. The empty value is `{NULL, 0, 0}`; every other
  value has a non-null `ptr` that `hew_bytes_new` returned, and several values
  may view one buffer.
- A `bytes` parameter is passed as a pointer to the caller's triple. It is
  borrowed for the call: the callee reads through it and never writes,
  retains or releases it. A parameter declared `consume` is passed the same
  way and transfers its one reference; the callee releases it with
  `hew_bytes_drop` or returns it.
- A `bytes` result is returned by value under the target's C convention and
  transfers one reference to Hew. `hew_bytes_new(capacity)` allocates a
  buffer whose reference count is one; `hew_bytes_clone_ref` and
  `hew_bytes_drop` add and release references.
- A `string` is an opaque `HewString *` handle to immutable UTF-8 whose layout
  is private, and `NULL` is the empty string. A `string` parameter is
  borrowed. C code that reads or produces text exchanges `bytes`: the Hew side
  converts with `s.to_bytes()` and `std.encoding.utf8.decode`.

```c
#include "hew.h"

/* extern "C" { fn xor_checksum(frame: bytes) -> bytes; } */
HewBytes xor_checksum(const HewBytes *frame) {
  uint8_t out[1] = {0};
  const uint8_t *data = hew_bytes_data(frame);
  for (uint32_t i = 0; i < frame->len; ++i) {
    out[0] = (uint8_t)(out[0] ^ data[i]);
  }
  return hew_bytes_copy(out, 1);
}
```

#### 3.9.4 Exporting Functions to C

Use `#[export]` on an ordinary monomorphic function to publish its name as
a C symbol. Use `#[export("name")]` to choose a different C name. Source
visibility is independent of C linkage. Each symbol must be unique across
the program and use a valid, available C identifier.

```hew
#[repr(C)]
type Reading {
    station: i32;
    value: f64;
}

#[export("weather_calibrate")]
fn calibrate(reading: Reading, adjustment: f64) -> Reading {
    Reading { station: reading.station, value: reading.value + adjustment }
}

#[export]
fn sensor_count() -> u32 { 4 }
```

Build a library source with `hew build weather.hew --emit-obj -o weather.o`.
A separately compiled C caller can declare `Reading weather_calibrate(Reading,
double);` and `uint32_t sensor_count(void);` and link the resulting object
with the matching Hew runtime. A C export accepts C-compatible values as
described in §3.9.2. A unit return maps to C `void`.

The call completes synchronously. A Hew fault runs the ordinary Hew cleanup,
reports the fault and terminates the process at the C boundary. For a host
that must recover a Hew fault or work with managed Hew values, use the
status-returning host interface in §8.3.1.

#### 3.9.5 Safety Rules

> Unsafe foreign calls and `#[resource]` wrappers (§3.7.8) are shipped. The
> C-string helper (`to_c_string`) used by the safe-wrapper pattern below is
> planned.

**All FFI calls are `unsafe`:**

```hew,ignore
fn allocate_buffer(size: usize) -> *mut u8 {
    unsafe {
        malloc(size)
    }
}

fn safe_read(fd: i32, buf: *mut u8, count: usize) -> Result<usize, string> {
    let result = unsafe { read(fd, buf, count) };
    if result < 0 {
        .Err("read failed")
    } else {
        .Ok(result as usize)
    }
}
```

**The only unsafe operation is calling a foreign function.** Raw pointers
are opaque values in Hew code: they pass to and return from foreign functions,
but a dereference is refused with `E_RAW_POINTER_OP` and a cast to another
pointer or integer type is refused with `E_TYPE_MISMATCH`. Read and write the
memory they point to through `extern` functions.

**Safe wrapper pattern:**

```hew,ignore
// Raw FFI (internal, unsafe)
extern "C" {
    fn open(path: *const u8, flags: i32) -> i32;
    fn close(fd: i32) -> i32;
}

// Safe wrapper (public API)
#[resource]
pub type File {
    fd: i32;
}

impl File {
    pub fn open(path: string) -> Result<File, string> {
        let c_path = path.to_c_string();
        let fd = unsafe { open(c_path.as_ptr(), O_RDONLY) };
        if fd < 0 {
            .Err("open failed")
        } else {
            .Ok(File { fd })
        }
    }

    fn close(consume self) {
        unsafe { close(self.fd); }
    }
}
```

#### 3.9.6 `#[opaque]` handle types

`#[opaque]` marks a type that is a **handle to something the FFI owns**. Its
body is empty — an opaque handle has no fields and no record-literal
constructor, so values come only from a foreign function
(`E_OPAQUE_TYPE_SHAPE` rejects a non-empty body). Opaque handles are the
opaque-handle category of §3.4.3: a second binding is a second name for one
resource, `is` compares identity, and methods act through the handle regardless
of whether the binding is `let` or `var`.

**An opaque handle may live inside an actor (normative).** An `#[opaque]`
value, or the `#[resource]` wrapper around one, may be an actor's init field,
moved in at `spawn`, owned by that actor's heap and closed by the actor's drop
glue when the actor stops. This is what lets one actor hold one connection and
serve many requests over it instead of re-opening the resource per message.

**A handle is not a message payload (normative).** A `receive fn` parameter
whose type holds an `#[opaque]` handle, directly or inside a record, enum or
tuple, is `E_OPAQUE_MESSAGE_PAYLOAD` (User), for local and remote sends alike:
a handle has no message transfer layout and no serializable one. Open or
construct the handle inside the handler, or keep it in the actor that owns it
and send that actor messages.

**One owner at a time (normative).** Declaring a type `#[opaque]` asserts that
the foreign object it names may be used from another thread by one owner at a
time, which happens whenever the actor that owns it moves between worker
threads. A user `#[opaque]` handle, or a value holding one, may therefore move
into an actor at `spawn`, and across no other concurrent boundary: it is not
`Send`, so `fork` cannot capture it, a message cannot carry it, it does not
satisfy `T: Send`, and two concurrent tasks never hold it at once. No marker
declares a handle `Send`. A foreign library that must always be called from
the same thread is outside this contract.

**A handle a resource holds is affine outside `close` (normative).** A
marker-free `#[opaque]` handle passes to a borrowing `extern "C"` parameter as
a plain pointer, but when a `#[resource]` record holds one - as a field, in a
plain record below it or inside an `Option` - that record's `close` releases
it. Outside that `close`, reading a value that carries the handle by value -
returning it, binding it, storing it or passing it to a `consume` parameter -
is `E_OWN_PARTIAL_CONSUME`, because it would leave two owners of one handle.
Destructuring hands the handle out without running `close`:

```hew
#[opaque]
type Handle {
}

extern "C" {
    fn handle_free(consume handle: Handle);
}

#[resource]
type Value {
    handle: Handle;
}

impl Value {
    fn close(consume self) {
        unsafe {
            handle_free(self.handle)
        };
    }

    // `self.handle` alone is refused here: `close` would free it again.
    fn release(consume self) -> Handle {
        let Value { handle } = self;
        handle
    }
}
```

#### 3.9.7 Native code in packages

A package's `hew.toml` declares the native code behind its `extern "C"`
functions in a `[native]` section: a Rust crate, C and C++ sources with their
include directories, definitions and flags, and the system libraries they need,
found with `pkg-config` or named directly. `[native.linux]`, `[native.macos]`,
`[native.freebsd]` and `[native.windows]` add inputs for one target operating
system.

```toml
[package]
name = "acme.tls"
version = "0.1.0"
edition = "2026"

[native]
sources = ["native/tls.c"]
include-dirs = ["native/include"]
pkg-config = ["openssl"]

[native.windows]
link-libs = ["libssl", "libcrypto", "ws2_32"]
```

```hew,ignore
extern "C" {
    fn acme_tls_handshake(fd: i32) -> i32;
}
```

A source file belongs to the package whose `hew.toml` is nearest above it.
Building a program builds and links the native code of every package it
compiles a module of, at any depth of imports, so neither the package nor its
consumers name its objects or libraries on the command line. Sources compile
with the C driver that links the program, for the same target and at the same
optimization level. Native code cannot join a WebAssembly module; a wasm build
of a program that compiles a `[native]` package is refused.

A Rust crate is declared by its directory, `crate = "<dir>"`. Its library name
and crate type are read from the crate's own `Cargo.toml`, never restated in
`hew.toml`; the build links the `staticlib`, or else the `cdylib`, that Cargo
reports building. A crate whose library target builds neither is refused with
`E_INVALID_NATIVE` by `hew check` and `hew pkg publish` before anything builds,
and a `[native]` section that still names `lib` or `kind` is refused with
`E_INVALID_NATIVE` and the line to delete.

Package native code defines its symbols under the package's own prefix, never
`hew_` (§3.9.1); only packages in the `hew.` namespace may define `hew_`
symbols. `docs/package-manifest.md` is the field reference.

---

### 3.10 Standard Library Architecture

Hew ships its standard library as Hew source under `std/`. Modules are imported
by path (`import std.math;`, `import std.fs;`) and most high-level APIs are
defined in those source modules rather than by a separate metadata system.

#### 3.10.1 Edition 2026 normative stdlib surface

Hew does **not** expose a user-visible `core`/`alloc`/`std` tier split in
source. The standard library is organised by module path. Edition 2026 makes
normative guarantees about a deliberately narrow core; broader modules exist
in `std/` and compile, but their surface is informative.

Normative in edition 2026:

- Core types and builtins: `Option<T>`, `Result<T, E>`, `Vec<T>`, `string`,
  `HashMap<string, V>`, `print`, `println`, `panic`.
- Concurrency: `Task<T>`, `Stream<T>`, `Sink<T>`, `ScopeFailure`, actor
  completion and submission envelopes (§2.1.1), `scope`, `fork`, `await`,
  `select` (§4); `after` is a select timer arm (§4.11.3).
- System and I/O: `std.fs`, `std.io`, `std.path`, `std.os`,
  `std.time`.
- Formatting: `std.fmt`.
- Encoding: `std.encoding.json`, `std.encoding.msgpack`.
- HTTP: `std.net.http.server` and `std.net.http.client`, at the
  request/response level.
- Utilities: `std.math`.

Modules in `std/` that are not normative include `std.net.dns`,
`std.net.tls`, `std.net.quic`,
`std.net.websocket`, `std.encoding.xml`/`yaml`/`toml`/`csv`,
`std.text.regex`, `std.process`, `std.encoding.compress`.

**Nothing is a grab-bag.** There is no `misc` namespace and no module whose
job is "the rest": a module that cannot be named for what it holds is deleted,
or its contents move to a module that can. `std.crypto.hash` names the hashing
module; `std.log` and `std.uuid` sit at the top level. `std.deque` and
`std.arena` are handle types (§3.4.3) rather than collections, so they stay at
the top level and never move under a `collections/` path. Modules with no
consumer are deleted rather than kept for symmetry. Retired spellings are
recorded in [`docs/migrations/v0.6.0.md`](../migrations/v0.6.0.md) and nowhere
else.

#### 3.10.2 Core Traits

The language supports user-defined traits, associated types, and the three
receivers of §3.6. `std/builtins.hew` declares `Iterator`,
`DoubleEndedIterator: Iterator`, and `IntoIterator`; built-in collections
(`Vec`, `HashMap`, `HashSet`, `string`) implement them, and `std.iter` provides
lazy `Iterator` combinators (`Map`, `Filter`, `Rev`, `Take`, `Skip`) and
terminal helpers (`fold`, `count`, `collect`, `any`, `all`, `sum`, `product`).

`Eq`, `Ord`, `PartialOrd`, and `Hash` are derived by default and may be
overridden by a user `impl`, which `==`, the ordering operators, and hashing
then dispatch to (§3.6).

The following traits are representative of the current trait style:

```hew
trait Printable {
    fn fmt(self) -> string;
}

trait Releasable {
    fn drop(consume self);
}
```

**`Error` (normative).** `Error` is a prelude trait declared in
`std/builtins.hew` with `Display` as its supertrait and no members of its own:

```text
trait Error: Display {}
```

Every public error enum in `std` and in a `hew.` package implements `Error`.
An error type that cannot print itself is not a finished error type:
`f"{e}"`, `println(e)`, a log line, and a JSON error body all reach the same
`Display` text, and `dyn Error` (§2.2.1) is the type that composes errors
across modules.

**`impl Error` supplies `Display` (normative).** A type that implements
`Error` and declares no `Display` receives one that renders the style below:
a unit variant is its name; a variant with payloads is its name, `": "`, and
the payloads separated by `", "`, a struct variant's as `field: value`; a
record is its type name, `": "`, and its fields as `field: value`. Each
payload renders through its own `Display` when it has one and structurally
otherwise, so a wrapped error reads outermost first. A declared `Display` is
the one used.

```hew
import std.fs;

enum StoreError {
    Io(fs.IoError);
    Missing(string);
    OutOfRange { name: string; value: i64; }
    Closed;
}

impl Error for StoreError {}

fn main() {
    println(f"{StoreError.Missing("port")}");                            // Missing: port
    println(f"{StoreError.OutOfRange { name: "port", value: 70000 }}");  // OutOfRange: name: port, value: 70000
    println(f"{StoreError.Closed}");                                     // Closed
}
```

**`Display` style for errors (normative).** An error's `Display` text names its
variant first, then the detail, separated by `": "` — for example
`Partition: the route to the monitored peer is unavailable or the peer is
suspect`. A log line or a JSON error body is then searchable by the same name
the program matches on in a `match`. Prose-only text that omits the variant
name is not conforming.

#### 3.10.3 Core Types and Error Handling

**Option and Result** are first-class generic enums:

<!-- Illustrates built-in `Option` and `Result`; these declarations would collide with the prelude. -->

```hew,ignore
enum Option<T> {
    Some(T);
    None;
}

enum Result<T, E> {
    Ok(T);
    Err(E);
}
```

`opt.take()` returns the current value of an `Option<T>` place and leaves
`None` in it. It mutates the place instead of consuming it, so like any
`var self` method it needs a `var` binding, field or actor state field.

Both types carry their methods in every program, with no import, like
`.len()`. `Option<T>` has `is_some`, `is_none`, `expect`, `map`,
`and_then`, `or_else`, `ok_or` and `take`; `Result<T, E>` has `is_ok`,
`is_err`, `expect`, `ok`, `err`, `map`, `map_err`, `and_then` and `or_else`.
The predicates borrow their receiver; `take` mutates it; the others consume
it. `ok_or` also consumes its error argument. A default for an absent
`Option` is `??`; a fallback for a failed `Result` is `handle` (see Local
recovery).

User-authored functions fail through `fails E` or return `Option<T>`, and use
`?` to propagate (§2.2.1). Any error type `E` may be a failure type. Each module defines its own structured error enum, as demonstrated by the canonical `std.fs.IoError`:

```hew,ignore
#[open]
pub enum IoError {
    NotFound(i64);
    PermissionDenied(i64);
    AlreadyExists(i64);
    TimedOut(i64);
    Cancelled(i64);
    Unsupported(i64);
    InvalidUtf8(utf8.Utf8Error);
    Message(string);
}
```

Each stdlib module defines its own error type following this shape (`std.io` and `std.io.scanner` share `std.fs.IoError`): an `#[open]` enum (§3.1), so the module can report a new kind of failure without breaking its callers, and with no `Other` catch-all variant. OS errnos in `fs.IoError`, `net.NetError`, and `process.ProcessError.System` format human-readable OS descriptions via `hew_errno_message`. There is no single cross-module error enum. A function that composes errors from several modules names `dyn Error` as its error type (§2.2.1) rather than declaring a union enum.

**Fallible means `Result` (normative).** A standard-library function reports
failure in the type system or not at all. Three rules cover the whole surface:

1. **Fallible is `fails E` with `E: Error`.** The bare name fails through its
   edge and its call is a `Result<T, E>`; there is no `try_`-prefixed twin
   beside it. A caller that wants a
   crash on failure writes `expect(reason)` at the call site, where the
   decision and its reason are both visible.
2. **Absence is `Option<T>`.** A lookup that can miss returns `None`, never a
   zero value, an empty string, or a designated "not found" variant of the
   success type.
3. **Nothing returns a status integer or a sentinel.** A negative `i64`, a
   zero-length string standing for "unset", and an error enum variant meaning
   "no error" are all fail-open shapes: the caller who forgets to test them
   runs on with wrong data. `ActorError` has no `NoError` variant.

The one stated exception is **indexing**. `v[i]`, `m[k]`, and `Vec.set` out of
bounds trap ("Bracket indexing" below), because a bounds failure is a
program error rather than a fallible operation. `Vec.get` and `HashMap.get`
remain the `Option`-returning forms for the case where a miss is expected.

Signatures the rules fix:

| Function | Signature |
| --- | --- |
| `os.env(name)` | `-> Option<string>` |
| `os.args()` | `-> Vec<string>` |
| `os.set_env(name, value)` | `-> Result<(), EnvError>` (`InvalidName` / `InvalidValue`) |
| `os.cwd()`, `os.hostname()` | `-> Result<string, fs.IoError>` |
| `os.home_dir()` | `-> Option<string>` |
| `fs.read(path)` | `-> Result<string, IoError>` (`InvalidUtf8` on bad UTF-8) |
| `stream.pipe(capacity)` | `-> Result<(Sink<T>, Stream<T>), PipeError>` |
| `stream.open(path)` | `-> Result<Stream<Result<bytes, fs.IoError>>, fs.IoError>` |
| `dns.resolve(host)`, `dns.resolve(host, timeout: d)` | `-> Result<Vec<string>, NetError>` |
| `observe.read(key)` | `-> Option<i64>` |
| `observe.barrier()` | `-> Result<(), ObserveError>` |
| `http.Server.accept()` | `-> Result<Request, NetError>` |
| `Request.respond(…)`, `.respond_text(…)`, `.respond_json(…)` | consume the request; `-> Result<(), NetError>` |
| `Request.respond_stream(…)` | consumes the request; `-> Result<Sink<string>, NetError>` |
| `json.decode<T>(text)` | `-> Result<T, wire.DecodeError>` |

**No error is reported by a side channel.** A module does not expose a
`*_message(e) -> string` function beside its error type — `Display` is the one
rendering authority (§3.10.2). A module does not expose a `last_error()` poll
backed by a thread-local slot: an error that is returned cannot be missed,
while an error that must be fetched can. Runtime FFI may use internal status
channels, but wrappers capture their detail in the returned error before another
operation can replace it. These channels are not the public recovery API.

**`string` and Vec** are built-in generic/runtime-backed types with dot-syntax
methods. Available `Vec<T>` methods:

| Method                    | Returns    | Description                    |
| ------------------------- | ---------- | ------------------------------- |
| `Vec.new()`               | `Vec<T>`   | Create empty vector             |
| `v.push(item)`            | `()`       | Append an element               |
| `v.pop()`                 | `T`        | Remove and return the last element; traps on empty vec |
| `v.len()`                 | `i64`      | Number of elements              |
| `v.get(index)`            | `Option<T>`| Look up an element by index     |
| `v.set(index, item)`      | `()`       | Overwrite an element; traps out of bounds |
| `v.contains(item)`        | `bool`     | Test membership                 |
| `v.clear()`               | `()`       | Remove all elements             |
| `v.append(other)`         | `()`       | Copy all elements of `other` onto the end |

**Collection element contracts.** A vector may own ordinary data, resource
handles, generators, tasks and supported callable values. Each admitted element
needs its exact layout and lifetime contract; a clone recipe is required only
for operations that copy it. A borrowed read and an owning removal are distinct
operations (§3.8.1).

Fixed-size arrays retain their exact element type and length on the native
path, including when stored in a collection. They use the element's ordinary
copy and cleanup contracts. Native storage currently uses a heap buffer;
allocation geometry must fit the target address space and runtime length
representation. There is no source size cap derived from a stack budget.

Commonly used string operations include `+`, `==`, `!=`, `.len()`,
`.contains()`, `.trim()`, `.replace()`, `.split()`, `.lines()`,
`.is_digit()`, `.is_alpha()`, and `.is_alphanumeric()`.

`HashMap<K, V>` is also built in. `HashMap.get()` returns `Option<V>`.

**Bracket indexing** — a `HashMap<K, V>` supports `m[k]` subscript syntax keyed
by the same `K: Hash + Eq` bound every HashMap method enforces. A read `m[k]`
returns the bare value `V`, and traps at runtime
(`hew: failure: IndexOutOfBounds (205)`, exit 1) when the key is
absent — it is NOT sugar for `m.get(k)`. Use `m.get(k)`, which returns
`Option<V>`, whenever the key may be missing. An assignment `m[k] = v` inserts
or overwrites the entry (sugar for `m.insert(k, v)`). Indexing with a key of
the wrong type is a type error. This matches `Vec<T>` indexing, where `v[i]`
takes an `i64` index and returns the bare element `T`.

```hew
fn main() {
    var m: HashMap<string, i64> = HashMap.new();
    m["answer"] = 42;        // insert/overwrite via index-assignment
    let hit = m["answer"];   // i64 — 42
    let miss = m.get("absent");  // Option<i64> — None (m["absent"] would trap)
    assert(hit == 42);
    assert(miss == Option.None);
}
```

**HashMap equality.** `a == b` holds when both maps have the same length and
every key of `a` is present in `b` with an equal value, whatever order either
was built in; it needs `V: Eq` beside the key's `Hash + Eq`. A `HashSet` is
equal to another of the same length whose every element it contains. A record,
tuple, `Option`, `Vec` or enum holding a map or set compares through it. Maps
and sets have no hash and no ordering, so neither is a map key or set element.

**HashMap value ownership.** Keys must satisfy `Hash` and `Eq` as well as the
supported layout contract. Values need a release contract. `get` may borrow a
clone-free value, and `remove` transfers it; operations that return independent
copies require a clone contract. `insert` releases the value a present key
held, while `replace(key, value) -> Option<V>` returns it, so a map of linear
values is filled with `replace`. A map containing an affine value cannot be
implicitly copied. Admission is checked per operation, not by a fixed list of
scalar value types.

**Map literal syntax** — a `HashMap<K, V>` can be constructed inline with
brace-colon syntax.  The parser disambiguates `{` as a map literal when the
first token after `{` is a `StringLit` followed by `:`:

```hew
fn main() {
    // Inferred: HashMap<string, i64>
    let scores = {"alice": 10, "bob": 20};

    // Explicit type annotation drives checking; each value must match V
    let env: HashMap<string, string> = {
        "HOST": "localhost",
        "PORT": "8080",
    };

    // Trailing comma is allowed
    let flags = {"debug": true, "verbose": false,};

    // Empty block {} coerces to HashMap<K,V> when the expected type is known
    let empty: HashMap<string, i64> = {};

    let _ = scores;
    let _ = env;
    let _ = flags;
    let _ = empty;
}
```

Rules:

- Keys must all have the same type; the key type is inferred from the first
  entry.
- Values must all have the same type; the value type is inferred from the
  first entry.
- The `{}` empty block coerces to `HashMap<K,V>` when the surrounding context
  supplies an expected `HashMap` type.
- Map literals compile to a `HashMap.new()` followed by one `insert` call per
  entry; no heap-coalescing is performed at compile time.

Available `HashMap` methods:

| Method                    | Returns         | Description                      |
| ------------------------- | --------------- | -------------------------------- |
| `HashMap.new()`           | `HashMap<K,V>`  | Create empty map                 |
| `m.get(key)`              | `Option<V>`     | Look up a key                    |
| `m.insert(key, value)`    | `()`            | Insert or overwrite              |
| `m.remove(key)`           | `Option<V>`     | Remove a key; `Some(value)` if present, else `None` |
| `m.contains_key(key)`     | `bool`          | Test membership                  |
| `m.len()`                 | `i64`           | Number of entries                |
| `m.is_empty()`            | `bool`          | True if no entries               |
| `m.keys()`                | `Vec<string>`   | Snapshot of all keys             |
| `m.values()`              | `Vec<V>`        | Snapshot of all values, same order as `keys()` |
| `m.clear()`               | `()`            | Remove all entries               |

Available `HashSet<T>` methods (supported element types: `i64` and
`string`):

| Method                    | Returns         | Description                      |
| ------------------------- | --------------- | -------------------------------- |
| `HashSet.new()`           | `HashSet<T>`    | Create empty set                 |
| `s.insert(item)`          | `()`            | Insert; duplicate inserts are a no-op |
| `s.contains(item)`        | `bool`          | Test membership                  |
| `s.remove(item)`          | `bool`          | Remove an item; true if present  |
| `s.len()`                 | `i64`           | Number of entries                |

#### 3.10.4 Collections, I/O, and Utility Modules

The standard library exposes concrete modules rather than a large trait
hierarchy. Representative APIs include:

```hew,no_run
import std.deque;
import std.fmt;
import std.io;
import std.iter;
import std.math;
import std.sort;

fn main() {
    let ints: Vec<i64> = Vec.new();
    let set: HashSet<i64> = HashSet.new();
    let dq = deque.new();

    println(math.abs(-5));
    println(fmt.to_hex(255));
    println(iter.sum(ints.into_iter()));
    assert(set.len() == 0);
    println(io.read_all().expect("standard input"));
}
```

Important current details:

- `std.io` currently provides plain functions (`read_line`, `write`,
  `write_err`, `read_all`), not `Read`/`Write`/`BufRead` traits
- Built-in `HashSet<T>` admits any element type that is `Hash` and `Eq`
  (§3.6): scalars, `string`, `bytes`, tuples, `Vec`s and records of such
  values. Any other element type is refused during type checking, including
  in nested annotations, function signatures and `#[wire] enum` payloads
- `std.iter` exposes lazy adapters (`map`, `filter`, `take`, `skip`) over
  any `Iterator`, driven by terminal helpers (`fold`, `count`, `collect`,
  `any`, `all`, `sum`, `product`); drive a
  `Vec<T>` through it via `.iter()` or `.into_iter()`. These adapters and
  terminal helpers consume the iterator: constructors store it, and terminal
  operations finish or release it. Ordinary iterator values copy when reused;
  affine iterators move and cannot be reused after the call. Callable arguments
  retain their own declared consume/borrow contract.
  The same adapters and terminals are methods on `VecIter<T>` and on each
  adapter, available without an import:
  `v.into_iter().filter(p).map(f).collect()`
- `std.sort` exposes `sort<T: Ord>` and `reverse<T>` over `Vec<T>`,
  preserving an independent input value. `sort_by<T>` accepts an explicit strict
  ordering and consumes its comparator, which may keep private mutable state.
  Floats retain
  their partial ordering and use `sort_by(values, |a, b| math.total_cmp(a, b) < 0)`
  for IEEE 754 total order, preserving signed zeros and NaN payloads. The
  sign and payload of a NaN that a computation produces are not specified, and
  can differ between builds and platforms, so `to_bits()`,
  `is_sign_negative()`, `math.copysign` and the place `total_cmp` gives such
  a NaN can too. `is_nan()` and the comparison operators do not depend on them.
- Assertions are one prelude builtin, `assert(condition)` or
  `assert(condition, message)`, desugared once in HIR. A failure reports the
  condition's source text; a comparison condition (`==`, `!=`, `<`, `<=`, `>`,
  `>=`) binds each operand once and reports both as `{:?}` renders them, and
  the message is evaluated only on failure. `assert_eq`, `assert_ne` and the
  `std.testing` assertion family are deleted

**One form per operation (normative).** Where a generic form compiles, the
monomorphic twins beside it do not exist: `std.vec`, `std.option`,
`std.result`, and `std.sort` expose the generic function and
nothing per element type. A module exposes an operation once — a method or a
free function, never both. Iterator adapters and terminals are the explicit
exception: free generic functions support every `Iterator`, and receiver
methods provide chaining through the same implementation. A `#[resource]`
type's release is its `close`
method, so there is no `Closable` trait and no per-type `free` function
(`csv.Table.free`, `semver.Version.free`, `json.Value.free` are all deleted;
scope-exit drop glue and an early `close()` are the two ways a resource ends,
§3.7.8).

#### 3.10.5 Printing, Formatting, and Strings

`print` and `println` are builtins. The current compiler lowers them through
type-specific runtime intrinsics; that lowering is an implementation detail.

F-strings support arbitrary expressions inside `{}`:

```hew
fn main() {
    let name = "world";
    let x = 10;
    let msg = f"hello {name}";
    let computed = f"result: {x + 1}";
    let nested = f"len: {name.len()}";
    println(msg);
    println(computed);
    println(nested);
}
```

F-strings are the sole string interpolation syntax in Hew.

**Number display.** `print`, `println` and `{}` in an f-string show an
integer in decimal, with a leading `-` when it is negative. A float, `f32` or
`f64`, shows at most six significant digits, with trailing zeros and a
trailing point dropped. The digits are the float's exact binary value rounded
to nearest, and a value exactly halfway between two six-digit results takes
the one whose last digit is even: `100000.5` shows `100000` and `100001.5`
shows `100002`. It takes exponent form, such as `1e+06` or `1.5e-05`, when its
magnitude rounded to six digits is below `0.0001` or at least `1000000`.
`{x:?}` shows a float the same way.

```hew
fn main() {
    println(f"{1.0} {2.5} {0.1 + 0.2} {1000.0005} {123456789.125}");
    println(f"{100000.0} {1000000.0} {0.0001} {0.000015} {-0.0}");
    println(f"{100000.5} {100001.5} {1234565.0}");
    let zero = 0.0;
    println(f"{1.0 / zero} {-1.0 / zero} {zero / zero}");
}
// Output:
// 1 2.5 0.3 1000 1.23457e+08
// 100000 1e+06 0.0001 1.5e-05 -0
// 100000 100002 1.23456e+06
// inf -inf nan
```

**One string surface (normative).** String operations are methods on `string`.
The `string_*` builtin family — the `string_*`-prefixed names, `substring`,
the free `len`, and the four `*_to_string` conversions — is deleted, together
with the free-function twins in `std.string` that shadowed the same methods
and the aliases in `std.fmt` that shadowed them again. `s.len()`,
`s[a..b]`, `s.contains(t)`, and `f"{v}"` are the spellings; there is no
second name for any of them. A type renders itself through `Display`
(§3.10.2), never through a per-type `to_string` builtin.

**Indexing and slicing (normative).** `string`, `bytes` and `Vec<T>` share one
index and range-slice surface. `s[i]` reads the `i`th codepoint of a string,
the `i`th byte of a `bytes` value, and the `i`th element of a vector.
String `len()` counts Unicode scalars; `byte_len()` counts encoded UTF-8 bytes.
Both lengths and scalar indexing take O(1) time, including on non-ASCII text.
`get(i)`, `first()` and `last()` return `Option<char>` in O(1) time. A range
such as `s[a..=b]` copies the selected scalars in O(result length) time;
`get(range)` returns `None` for invalid bounds and `Some("")` for a valid empty
range. Negative bounds, reversed ranges and inclusive endpoints that cannot
name a scalar are invalid; an inclusive maximum integer is a bounds failure,
not an arithmetic overflow. An index or range bound narrower than `i64` widens
as §3.1 (Tuples, fixed arrays and vectors) describes; an unsigned index
needs `as i64`.

Strings have value semantics. `s += suffix` and `s.push(c)` update a writable
string and preserve earlier copies and iterators as snapshots. Unique storage
grows in amortized O(added length) time; `s + suffix` creates a new string.
`clear()` empties a writable string. Indexed assignment is refused with
`E_STRING_INDEX_ASSIGN`. `s.iter()` yields scalars in linear time without
first building a vector. `find(needle)` and `find_from(needle, start)` return
scalar positions; the latter searches from `start` without copying the tail.
The clamping `slice`, `char_at`, `chars`, `char_count_utf8`,
`codepoint_at_utf8` and whole-string classification aliases are absent.

Character classification belongs to `char`: `is_digit` means ASCII digits,
`is_letter` means Unicode Alphabetic, and `is_alphanumeric` is their union.
`is_whitespace`, `is_upper`, `is_lower`, `is_punctuation`, `is_control` and
`is_ascii` expose their Unicode or ASCII properties. `to_upper`, `to_lower`
and `to_title` return a single scalar, leaving it unchanged when the full
mapping expands; string case conversion performs full mapping. `to_digit`
accepts radices 2 through 36 and returns `Option<i64>`. `len_utf8` reports a
scalar's encoded width. `as u32`, `as i64`, `as_u32()` and `as_i64()` preserve
the scalar value. Casts to 8-bit or 16-bit integers are refused; use an exact
integer conversion such as `(c as u32).try_to_u8()`. Every integer type has
`try_to_char()`, returning `None` for a negative value, surrogate or value
above U+10FFFF. Integer `as char` casts remain refused. `std.text.unicode`
is replaced by these character methods and string scalar access.

`x[a..b]`, `x[a..]`, `x[..b]` and `x[..]` select a range: a string slice is a
fresh owned string of codepoints, a bytes slice is an independent handle onto
the same buffer, and a `Vec<T>` slice is a fresh vector holding a copy of each
selected element. An index or endpoint outside the value reports
`IndexOutOfBounds` and releases the live owners on the way out. Because a Vec
slice copies its elements, a vector whose element type has no clone — a
`#[resource]` or `#[linear]` type, an opaque handle, a pipe half, a
generator — cannot be range-sliced; an owning removal moves those elements out
instead. `for c in s` walks a string's codepoints and `for b in raw` walks a
bytes value's bytes, in each case yielding the same element `s[i]` would.

**Borrowed elements (normative).** When a `Vec<T>` element type has no clone,
`for x in v` binds each element as a borrow of the slot the vector still owns,
and `v[i]` reads one the same way. The body may read the element and call its
borrowing methods; consuming it — moving it into another binding, passing it
to a consuming parameter, calling a `consume self` method, or returning it —
is refused, as is mutating or draining the vector while the loop holds it.
The loop holds the vector from its first iteration until it ends, by any
exit, so an exit from inside the loop may run a deferred action that drains
it, and code after the loop may take or replace it. Inside an actor, a call
to one of the actor's own methods while a loop or an element read holds one of
its fields is refused when the method names that field, directly or through
another of the actor's methods, since it may change the field; a method that
names only other fields may run. An owning removal moves
elements out. An element type with a clone keeps the per-iteration
independent copy, so existing loops are unchanged.

#### 3.10.6 Prelude (Automatically Imported)

The following are automatically available in every Hew module (see
`std/prelude.hew` and `std/builtins.hew`):

```text
// Built-in & prelude types (constructors via contextual `.Some`/`.None`, `.Ok`/`.Err`)
Option, Result, Never
string, bytes, Vec, HashMap, HashSet, Rc, Weak, Range
Task, Generator, Stream, Sink, Children, StartKeys, StartError
NodeId, ActorId, Location, NodeConfig, SourceLocation
PeerInfo, Visibility, Publication, PublishError, OffloadError
MetaKey, TraceContext, TraceId, SpanId
ActorError, SendFailure, SendError, Delivery, CallOutcome, OnFull, Mailbox, MailboxError
LinkError, NodeError, LookupError, ScopeFailure
MachineStepError, MachineStepInfo
CrashInfo, CrashAction, CrashNotification, CrashKind, DeliveryStage, DownTarget
LinkPartition, MonitorId, DownReason, DownNotification, MonitorRef

// Traits
Clone, Copy
Send
Debug, Display, Error, From, Index
Iterator, IntoIterator
Eq, PartialOrd, Ord, Hash, Machine
Add, Sub, Neg, Mul, Div, Rem, MulBy, DivBy

// Functions
print, println, to_string
panic, assert, abandon
sleep, sleep_until, deadline_remaining, exit, shutdown
stop, terminate, stopped, restarted
link, unlink, monitor, mailbox, policy, shed
```

#### 3.10.7 Typed Handles

Standard library functions return opaque typed handle objects. A handle is
released by its `close()` method or by scope-exit drop glue, whichever comes
first: a `#[resource]` handle is closed at scope exit (§3.7.8), and `close()`
is the way to release one early. A handle that is neither `#[resource]` nor
closed is a leak, so a new handle type carries the attribute.

Every acquisition and every operation that can fail reports it as a `Result`
(§3.10.3); there is no `try_`-prefixed twin beside any of these names.

| Type             | Created by                                 | Methods                                                                                                                              |
| ---------------- | ------------------------------------------ | ------------------------------------------------------------------------------------------------------------------------------------- |
| `http.Server`    | `http.listen(addr)` or `http.listen_with(addr, limits)` → `Result<Server, NetError>` | `.incoming()` → `Stream<http.Request>` (consumes the server; ends on a shutdown request), `.accept()` → `Result<http.Request, NetError>`, `.stop_accepting()`, `.cancel_connections()`, `.close()` |
| `http.Request` | `server.accept()` | `.path()`/`.method()` → `string`, `.body(encoding)` → `Result<string, NetError>`, `.header(name)` → `Result<Option<string>, NetError>`, `.headers()` → `Result<Vec<(string, string)>, NetError>`; `.respond*()` consumes the request; `.close()` abandons it |
| `client.Response` | `client.request/get/post` → `Result<Response, HttpError>` | `.status()`, `.body()` → `Result<string, HttpError>`, `.header(name)`/`.content_type()` → `Result<Option<string>, HttpError>`, `.headers()` → `Result<Vec<(string, string)>, HttpError>`, `.close()` |
| `net.Listener`   | `net.listen(addr) -> Result<Listener, NetError>` | `.accept()` → `Result<net.Connection, NetError>`, `.close()` |
| `net.Connection` | `listener.accept()` or `net.connect(addr)` | `.recv()` → `Option<bytes> fails fs.IoError`, `.send(data)` → `Result<(), SendError>`, `.finish()`, `.split()` → `(Stream<Result<bytes, fs.IoError>>, Sink<bytes>)`, `.set_read_timeout(timeout)`, `.set_write_timeout(timeout)`, `.close()` |
| `process.Child`  | `process.start(command) -> Result<Child, ProcessError>` | `.id()`, `.stdin()` → `Result<Sink<bytes>, ProcessError>`, `.stdout()`/`.stderr()` → `Result<Stream<Result<bytes, fs.IoError>>, ProcessError>`, `.wait()` → `Result<ExitStatus, ProcessError>`, `.try_wait()` → `Result<Option<ExitStatus>, ProcessError>`, `.terminate()`, `.kill()` → `Result<(), ProcessError>`, `.close()` (§6.4.7) |

Handle types are opaque — their internal representation is not accessible.
They can be stored in variables, passed as function arguments, and
returned from functions. Opaque resource handles are affine: a second binding
transfers ownership rather than creating another closer. `is` compares handle
identity, and each method's declared receiver controls borrowing, mutation or
consumption. The actor ownership rules of §3.9.6 still apply.

`net.Listener.accept()` and `net.Connection.recv()` are plain suspending
calls (§4.0): they park the calling execution context rather than blocking
its thread, and they carry no `await`. Each ends at the earlier of the
socket's own read or write timeout and the ambient deadline (§4.5.1); there
is no expression timeout combinator.

#### 3.10.8 Regular Expressions

`std.text.regex` is shipped. It compiles patterns and supports matching,
replacement, indexed and named captures, and multi-match capture tables.
In a match arm, a regex binds one visible match object with `as`. Its named
groups are fields of that object, in scope in the guard and the arm body. A
group that participates on every path is a `string` field. A group inside an
alternative or a possibly empty repetition is an `Option<string>` field. A
participating group can capture an empty string.

```hew,ignore
fn greet(line: string) -> string {
    match line {
        re"^hello (?P<name>[A-Za-z]+)$" as m => f"Hello, {m.name}!",
        _ => "Hello!",
    }
}
```

Capture names must be valid Hew field names. Only the object's name enters
scope, so a group name never shadows or collides with another binding.
A pattern with zero named groups still accepts `as m`, binding an empty
match record with no fields. Each `as m` arm synthesizes a private anonymous
record type for that arm: its capture fields (`string` or `Option<string>`)
can be returned or passed to other functions, while the whole match record has
no public nominal type name outside the arm. In an OR-pattern of regex
alternatives (`re"..." as m | re"..." as m`), every alternative must bind the
same match name and produce the same set of named capture fields with matching
field types (`string` vs `Option<string>`), regardless of group order or
unnamed groups in each alternative.

`regex.Pattern` is a `#[resource]`-annotated type with RAII handles (§3.7.8):
`close()` releases early, and the implicit scope-exit drop covers the rest.
`regex.new(pattern)` returns a checked `Result<Pattern, RegexError>`. Invalid
patterns return `RegexError.InvalidPattern`; `expect` is an explicit caller
choice. `Pattern.find(input)` returns `Option<string>`, distinguishing no
match from a matched empty string.

**A `re"..."` literal is also a match-arm pattern (normative, D469).** Each
literal in a module compiles once, in that module's entry prologue, into a
private compiled-pattern table; a match arm tests the scrutinee — a borrowed
`string` — against its compiled handle. A module using a regex-literal arm
must have an entry callable (`main` or an exported entry point) to host that
prologue. An arm written `re"..." as m` binds `m`, the match object, in its
arm, guard included; each named group `(?P<name>...)` is the field `m.name`.
The field is a `string` when every match fills the group, and
`Option<string>` when an enclosing alternative or repetition can skip it; a
present but empty capture is `""`. A group name must be a Hew identifier. An
arm without `as` binds nothing, and no group name is ever bound on its own.

```hew
fn classify(s: string) -> i64 {
    match s {
        re"^[0-9]+$" => 0,
        re"^[a-zA-Z]+$" => 1,
        _ => 2,
    }
}

fn main() {
    println(classify("123"));
    println(classify("abc"));
    println(classify("a1b2"));
}
```

---

## 3.11 `machine` Types

A `machine` is a **value type** holding one state from a closed set, with
compiler-checked rules mapping a `(state, event)` pair to the next state. It
compiles to a tagged union with a generated `step()` method. Machines are not
actors: they are pure data, like enums with per-state fields, and a machine
owns no thread, mailbox or output queue.

> **Detailed specification:** See [`docs/specs/MACHINE-SPEC.md`](MACHINE-SPEC.md)
> for the full normative reference.

**Design pillars:**

- **Value semantics** — a machine is a tagged union (like `enum`), not a
  reference type.
- **Exhaustiveness** — every `(state, event)` pair is covered by an explicit
  rule, a wildcard rule, or `default { state }`.
- **Ordinary storage** — a state tag plus its payload, with normal ownership
  for heap values and output collections.

### 3.11.1 Declaration Syntax

A machine body contains members: the mandatory `events`
header, the optional `emits` header, the `state` declarations, the `on` rules,
and an optional `default`. A rule whose body is braced is self-delimiting; one
without a body ends with `;`, like every other bodyless member.

```hew
machine Door {
    events {
        Open { by: string; }
        Close;
    }

    emits {
        Announce { text: string; }
    }

    state Shut;
    state Ajar {
        by: string;
        entry {
            emit Announce { text: "opened by " + state.by };
        }
    }

    on Open { by }: Shut => Ajar { by: by }
    on Close: Ajar => Shut;

    default { state }
}

fn main() {
    var door: Door = .Shut;
    let report = door.step(.Open { by: "sam" }).expect("machine step failed");
    for output in report.outputs {
        match output {
            .Announce { text } => println(text),   // opened by sam
        }
    }
    println(door.state_name());                    // Ajar
}
```

`events` declares the input vocabulary; `emits` declares a separate output
vocabulary. A state is a unit (`state Shut;`) or carries named fields, and a
fielded state may declare `entry` and `exit` hooks (§3.11.5). A rule head is
`on Event: Source => Target`, optionally with a payload head binding
(`on Open { by }:`), `reenter`, and a `when` guard. The head binding names
event fields in braces, as the record pattern `.Open { by }` does, and binds
each to a local of the same name in the rule's guard and body; the retired `on Open(by):` is refused with
`E_EVENT_HEAD_PARENS` and a fix-it.

**Surface spelling** (an illustration of what `hew-parser` accepts, not a
normative grammar — see §12):

```ebnf
MachineDecl    = "machine" Ident MachineParams? WhereClause? "{"
                   EventsHeader
                   [ EmitsHeader ]
                   { StateDecl }
                   { TransitionDecl }
                   [ DefaultArm ]
                 "}" ;

MachineParams  = "<" [ TypeParam { "," TypeParam } ]
                     { "," "const" Ident ":" "usize" [ "=" ConstExpr ] } ">" ;

EventsHeader   = "events" "{" { EventDecl } "}" ;
EventDecl      = Ident ( ";" | "{" FieldList "}" ) ;
FieldList      = { Ident ":" Type ";" } ;
EmitsHeader    = "emits" "{" { EventDecl } "}" ;

StateDecl      = LeafState | CompositeState ;
LeafState      = "state" Ident ( ";" | "{"
                   { Ident ":" Type ";" }          (* field declarations *)
                   [ "entry" Block ]                (* entry hook *)
                   [ "exit"  Block ]                (* exit hook  *)
                 "}" ) ;
CompositeState = "state" Ident "{"
                   { Ident ":" Type ";" }          (* shared fields *)
                   [ "entry" Block ] [ "exit" Block ]
                   { [ "initial" ] LeafState }     (* exactly one initial *)
                   { TransitionDecl }               (* parent-level rules *)
                 "}" ;

TransitionDecl = "on" Ident [ "{" Ident { "," Ident } "}" ] ":"
                 StatePattern "=>" StatePattern
                 [ "reenter" ] [ "when" Expr ] TransitionBody ;
TransitionBody = ";" | "{" FieldInitList "}" | Block ;
StatePattern   = Ident | "_" ;
DefaultArm     = "default" "{" "state" "}" ;

(* Emit expression, usable in transition bodies and entry/exit blocks: *)
EmitExpr = "emit" Ident ( "{" FieldInitList "}" )? ;
```

**Visualisation:** `hew machine diagram <file.hew>` renders any `machine`
declaration as a Mermaid state diagram, Graphviz DOT, or JSON schema. The
command runs the static checks before rendering, so it doubles as a structural
validator.

The diagram preserves authored compound and parallel-region boundaries, child
initializers, guards, actions and entry/exit hooks. Rules stay at their authored
scope rather than expanding into every possible active configuration. There is
no root entry arrow: callers construct the initial machine value explicitly.
JSON includes declaration IDs, parent IDs and formatted source logic;
`--machine` accepts a qualified imported name when simple names are ambiguous.

```
hew machine diagram                                     # the enclosing package
hew machine diagram traffic_light.hew                   # Mermaid (default)
hew machine diagram traffic_light.hew --format dot      # Graphviz DOT
hew machine diagram traffic_light.hew --format json     # JSON schema
hew machine diagram traffic_light.hew --machine Name    # filter one machine
hew machine diagram traffic_light.hew --no-check        # skip the checks
```

### 3.11.2 Constraints

A machine declares at least one state and one input event. Every state/input
pair needs an explicit rule, a source wildcard or `default { state }`. Guarded
rules require an unconditional fallback at the same or a lower priority. Rules
after an unconditional fallback at the same priority are unreachable. A fixed
target must be constructed on every normal path with all payload fields
initialized.

Machine evaluation is synchronous and pure: guards, transition bodies, hooks
and their transitive helpers may compute and mutate local value data, but
cannot perform I/O, interact with actors, spawn, suspend or access unsafe
memory. Releasing a `#[resource]` runs its `close` and abandoning a `#[linear]`
value runs its `#[on(abandon)]` hook, so the `close` or `#[on(abandon)]` hook of
every resource or linear value a transition or its helpers can reach is judged
like any other call. An unknown or indirect call has no purity proof and is
rejected. Checked computation faults remain possible.

**A machine holds only data.** The code that steps a machine owns its
resources; the machine itself does not. A state, event or output type that
reaches a `#[resource]`, `#[linear]` or `#[opaque]` type — directly, or
through a field, an `Option`, a collection or an `Rc` — is refused at the
declaration, naming the machine, the state, event or output, the field and
the type. A machine that tracks a resource holds an identifier for it, and the
actor that steps the machine holds the resource.

The native evaluator admits ordinary concrete machines, generic machines (each
concrete instantiation must support the staged copy, so an argument with none
is refused at the transition that takes it), `usize` const parameters, and
nested composite and parallel state blocks (§3.11.9). Additional source forms
are not yet admitted by this execution path; parser or diagram support for a
form is not evidence of executable support.

### 3.11.3 Transition Bodies

Inside a rule the compiler binds two implicit names, and only these two:

| Binding | Type              | Meaning                                       |
| ------- | ----------------- | --------------------------------------------- |
| `state` | source state type | Fields of the current (source) state          |
| `event` | event payload     | Payload fields of the incoming event (if any) |

`self` is the receiver of an actor or a method. It is not bound in a machine
body — writing it is refused with `E_MACHINE_SELF`, which names `state`.

A rule head already says which state the transition produces, so the body says
only what the head cannot. There are three forms.

**A unit target takes no body.** The rule ends with `;`:

```hew
machine Switch {
    events {
        Toggle;
    }

    state Off;
    state On;

    on Toggle: Off => On;
    on Toggle: On => Off;
}

fn main() {
    var switch: Switch = .Off;
    let _ = switch.step(.Toggle).expect("machine step failed");
    println(switch.state_name()); // On
}
```

**A fielded target takes the field list, with the target elided.** The braces
hold field initializers, nothing else:

```hew
machine Elevator {
    events {
        GoTo { floor: i64; }
        Arrive;
    }

    state Stopped { floor: i64; }
    state Moving { from: i64; to: i64; }

    on GoTo: Stopped => Moving { from: state.floor, to: event.floor }
    on Arrive: Moving => Stopped { floor: state.to }

    default { state }
}

fn main() {
    var lift: Elevator = .Stopped { floor: 1 };
    let _ = lift.step(.GoTo { floor: 4 }).expect("machine step failed");
    println(lift.state_name()); // Moving
    let _ = lift.step(.Arrive).expect("machine step failed");
    match lift {
        .Stopped { floor } => println(f"stopped at {floor}"), // stopped at 4
        _ => println("moving"),
    }
}
```

**The field list takes the record spread of §3.1**, so a transition writes only
what it changes and `..state` carries the rest:

```hew
machine Till {
    events {
        Sale;
    }

    state Empty;
    state Filled { count: i64; label: string; }

    on Sale: Empty => Filled { count: 1, label: "open" }
    on Sale: Filled => Filled reenter { ..state, count: state.count + 1 }

    default { state }
}

fn main() {
    var till: Till = .Empty;
    let _ = till.step(.Sale).expect("machine step failed");
    let _ = till.step(.Sale).expect("machine step failed");
    match till {
        .Filled { count, label } => println(f"{label}={count}"), // open=2
        .Empty => println("empty"),
    }
}
```

**An expression body computes the state value.** This is the form for a
wildcard target (§3.11.4), for a rule that also emits outputs, and for the
identity `{ state }` that keeps a fielded state unchanged. The body's final
expression is the next state, and a state is named bare inside the machine that
declares it:

```hew
machine Meter {
    events {
        Reading { value: i64; }
    }
    emits {
        Alarm { value: i64; }
    }

    state Watching { peak: i64; }

    on Reading: Watching => Watching when event.value > state.peak {
        emit Alarm { value: event.value };
        Watching { peak: event.value }
    }
    on Reading: Watching => Watching {
        state
    }
}

fn main() {
    var meter: Meter = .Watching { peak: 0 };
    let report = meter.step(.Reading { value: 7 }).expect("machine step failed");
    for output in report.outputs {
        match output {
            .Alarm { value } => println(f"alarm at {value}"), // alarm at 7
        }
    }
    let quiet = meter.step(.Reading { value: 3 }).expect("machine step failed");
    println(f"outputs={quiet.outputs.len()}"); // outputs=0
}
```

A body that is nothing but the target the head already named — `=> Ajar { Ajar
{ by: by } }`, `=> Shut { .Shut }`, `=> Shut { Door.Shut }` — is refused with
`E_MACHINE_REDUNDANT_TARGET`. Write the field list, or no body at all.

**State names are not variants (normative).** The name after `=>` in a rule
head is a state name in the machine's own namespace, resolved against the
machine's `state` declarations. It is not an enum variant in expression
position, so the variant-spelling rule of §3.1 does not reach it and
`on Toggle: Off => On;` is well formed as written. A machine's states desugar
to an enum below the surface, and that desugar — not the source spelling — owns
their identity. Outside the declaring machine, a state is written `Door.Shut`
or, where the expected type is the machine, `.Shut` (§3.1).

### 3.11.4 Guards, Wildcards and Priority

A rule may carry a boolean guard after the target, written `when <expr>`.
Guards are evaluated in declaration order; the first rule whose event and
source state match *and* whose guard passes fires.

`_` in the source position matches any state. `_` in the target position means
the body produces a value of the machine type — any state, not a fixed one. The
identity rule `on E: _ => _ { state }` keeps the current state as a value.

```hew
machine Conn {
    events {
        Start;
        Bump;
        Kill;
    }

    state Idle;
    state Live { hits: i64; }
    state Dead;

    on Start: Idle => Live { hits: 0 }
    on Bump: Live => _ {
        if state.hits + 1 >= 3 {
            Dead
        } else {
            Live { hits: state.hits + 1 }
        }
    }
    on Kill: _ => Dead;

    default { state }
}

fn main() {
    var conn: Conn = .Idle;
    let _ = conn.step(.Start).expect("machine step failed");
    let _ = conn.step(.Bump).expect("machine step failed");
    let _ = conn.step(.Bump).expect("machine step failed");
    println(conn.state_name()); // Live
    let _ = conn.step(.Bump).expect("machine step failed");
    println(conn.state_name()); // Dead
}
```

Priority order (highest to lowest):

1. Explicit rules (specific source state, no wildcard)
2. Wildcard-source rules
3. The `default` handler

A specific rule always wins over a wildcard for the same event. Guard success
selects a rule; guards alone never establish coverage.

### 3.11.5 Hooks and Reentry

A state may declare `entry` and `exit` blocks. They see the same `state` and
`event` bindings as a transition body and may emit outputs and mutate the
staged payload.

For a fixed target that changes state, evaluation order is exit, transition
body, entry. A fixed same-state target runs only its body, unless the rule says
`reenter`, which runs exit and entry as well. A wildcard target **always** runs
exit, body and entry, including when the body produces the source state's tag;
`reenter` is allowed and redundant there. Hook selection therefore never
speculates about, or repeats, an unevaluated body.

Source exit mutations are visible to the transition body; destination entry
mutations become part of the committed state. Output order follows evaluation
order across hooks and body.

### 3.11.6 Generated API

Each `machine Name` becomes an ordinary state enum and methods, with these
companion types:

| Generated item        | Behaviour                                                            |
| --------------------- | -------------------------------------------------------------------- |
| `Name.Event`          | Typed input variants from `events`                                   |
| `NameOutput`          | Separate typed output variants from `emits`                          |
| `NameStepDisposition` | `Taken` for an explicit rule; `Ignored` for the default fallback     |
| `NameStep`            | Must-use report: `outputs: Vec<NameOutput>`, `disposition`, `input: string`, and `rules: Vec<i64>` |
| `m.step(event, limit: 1024)` | Returns `Result<NameStep, MachineStepError>`, committing `m` on success; `limit` defaults to 1024 |
| `m.state_name()`      | Returns the current state tag as a string                            |

`emit` appends output data in evaluation order; it never feeds an input event
back in or performs the represented work. A unit output is emitted by its name
alone, `emit Ready;`; `emit Ready {}` is refused (`E_EMPTY_KEY_BRACES`). Without an `emits` header,
`NameOutput` is an empty enum and the report's vector is empty. There is no
dummy output variant and no hidden queue.

The step copies the current owning value into staged evaluation. A checked
fault before commit leaves the caller's state unchanged and releases the
candidate and any collected outputs. Successful output values remain valid
independently of later state changes or the machine's lifetime.

**Pattern matching** — machine values destructure in `match`, `if let`,
`while let`, and function parameters exactly like enums:

```hew
machine Breaker {
    events {
        Trip;
        Reset;
    }
    state Closed { failures: i64; }
    state Open;
    on Trip: Closed => Open;
    on Reset: Open => Closed { failures: 0 }
    default { state }
}

fn describe(breaker: Breaker) -> string {
    match breaker {
        .Closed { failures } => f"failures = {failures}",
        .Open => "open",
    }
}

fn main() {
    println(describe(.Closed { failures: 2 })); // failures = 2
    println(describe(.Open)); // open
}
```

### 3.11.7 Using Machines Inside Actors

Machines are values, so they are commonly held as actor fields:

```hew
machine Tcp {
    events {
        Connect;
        Close;
    }

    state Closed;
    state Established { port: i64; }

    on Connect: Closed => Established { port: 8080 }
    on Close: Established => Closed;

    default { state }
}

actor ConnectionManager {
    var tcp: Tcp = .Closed;

    receive fn handle(event: Tcp.Event) {
        let _report = tcp.step(event).expect("machine step failed");
        match tcp {
            .Established { port } => println(f"established on {port}"),
            .Closed => println("closed"),
        }
    }
}

fn main() {
    let manager = spawn ConnectionManager;
    let _ = manager.handle(.Connect); // established on 8080
    let _ = manager.handle(.Close); // closed
}
```

Because `machine` is a value type, assigning a machine variable copies it. A
successful `step()` updates its receiver and returns a report. Actor and
supervisor composition satisfies its ordinary value ownership and lifecycle
contracts; embedding a machine introduces no second runtime, and it does not
move the surrounding actor's effects into `step`.

### 3.11.8 Type System Integration

- A machine type is a nominal type; it does not implicitly unify with any
  `enum` or other machine.
- Machines satisfy `Send` if all their state fields satisfy `Send`
  (same rule as records).
- Machines can be used as type parameters wherever the bound permits.
- A machine declaration may itself be generic (`machine Lifecycle<T> { ... }`);
  see §3.11.2 for the type arguments the evaluator admits.

### 3.11.9 Const Parameters and Composite States

**Const parameters.** A machine may declare `usize` const parameters after its
type parameters. A const parameter names a fixed value of the declaration,
visible in guards, transition bodies and hooks like an immutable binding. Its
value is its declared default; a type annotation cannot spell const arguments,
so a const parameter without a default is refused where it is declared. A body
binding that reuses a const parameter's name is refused rather than shading it.

```hew
machine Retry<const MAX: usize = 3> {
    events {
        Fail;
    }

    state Trying { attempts: usize; }
    state Exhausted;

    on Fail: Trying => Trying when state.attempts + 1 < MAX { attempts: state.attempts + 1 }
    on Fail: Trying => Exhausted;
    on Fail: Exhausted => Exhausted reenter;
}
```

**Composite states.** A `state` block that declares substates is a composite
state: a grouping name, not a live state. Its direct children may be leaves or
further composites. Exactly one direct child is marked `initial`. A target
naming a composite follows initial children recursively until it reaches a
leaf. State names remain unique within the machine; qualified source and
target heads must follow the declared ancestry.

A compound's fields are inherited by every descendant leaf. Redeclaring an
inherited field is refused. Parentage and transition domains are checked before
the machine generates ordinary enums and methods.

- The active leaf's rules have priority, followed by its nearest ancestor's
  rules, successively broader ancestors and machine-wide wildcard rules. A
  guarded rule retains broader rules as fallback; an unconditional rule ends
  fallback. Source order decides priority among rules at the same level.
- A named transition retains the nearest common ancestor of source and target.
  It exits descendants from the leaf outwards, evaluates the body once, then
  enters the target branch from outside in. Shared ancestors run neither hook.
- Targeting an active ancestor descends through its initial children, exiting
  and entering its descendants even when the initial leaf is already active.
  The target compound itself runs hooks only for `reenter`. A fixed
  leaf self-transition runs no hooks unless marked `reenter`. Reentry of an
  active composite exits and enters that composite as well as its descendants.

A computed `_` target exits the full active branch before the body runs, then
enters the full branch returned by its single evaluation. Even same-leaf and
sibling returns exit and re-enter shared compounds. This differs from named
sibling targets, which retain common ancestors. Existing intra-compound `_`
transitions that depend on skipping compound hooks should use a named target.

```hew
machine Session {
    events {
        Open;
        Authed;
        Close;
    }

    emits {
        Trace { text: string; }
    }

    state Closed;
    state Kicked;

    state Live {
        entry {
            emit Trace { text: "Live.entry" };
        }
        exit {
            emit Trace { text: "Live.exit" };
        }
        initial state Authing;
        state Active;

        on Close: _ => Closed;
    }

    on Open: Closed => Live; // enters Authing
    on Authed: Authing => Active; // no composite hook
    on Close: Active => Kicked; // beats the parent Close rule

    default { state }
}
```

`hew machine diagram` draws nested groups. Its JSON form retains each state's
qualified `path` and `parent`, and a `composites` array naming each compound,
its direct members and its initial child. Parallel regions have distinct scoped
IDs, and history/reentry intent appears on the authored transition edges.

---

## 4. Effects, IO, and Async Semantics

Actors are independent failure domains. Structured tasks run concurrent work
whose lifetime is bounded by its parent. Ordinary calls wait for their result;
`fork` starts concurrent work and `await` joins tasks.

### 4.0 Suspension (normative)

Suspension is an inferred callable effect. A named function or closure that
reaches a suspending operation suspends; the call is still written `f(x)`.
There is no `async fn` declaration or `await` on an ordinary call.

**Callable parameters are transparent.** A call to a function that takes a
callable parameter waits only when the argument passed for it waits. The
compiler infers this at each call site: `apply(x, |v| v + 1)` does not wait,
and `apply(x, |v| cache.get(v).expect("cache"))` does, because its argument
asks an actor. A plain `fn(...) -> T` parameter accepts either argument.
For direct calls, writing `fn[suspends](...) -> T` on a parameter is optional
and states that waiting arguments are expected; it does not make the call wait
when the argument does not, nor does it turn a transparent parameter into a
stored slot. When the body stores a callable parameter in a non-waiting slot,
returns it as one or forks it directly (`fork f()` or `fork { f() }`), that
use constrains the parameter against waiting arguments, and a waiting argument
is refused. A callable held in a `fn[send, suspends](...) -> T` stored slot
(such as the `Vec<fn[send, suspends]() -> Result<T, E>>` passed to `first_ok`
in §3.8.6) keeps its stored waiting contract and may be forked directly or
passed into a forked helper function.

```hew,ignore
fn retry<T>(times: i64, attempt: fn() -> Option<T>) -> Option<T> {
    for _ in 0..times {
        if let .Some(value) = attempt() { return .Some(value); }
    }
    .None
}

impl Hash for Key {
    fn hash(self) -> i64 {
        // The argument does not wait, so neither does this call, and a
        // runtime-called hook may make it.
        match retry(1, || .Some(self.id)) {
            .Some(id) => id,
            .None => 0,
        }
    }
}
```

**Stored callables state their effect.** A callable type written at a data
boundary that holds the value — a field, an element type, a return type or an
annotated binding — specifies its effect. `fn(...) -> T` there is non-waiting
and `fn[suspends](...) -> T` may wait. The qualifier composes with the callable
capabilities in §3.8.6. A non-waiting callable can fill a waiting slot, but the
reverse is rejected.

**Code that must not wait.** Two forms state that code never waits:

- `#[nowait]` on a function declaration: the body and everything it calls,
  callbacks included, never wait. A waiting callback is refused. On a
  `receive fn` or `receive gen fn` this constrains the handler body.
  The caller can still wait for delivery, completion or a stream item.
- `fn[nowait](...) -> T` on a parameter: that callback may not wait, even
  when the function that takes it waits elsewhere.

A deferred body (§4.5), a runtime-called hook (§3.6), a resource's `close`
(§3.7.8) and an interceptor outside `call.proceed()` (§2.1.4) never wait either. Each constraint is
checked in both directions: a waiting call inside code that must not wait, and
a waiting argument passed where no wait is allowed. The error is reported at
the call where the constraint originated, the waiting call or the argument
that waits, with a note naming the other end.

```hew,ignore
#[nowait]
fn checksum(items: Vec<i64>, weigh: fn(i64) -> i64) -> i64 {
    var sum = 0;
    for item in items { sum += weigh(item); }
    sum
}

fn with_cleanup(work: fn(), cleanup: fn[nowait]()) {
    defer cleanup();     // a deferred body never waits
    work();              // waits when the caller's `work` waits
}
```

**Generics and trait methods.** Called directly or through a generic bound, a
trait method waits per instantiation: with `fn total<S: Source>(s: S)`,
`total(local)` need not wait while `total(remote)` does. An error that an
instantiation causes is reported where the caller supplies the type or value,
with a note into the generic body, never as a bare error inside the generic
code. Through `dyn Trait` the implementation is not known, so a method may
wait only when the trait declares it `fn[suspends]`, as in
`trait Source { fn[suspends] read(self) -> i64; }`; an implementation that
waits cannot fill a slot the trait declares non-waiting (§3.8.2). The traits
whose methods the runtime calls never wait, whatever the instantiation
(§3.6).

Waiting for actor completion, task results, pipe input, timers
and suspending I/O uses the caller's execution context. For example,
`sleep(1s)`, `fs.read(path)` and `rx.recv()` are plain calls. The compiler
rejects suspension in a context that cannot support it, including a deferred
body. `await` is reserved for `Task<T>` and `Vec<Task<T>>` (§4.4).

### 4.1 The Task Type

`Task<T>` denotes an inferred scoped handle and cannot be written as a type
annotation. It owns a concurrent computation whose ordinary result has type `T`.
It is affine and cannot be sent as an actor message. Its owner may join it
once. The task may be pending, running, completed with a value, cancelled or
faulted; cancellation and faults are structured outcomes, not extra variants
inserted into `T`.

Tasks do not share mutable parent state. Their captures must satisfy the
owning transfer contracts of §4.3. Scheduling is an implementation detail;
source code does not select an OS thread or a coroutine substrate.

### 4.2 Scope: Structured Concurrency Boundary

`scope { ... }` is an expression. Its tail supplies its value; no tail means
unit. Before delivering the value, the scope drains its children and completes
its cleanup. It can be used in a binding, return value or select-arm body.

```hew
fn square(n: i64) -> i64 { n * n }

fn main() {
    let total = scope {
        let first = fork square(3);
        let second = fork square(4);
        (await first) + (await second)
    };
    println(total);
}
```

Every callable also supplies an implicit task lifetime. An explicit `scope`
creates a narrower boundary; `fork` does not require a redundant explicit
scope around every function body. A task cannot escape the lifetime that owns
it, including through an aggregate returned as a scope's value.

Normal exit waits for unfinished children. A structured fault or cancellation
cancels and drains affected children before releasing parent-owned resources.
An ordinary child `Err(e)` is a value, not a scope-cancellation trigger.

A handler attached directly to a scope recovers a structured failure:

```hew
fn main() {
    let answer = scope within 20ms {
        sleep(1s);
        42
    } handle failure {
        0
    };
    println(answer);
}
```

The failure binding has type `ScopeFailure`, with `Deadline` and `Fault`
cases. Its message preserves application text, falling back to the fault kind
when no text was supplied. Additional cleanup failures follow in order, without
CLI report framing or an added trailing newline. When the active heap budget
cannot retain this diagnostic text, the message is empty so recovery can still
proceed. The handler runs after the scope's children and cleanup have settled
and must produce the scope's value type or diverge. A scope or a handler whose
value is a local of the enclosing code leaves that local usable afterwards, as
any other block does; a value that cannot be copied moves out. Cancellation
inherited from a parent continues outward; an inner handler cannot clear it. It
does not intercept an ordinary `Err` returned by the scope body.
To handle that Result, first bind the scope's result and apply ordinary
Result `handle` to the binding (§2.2.1).

A `within` expiry also bounds actor requests made in that scope (§2.1.1).
The request budget can outlive the caller as metadata of a claimed handler;
it does not extend the caller's task lifetime.

### 4.3 Spawning Child Tasks

```ebnf
Scope     = "scope" [ "within" Expr ] Block ;
ForkChild = "fork" ( CallExpr | Block | BatchCalls ) ;
```

`fork call(args)` starts a call and produces `Task<T>` for the call's result
`T`. `fork { ... }` starts a body with its own return context. Arguments and
captures are acquired before the child uses them: ordinary data gets an
independent value, while an affine owner transfers to the child. The child
cannot retain a borrowed parent resource or view beyond its borrow.

A resource transferred into a child receives automatic cleanup on normal,
fault and cancellation paths. Its `close(consume self)` returns unit. Linear
values retain their must-consume obligation; a child shape that cannot meet it
is rejected (§3.7.8). Actor state is not shared mutable capture storage.

An unbound `fork` gives up direct access to the result, but its parent still
drains the child. It is not detached work, and discarding its handle does not
suppress a structured fault. A child leaves its scope once it has finished
and its handle is gone, whether or not the scope forks again: an awaited
child leaves when its await ends, and a discarded child releases its result
as it finishes. A `close` that fails there is reported when the scope exits.
A child that failed stays until the scope reports its fault, and a discarded
result whose release can suspend is released at the scope's exit. When the
child's result is a Result, a bare `fork` statement is `E_RESULT_DROPPED`:
await the task, or write
`let _ = fork call();` to record a deliberate discard. A forked actor call
whose handler declares no failure is exempt, because the runtime reports an
actor that crashes.

### 4.4 Awaiting Tasks

`await` preserves the result type exactly:

```text
await : Task<T> -> T
await : Vec<Task<T>> -> Vec<T>
```

For a pending task it suspends until completion; for a completed task it
extracts the value. It consumes the task's ownership. Vector await joins every
task and returns values in vector order, not completion order.

| Operand | Ordinary result |
| --- | --- |
| `Task<i64>` | `i64` |
| `Task<Result<T, E>>` | `Result<T, E>` |
| `Vec<Task<Result<T, E>>>` | `Vec<Result<T, E>>` |

There is no implicit `Ok` wrapper and no automatic Result flattening.
`await task?` applies `?` to the awaited value, as does `(await task)?`, when
`T` is an Option or Result accepted by `?`; `await fork work()?` does the same
for a forked call. An ordinary unary prefix keeps its usual operand
propagation: `-number()?` negates the successful number. It is not a cancellation-handling operator. Task faults and cancellation
follow the structured scope path (§4.5).

```hew
fn square(n: i64) -> i64 { n * n }

fn main() {
    var tasks = [fork square(3)];
    tasks.push(fork square(4));
    let values = await tasks;
    for value in values { println(value); }
}
```

**Batch fork.** `fork [a(), b()]` starts homogeneous calls and returns
`Task<Vec<T>>`. `fork (a(), b())` starts calls with a tuple result and returns
one task over that tuple. `await fork [a(), b()]` joins that batch. This differs
from a vector containing separate task handles, but both preserve their
ordinary result values.

Actor handles, actor-call results and stream operations are not await operands.
A concurrent actor call is `fork worker.compute(x)`; the task result is the
actor completion envelope. Actor termination uses `stop` or `stopped`, and
stream iteration uses plain `for` (§4.10, §4.12).

### 4.5 Cancellation

Cancellation is cooperative. A scope cancels affected children when a child
faults, an enclosing lifetime is cancelled, or its `within` deadline expires.
A fault in a fork cancels the scope body too, including a body parked on a
wait. Its deferred actions run before the scope delivers the fault.
A `select` also cancels its losing arms (§4.11.1). Ordinary `Err` values do not
trigger these transitions.

Cancellation is observed at suspending calls, task waits and compiler-inserted
safepoints at loop headers and non-leaf function entry. A function with no
loop whose callees are all such functions performs bounded work, so neither
it nor a call tree made only of such functions has a structural poll; a
recursive function always keeps its entry poll. A deadline that expires
inside such a tree is observed at the next safepoint after it returns.
The scheduler checks cancellation after each budget of 4000 structural polls;
nested and recursive calls share the same budget. When other work is runnable,
a spent budget also yields the current continuation. Deferred actions and their
callees suppress structural polls and run to completion. Extern calls contain
no polls, so a long extern call delays cancellation and scheduling until it
returns. This is not preemption of an arbitrary instruction. The scope
waits for cancelled children to drain before returning or running its attached
failure handler. Nested lifetimes receive the cancellation; unrelated actors
do not become children of that scope.

Cancelling an actor call withdraws unclaimed work or abandons a claimed
handler's reply (§2.1.1). It never makes the receiving actor a child of the
caller's cancellation scope.

Cleanup follows explicit ownership edges. Deferred actions and resource closes
run according to their contracts; Hew has no user-defined `Drop` implementation
(§3.7.3). A deferred action cannot return from its enclosing function, propagate
with `?`, or suspend. Secondary cleanup failures remain observable without
replacing the primary failure.

There is no user cancellation-token API or cancellation opt-out attribute in
this surface. Programs must not rely on prompt cancellation of code that never
reaches a supported safepoint.

#### 4.5.1 Deadlines

A deadline is ambient. The deadline in force at any point is the earliest of
the enclosing `scope within` expiries and, inside a receive handler, the
incoming expiry of the request being handled. The waiting operations whose
result is already a typed outcome draw on it: actor calls, one-way sends, stream
reads and the standard library's I/O — HTTP, TCP and TLS connect, read and
write, DNS, WebSocket and calls marked `#[offload]` or `#[blocking_on]`.
A function does not take a
deadline or cancellation parameter, and the standard library has no
process-wide timeout setter.

- **A sleep does not observe the incoming deadline.** `sleep(d)` and
  `sleep_until(t)` cannot fail and wait their full time; the next call, send,
  read or I/O after the deadline reports it. A lexical deadline still ends a
  sleep: a `scope within` cancels the region that contains it, and a `select`
  ends at its `after` arm. A handler that should stop sleeping at its
  incoming deadline bounds the sleep itself, with `sleep_until` the earlier of
  its wake time and the deadline, or with a `select`.
- **The deadline stays with the request.** It does not follow a one-shot
  timer, an `#[every]` handler, a one-way send or a `spawn` made inside the
  handler; those outlive the request (§2.1.2).

- **Per-call `timeout:` only shortens.** An operation that takes a `timeout:`
  argument ends at the earlier of that timeout and the ambient deadline. A
  per-call timeout can never extend the budget the caller was given.
- **`deadline_remaining()`** returns `Option<duration>`: the time left before
  the ambient deadline, `Some(0ns)` once an active deadline has elapsed, or
  `None` when no deadline is in force. A package that
  wraps a blocking C library reads it to pass the budget on, as a statement
  timeout or a socket option.
- **The caller's deadline is data to the callee.** A completion call carries
  the caller's deadline with the request. The callee's handler receives it as
  its incoming expiry (§2.1.1). The handler is not cancelled when that expiry
  passes; its later calls, sends, stream reads and I/O fail instead, each with its operation's
  visible deadline error — `ActorError.TimedOut` for a nested call, the
  `TimedOut` variant of an I/O error type — returned through the ordinary
  `Result`, so the handler decides what to do.
- **A claimed handler is never unwound.** Once a handler has claimed a
  message, nothing outside its actor cancels it: not the caller's expiry, not
  the caller's cancellation and not the caller's crash. The caller's wait ends;
  the handler runs to the end of its turn.
- **Expiry of the caller's own scope cancels the caller's waits** (§4.5).
  That cancellation stays inside the caller's actor.

```hew,ignore
import std.net.http.client;

actor Gateway {
    receive fn fetch(url: string) -> string fails client.HttpError {
        // Ends at the caller's deadline or after 2s, whichever is sooner.
        let response = client.get(url, timeout: 2s)?;
        response.body()?
    }
}
```

A socket's own read and write timeouts follow the same rule: a read ends at
the earlier of the socket's timeout and the ambient deadline.

There are no cancellation tokens. To stop waiting when some other event
happens, wait for both in a `select` (§4.11.1).


### 4.6 Error Handling in Tasks

Application errors and structured failures are different:

- A child returning `Result<T, E>` completes normally with that value, even
  when it is `Err(e)`. `await` delivers it unchanged.
- A child fault initiates structured cleanup and cancellation of the scope body and its siblings.
  It propagates unless a scope failure handler recovers it.
- Cancellation does not create an `Err` variant in an arbitrary task's result
  type. A scope handler can recover its own deadline or fault after cleanup;
  inherited parent cancellation still propagates (§4.2).

```hew
fn read_count(valid: bool) -> i64 fails string {
    if !valid { return error "count unavailable"; }
    7
}

fn main() {
    let result = scope {
        let task = fork read_count(false);
        await task
    };
    let count = result handle problem { 0 };
    println(count);
}
```

To collect application errors, return the joined Result values from the scope
and inspect them. The runtime does not synthesize a `ScopeError<E>` from child
application errors. `?` still targets its enclosing function or child body;
there is no scope-local implicit error return.

An unrecovered child fault escaping a receive handler faults that actor and
reaches its supervision policy. A handled actor-call error is an ordinary
Result in the caller; it does not transfer the callee's fault ownership.

### 4.7 IO and Effects

I/O uses ordinary calls and the operation's declared return type. For example,
`fs.read(path)` returns a Result; no `await` marks the call. Failure types belong
to each operation. Scope cancellation is not an implicit `Err(Cancelled)` added
to every I/O API.

```hew
import std.fs;

fn read_config(path: string) -> string fails fs.IoError {
    fs.read(path)?
}
```

A runtime may offload a blocking operation or park a continuation. This must
preserve the source suspension and cleanup contracts. An execution substrate
or readiness mechanism is not a separate public call spelling.

Waiting never holds a scheduler thread. A call that waits on a socket, a timer
or offloaded work suspends only its own task; the worker runs other tasks and
actors meanwhile. Cancelling the waiting task abandons the result, not an
effect the operating system has already begun.

Operations with no portable readiness, such as file system calls, name
resolution and blocking C libraries, use `#[offload]` for copied inputs or
`#[blocking_on]` for an exclusive resource loan (§3.9.1). Standard input,
sockets and timers wait on readiness instead.

Writes to standard output and standard error (`print`, `println`, `io.write`,
`io.write_err`) never wait for the terminal or pipe. Each copies its bytes into
one ordered queue shared by both streams and returns; the runtime writes the
queue in program order, so output from one task, and output ordered by a
message between tasks, appears in that order on either stream. A runtime fault
report joins the same queue, and the queue is written out before the process
exits or starts a child that inherits its output.

#### 4.7.1 Resource construction and confinement

A resource or service value carries its own authority. An application root
acquires the resources it needs and supplies them when constructing an actor
or component. Ordinary methods and helpers operate on those values; a separate
permission key is not passed beside each call.

`std.fs.open_read(path)` returns an owning `ReadFile`, and
`std.fs.open_write(path)` returns an owning `WriteFile`. These resources
retain the opened file, not its path. `ReadFile.read()` reads the remaining
bytes; `WriteFile.write(bytes)` advances the write cursor. Neither resource can
open another path or perform the other direction's operation. Moving or
replacing the original path does not redirect an already supplied resource.
Their ordinary consuming `close` methods also run through required cleanup.

`std.fs.open_read_dir(path)` and `std.fs.open_write_dir(path)` acquire
`ReadDir` and `WriteDir` resources over existing directories. A root retains
the opened directory object. Child operations accept relative paths beneath
that object; traversal above the root, absolute paths and escaping symlinks are refused.
Relative symlinks that stay within the supplied root are permitted. Renaming a
root does not redirect its authority to a replacement at the original path;
an operating system may refuse the rename while the root is open.

`ReadDir.read(path)` reads a child file's bytes, and `WriteDir.write(path, bytes)`
creates or truncates a child file. `subdir(path)` narrows either resource to an
existing child directory without changing its direction. `ReadDir.open_read`
and `WriteDir.open_write` return the ordinary directional file resources above.
Narrowed roots and opened files own independent handles and remain valid after
the parent closes. No directory operation grants the other direction or ambient
path access. Required cleanup consumes these resources just as it consumes
opened files; acquisition and narrowing do not suspend.

`#[confined]` on an actor or free function forbids transitive ambient authority
acquisition and opaque raw escapes. It takes no arguments. The compiler follows
checked calls, imported helpers, callable origins, selected trait
implementations, implicit iterator and value callbacks, constructed actors and
required cleanup. A generic library can be checked without its clients:
declaration-owned supplied parameters retain their authority obligations.
Concrete calls and actor constructions discharge those obligations using the
actual types and callable origins. Definite ambient acquisition and raw escapes
are rejected even in unused annotated bodies. Unknown concrete callables,
implementations or extern authority summaries are refused rather than assumed
safe.

Pending results, queued stream values and collection elements retain their own
cleanup effects. Placing a resource inside a service or container does not hide
its destructor, including during explicit close or destructive updates.

Erased callables, dynamic services and generators retain their checked source
origins through construction and forwarding. Confined execution and required
cleanup follow those concrete bodies and captures. A generator's early close
includes its producer's resource cleanup. Unknown origins remain refused.
Generic resource cleanup proves the close implementation's ordinary trait
arguments and associated-type bindings at each concrete application.

```hew,no_run
import std.fs;

#[confined]
actor Reader {
    let source: fs.ReadFile;
    receive fn read() -> Result<bytes, fs.IoError> {
        source.read()
    }
}

fn main() {
    let source = fs.open_read("orders.txt").expect("open orders");
    let reader = spawn Reader { source: source };
    let data = reader.read().expect("actor reply").expect("read orders");
    println(data.len());
    stop(reader);
    stopped(reader);
}
```

Supplied-service I/O is permitted inside the boundary. Acquiring a file from a
path, using standard input/output directly, acquiring host or global-registry
services, and calling an opaque user extern are refused. A dependency cannot
hide acquisition behind another helper, a callback or a destructor. Actor
confinement covers field defaults, initialization, receive handlers, ordinary
methods, lifecycle hooks and terminal field cleanup. Calling a supplied actor
service does not transfer the callee's private construction authority to its
caller. Constructing another actor inside a confined body checks the new
actor's construction and callbacks.

Confinement is independent of suspension and deterministic execution. Existing
`fn[suspends]` types retain their meaning; no public effect-row syntax is
introduced. An in-memory implementation can satisfy the same ordinary domain
trait as a native resource adapter.

On WASI, `std.fs.read`, `std.fs.open_read`, `std.fs.open_write` and
`std.stream.open` resolve guest paths under directories explicitly preopened by
the host. The default CLI runner supplies no such grant. An inaccessible path
returns an error at acquisition. Regular file streams support chunk reads, line
decoding, EOF and `select`. As on native targets, construction restrictions and
generator policy apply independently of the host's filesystem grants.

On WASI and in the browser VM, `std.os.temp_dir()` reads the guest's
`TMPDIR`, defaulting to `/tmp` when absent or empty. Naming a directory
confers no permission to read or write it.

A browser host can supply origin-private filesystem (OPFS) directory handles
through its execution options. The browser grants no directory authority by
default. Both hosts use the ordinary `ReadDir`, `WriteDir` and child file APIs.
Browser picker-backed directories are refused because their symlink confinement
is not standardized. Browser file writes are visible before returning, and
cancellation drains or aborts pending host operations before releasing their
borrowed resources. WASI preview1 host syscalls are synchronous and cannot be
interrupted after entry.

Application source roots and the configured standard library remain trusted.
This is a checked source boundary, not an operating-system sandbox or a
mechanism for treating arbitrary native code as untrusted. Unclassified native
operations remain unavailable inside a confined boundary until their owning
contract supplies an authority summary.

Distributed delegation requires an authenticated narrowed service reference,
not a serialized native handle, path or forgeable identifier. Its contract must
bind issuer, recipient, incarnation and rights, and define whether and how
rights may be delegated onward or discovered through a registry.
`Node.lookup<A>` returns a handle only to a caller that the name's publication
admits (§11), and session exports grant one session; both provide ordinary
actor handles with narrowed rights. Confinement admits invocation through these supplied authenticated actor
handles independently of their placement. Acquiring peers or discovering service
authority through ambient registries remains unavailable inside confinement.

### 4.8 Interaction with Actor Messages

An actor processes one receive handler at a time. Forked work cannot mutate
its state through shared aliases. The handler's task lifetime drains before
the next message turn begins. Results returned to the handler can be used to
update its state after joining.

```hew
fn twice(n: i64) -> i64 {
    n * 2
}

actor Counter {
    var total: i64 = 0;
    receive fn add_twice(n: i64) {
        let work = fork twice(n);
        total += await work;
    }
    receive fn get() -> i64 {
        total
    }
}
```

A call from that child to another actor still crosses an actor boundary. Its
completion envelope follows §2.1.1; submission still requires a mailbox view.
Incoming request expiry follows ordinary calls, suspension and forked task
frames. A longer nested `scope within` cannot extend that request budget.

### 4.9 Summary: Tasks vs Actors

| Aspect | Structured task | Actor |
| --- | --- | --- |
| Start | `fork call(...)` or `fork { ... }` | `spawn Actor { ... }` or a lambda actor |
| Result | `await` yields the declared `T` | a completion call yields the actor envelope |
| Application error | an ordinary Result value | declared `fails` error reaches the completion envelope |
| Fault | propagates through the owning scope | belongs to the actor and its supervisor |
| Lifetime | bounded by its parent | independent actor lifetime |
| Request expiry | bounds outgoing calls | prevents queued dispatch; claimed handlers retain ownership |
| Termination wait | task join | `stopped(actor)` |

**Historical note.** Earlier drafts exposed a scope handle with separate task
launch methods. Those drafts are not source syntax for this edition. There is
one `fork` operation; scheduling choices are not public aliases.

### 4.10 Actor Completion and Termination

`stop(pid)` requests graceful stop and returns at once; `terminate(pid)`
requests cancellation and returns at once. `stopped(pid)` waits for terminal
cleanup. To request a graceful stop and wait, write `stop(pid); stopped(pid);`.
To wait concurrently, `fork stopped(pid)` returns a `Task<DownReason>` that
must be joined. These operations are idempotent once the actor is terminal.

`stopped` returns how the actor ended, the same `DownReason` a monitor
receives (§5.7.1): `Stopped` for a stop that finished (including `stop(self)`),
`Terminated` for a forced end or a cut, and `Crashed(kind)` for a crash,
including a fault in its cleanup. A supervisor's end is `Stopped` for `stop`,
`Terminated` for `terminate`, and `Crashed(CrashKind.Fault)` when it gave up
(§5.9.2). An end whose record is gone reads as `Stopped`. A local wait never
returns `MonitorLost` or `LocalShutdown`.

```hew
import std.link_monitor.{DownReason};

actor Worker {
    receive fn ping() -> i64 {
        return 1;
    }
}

fn main() {
    let worker = spawn Worker;
    terminate(worker);
    match stopped(worker) {
        DownReason.Terminated => println("terminated"),
        _ => println("ended otherwise"),
    }
}
// stdout: terminated
```

`stopped(pid)` on an actor that crashed returns once its cleanup is complete.
The crash was reported when it happened and counts toward the exit status on
its own (§5.8); the waiter does not raise it again, and a later call on the
actor reports `ActorError.Dead`. A fault from a stop hook or state release,
including cleanup after a crash, is not passed to the caller waiting in
`stopped` either: `stopped` returns, and the fault ends the actor as
`Crashed(kind)` for its monitors, its links and the exit status (§5.10.3).

A call on a receive handler waits for that handler's completion, not the
actor's entire lifetime. `fork pid.method(args)` runs it concurrently; `await`
then joins that task. `for item in pid.stream()` waits per item using ordinary
iteration (§4.12).

Request expiry does not request `stop` or `terminate`. A claimed handler
finishes under the actor's own lifetime even if its caller stops waiting.

A supervisor uses the same three verbs. `stop(sup)` requests graceful
shutdown of its children in reverse start order, and `stopped(sup)` waits for
their cleanup; see §2.1.1, §5.6 and §5.10.

### 4.11 Select Expressions

`select` is the built-in expression for waiting on the first of several
operations. It produces a value and integrates with structured concurrency and
the actor model. The all-of counterpart is not a second construct: waiting for
every operand is batch `fork` (§4.4). Waiting for the first *successful*
result among several is the standard library's `first_ok`, built on `select`
(§4.11.2).

A losing actor-call operand withdraws queued work or abandons its reply after
dispatch, using the same ownership boundary as caller cancellation (§2.1.1).
A timer arm does not create a new public cancellation token.

#### 4.11.1 `select` Expression

`select { }` is a **sealed compiler-known construct** in edition 2026. It
waits for the first of five named operation forms to complete, evaluates
the corresponding arm, and disarms the losing registrations. There is no
user-implementable `Awaitable` trait — the five forms are exhaustive.

**Canonical syntax:**

<!-- Illustrates the select arm forms. -->

```hew,ignore
select {
    reply   from worker.call(x)        => use(reply),     // actor call
    item    from inbox.recv()          => use(item),      // stream receive
    value   from job                   => use(value),     // forked task
    notice  from subscription.recv()   => use(notice),    // ordinary call
    after 5s                           => abort(),        // timer
}
```

The checker classifies each source by its resolved type and operation; HIR
consumes that classification:

- `<actor-expr>.<method>(<args>)` — a method-call expression on an actor
  expression. The receiver and handler identify a completion call; no `ask`
  marker is used.
- `<stream-expr>.recv()` — a receive on a `Stream<T>`, or a direct
  `net.Connection.recv()` (§6.4.5, §6.4.7). A direct socket receive arm
  observes descriptor readiness rather than starting an eager call during
  preparation, so a losing arm leaves pending bytes and socket errors intact.
- `<task-expr>` — an expression of type `Task<T>`, the handle `fork`
  produces (§4.4).
- `<call-expr>` — any other ordinary checked call, including a callable value.
  The call starts during source preparation and produces its ordinary result.
- `after <duration-expr>` — the timer arm; carries no binding.

A selected arm binds the completed result with an **irrefutable pattern**:
an identifier, `_`, or a tuple or record destructure whose fields are also
irrefutable. Selection waits for source completion; a pattern never filters
completed results. Bind the complete result and use `if let` or `match` in
the body when a variant or value determines what to do:

```hew
fn answer() -> Option<i64> { .Some(42) }
fn main() {
    select {
        result from answer() => {
            if let .Some(value) = result { println(value); }
        }
    };
}
```

An arm source never writes `await`: the `select` is what waits (§4.0). The
spelling is refused at check time with a fix-it that deletes it, and a
`select` with no arms at all is refused the same way.

Current native realization of the specified forms is listed in
§2.1.1.

**The five forms (closed set).** Each form is fully specified by four
columns: what the winning arm binds, how the winning arm propagates a
non-success outcome at the source, how the runtime cleans up *that* arm
when a different arm wins (loser cleanup), and how the runtime cleans up
the arm when the enclosing scope is cancelled while the `select` is still
pending (outer-cancellation cleanup). Sources are the same in both
cleanup columns; the difference is which side initiates the teardown.

| Form                       | Winning bind / type             | Winning error or trap at the source                                                                                                                                                                                       | Loser cleanup (a different arm won)                                                                                                                                                                       | Outer-cancellation cleanup (enclosing scope cancelled, `select` still pending)                                                                              |
| -------------------------- | ------------------------------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- | --------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- | ----------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `<id> from <actor>.<method>(<args>)` | `id: Result<R, ActorError<E, Req>>` for a reply type `R` | `ActorError` per HEW-DIST-SPEC §6 — including `TimedOut`, `Partition`, `Dead`, `Refused`, `Full`, `Rejected`, `Failed(E)` and `Trapped(CrashInfo)` as observed by the caller. A callee trap is delivered as `Err(ActorError.Trapped(info))` rather than crashing the caller directly. | If the envelope has **not yet been dispatched**, withdraw it from the target actor's mailbox by correlation id — no `OrphanedAsk` is observed on either side. If it **has been dispatched**, the reply sink is tombstoned; a late reply arriving at the tombstoned sink is classified as `OrphanedAsk` and discarded silently (no caller-visible failure). | Same as loser cleanup: withdraw-or-tombstone by correlation id, late reply classified as `OrphanedAsk` and discarded.                                       |
| `<id> from <rx>.recv()`    | `id: Option<T>` for `Stream<T>`, or `Result<Option<bytes>, fs.IoError>` for `net.Connection` | `None` (or `Ok(None)`) is a normal winning value indicating end of data; `Some(value)` (or `Ok(Some(bytes))`) carries the received item. Transport read failures deliver a typed `fs.IoError` (§6.4.4, §6.4.7); a faulted ordinary pipe traps the winner exactly as a plain `recv` would (§6.4.4). | Pending receive or socket readiness watch is withdrawn without consuming bytes or clearing pending errors; the stream or connection binding remains usable in the enclosing scope. | Same as loser cleanup: pending receive or readiness watch withdrawn, binding remains usable for the cancellation handler. |
| `<id> from <task>`         | `id: T` for `Task<T>`             | The task's own outcome, exactly as `await` would deliver it.                                                                                                                                                | The handle is not consumed: the losing task keeps running and its handle stays owned by the enclosing scope, which must still join it. Its registration is disarmed, never cancelled.                     | The registration is disarmed; the task takes the enclosing scope's ordinary cancellation.                                                                  |
| `<id> from <call>` | The call's ordinary return type | A selected fault propagates as an ordinary call fault. | The select-local invocation is cancelled and drained before entering the winning arm. | The invocation is cancelled and drained before releasing its inputs. |
| `after <duration>`         | no binding; arm type is `()`-shaped at the source | Timer expiry selects this arm; evaluating its duration follows ordinary expression rules.                                                                                                                                                                          | The timer is cancelled. No effect propagates.                                                                                                                                                            | The timer is cancelled. No effect propagates.                                                                                                              |

Ordinary calls may perform effects while the remaining sources are being
prepared. Cancellation does not undo those effects. Shared inputs require
`Sync`; exclusively borrowed or transferred inputs and returned values require
`Send`. The prepared invocation retains its input slots and loans until it has
finished cleanup, including when later source preparation faults. Those loans
end before the selected arm runs. This private lifetime applies only to newly
prepared calls; an explicitly forked task keeps the task-arm rules below.
Mutable method receivers are restored before that invocation completes, on
success, fault and cancellation. Staged machine receivers commit only on
success. Trait-object calls use their checked receiver mode and vtable slot;
their erased type must retain the `Send` or `Sync` bounds required above.

**Only the winning task arm consumes the task (normative).** A task arm takes
the task's result only when it wins, so only the winning arm's body sees the
handle consumed. In every other arm's body the handle is still owned and may
be selected again, awaited or left to the scope. A `select` in a loop can
therefore poll a slow task: a timer win continues the loop with the task
intact, and the task arm leaves the loop or forks a replacement, since a later
iteration may not select a consumed task (§3.6).

```hew
fn slow() -> i64 {
    sleep(30ms);
    42
}

fn main() {
    scope {
        let job = fork slow();
        var ticks = 0;
        loop {
            select {
                value from job => {
                    println(f"{value} after {ticks} ticks");
                    break;
                }
                after 5ms => {
                    ticks = ticks + 1;
                }
            }
        }
    }
}
```

The same handle is never given to two arms of one `select`: every source is
prepared before a winner exists. A task's result is delivered once; `await`
and a winning arm both consume the handle, and there is no re-await. A task
result may own a resource, and delivering it twice would need a copy the type
may not have.

**A task arm does not bound the task.** A timer that beats a task arm leaves
the task running, and the scope that forked it still waits for it at exit, so
the `select` returns early while the scope does not. When the task's only wait
is a timed `select`, the checker warns (`fork_outlives_timed_select`). Put the
deadline on the work instead: `scope within` cancels it when the time is up.

```hew,no_run
import std.net;

fn main() {
    let listener = net.listen("127.0.0.1:0").expect("listen");
    // Warned: if no client connects within 50ms, the timer wins, but the
    // scope still waits for `pending` to accept a connection.
    //     scope {
    //         let pending = fork listener.accept();
    //         select {
    //             conn from pending => true,
    //             after 50ms => false,
    //         }
    //     }
    let accepted = scope within 50ms {
        match listener.accept() {
            .Ok(conn) => { conn.close(); true }
            .Err(_) => false,
        }
    } handle failure {
        false
    };
    println(accepted);
}
```

For a listener, `listener.incoming()` (§6.4.5) is also a select source and
accepts nothing when it loses.

**Semantics:**

1. **Exhaustive arm set.** Each arm's source must be one of the five
   forms above. Anything else is `SelectArmInvalid` at parse or type-
   check time.
2. **First-completion wins.** The first arm whose source completes (or
   whose timer fires) wins. The bound identifier is in scope for that
   arm's `=>` expression.
3. **Loser cleanup is per-form.** The runtime applies the cleanup rule
   from the table above to every non-winning arm before the `select`
   expression returns. Cleanup runs synchronously from the `select`
   site's perspective; observable effects on other actors are
   asynchronous.
4. **Same-type arms.** All arm result expressions must have the same
   type `T`. The `select` expression has type `T`. There is no `T =
   Result<U, E>` flattening — if arms return `Result`, the `select`
   returns `Result`.
5. **Cancellation propagates outward.** If the enclosing `scope {}` is
   cancelled while a `select` is pending, every arm runs its loser-
   cleanup rule and the cancellation propagates through the `select`
   site as if it were any other safepoint.

**Type rule:**

```
select {
    p1 from act.call(x)      => r1,         where p1: Result<B, ActorError<E, Req>>, r1: T
    p2 from rx.recv()        => r2,         where rx: Stream<D>, r2: T
    p3 from job              => r3,         where job: Task<C>, p3: C, r3: T
    p4 from f(x)             => r4,         where f(x): U, p4: U, r4: T
    after d                  => r5,         where d: duration, r5: T
} : T
```

The bound identifiers are in scope only inside their own `=>`
expression. Their static types follow the table above: `p1:
Result<B, ActorError<E, Req>>` for the actor-call arm, because an actor call
completes with a `Result` whatever else happens; `p2: Option<D>` for the
stream receive arm (so `None` is a legitimate winning value indicating
the pipe observed end of data on that call); `p3: C` for the task arm;
and no binding for `after`.

**Custom waiting through ordinary functions.**

A user function can suspend while composing existing operations. Forking that
function produces a `Task` that participates in `select`, without a poll,
waker or pinning interface. For example, the existing
[`select-task-arm-loop-poll` source case](../../tests/core-acceptance/cases/select-task-arm-loop-poll.hew)
uses this adapter:

```hew
import std.stream;

fn wait_for(consume rx: stream.Stream<i64>) -> i64 {
    let value = match rx.recv() {
        .Some(v) => v,
        .None => -1,
    };
    rx.close();
    value
}
```

The caller starts `let job = fork wait_for(rx)` inside a scope and selects on
`job`. Its timer arms leave the same task live until the caller releases the
pipe and receives the result. A losing task arm continues scope-owned work;
withdrawing a native readiness registration has a different cleanup contract.
Direct custom `select` registrations remain design-dependent future work.

The source forms and cleanup table are the intended contract. The current
native actor-call gap is recorded in §2.1.1.

#### 4.11.2 First success: `first_ok`

Hew has no `race` expression. A first-to-finish wait over a fixed set of
operations is a `select` with one arm per operation; each arm's source is an
ordinary call, and the losers are cancelled and drained before the `select`
produces its value (§4.11.1).

```hew,ignore
let reply = select {
    v from primary.fetch(key) => v,
    v from replica.fetch(key) => v,
};
```

A first-to-finish wait lets a fast failure beat a slower success. The standard
library function `std.concurrency.first_ok` starts every operation and waits
for the first `Ok`. It cancels and drains the remaining operations before
returning that success. If every operation fails, it returns `Err(errors)`
with every error in the order the operations failed. An empty vector of
operations gives `Err([])`. A producer fault propagates through the enclosing
scope. The callables cross into concurrent tasks, so each must be `Send`,
which is inferred from its captures (§3.8.6).

Cancellation does not retract work already dispatched to another actor or
undo an external effect. It waits for producers and consuming cleanup to stop;
it is not a transaction rollback.

#### 4.11.3 `after` and Deadlines

`after` marks the timer arm of a `select`:

```hew,ignore
select {
    result from server.fetch() => result,
    after 5s => default_value,
};
```

That is its only position. A deadline over a region of code is a `scope`
with a `within` clause:

```hew,ignore
let total = scope within 1s {
    let count = fork counter.get_count();
    await count
} handle failure {
    return;
};
let value = total handle error { 0 };
```

`scope within d { ... }` cancels affected work when `d` elapses, including a
`sleep` inside the region. Its attached
`handle failure` runs after structured cleanup and must produce the scope's
ordinary value type or diverge. An application `Err` remains an ordinary
result and is handled separately. A socket operation's own timeout is a
parameter of that API, not a wrapper around the call.

There is no timeout combinator. `expr | after d` is not Hew syntax; the
three shapes above are the whole surface, and `|` is only the bitwise
operator (§12.2).

#### 4.11.4 `scope`/`fork` and `select` Composition

Edition 2026 defines the legal compositions of `scope {}` and `select {}`
explicitly. Anything not listed is rejected by type checking, with the
diagnostic pointing at the offending position.

| Composition                                              | Legality        | Rationale                                                                                                                                                                                          |
| -------------------------------------------------------- | --------------- | -------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `select {}` inside a `scope {}` body or child             | Legal           | The `select` forms are single-await constructs and compose with the scope block's cancellation discipline at their safepoints.                                                                |
| `let r = fork { select { ... } }`                             | Legal           | A child task's block may return a `select` expression; the task's result type is the `select` expression's type.                                                                                  |
| `scope {}` inside a `select` arm's `=>` result expression | Legal           | The arm has already won; its result expression runs in the surrounding scope as ordinary code that happens to contain a scope block.                                                               |
| `scope { ... }` as a `select` arm source                  | **Rejected**    | A scope produces a value and owns a lexical lifetime; it is not a select registration. Fork the work and use the resulting task as the arm source, without `await`. |

**Cancellation propagation across the composition (normative):**

- When a `scope {}` enters its cancelling state while a `select {}` in
  its body is still pending, every `select` arm runs its loser-cleanup
  rule (§4.11.1) and the cancellation then propagates through the
  `select` site as if the site were any other safepoint. The `select`
  does not return a value in this case; control unwinds.
- When a `select` arm wins inside a scope-block body, only the *losing*
  arms run their loser-cleanup. Sibling fork-children are not affected
  by the arm transition; their scope is bound to the enclosing scope
  block, not to the `select` site.
- A child task faulting while a `select` in the
  scope-block body is still pending cancels the scope block; the
  outer-cancellation rule applies to the in-flight `select`.

The same distinction holds inside a select: ordinary Result values do not
cancel the scope. The arm bodies must agree on their result type; their source
values need not share an error or request type.

### 4.12 Generators

A generator is declared `gen fn`, or written inline as a `gen { ... }` block.
A `receive gen fn` inside an actor declares a stream producer whose consumer
pulls across the actor boundary (§4.8).

**The return type of a `gen fn` names the yield type (normative).** In
`gen fn f() -> Y`, `Y` is the type of each `yield` operand, not the type the
call produces. Spelling the handle instead — `gen fn f() -> Generator<Y, R>` —
is `E_GEN_RETURN_SPELLING` (User), with a fix-it that replaces the annotation
with `Y`. The handle type is what the caller receives; a declaration that
names it says the body yields handles. A generator yielding `i64` is declared
`gen fn counter() -> i64`, and its `yield` operands are `i64`.

**A failing generator (normative).** `gen fn f() -> Y fails E` yields
`Result<Y, E>` items: the handle is `Generator<Result<Y, E>, ()>`. `yield y`
produces `.Ok(y)`; `return error e` and a `?` whose operand fails produce
`.Err(e)`, converted by the failure-edge rules (§2.2.1), as the last item and
complete the generator. The consumer writes `let y = item?;` or recovers with
`handle`, so `for` stays one construct whose item names where iteration
stopped. A fault in a local generator faults the consumer's pull.
`gen fn f() -> Result<Y, E>` yields `Result` values as data and has no edge.
A `gen { ... }` block has no edge either: a `?` on a `Result` or a
`return error` in it is `E_NO_FAILURE_EDGE`, and a failing sequence is written
as a `gen fn ... fails E`. Across an actor boundary,
`receive gen fn f() -> Y fails E` produces a
`Stream<Result<Y, ActorError<E>>>`. Omitting `fails E` sets `E` to `Never`.
Each yield produces `.Ok(y)`. A declared
failure produces `.Err(.Failed(e))` and a producer crash produces
`.Err(.Trapped(info))`. Either ends the stream after that item (§6.4.4).
The actor that crashed remains subject to supervision (§5.7).

```hew,ignore
actor Export {
    let db: Connection;

    receive gen fn rows(table: string) -> Row fails DbError {
        for row in db.scan(table)? { yield row; }
    }
}

fn copy(source: Export, out: Sink<Row>) -> i64 fails ActorError<DbError> {
    var n = 0;
    for item in source.rows("orders") {   // item: Result<Row, ActorError<DbError>>
        out.send(item?).expect("sink");
        n += 1;
    }
    n
}
```

There is no `async gen fn`. A plain `gen fn` body may wait between yields —
sleep, call an actor, read a pipe — and whether it does is inferred like any
other function's suspension; `#[nowait]` on a `gen fn` forbids it (§4.0). It
is consumed by `for` wherever its producer lives, so the word marked nothing; `async` is
not a keyword (§12) and `async gen fn` does not parse. `gen.next()` and `for x in gen` are plain calls:
pulling from a generator you own is a call into your own frame, and it carries
the generator's inferred suspension effect like any other call (§4.0). The
pull that crosses an actor boundary is written the same way:
`for x in pid.stream()` waits per item with no marker on the loop. There is no
`for await` spelling; `for await` is `E_FOR_AWAIT` (User) with a fix-it that
deletes `await`.

Ordinary generator construction snapshots copyable captures into an owned
environment before the body executes. Affine captures transfer their owner. Bit-copy values and
proven null-environment function values are copied directly. Strings, bytes,
`Rc`, `Weak`, supported collections, tuples, fixed arrays, records, and enums
are cloned structurally when every reachable leaf has both a total clone and
the matching inverse drop.

The source of a copyable capture keeps its own value. The generator owns
its independent snapshot. A captured `var` binding,
including a `gen fn` parameter declared `var` or `consume var`, may be
assigned in the body; the assignment changes the snapshot and never the
capture source. Destroying a completed, suspended, or never-resumed generator destroys the coroutine frame first,
drops environment fields in reverse declaration order, frees the environment,
drops any pending yielded value, and finally frees the companion.

Each yielded owning value transfers to the consumer. The producer retains
its other captures and any state needed for its next resume; an affine value
cannot be used again after its owner transfers.

**Sendability (normative).** A generator's inferred type is `Send` only if
its captures and every value alive at a `yield` are `Send`. These values are
alive at a `yield`:

- each parameter of a `gen fn`;
- each binding whose scope contains the `yield`, whether a `let`, a `var`, a
  pattern or a loop variable introduced it;
- the iterator of each `for` loop around the `yield`;
- each value a `defer` registered in an enclosing block evaluated, and each
  value a statement of an enclosing task scope evaluated;
- each temporary of a statement that has not finished, including the
  statements that contain the `yield`. A temporary given to a `consume`
  parameter, a constructor or a collection stops counting when that call or
  constructor finishes; one that a call only borrows counts until its
  statement ends.

A binding counts even when its value was moved away earlier in the same
scope: another path can reach the `yield` with the value in place, and a
later assignment can store one. A `_`-prefixed name can be bound again in
the same scope; its first value counts too, since it stays in the frame until
the scope ends. The value a `yield` produces leaves the
frame, as in `yield Rc.new(1);`, but a binding it is read from counts like
any other, and so do the temporaries that built it, until the statement ends.

A value that is not `Send` stays out of the frame when its scope ends before
the `yield`, in an inner block or in a helper function:

```hew
gen fn counts() -> i64 {
    let n = {
        let shared = Rc.new(7);
        shared.get()
    };
    yield n;
}
```

Only inference or a generic parameter preserves the guarantee. Binding a
generator, returning it from a helper, pulling an item or placing it in a
`Vec` or `Option` preserves the inferred producer. A generator that captures
an `Rc` stays local. A generic function that builds a generator is checked
for every instance the program builds, including instances a recursive call
builds and the impl methods a coercion to `dyn Trait` puts in the object's
table; when those instances cannot all be listed, the generator is not
`Send`.

Like a plain `fn()` (§3.8.6), a written `Generator<Y, R>` type is local-only.
A non-generic parameter, a record field or an actor reply declared with
that type gives no `Send` guarantee, even when the supplied generator is
`Send`. A helper that must transfer the generator can take a generic
parameter with a `Send` bound, as in `fn hand_off<G: Send>(consume g: G)`.

**Erasing a generator's type (normative).** A generator that never waits
fills a plain `dyn Iterator<Item = Y>`, the owned box of §3.8.2; a generator
is affine, so it never fills `dyn (Iterator + Clone)`. A generator that waits
cannot fill `dyn Iterator`, whose `next` does not wait. Such a sequence is
erased as a `Stream<Y>` with `stream.from_generator(g)` (§6.4.1): an owned
stream, `Send` when `Y` is, and usable as a `select` source. The generator
itself must be `Send` to pass to `stream.from_generator`.

```hew,ignore
import std.stream;

gen fn counter(n: i64) -> i64 { for i in 0..n { yield i; } }

fn pages(client: Api) -> Stream<Page> {
    stream.from_generator(gen { /* asks the client for each page */ })
}

fn main() {
    let numbers: Vec<dyn Iterator<Item = i64>> = [counter(3), counter(5)];
    let sources: Vec<Stream<Page>> = [pages(primary()), pages(replica())];
}
```

**Leaving early (normative).** Dropping or closing a generator or a stream
before its end cancels the producer at its current wait and drains it: its
deferred actions run and the child tasks it started are cancelled and joined.
The drain never waits on an outside event, as no implicit cleanup does
(§1.1); a deferred body cannot wait (§4.5), and joining a cancelled task is
bounded by how soon it observes cancellation.

An actor's `receive gen fn` runs as one exclusive producer turn over live
actor state. The first pull submits the request. The producer holds its actor
until the consumer closes the stream, reads its end or reads its terminal
failure. A buffered last success still leaves the reader responsible for
ending the turn. Buffer capacity controls only how far ahead the producer
can run.

A consumer's wait participates in cycle detection (§5.7). A call back to
the producer while holding its turn can close a cycle, including through
a task the consumer joins. In an actor this crashes the waiting turn with
`CrashKind.WaitCycle`. In `main` or a task it joins, the call returns
`.Err(.Trapped(info))` with that kind. For a subscription that leaves the
actor free between items, keep a `Sink<T>` in the actor and send to it.

Closing the consumer discards buffered output and requests cancellation
of the producer, including a pending wait.
The next handler waits until the producer has released its pending output and
local owners; closing the consumer does not itself join that cleanup. Writes
performed before the producer finishes or observes cancellation remain in the
actor. An ordinary `gen { ... }` created inside the turn still owns independent
captured snapshots.

> There is no `async gen fn` form: a generator
> whose body suspends carries no marker, because suspension is inferred from
> the body rather than declared on the signature (§12).

---

## 5. Supervision (fault tolerance)

Hew's supervision is modelled after OTP concepts with first-class language syntax:

- Supervisor owns children; children fail independently.
- Restart classification: `permanent`, `transient`, `temporary`. ([Erlang.org][2])
- Supervisor strategy: `one_for_one`, `one_for_all`, `rest_for_one`.
- Children are declared one by one (`child`) or as a set of one actor type
  (`children`), started together or one at a time while the program runs.
- Crash isolation covers traps raised by the program — `panic`, an arithmetic
  or bounds fault the runtime detects, an exhausted `#[max_heap(N)]` value budget.
  Synchronous hardware faults (SEGV, SIGBUS, SIGFPE, SIGILL) are process-fatal
  and are NOT converted into a supervised crash (§5.7).

### 5.1 Supervisor Declaration

```hew
actor Worker {
    var id: i64;
    var count: i64;
    receive fn work() {}
}

actor Logger {
    var level: i64;
    receive fn log(msg: string) {
        let _ = msg;
    }
}

supervisor MyPool {
    strategy: one_for_one;
    intensity: 5 within 60s;

    child worker1: Worker { id: 1, count: 0 };
    child worker2: Worker { id: 2, count: 0 } restart: transient;
    child logger: Logger { level: 3 } restart: temporary stop: 10s;
}
```

**Header parameters.** `supervisor Name(param: Type, ...)` declares the values
a spawn of the supervisor supplies: `spawn Name { param: value, ... }`. Every
parameter is a required key, and child keys may read the parameters. Child
handles are reached as fields of the supervisor handle.

```hew
type Plan {
    name: string;
    kind: i64;
}

actor RoleWorker {
    let plan: Plan;
    var failed: bool = false;
    receive fn describe() -> string {
        f"{plan.name} kind={plan.kind} failed={failed}"
    }
}

supervisor RoleBranch(plan: Plan) {
    strategy: one_for_one;
    intensity: 2 within 60s;
    child role: RoleWorker { plan } restart: transient;
}

fn main() {
    let branch = spawn RoleBranch { plan: Plan { name: "relay", kind: 2 } };
    println(branch.role.describe().expect("describe")); // relay kind=2 failed=false
}
```

**Fields:**

- `strategy`: Restart strategy (`one_for_one`, `one_for_all`, `rest_for_one`).
  Default `one_for_one`; the formatter always writes it
  explicitly so the restart contract is never silently defaulted.
- `intensity: N within D` permits at most `N` restarts in the rolling
  window `D`. The default is `10 within 5s`. The count is a non-negative
  `i64` expression and the window a positive `duration` expression, measured
  in nanoseconds. For example, `intensity: attempts + 1 within 250ms;`
  uses a supervisor parameter and a sub-second window.
- `backoff: <expression>`: an optional `std.restart.Backoff`, usually
  `restart.exponential(initial: 100ms, maximum: 5s)`; `maximum` defaults to
  `30s`. The expression runs once during supervisor construction and can use
  its configuration parameters. Without `backoff`, a crashed child restarts
  immediately. A child's own `backoff:` clause replaces it for that child.

**Child specifications:**

- `child <name>: <ActorType> { <key>: <expr>, ... }` — a static supervised
  child. Its keys are those a `spawn` of the actor takes (§2), with the same
  shorthand, defaults and refusals; a child with no keys is written
  `child <name>: <ActorType>;`. The retired parenthesised list is refused with
  `E_CHILD_PAREN_ARGS` and a fix-it.
- `children <name>: <ActorType>;` — a children set: a supervised set of
  members of one actor type, empty when the supervisor starts. Members are
  started while the program runs with `spawn sup.name { <keys> }` (§5.6).
- `children <name>: <ActorType> { <key>: <expr>, ... } count: <N>;` — a
  children set that starts `N` members with the supervisor. The braces hold
  the key template each of those members is spawned with, exactly as for
  `child`. When no keys are needed, write
  `children workers: Worker count: 4;`.
- Per-child suffix clauses, accepted in any order:
  - `restart: permanent | transient | temporary` (optional, default
    `permanent` for a `child` and `temporary` for a `children` set). This is
    the only restart spelling — bare `T permanent` and
    `with restart:` are not accepted.
  - `backoff: <expression>` (optional) — this child's `std.restart.Backoff`,
    replacing the supervisor's `backoff` for this child alone; refused on a
    `restart: temporary` child, which never restarts;
    `restart.immediate()` restarts it without delay under a supervisor that
    declares one. A child without the clause inherits the supervisor's policy.
  - `stop: <duration>` or `stop: none` (optional) — the graceful-stop bound
    of the child. Without the clause, and with `stop: none`, the child has no
    limit: its `#[on(stop)]` hook may take as long as it needs. `stop: 0s`
    terminates immediately and `stop: 10s` allows ten seconds. A child still
    running when its bound passes is terminated and its hook does not finish.
    The bound is any `duration` expression over the supervisor's parameters:
    a literal, a constant, a call or arithmetic such as `stop: 2 * grace`.
    It is evaluated once, in declaration order, when the supervisor is
    constructed; a fault while evaluating it fails the construction, and a
    negative bound has already passed and acts as `0s`.
    `none` is contextual here: where it names a binding in scope, such as a
    supervisor parameter named `none`, or a constant, that value is the bound.
    Where it names any other declaration, such as a function, the clause
    still sets no limit and the compiler warns; `stop: none()` calls it.
    The order in which children stop is given by §5.9.4.
  - `count: <N>` — the number of members a `children` set starts with its
    supervisor. A key template requires a count. Without a template, each
    initial member must be constructible from defaults and wiring alone.
    A `child` declaration cannot take a count.
  - `max: <N>` (optional, `children` sets only) — the most members the set
    holds at once. A start beyond it is refused with `StartError.Full`.
    Without the clause the set has no count limit; the supervisor's memory
    is its bound.
  - `wired_to: { <param>: <sibling>, ... }` (optional) — passes a sibling
    child's handle to this child's init param.
- Child actor types must be declared before the supervisor.

Each supervisor field and each child clause may appear only once.
The supervisor evaluates its numeric and duration expressions once during
construction, using its configuration parameters. Explicit `count:` and
`max:` values are `i64` expressions from 0 through 2,147,483,647. The
initial count must fit the maximum. A zero count starts no members and
a zero maximum refuses all starts. The compiler checks constant bounds.
An invalid computed restart budget, window or set size fails construction
before any child starts.

**Sibling wiring (normative).** A `wired_to` key names an actor init
parameter; its value names a sibling declared in the same supervisor.
Explicit keys, wired keys and defaults together bind the ordinary actor
construction arguments. A key cannot be supplied twice, including once
explicitly and once through wiring. The sibling's complete instantiated role
type must match the parameter type. Unknown names, self-wiring and dependency
cycles are compile-time errors.

Children start after their wired prerequisites, with declaration order breaking
ties. Forward sibling references are allowed. The argument is an ordinary
stable role: retaining it follows the sibling's current incarnation after a
restart. A dependent's own restart reruns init from its declaration and retained
supervisor configuration. A group reconstruction applies the same startup order
to its members. Restart-group membership remains defined by the supervisor
strategy. Stopping reverses the start order (§5.9.4), so a dependent stops
before the sibling it is wired to and its stop hooks can still call it. Wiring
adds no ongoing health cascade: a sibling's crash restarts a dependent only
when the strategy does.

**Set size is a clause, not an init field (normative).** `count:` and `max:`
sit beside `restart:` and `stop:` in the child's clause namespace, and the
braces stay the actor's own key namespace. An actor that happens to declare a
field named `count` or `max` can be a set member like any other, and that
field is set the same way every other field is. The two namespaces never
collide, so no diagnostic about set size can land on a user's field.

**Children sets (normative).** A member's keys are moved into it when it
starts. A `transient` or `permanent` set replays them on every restart, so
each key of such a set must be copyable; a set whose actor takes a resource
or other affine key is refused unless it is `temporary`. A `temporary`
member's handle is its incarnation. A `transient` or `permanent` member's
handle is a stable role, like a `child`'s, and a member that is `Gone`
(§5.10.1) leaves the set. `stop(member)` and `terminate(member)` retire a
`temporary` or `transient` member for good.

**Member starts and construction (normative).** A member's `init` runs
beside the rest of its supervisor. Its start holds only a place in the set,
so another start, in any set, and the supervisor's restarts and lifecycle
rulings go on while it runs. A member's `init` may itself start members of
its own supervisor, in its own set or another, and may wait on that
supervisor, as with `restarted(sup.child)`. The member joins the set only
between the supervisor's turns, never during the supervisor's initial
construction or a restart's construction of replacements: a member whose
`init` returns meanwhile joins once that construction ends, into the group
it built. A stop that arrives between the end of `init` and joining stops
the initialized member, which runs its own stop. Members whose `init` returns
together join one at a time, in the order their starts resume; that order
is their start order in the set, which their stop reverses (§5.9.4).

Initial construction and a restart's construction stay serialized, so a
member start that the `init` of a declared child or initial member waits
on, directly or through another actor, cannot join until that `init`
returns, and neither can finish. The supervisor waits without running.
A stop asked of that supervisor or of one above it, by `stop(sup)` or
`stop(parent.role)`, answers the start `Stopping`, whether the start already
waits or comes later: the `init` finishes, the restart settles and the held
stop (§5.3) then applies. A `terminate` of the supervisor or of an ancestor, or
a shutdown request, cuts the construction and cancels that `init`. The
program's end reports a start that the `init` awaits, directly, through a task
it forked or through another actor, as a stall (§5.9.5).

```hew,ignore
actor Job {
    let id: i64;
    receive fn run(n: i64) {
        if n < 0 { panic("bad input"); }
        println(f"job {id}: {n * 2}");
    }
}

actor Worker {
    let shard: i64;
    receive fn work() {}
}

supervisor Jobs {
    strategy: one_for_one;
    intensity: 10 within 1s;
    children workers: Worker { shard: 0 } count: 4 restart: permanent;
    children job: Job max: 10000;
}

fn main() {
    let jobs = spawn Jobs;
    let a = spawn jobs.job { id: 1 }.expect("start");
    a.run(4).expect("run");
    stop(jobs);
    stopped(jobs);
}
```

### 5.2 Restart Semantics (normative)

Let a child end with one `DownReason`: `Stopped`, `Terminated`, or
`Crashed(kind)`. Remote monitoring additionally uses `MonitorLost` and
`LocalShutdown`.

Then:

- `permanent`: always restart
- `temporary`: never restart
- `transient`: restart after `Crashed`. A named child also restarts after
  `Terminated`. Explicit `terminate(member)` retires a set member permanently
  (§5.1). Neither restarts after `Stopped`.

The restart kind reads the end that was requested, not the end that happened.
A `transient` child asked to stop is not restarted when its hook finishes,
when its `stop:` bound cuts it, when `stop: 0s` terminates it at once, when
its hook faults, or when a turn queued before the stop faults while it
drains. Its monitors and links still see the end that happened: `Terminated`
for a cut and `Crashed(kind)` for a fault (§5.10.3).

The kind decides every restart, a group restart's (§5.3) included. A group
restart stops a `temporary` sibling with the rest and does not start it
again, and it does not start again a sibling whose requested stop its kind
does not bring back, even when that stop is still finishing:

```hew
actor Worker {
    var label: string;

    init(name: string) {
        label = name;
        println(f"init {name}");
    }

    receive fn fail() {
        panic("worker failed");
    }

    receive fn ping() -> i64 {
        1
    }
}

supervisor Group {
    strategy: one_for_all;
    intensity: 10 within 60s;
    child p: Worker { name: "p" };
    child t: Worker { name: "t" } restart: temporary;
}

fn main() {
    let group = spawn Group;
    let _ = group.p.fail();
    restarted(group.p);
    match group.t.ping() {
        .Ok(_) => println("t answered"),
        .Err(ActorError.Dead) => println("t is gone"),
        .Err(_) => println("t is returning"),
    }
    stop(group);
    stopped(group);
}
// Output:
// init p
// init t
// init p
// t is gone
```

### 5.3 Restart Strategies

| Strategy              | Behaviour                                                           |
| --------------------- | ------------------------------------------------------------------- |
| `one_for_one`         | Only the crashed child is restarted.                                |
| `one_for_all`         | All children are stopped; each whose kind restarts is started again (§5.2). |
| `rest_for_one`        | The crashed child and all children declared after it are stopped; each whose kind restarts is started again. |

A `children` set occupies one sibling position, at its declaration, under
every strategy. A member's crash is answered for that member alone: its kind
decides whether it restarts, and no group restart follows. A group restart
caused by another sibling — any sibling's crash under `one_for_all`, an
earlier one's under `rest_for_one` — stops the whole set with the rest of the
group; each member then follows its own kind, so `temporary` members stay
down. Member restarts charge the supervisor's one intensity budget (§5.4).

A group restart stops the siblings it restarts as a supervisor's own stop
takes them (§5.9.4): in reverse start order, one at a time, each within its
own `stop:` bound, and all of them before any replacement starts. Their
answers, and the cut of a sibling that would wait on its own stop, are given
in §5.10. A crash that arrives while a group restart is still stopping its
siblings joins it: the roles that crash restarts are stopped with the rest,
and each role restarts once. The crash of a sibling the group has already
taken, such as one whose `#[on(crash)]` hook was still running when the group
stopped it, is ruled by that hook's answer: after `Restart` the crash joins
the group, which recovers it when the roles come back; after `GiveUp` the
role is spent, the group does not start it again and the crash is ruled as
the program declared; after `Escalate` the supervisor gives the failure up
once (§5.5).

A stop requested of a supervisor while it restarts children to answer a
crash, whether `stop(sup)` of a top-level supervisor or `stop(parent.role)`
of a nested one, is held until that restart settles: the replacements start,
the crash counts as recovered, and the stop then takes every child within its
own bound (§5.5). A member start that a replacement's `init` waits on does not
keep the restart from settling, because the held stop answers it `Stopping`
(§5.1). A restart waiting out a backoff delay does not hold it. `terminate` is never held: it cuts the restart, the
replacements that have not started never run, and the crash stays
unrecovered. A replacement that a stop overtakes when no crash holds the stop,
such as one that answers a requested end, stops like its siblings: once its
`init` has finished, its stop hook runs unless a `terminate`, or a cut that
ends the program's wait, leaves it out. An `init` that the cancellation finds
still running, even in its last statement, is cancelled, and that child has no
stop hook to run. A shutdown request or a termination signal (§5.9) does not
wait either: a held stop applies at once and a replacement still in its
`init` is cancelled, which leaves its crash unrecovered. A restart still
stopping siblings is not cut: they finish within their own bounds and the
replacements then start. A restart that begins after that point runs as
usual. `main` returning is not such an
end: a restart under way then is ordinary work, so it finishes and a stop
held behind it applies once it settles. A replacement whose `init` never
finishes keeps the program running until a signal, like any actor that never
finishes, and one whose `init` waits on work that cannot arrive is a stall
(§5.9.5).

```hew,no_run
actor Gate {
    var attempts: i64 = 0;
    receive fn attempt() -> i64 {
        attempts += 1;
        attempts
    }
}

actor Worker {
    init(gate: Gate) {
        if gate.attempt().expect("gate") > 1 {
            loop { sleep(1s); }        // a replacement never finishes `init`
        }
    }
    receive fn fail() { panic("worker failed"); }
}

supervisor App(gate: Gate) {
    child worker: Worker { gate: gate };
}

fn main() {
    let gate = spawn Gate;
    let app = spawn App { gate: gate };
    let _ = app.worker.fail();
    stop(app);      // meets the restart and is held
    stopped(app);   // keeps waiting; one termination signal ends the run
}
// With `terminate(app)` in place of `stop(app)`, the restart is cut,
// `stopped(app)` returns and the run exits 1. Without `stopped(app)`, `main`
// returns and the restart keeps running; one termination signal cuts it,
// applies the held stop and the run exits 1.
```

### 5.4 Restart Budget and Escalation

The supervisor's `intensity: N within <window>` budget caps restarts; exceeding it escalates failure to the parent supervisor. The runtime tracks restarts in a sliding window.

A replacement that faults in its `init` counts against the budget like any
crash of its role (§5.5).

An optional `backoff` delays crash recovery per stable child role, including
nested supervisors and individual members of a `children` set. Its first delay is `initial`;
later failures double it up to `maximum` and never decrease, so a `maximum`
below `initial` holds the delay at `initial`. `restart.exponential` defaults
`maximum` to 30 seconds; both durations must be positive.
`restart.immediate()` sets both to zero and selects no delay. Any other
`Backoff` value built directly must have a positive `initial` and a `maximum`
of at least `initial`. A child whose effective policy holds an invalid value
fails supervisor construction before any child starts.

A child's `backoff:` clause replaces the supervisor's policy for that child; a
child without one inherits it. The supervisor's expression runs first, then
each child's in declaration order, each once per construction. Every member of
a `children` set carries its declaration's policy. Under `one_for_all` and
`rest_for_one`, the crashing child's policy delays the group restart. A
group restart that replaces a role whose own delayed restart is still pending
recovers that role's fault and cancels the pending restart, so the group is
restarted and the budget charged once. Likewise a crash of a role the group
has taken, while it still stops its roles, joins the group with no charge of
its own; a crash that widens the group to a role it had not taken, or of a
replacement it started, is a new failure and is charged. A
`temporary` child never restarts, so a `backoff:` clause on it is a compile
error; a `transient` child's applies to its restarts after `Terminated` or
`Crashed`. A child inheriting the supervisor's policy is unaffected by its
restart kind.

After a replacement runs without failure for the supervisor's existing restart
window, its next crash uses `initial` again. That healthy interval begins when
the replacement is published; time spent waiting or constructing it does not
count. Each role resets on its own window. Delays never change the restart
intensity budget, which stays one per supervisor. A restart counts from the
failure it answers, or from the end of its delay if it had one, and a restart
is refused when one window that holds it already holds `intensity` others.
Stopping a supervisor cancels pending delays and waits for their
cleanup. A child with no effective `backoff` restarts immediately; the
intensity budget alone bounds its crash loop.

### 5.5 Nested Supervisors

A child declaration can name another supervisor. Dotted access such as
`root.sub` addresses that supervisor, and `root.sub.worker` addresses the
leaf's stable `Worker`. Each role resolves the currently supervised
incarnation rather than preserving a stale child address.

The shape is:

```hew
actor Worker {
    let id: i64;
    var count: i64;
    receive fn tick() {
        count += 1;
    }
}

actor CacheActor {
    let capacity: i64;
    receive fn size_limit() -> i64 {
        capacity
    }
}

supervisor Inner {
    strategy: one_for_one;
    intensity: 3 within 60s;

    child w1: Worker { id: 1, count: 0 };
    child w2: Worker { id: 2, count: 0 };
}

supervisor Root {
    strategy: one_for_one;
    intensity: 5 within 60s;

    child workers: Inner;
    child cache: CacheActor { capacity: 1000 };
}
```

A replacement that faults in its `init` is a crash of its role, and the
supervisor answers it as it answers any crash of that role: the restart
counts against the intensity, the role's `backoff` delays it, and the
strategy decides which roles it takes. Under `one_for_all` and
`rest_for_one` the siblings the restart had already brought back stop again
and the group starts once more; a role the restart had not yet started
still starts. The crashes that restart was answering are recovered when a
later replacement finishes `init`, and stay unrecovered when the supervisor
gives up. A supervisor whose intensity is `N` therefore starts at most `N`
replacements for one failing role within the window: with `intensity: 2`, a
child whose replacements always fault runs `init` three times, the first
incarnation included, before the supervisor gives up. A fault in a child's
`init` while its supervisor is first spawned is not a restart: it fails the
`spawn`.

When a child supervisor's restart budget is exhausted, or a child's
`#[on(crash)]` hook answers `Escalate`, the child supervisor stops and
escalates to its parent, once. The parent attempts to restart the entire
child supervision subtree. A rebuild in which a child faults in its `init`
builds nothing: it is a crash of the nested role, which the parent answers
against its own intensity, so a parent with `intensity: N` rebuilds a
subtree that keeps failing `N` times and then gives up. If the parent's
budget is also exhausted, the
escalation propagates further up the tree. A crash below a supervisor that
has escalated, or that a parent's group restart is stopping, is the parent's
restart to answer: it settles with the failure that restart answers (§5.8).
A fault in a stop hook while that subtree stops is not such a crash: it
counts toward the exit status on its own (§5.10.3 rule 4).

A stop requested of a child supervisor is not a failure, also when it
arrives while that supervisor is restarting one of its own children: a
restart that answers a crash settles first and the crash counts as recovered
(§5.3); the child supervisor then stops without escalating, and
the parent neither restarts it nor charges its budget unless its kind brings
a stopped child back (§5.2). A `permanent` child supervisor comes back after
a stop that was held as after any other: the parent starts it again once it
has stopped. When the restart the stop waited behind fails and the child
supervisor escalates, the stop applies to the supervisor the parent rebuilds.
`terminate(parent.role)` is not held: the child supervisor ends at once, its
restart is cut and the crash stays unrecovered.

### 5.6 Spawning and Accessing Supervised Children

```hew,ignore
fn main() {
    let pool = spawn MyPool;
    sleep(50ms);

    // Access children by declared name
    let w = pool.worker1;              // Worker
    let _ = w.tick();

    let w2 = pool.worker2;             // Worker
    let _ = w2.tick();

    stop(pool);               // Request graceful shutdown
    stopped(pool);            // Wait for child cleanup
}
```

- `spawn SupervisorName { ... }` — starts a supervisor with its declared children
- `sup.child_name` — named actor-child access via field syntax. The compiler
  resolves the child name to a static slot and returns `Actor`, which
  re-resolves the current incarnation on every ask or tell. The child name must
  match one of the `child` declarations in the supervisor definition.
- `sup.set_name` — a `children` set, as a `Children<A>` handle. `len()`
  reports how many members it holds now. The handle can be passed to a
  sibling through `wired_to`. It is local to its node and is not a `#[wire]`
  value.
- `spawn sup.set_name { <keys> }` — starts one member, moving its keys in, and
  returns `Result<A, StartError>`. A set start accepts empty braces when
  there are no keys to supply, as in `spawn sup.jobs {}`. This is an
  exception to §2. Direct actor construction still uses `spawn E` and
  rejects `spawn E {}` with `E_EMPTY_KEY_BRACES`.
  - `Full(keys)` means the set is at its `max:`.
  - `Stopping` means the supervisor began stopping before the start
    committed, including while the member was in `init`. It carries
    `.Some(keys)` before the constructor takes the keys or when the set
    retains them for replay (`permanent` or `transient`). It carries
    `.None` once a `temporary` member has taken its keys.
  - `Faulted(CrashInfo)` reports a fault in the member's own `init`. It
    fails only that start. Supervisor shutdown is not an `init` fault.

  Returned keys are sealed in a `StartKeys<A>` value. Calling `keys.retry()`
  consumes it to try the same start again. Dropping it releases the keys.
- `restarted(sup.child_name)` / `restarted(member)` — resume
  once that one role is live again after a crash, or is permanently gone,
  returning `()`: the role's ruling is `Live` or `Gone` (§5.10.1). The retained `Actor` keeps its role identity. A whole set names many roles and has no single
  restart signal, so its handle is not an operand of `restarted`, `stopped`
  or `link`. The form resumes when the role holds
  a live incarnation with no crash still awaiting a supervisor's ruling, or when
  the role is permanently gone; a role with nothing pending resumes at once. A
  sibling's crash whose restart takes the role with it counts as the role's
  own: any sibling's under `one_for_all`, an earlier one's under
  `rest_for_one`. A nested supervisor's role waits for every crash and restart
  below it to settle, because each can still replace that supervisor (§5.5).
  An `#[on(crash)]` hook must therefore not wait, itself or through another
  actor, for `restarted` on its own role or on a supervisor above it: that wait
  cannot end before the hook does.
  A crash the caller has already observed — its own completion
  call returned `Err` — is pending by then, so
  `let _ = child.fail(); restarted(sup.child);` waits for the ruling, and
  `let _ = sup.sibling.fail(); restarted(sup.child);` waits for the group. A crash from a one-way mailbox submission that has not been
  processed when `restarted` is entered is not yet pending and is not waited
  for. Direct-incarnation and imported references have no local role replacement
  to settle and return immediately; this does not establish their liveness or
  remote readiness.
- `stop(sup)` — requests a graceful stop of every child in reverse start
  order (§5.9.4).
- `terminate(sup)` — requests cancellation of every child in that order.
- `stopped(sup)` — waits for the whole tree's terminal cleanup and returns
  how it ended (§4.10).
- `stop(sup.child_name)` / `terminate(sup.child_name)` — request a stop of the
  role: of the incarnation it holds, or, while a crash is still being ruled
  on, of the incarnation the restart installs (§5.10.3 rule 5); the child's
  restart policy then applies as for any other exit. A request during a
  restart delay settles at once: it ends a transient or temporary role for
  good and leaves a permanent one to its delayed return.
  `stopped(sup.child_name)` waits for the most recent incarnation of the role
  that began to end, or that a held request will end, even once a replacement
  fills the slot, so `stop(role); stopped(role);` observes one incarnation
  (§5.10.4).

**Transient restarts and terminal destinations (normative).**

A supervised actor reference names a stable role and resolves its current incarnation for
each call or submission. While the role is restarting — including during a backoff
delay or an `#[on(crash)]` hook that has yet to answer
for a child its policy and restart budget would bring back — calls and submissions
fail fast instead of silently parking the caller:

- A bare completion call reports `ActorError.Restarting`.
  The handler did not run; the caller may await `restarted(role)` and repeat the call.
- A `policy(role, on_full: .Reject)` completion call reports
  `ActorError.Rejected(SendFailure { reason: SendError.Restarting, message })`,
  retaining the sealed request so the caller may await `restarted(role)` and call
  `failure.message.retry()`.
- A `mailbox(role, ...)` one-way submission reports
  `ActorError.Rejected(SendFailure { reason: SendError.Restarting, message })`.

A completion call already queued on an incarnation that crashes or is
terminated is discarded unrun and answered by the role's ruling (§5.10.3). It
reports `ActorError.Restarting` on either view when the role will come back:
its handler did not run, but its request was admitted and is not returned, so
a `.Reject` caller repeats the call rather than retrying a sealed request.

Once the role is permanently unavailable, such as when its restart budget is spent
or its supervisor has begun to stop, a completion call reports `ActorError.Dead`.
A mailbox submission reports a `SendFailure` with `SendError.Dead`. Neither
can report successful acceptance of work that cannot be delivered. Which
answer each state of an ending incarnation gives is the table of §5.10.3.

Completion and submission retain their distinct envelopes (§2.1.1). Ordinary
`Err` recovery does not turn a dead target into a live one. Accidental Result
discard is rejected for both forms; `let _ = ...;` is the deliberate discard.

### 5.7 Crash Isolation

A checked panic or trap in an actor ends its turn. The runtime releases
owned state, records the failure and notifies the supervisor. Other actors
can continue. Native execution and the WASI process driver use the same
restart and failure-settlement rules. An unchecked host fault or a trap in
the WebAssembly engine itself is outside this recovery contract.

Synchronous hardware faults (SEGV, SIGBUS, SIGFPE, and SIGILL) are process-fatal.
Signal handlers run on an alternate signal stack, record the terminal cause
using async-signal-safe operations, and terminate; the runtime never jumps out
of an arbitrary instruction or resumes a potentially corrupted process.
A process-fatal fault dies by the original signal or exception after its
record is written, so the operating system's crash artefacts (cores, crash
reports, dumps) are still produced. A fault in a thread's stack guard is
reported as the failure kind `StackOverflow`.

Stack exhaustion in Hew code is not a hardware fault: every function that calls
another checks its frame on entry and fails with the ordinary trap
`StackOverflow` (§2.2), which crashes only the actor that recursed. Only frames
the check does not cover can still reach a thread's stack guard: foreign code,
the runtime itself (such as a wake relayed through deeply nested generators),
and the generated drop and copy glue that walks a deeply nested recursive value.
Such a fault is reported as `StackOverflow` and remains process-fatal.

A `panic()` outside an actor unwinds the same way. The generated entry runs
beneath a runtime-owned catch boundary, so the same LLVM cleanup pads discharge
the same drop obligations - `#[resource]` closes included - before the process
ends with the panic status and the panic message on stderr. There is no
main-context carve-out: cleanup is not conditional on where the call sits.

A panic in an actor lifecycle hook — `init`, `#[on(start)]`, `#[on(stop)]` or
`#[on(crash)]` — is an ordinary crash of that actor. Its owned state is
cleaned up and its supervisor sees the crash and rules on it like any other
(§9.1.2); an unsupervised actor's crash is reported as any other actor's is.
A fault in `init` while the actor is spawned fails that spawn (§5.5). No
lifecycle hook ends the program: only `main` does.

The `panic()` builtin triggers the recoverable language-panic path for testing.

**Wait cycles.** A completion call that waits, directly or through other
actors' turns and the tasks they started, on a turn that waits on it can never
finish. The turn whose wait closes such a cycle crashes with the crash kind
`CrashKind.WaitCycle`; its message names the actors on the cycle by their
`ActorId` (§2.1.4), following the waits from the actor that crashes. Its caller
receives `ActorError.Trapped` with that kind, and its supervisor rules on it
like any other crash. Actors that call each other can begin waiting in either
order, so which of them closes the cycle can differ between runs.

A timer, an independent pipe writer or I/O can wake a turn from outside
the cycle. When the only writer is blocked joining a task that needs the
reading actor, that join can close a cycle once the program has no other
source of progress. A wait on an actor stream takes part directly. Only
its producer can wake the consumer, and only the consumer can release the
producer's actor (§4.12). A cycle through an imported actor on another node is detected
when that node supports it, and the turn whose wait closes it crashes the same way
(distributed spec §8.1).

#### 5.7.1 Links and Monitors

`link(pid) -> Result<(), LinkError>` and
`monitor(pid) -> Result<MonitorRef, LinkError>` subscribe the caller to another
actor's exit, for local and remote pids alike. Both share one error type with
one inhabitant, `NoContext`. A dead, retired or unreachable target is not a
failure: `monitor` delivers its `DOWN` at once, and `link` delivers the
target's crash at once (for a remote pid, its partition choice applies), exactly
as if the target had ended or its node had been ruled unreachable after the
call. A dropped connection alone ends neither while the peer may come back at
the same session (HEW-DIST-SPEC §9.1). Setting up either one for a remote pid
waits for the peer's acknowledgement, and a value of a local actor type can
name a remote pid, so `link` and `monitor` may suspend and a deferred action
cannot call them. `unlink` and `MonitorRef.close()` return at once.

Once `unlink(pid)` returns, no link the caller had to `pid` can crash it or run
its `#[on(link)]` hook, even if the target crashed first and the notice is still
queued. For a supervised role this covers every occupant the caller linked to
through the role. Links to other actors, monitors and supervision are not
affected, and linking again starts a new link.

A `DOWN` reports every end. A link reports only a crash, and a remote link
also a partition: a target that stops or is terminated, before or after the
`link`, sends its linked actors nothing, whether it is local or remote. A supervised role with no current child answers
for the child that last held it. What each observer sees as an actor ends is
the table of §5.10.3.

A partition is the target's node being ruled unreachable: declared dead,
gone, or restarted as a new session (HEW-DIST-SPEC §9.1). A remote link's
partition crashes the linked actor with `CrashKind.PartitionDetected` unless
the link was made with `link(pid, on_partition: LinkPartition.Unlink)`, which
removes the link and leaves the actor running. The choice is written at the
call as a variant of `LinkPartition`, `Crash` being the default, so the link a
call makes is known where it is made. A crash of the target is fatal under
either choice, and a local link has no partition.

Their operand, and `unlink`'s, is an actor. A supervisor handle, a tree or a
nested supervisor role, is refused at compile time, directly, through a
function value or through a closure: link to or monitor one of its actor child
roles, or wait for the tree with `stopped`. A closure whose parameter reaches
`link`, `unlink` or `monitor` stays generic, so one closure can observe actors
of different types; each call of it is judged with the value it passes, and a
call that passes a supervisor or a non-actor is refused at that call.

Both are actor-context operations, because only an actor can receive the `DOWN`
record or the linked exit the call subscribes to. A `link` or `monitor` written
directly in `main` is `E_ACTOR_CONTEXT_REQUIRED`, refused at compile time. The
same call reached through a free function that `main` happens to call is the
same fact decided at run time: `Err(LinkError.NoContext)`. It is decided at run
time deliberately — the execution context is dynamic (§4.2), and a static
"actor-only function" marker would colour every function that might one day
link. Neither form succeeds silently, which is the property that matters: a
subscription with no reader is always reported.

### 5.8 Process Exit Status (normative)

A Hew program's exit code is:

```text
user_code = the argument to exit(code), if the program called it;
            else main's return value, if non-zero;
            else the first non-zero shutdown(code:);
            else 0
final     = user_code      if user_code != 0
          = 1              if a language fault went unrecovered, the program
                           stalled, a shutdown deadline cut work, or an actor
                           was unresponsive (§5.9.5)
          = 0              otherwise
```

The process status is the low byte of `final`, with 1 substituted when a
non-zero value would otherwise yield 0. A unit `main` returns 0. A non-zero code the program chose is never
overwritten: it is already a failure and carries more information than `1`. A
zero never masks a fault. This rule combines the chosen code with faults
already recorded on termination. An explicit `exit(0)` does not erase an
already recorded unrecovered fault. One ending is outside the rule: a shutdown
that a SIGINT requested ends by SIGINT after Stop, whatever `final` is
(§5.9.6).

**Three ways to end differ.** Returning from `main` completes its structured
task lifetime and cleanup, and the program then runs until its work is done
(§5.9). A `main` that ends by a trap or panic also completes its cleanup, then
requests shutdown with no grace period, and a top-level supervisor that fails
requests one with no deadline (§5.9.2). `shutdown` requests an orderly stop of the work that remains, with an
optional deadline and status. `exit(code)` terminates immediately: it does not
run lexical cleanup, deferred actions, child draining or actor stop hooks. Use
orderly return or `shutdown` when that cleanup is required. Hardware faults
and process abort are also outside graceful cleanup (§5.7).

**A signal-requested shutdown** that finishes its work exits with `final`: 0
for a healthy server. SIGINT is the exception: once Stop has run, the process
ends by SIGINT itself, which a shell reports as status 130 (§5.9.6). Only a
second signal ends a process at once.

**A closed standard output ends the program by SIGPIPE.** A write to stdout
that fails with a broken pipe restores the default disposition and raises
SIGPIPE, as a C program does, so `prog | head -1` ends quietly.

**Traps and panics are faults under this rule.** A trap or a `panic()` that no
supervisor recovers ends the process with status 1, wherever it was raised,
`main` included. It first writes one line to stderr: `hew: failure: ` followed
by the trap kind and its code, and, for a panic, `: ` and the panic text — for
example `hew: failure: IndexOutOfBounds (205)`. The code in that line is the
runtime's internal fault tag and names the failure for a reader; it is never
the process exit status.

**An exit that crashes decide says so.** When `final` is 1 only because
faults of actors went unrecovered, a native run writes a last line to stderr,
`hew: exiting 1: 2 unrecovered actor crashes`, with their number. It counts
each fault this section calls unrecovered once, however it came to be: no
supervisor, a spent budget, a restart that was cut, or a stop hook.

**A failure names the actor it ends.** When a fault ends an incarnation as
`Crashed` (§5.10.1), the failure line is followed by a line that names that
incarnation and, for a supervised actor, a line that gives its role:

```text
hew: failure: UserPanic (212) at app.hew:10:15: worker failed
hew:   in actor Worker#5 handler Worker.run
hew:   supervised as App#3/Pool#1/worker
hew:   restarted from actor #2
```

The actor is written as its type, `#` and its `ActorId` number (§2.1.4). The
role is the path of supervisors from the outermost inwards, each written the
same way, then the child's name, which for a member of a `children` set is
the set's name. A supervisor takes its number once its children are
constructed; until then it is written as its type alone. A third line names
the incarnation that last failed in the same role, when there was one. Native
runs add the source location to the failure line when the build carries it,
and the worker thread to the actor line; the sandbox has neither. Everything
else in these lines is the same on every engine. The actor named is the one
whose incarnation the fault ends:

- A fault in a handler, or in anything its turn calls, names the handler's
  actor and ` handler ` with the handler as `Type.handler`.
- A fault in a field initializer or in `init` ends the turn that evaluates the
  `spawn`, since no actor exists until construction finishes. The lines name
  the spawning actor, its handler and its own role. This holds when the
  `spawn` is of a supervisor and the fault is in one of its children: the
  supervisor is not constructed, and neither it nor the child is named.
- A fault in an `#[on(stop)]` hook, or in a `#[resource]` close of the state
  an ending actor releases, names the ending actor without a handler, and its
  role. The actor that asked for the stop is not charged.
- A fault in the `init` of a replacement (§5.5) ends no actor and no turn: the
  supervisor starts the replacement by itself. The failure line is followed by
  the line that gives the role the replacement was made for, and by no line
  that names an actor. When the replacement is of a nested supervisor and the
  fault is in one of its children, the role is that child's.
- A fault that ends no actor, such as one in `main` or in a `spawn` that
  `main` evaluates, is followed by neither line.

**`fn main() -> Result<(), E>`** requires `E: Error` (§2.2.1). Returning
`Ok(())` sets `user_code` to 0. Returning `Err(e)` writes one line to stderr —
`error: ` followed by the error's `Display` text — and sets `user_code` to 1.
The error reaches the operator through the same `Display` a log line uses; a
program that returns `Err` and prints nothing is not conforming.

**Each supervised crash carries a record**, opened at the crash site and settled
by exactly ONE ruling. A crash is HANDLED only when a recovery took EFFECT — the
failed child is alive again. Not when one was intended: a non-null parent
pointer, a message that was sent, a timer that was requested are all plans that
can fail after they are made.

Two rulings transfer a record:

- **escalation** to a parent that ACCEPTS it (§5.5). The record stays open and
  the parent's own ruling settles it. A subtree the parent then restarts CLEARS
  the record — nested budget exhaustion followed by a recovery upward is not a
  fault of the run.
- **arming a delayed restart** (the backoff in §5.4). The record stays open and
  the restart's effect when the timer fires settles it.

**An actor fault is unrecovered** when it reaches a point with no recovery
authority left:

- an actor crashes with no supervisor attached — nothing owns the recovery
  decision; a top-level supervisor actor crashing is this case, since it has no
  supervisor of its own;
- a supervisor rules that it cannot recover the fault: the restart budget is
  exhausted (§5.4), the restart itself produces
  no child, or an `#[on(crash)]` hook answers `Escalate` at a supervisor with
  no parent. The last two that reach a top-level supervisor also stop the
  program (§5.9.2);
- a TRANSFER fails: the parent is stopped or closed and never receives the
  escalation, the restart timer cannot be armed, or a deadline cuts an armed
  restart before it takes effect. Handing a record to an authority that never
  receives it, or cancelling that authority before it acts, leaves the fault
  unrecovered;
- a supervised crash whose supervisor never rules at all — its supervisor was
  already stopping, its mailbox was closed, or shutdown joined the workers
  before the queued decision ran. An undelivered decision is not a recovery.
  The exception is a supervisor that stops because it escalated, or because
  a parent's group restart took it: a crash below it joins the record that
  escalation or restart answers, and settles with it, so a subtree the parent
  restores leaves the exit status successful.

**A crash the program's own policy settles is accepted.** A `temporary` child
is declared never to come back, and an `#[on(crash)]` hook that answers
`GiveUp` chose to leave its child down. The supervisor rules as the program
asked, the child stays down, and the crash does not fail the run. The failure
line for the crash is still written.

A crash a supervisor HANDLES or ACCEPTS leaves the exit status successful.
That, and only that, keeps a crashed actor out of the exit status. A ruling settles only its own
record: one supervisor recovering its child does not clear a sibling
supervisor's unrecovered crash, and a later successful restart does not retract
an earlier unrecovered fault. A crash raised after shutdown has begun counts
exactly like one raised mid-run.

The rule does not depend on program shape. A program that contains a supervisor
and ALSO spawns an unsupervised actor that crashes exits non-zero — the
supervisor recovers what it supervises, and nothing else.

### 5.9 Program End and Shutdown (normative)

A Hew program runs until its work is done. Returning from `main` ends the root
task; it is not a request to stop. A `main` that fails by a trap or panic is
one, and so is a top-level supervisor that fails (§5.9.2). Nothing else has a
default time limit.

#### 5.9.1 Work and the end of a program

**Work** is exactly:

1. a handler turn that is queued, running or suspended, whether it waits on a
   sleep, an I/O operation, a call to another actor, a stream or a channel;
2. a pending one-shot timer, `mailbox(self, after: d)`, and an armed restart
   backoff (§5.4);
3. a live task. Most tasks belong to a turn or to `main`, so this follows from
   the first rule and from `main` itself. A generator that an actor keeps in its
   state can hold a task after the turn that started it ended; the actor then
   has work although none of its turns is running;
4. a supervisor stop already requested and not yet finished, such as one
   `main` made before it returned: its children's `#[on(stop)]` hooks are
   turns still to run.

These are **not** work: an actor waiting for messages; an `#[every]` handler
between ticks; an open listener nobody is waiting on; a held handle; and
everything a `#[background]` actor does.

`main` is work until it returns. The program is **done** when `main` has
returned and no work remains. While work remains, everything keeps running as
it did before `main` returned: periodic handlers tick, listeners accept and
supervisors restart children within their budgets. A restart under way when
`main` returns finishes, and a stop held behind it then applies (§5.3).

- An actor parked in `accept`, `recv`, `io.read_line` or on
  `os.shutdown_signal()` holds the program open with no limit. That is a
  server.
- A batch program ends when its actors have emptied their queues. It does not
  stop its actors by hand.
- A program whose actors are all idle ends when `main` returns.
- An actor with only an `#[every]` handler does not hold a program open. A
  periodic-only daemon waits for its termination request at the end of `main`
  with `os.wait_for_shutdown();`. This keeps signal handling with the runtime.

**Background actors.** `#[background]` on an actor declaration marks an actor
whose turns, waits and timers are not work. It runs normally while other work
holds the program open. When the program is done it is cancelled with
`terminate` semantics before the other actors stop (§5.9.4): its `#[resource]` fields are
closed, its `#[on(stop)]` hooks do not run, nothing is reported and the exit
status is unaffected. Its restart backoffs are not work either, and its turns
do not hold a virtual clock (§5.9.5). Use it for helpers that wait by design, such
as watchers and cache refreshers. An
unmarked actor parked inside a handler holds the program open unless the
turn only observes Close (§5.9.3). The report in §5.9.5 names each holder.

#### 5.9.2 Shutdown requests

One operation ends a program that still has work: a **shutdown request**.
`shutdown` is a builtin beside `exit`:

```hew,no_run
fn main() {
    shutdown();                        // finish accepted work, then stop; no limit
    shutdown(within: 25s);             // accepted work gets 25 seconds, then is cancelled
    shutdown(within: 0s);              // cancel now; the program still stops in order
    shutdown(code: 2);                 // as shutdown(), and exit with status 2
    shutdown(within: 10s, code: 2);
}
```

`shutdown` accepts two optional labelled arguments. `within:` takes a
`duration` and `code:` takes an `i64` with the same portable process status
mapping as `exit` (§5.8). An unknown, repeated or positional argument to
`shutdown` is a compile-time error.
A negative `within` is a deadline that has already passed and acts as `0s`.

`shutdown` returns unit at once and never suspends: like `stop(a)`, it only
requests. It is callable from `main` and from any handler. Repeated requests
are idempotent: the earliest deadline wins and the first non-zero code wins. A
function named `shutdown` that the program declares or imports owns its call
sites (§2.1).

`exit(code)` is the immediate exit (§5.8): it requests nothing, runs no hooks
and loses queued work. A termination signal with no subscriber is the same
request as `shutdown()` (§5.9.6). Returning from `main` is not a request: the
program ends when it is done, and a request that arrives earlier or later
leaves that rule alone.

**A failed `main` is a request.** When `main` ends by a trap or `panic()`, the
runtime requests shutdown after `main`'s own cleanup has run, as
`shutdown(within: 0s)` would, or within `HEW_SHUTDOWN_WITHIN` when the operator
set it (§5.9.6). Work still running is cut and reported, idle actors run their
`#[on(stop)]` hooks, and supervisors stop in order. The process exits 1 under
§5.8 unless the program already chose a non-zero code. A `main` that returns,
including one that returns `Err`, makes no request.

```hew,no_run
actor Slow {
    receive fn nap() {
        sleep(1h);
    }
}

fn main() {
    let slow = spawn Slow;
    let _ = mailbox(slow).nap();
    panic("boom");
}
// stderr:
//   hew: failure: UserPanic (212) at main.hew:10:11: boom
//   hew: shutdown deadline (0s) reached; cancelled 1 actor
//   hew:   Slow#1 handler nap: sleeping, wakes in 59m
// exit 1, at once
```

**A failed top-level supervisor is a request.** A supervisor that no other
supervisor supervises fails when its restart budget is spent, or when a
child's crash is escalated past it. It stops its tree and requests shutdown,
as `shutdown()` would, or within `HEW_SHUTDOWN_WITHIN` when the operator set
it. No deadline applies otherwise: `main` may still be running, and it can
observe the failure, for example by `stopped(sup)`, and return. Close ends
listener admission and wakes shutdown observers, so a server whose tree
failed stops instead of answering `Dead` to every request. The process exits
1, since the crash went unrecovered. A stop the owner asks for while the tree
restarts children to answer a crash waits for that restart to settle (§5.3),
so the crash counts as recovered and the program's status follows it. A
`terminate`, or a stop that a shutdown request or a signal applies before the
restart settles, cuts the restart, as does a stop that cancels a restart waiting out
a backoff delay: the crash stays unrecovered, but the tree
does not request shutdown, since the request ended it, not a failed
recovery. To keep a part's failure local, give it
a parent supervisor that restarts it.

```hew,no_run
actor Worker {
    receive fn fail() {
        panic("worker failed");
    }
}

supervisor Tree {
    intensity: 0 within 60s;
    child worker: Worker;
}

fn main() {
    let tree = spawn Tree;
    let _ = tree.worker.fail();
    stopped(tree);
    println("the tree stopped");
}
// stdout: the tree stopped
// stderr:
//   hew: failure: UserPanic (212) at main.hew:3:9: worker failed
//   hew: supervisor Tree#2 [one_for_one] giving up on child worker: ...
// exit 1
```

#### 5.9.3 Phases of a request

A request moves the program through three phases.

1. **Close.** Listeners end admission, shutdown observers wake, and a `main`
   that has no part in the stop ends: at once when a signal made the request,
   and otherwise at the next new work it starts. Periodic ticks and one-shot
   timers that are not yet due are cancelled. Armed restart backoffs run under
   their existing policy, budget and deadline.
2. **Finish.** Accepted turns run to completion, including the calls, sleeps
   and connections they start. Supervisors keep restarting children within
   their budgets, so a call queued behind a crash still reports `Restarting`
   and can be retried. A restart whose replacement is still in its `init`
   when the request arrives is cancelled, and a stop held behind it applies
   (§5.3). Nothing bounds this phase unless a `within` was given;
   the operator's kill timer and a second signal remain the outer bound.
3. **Stop.** The sequence in §5.9.4.

When only shutdown observers remain after `main` returns, Close wakes them
and Finish runs their continuations. A program with no work or observers
goes through Close to Stop, so a stop hook that waits for the shutdown
returns at once.

**Cut.** When a `within` deadline arrives with work remaining, the remaining
work is cut. Each busy actor gets `terminate` semantics: its turn is cancelled
at its next suspension or safepoint (§4.5), its queue is discarded, its
`#[on(stop)]` hooks do not run and its `#[resource]` fields are still closed.
An actor that had finished stops gracefully as usual. `main`, if it has not
returned, is cancelled the same way as a scope whose `within` deadline has
expired: at its next suspension or safepoint, running its deferred actions and
closing its resources. A `main` that returns before reaching either simply
returns. The deadline therefore ends a program whose `main` sleeps or waits, so
a daemon that parks `main` on a wait does not outlive its operator's deadline.
A deferred action is not cut: one that has started, in `main` or in a turn,
runs to its end, and the program waits for it.
The runtime writes one report (§5.9.5) and the exit status becomes 1. A
deadline with no work remaining changes nothing: `shutdown(within: 0s)` with
every actor idle runs every hook and exits 0.

The deadline is measured on the runtime clock. Under the deterministic driver
that is virtual time, so a cut happens at exactly its virtual instant.

**`main` after Close.** `main` is work, and Close treats it by whether it takes
part in the stop. It does once `main`, or a task of it, has called
`os.wait_for_shutdown()`, waited for a connection on a listener, opened
`os.shutdown_signal()`, or called `shutdown`. One such call counts for the rest
of the run, also when it lost a `select` or its stream has been closed. Such a
`main` finishes like an accepted turn: its calls, processes and connections are
admitted until it returns. It can save through its actors before it ends.

Close ends any other `main`. It is cancelled as a scope whose deadline has
expired: its deferred actions run and its resources close. The stop reports
nothing for it and the exit status is the request's own (§5.8, §5.9.6), so a
program needs no code for Ctrl-C. A panic in a deferred action is still a
failure. Where `main` ends depends on the request:

- **A termination signal** ends it in the wait it is in: a `sleep`, a call, a
  read, a `select` or the join of its tasks. A `main` that is running ends at
  its next suspension or safepoint (§4.5), so a loop that computes ends too. If
  it first makes one of the calls that take part, such as a first
  `os.wait_for_shutdown()`, it stays and finishes.
- **A `shutdown` from a handler, or a top-level supervisor that failed,** leaves
  it what it already waits for. The first new work that `main` or a task of it
  starts ends it, in place of a refusal: a call or submission to an actor, a
  call still waiting for room in a full mailbox, a process, a connection or a
  listener. After a signal, new work ends it the same way. A `panic` that
  unwraps the refused start of a process or a listener is part of that end, not
  a failure.

A call that `main` made before the signal and that its actor accepted is
accepted work, although nobody awaits the reply any more: the request stays
queued and its turn runs in Finish. This differs from other cancellations,
which withdraw a queued request (§4.5).

Code outside `main` and every accepted turn, such as an embedding host, has
nothing to cancel and is refused. The destination actor is still alive, so a
refused call never reports `Dead`. A completion call without `.Reject` reports
`ActorError.NodeNotRunning`: it holds no request to return. A
`policy(target, on_full: .Reject)` call reports `ActorError.Rejected` and a
`mailbox(target)` submission reports its `SendFailure`, both with
`reason == SendError.LocalShutdown` and the unaccepted request returned.

Request deadlines retain the same queued/claimed boundary during shutdown.
An expired queued ask does not begin merely because the runtime is shutting
down; a claimed handler stays subject to the actor and shutdown lifetimes.

**Handles and waits.** Close preserves data operations in accepted work,
including in-flight client requests and connection attempts. Reads, writes
and waits on sockets, pipes, FIFOs, standard input, child processes, HTTP
bodies and actor streams keep their ordinary outcomes whether they start
before or after Close. A stream reaches EOF when its source ends. Caller
cancellation and an expired shutdown deadline can still cancel the operation.

A wait for standard input does not hold a program open after a termination
signal (§5.9.6). In a `main` that has no part in the stop it ends with `main`.
Once nothing else can move the program, the runtime also cancels every other
turn, and a `main` that takes part, that waits for one: deferred actions and
closes run, and Stop follows. This is not a stall: it writes no report and
leaves the exit status alone. Other work still finishes first, and input that
arrives while it does is read as usual. A program that has called
`os.wait_for_shutdown()` takes its own steps at the stop, such as asking
whether to save, so its reads of standard input still wait. So does a read
after a `shutdown()` that the program itself requested.

Listeners stop admitting connections everywhere and their `incoming` streams
end. A client that arrives after Close, or that waited and was never accepted,
is refused at once, even while the program finishes other work. A stopped
listener keeps its handle and still reports its port. Every `main` may still spawn an actor, which is no work until something
calls it.

**Observing Close.** `os.wait_for_shutdown() -> ()` suspends until Close takes
effect. All observers wake, including for a program's own `shutdown()`.
Later calls return immediately. Tasks, handlers and `main` can wait directly
or use the call as a `select` source. A losing arm withdraws its wait. Scope
cancellation and deadline cuts unwind observers like other suspending calls.
Observing Close leaves default signal handling in effect.

The wait itself contributes no work. Once `main` returns, a turn parked only
on this wait can let the program finish if it has no queued calls or other
work. A `main` parked on this wait is still live: a daemon may wait this way
until a handler or termination signal requests shutdown. This also applies
while `main` is joining its own observer tasks before returning.

Close also ends every `os.shutdown_signal()` stream, whether `shutdown`, a
signal with no subscriber or the end of all work led to it: a parked receive
returns `None`, and a later receive returns `None` at once, because the end it
waits for has come. A `main` that ends with `let _ = os.shutdown_signal().recv();`
therefore returns when a handler calls `shutdown`.

A plain session read can hold the program open until its peer sends data or
closes, or a deadline cuts the work. Select on `os.wait_for_shutdown()` at
the boundary between requests when an idle session should finish at Close.

#### 5.9.4 Stop order

Stop runs once, when the program is done or Finish ends, after Close (§5.9.3).
Each phase waits only for the ends of its own members (§5.10.1); it never
cancels anything, so a turn that belongs to a later phase cannot fail an
earlier one.

1. Supervisor stops already under way, such as one `main` requested before it
   returned, finish.
2. `#[background]` actors are terminated (§5.9.1): no hooks run and nothing is
   reported.
3. Unsupervised actors: all of them close to new messages first, then stop is
   requested of each in reverse spawn order, and they are awaited together.
   They are the ad-hoc clients (sessions, readers), so their `#[on(stop)]`
   hooks can still call the supervised services; a call from one hook to
   another unsupervised actor is refused, whichever hook runs first.
4. Top-level supervisors, the latest spawned first, one at a time.
5. A hook may have spawned or stopped something: the order starts again at
   step 1 until a pass finds nothing to do.
6. Workers join, output flushes and the exit status is settled (§5.8); it is 1
   if any actor was left behind (§5.10.5).

**A supervisor's stop**, here, at `stop(sup)` and in a group restart (§5.3),
stops its children in reverse start order: the start order of §5.1, which is
declaration order adjusted by `wired_to`, reversed. A child therefore stops
before the dependency it is wired to, and that dependency still answers its
stop hook. The stops are serial: each child reaches `Ended` or `Left` before
the next one is stopped. A nested supervisor stops its own children the same
way before it ends. A `children` set stops at its own position in that order,
and its members stop in reverse start order, the most recently started first,
each within the set's `stop:` bound.

Each child is bounded by its own `stop:` clause (§5.10.4): `stop: 0s`
terminates at once, `stop: 10s` allows ten seconds, and a child with
`stop: none`, or with no `stop:` clause, may take as long as its hook needs.
A stop that overruns its bound is terminated and its hook does not finish.
Only a child's own clause bounds it: a nested supervisor's `stop:` clause
bounds the nested supervisor's own end, and each of its children is bounded by
its own clause.

A `within` deadline never bounds Stop: it bounds Finish only. The bounds on
Stop are the children's `stop:` clauses, and an unsupervised actor's hook has
none. A hook that must be bounded belongs to a supervised child with a
`stop:` clause.

#### 5.9.5 Stuck programs and reports

Three conditions end a program that cannot finish normally. None of them waits
for a guessed timer, and a wait that can still be satisfied is never a
failure: a server waiting on a socket is running, not stuck.

| Condition | Detection | Outcome |
| --- | --- | --- |
| **Stalled**: work remains but nothing can ever wake it | no ready turn, no timer of any kind armed, no I/O wait, no host or blocking-pool operation and no signal that can wake the waiting work | the program reports it at once, recovers it as below, runs Stop and exits 1 |
| **Cut**: a `within` deadline arrived with work remaining | the deadline is an ordinary runtime-clock timer | the cut report (§5.9.3), exit 1 |
| **Unresponsive**: a cancelled turn never reaches a suspension or safepoint, which happens only inside foreign code | a fixed acknowledgement period of one second of wall-clock time after cancellation; it bounds noticing a cancellation, not doing work, and time inside a deferred action does not count | the program reports it and exits 1 without freeing that actor |

**Recovering a stall.** A stall is recovered by the steps of §5.10.5, in Finish
and in Stop alike. A cancelled turn unwinds as at a suspension and its caller
is answered `Dead`; the actor is not stopped, serves later messages and stops
in order with its hooks. A stop hook that waits is cut only when nothing more
can be cancelled, and an actor whose cleanup still waits after that is left
behind while the stop order goes on. A restart whose replacement's `init`
waits on work that cannot arrive is stalled the same way, whether or not
`main` has returned: the report names its role as `restart pending` and the
run exits 1. A program reports one stall.

A stall is only visible when no timer of any kind is armed, so a program with a
live `#[every]` handler, or with work that keeps re-sending to itself, is not
stalled. It runs until something ends it, and the held-open report names what
it is doing. A native daemon whose `main` waits on `os.wait_for_shutdown()`
can receive a termination signal even without a signal subscriber. It
continues waiting.

**Timers and ready turns.** Every engine follows two rules. A timer that is
due fires before the next ready turn runs, so an actor that keeps itself busy
never starves a sleeper. Where time is virtual, as under the deterministic
driver and in the sandbox, it moves on to the next timer only when no
foreground turn is ready, so ready `#[background]` turns (§5.9.1) do not hold
it; apart from that, only the tick for a spent scheduling budget (§9.0)
advances it. A foreground actor that never
stops being ready therefore holds a virtual clock: the program ends when the
step budget is spent, with the held-open report and exit 1, on the driver and
in the sandbox alike. On a real clock the same program runs its timers and
finishes.

Virtual time moves both clocks. Under the deterministic driver, which `hew
test` uses unless a test is marked `#[real_time]` (§12.6), and in the
sandbox, `instant.now()` and `timestamp.now()` advance together, so code that
schedules by the calendar, such as a cron-style job, runs under a virtual
clock exactly as code that schedules by `instant` does.

Hew's own test tooling can ask the deterministic driver to model a slow host.
At points the seed chooses, virtual time then moves on to the next timer while
foreground turns are still ready, up to a fixed total for the run. A program
can meet the same order of events on a real clock, where a deadline may pass
before the work it bounds has started. This is off unless requested, and `hew
test` never requests it.

**Report format.** Every report goes to stderr. Each line, a continuation line
included, begins `hew: `, and a continuation line adds two further spaces after
the prefix. Native and sandbox execution print the same lines. A count reads
`1 actor` or `N actors`, `0 actors` included.

A duration that was requested prints as the Hew literal that spells it, in the
largest unit that divides it exactly (`25s`, `1500ms`, `2m`). A duration that
was observed, such as an age or a remaining time, prints in the largest whole
unit it reaches, rounded down (`42s`, `58m`).

The **held-open report** says what keeps a program running. It is printed for
SIGQUIT, SIGINFO and Ctrl-Break, for a `hew test` or `hew run --timeout` that
runs out of time, and when the sandbox or the deterministic driver spends its
step budget, which then ends the program with status 1:

```text
hew: main returned 42s ago; held open by 4 actors
hew:   Indexer#7 handler rebuild: running on worker 2, 61 queued
hew:   Refresher#9 handler refresh: sleeping, wakes in 58m, timer pending
hew:   Uploader#11 handler send: waiting for a reply
hew:   Cache#4/cache: restart pending
```

While `main` has not returned, the first line reads
`hew: main is running; 2 actors hold work` (`1 actor holds work`).

One line follows for each actor the heading counts, in the order of their ids:
`Type#id[ handler name]: activity[, N queued][, timer pending]`. The line names
the handler of a turn that runs or waits, and no handler for a lifecycle hook.
The activity is `running on worker N` or `running on the main thread` for a
turn that runs now; `runnable` for one that waits for its turn; and `stopping`
for an actor whose end is under way. A turn or stop hook that waits for
something says what it waits on:

| Activity | The turn waits on |
|---|---|
| `sleeping, wakes in 58m` | a `sleep`, with the time it has left |
| `waiting for a reply` | the reply to a call |
| `waiting on a stream` | a stream read or write |
| `waiting on I/O` | a file, network or other I/O operation, or an `#[offload]` or `#[blocking_on]` call |
| `waiting for a task` | an `await` or a scope's join, or a task in a generator the actor keeps |
| `suspended` | anything else: a `select`, a permit, a generator, a full mailbox, another actor's start or stop |

A turn's wait is what the turn itself parked on; a task it started or a
generator it drives is part of that wait and is not named. An actor that only
has queued messages or a pending one-shot timer shows no activity. A crashed child whose
restart waits on its backoff or is under way counts as an actor. Its line comes
after the others and gives its role path, the outermost supervisor first, each
supervisor labelled by its type and id (`Cache#4/cache`).

The other reports have these forms:

```text
hew: stopping; finishing 2 actors (no deadline). Signal again to end now.
hew: stopping; finishing 2 actors (within 25s). Signal again to end now.
hew: stopping; finishing main (no deadline). Signal again to end now.
hew: program cannot finish: 2 actors wait on work that cannot arrive
hew: program cannot finish: 1 actor waits on work that cannot arrive
hew: program cannot finish: main waits on work that cannot arrive
hew: shutdown deadline (25s) reached; cancelled 2 actors
hew: Indexer#7 did not yield after cancellation (handler rebuild); exiting without its cleanup
hew: main did not yield after cancellation; exiting without its cleanup
```

The `stopping` line is printed at once when a signal requests shutdown while
work remains. A `main` that the signal ends is not such work, and nothing is
printed when no other work remains. If the program is still running cleanup or
a stop hook one second after a signal that printed nothing, the line is printed
then, without the deadline once Stop has begun, which no deadline bounds:
`hew: stopping; finishing 1 actor. Signal again to end now.` Under the
deterministic driver that late line is never printed. The deadline in it is the
one in force, the operator's or the program's, whichever is earlier. The
`stopping`, stall and cut headings are followed by the lines of what they
count, in the form above. A `main` that has not returned is listed first, as
`hew:   main: suspended` when it waits for something and `hew:   main: running`
otherwise, and is not counted; a stop or stall in which only `main` is left names it in
its heading. The unresponsive line names the handler only
when one was running.

#### 5.9.6 Termination signals

SIGTERM and SIGINT on Unix, and Ctrl-C and console close on Windows, are
termination requests. By default a request is a shutdown request (§5.9.2): it
ends `main` where it waits or at its next loop check, with its cleanup, unless
`main` takes part in the stop, and accepted turns finish (§5.9.3). A program that never starts the actor runtime keeps the platform
default and ends without cleanup. Actors and tasks start it, and so do library
operations that wait on I/O, offload work or read a stream, such as
`io.read_line`. SIGQUIT, SIGINFO and Ctrl-Break are not requests: they print the
held-open report (§5.9.5) and the program carries on.

**Operator deadline.** `HEW_SHUTDOWN_WITHIN=<duration>` in the environment
applies `within` to every shutdown that a signal requests. The value is a
duration literal (§12.3) such as `25s` or `2m`. It does not affect `shutdown()`
called by the program, and the earliest deadline wins. When it is unset a
signal-requested shutdown has no limit. A value that is not a duration literal,
with no unit, a sign or an unknown unit, is refused at start-up: the program
writes a diagnostic that names the variable and ends with status 1 before
`main` runs.

The deadline bounds Finish, not Stop (§5.9.4). A platform that kills a service
after a grace period needs the whole stop to fit inside it: set the deadline
below the grace period, and bound slow hooks with `stop:` clauses on the
supervised children that own them. A program that observes the signal itself
through `os.shutdown_signal()` and then calls `shutdown` has not been requested
by a signal, so the operator's deadline does not apply to it; it passes its own
`within` and picks one below the grace period.

**Ending.** A second signal during a shutdown ends the process at once, the
way the platform ends it for that signal; Stop does not run. Only signals that
reach the default reaction count: one that a subscriber receives does not, and
neither does a shutdown the program requested or a program that is done and
running Stop. The first signal that arrives in any of those states is an
ordinary request, and the next one ends the process at once. A first signal
that arrives while Stop is running changes only how the process ends (below),
and prints a `stopping` line only if the stop is still running a second later
(§5.9.5).

At a terminal, one Ctrl-C therefore ends a program whose `main` sleeps,
computes, waits for its actors or waits at a prompt, after its cleanup and the
turns its actors accepted. Those turns, and a `main` that takes part in the
stop, may take longer: the first Ctrl-C prints the `stopping` line, and a
second ends the program at once. `hew run`, with `--watch` too, behaves the
same way as the executable it runs, and the watch ends with the program.

When a requested shutdown completes, SIGTERM ends the process with the final
exit status (§5.8). A shutdown that a SIGINT requested runs Stop and then ends
the process by SIGINT, which a shell reports as status 130, so that shells and
build tools stop their own work. This holds even when `shutdown(code:)` or
`main` chose a code. A shutdown is SIGINT-requested when the first signal to
reach the default reaction was SIGINT. A program that receives Ctrl-C through
`os.shutdown_signal()` and then calls `shutdown` makes its own request and ends
with the final status. On Windows a Ctrl-C that requested the shutdown ends the
process with status `0xC000013A`, which is the status Windows gives a process
that Ctrl-C ended; console close and every other request end with the final
status.

`os.shutdown_signal()` hands the decision to the program. It returns a
`Stream<()>` that receives one `()` per request; requests that arrive before
the next receive coalesce into one. While any such stream is open, a request
starts no shutdown: root calls keep working, and the program decides what to
do, by calling `shutdown`, by returning from `main`, or by carrying on. An
open subscription is not work, but an actor or `main` parked on its `recv` is.
Closing every subscription restores the default. The stream never ends on its
own: only a shutdown request that the program makes ends it (§5.9.3). It is a
`select` source (§6.4.5):

```hew,no_run
import std.os;

actor Journal {
    var entries: i64 = 0;
    receive fn record() {
        entries += 1;
    }
    receive fn flush() -> i64 {
        entries
    }
}

fn main() {
    let stop = os.shutdown_signal();
    let journal = spawn Journal;
    for i in 0..3 {
        let stopping = select {
            request from stop.recv() => true,
            after 10ms => false,
        };
        if stopping {
            break;
        }
        journal.record().expect("record");
    }
    let saved = journal.flush().expect("flush before exit");
    println(f"flushed {saved} entries");
}
```

Windows treats console close differently from Ctrl-C: it ends the process as
soon as the console control handler returns, so a close request reaches a
subscriber, or starts the default shutdown, but neither can rely on running to
completion. A Windows program that must save work on console close saves it
before the request arrives.

A write to a closed standard output ends the program by SIGPIPE on Unix
(§5.8). Windows and wasm32 have no such signal: there the failed write is
dropped, as every standard-output write is queued (§4.7), and the program
carries on.

A signal handler installed through FFI competes with the runtime's own and is
not supported; `shutdown_signal` is the program's way to observe a request.

#### 5.9.7 Examples

**A batch job** needs nothing beyond returning from `main`. Every queued
resize runs, `report` runs, and the status is 0.

```hew
import std.os;

actor Resizer {
    let out_dir: string;
    var done: i64 = 0;

    receive fn resize(path: string) {
        // read, scale and write the image under out_dir ...
        done += 1;
    }

    #[on(stop)]
    fn report() {
        println(f"resized {done} images into {out_dir}");
    }
}

fn main() {
    let resizer = spawn Resizer { out_dir: "thumbs" };
    for path in os.args_tail() {
        let _ = mailbox(resizer).resize(path);
    }
}
```

**A pipeline whose consumer must finish.** The producer is done long before
the consumer. A sleep inside a handler is work, so the program waits for it:
100 batches at 200 ms each end after about twenty seconds with `flushed 300
rows` and status 0.

```hew,no_run
actor Sink {
    mailbox 64;
    var written: i64 = 0;

    receive fn write(batch: Vec<i64>) {
        sleep(200ms);                 // a slow downstream
        written += batch.len();
    }

    #[on(stop)]
    fn flush() {
        println(f"flushed {written} rows");
    }
}

actor Source {
    let sink: Sink;

    receive fn run(batches: i64) {
        for i in 0..batches {
            let _ = mailbox(sink).write([i, i + 1, i + 2]);
        }
    }
}

fn main() {
    let sink = spawn Sink;
    let source = spawn Source { sink: sink };
    let _ = mailbox(source).run(100);
    println("submitted");
}
```

**A server with a graceful SIGTERM.** Closing listener admission ends
`incoming`. Each echo session selects between the next chunk and Close.
Once the session takes a chunk, it finishes writing it before waiting again.
The deadline bounds the time allowed for that write.

The standard HTTP server releases idle keep-alive connections at Close.
It finishes admitted requests, including reading their bodies and delivering
their responses, and sends `connection: close` when the response headers
are still open. It declines the next request.

`server.stop_accepting()` starts this drain for one HTTP listener. Pending
and subsequent accepts return `NetError.Cancelled`. The address is released
before the method returns. `server.cancel_connections()` also stops admission
and interrupts open connections. Both methods borrow the server. Releasing
the handle through `close()` or scope exit stops admission and lets accepted
requests finish.

`http.listen_with(addr, limits)` applies `http.Limits` from the first TCP
connection. It closes connections beyond `max_connections` (1 to 1024).
`request_timeout` bounds each request head and body separately.
`max_connection_age: .Some(age)` sets one deadline from TCP acceptance through
all requests and responses, including the drain. `.None` omits this deadline.
Durations must be positive and round up to whole milliseconds.

The HTTP client keeps connections open between requests. A server may close a
kept connection just as the next request goes out on it. A `GET` or `HEAD`
request that got no part of an answer then goes out once more on a new
connection, within the same timeout. Other methods report
`HttpError.Protocol`, because the server may have acted on the request.

A WebSocket server begins
the closing handshake at a message boundary. If a message has started,
the session finishes receiving it first.

```hew,no_run
import std.net;
import std.os;
import std.stream.{Sink, Stream};
import std.fs;

actor Session {
    let input: Stream<Result<bytes, fs.IoError>>;
    let output: Sink<bytes>;

    receive fn serve() {
        var open = true;
        while open {
            let next = select {
                _ from os.wait_for_shutdown() => .None,
                chunk from input.recv() => chunk,
            };
            match next {
                .Some(.Ok(request)) => {
                    let _ = output.send(request);
                }
                .Some(.Err(error)) => {
                    println(error);
                    open = false;
                }
                .None => {
                    open = false;
                }
            }
        }
        output.finish();
        stop(self);
    }
}

fn main() {
    let listener = net.listen("0.0.0.0:8080").expect("listen");
    for conn in listener.incoming() {
        let (input, output) = conn.split();
        let session = spawn Session { input: input, output: output };
        let _ = mailbox(session).serve();
    }
    // Bound any writes still in flight.
    shutdown(within: 25s);
}
```

**A supervised service that decides for itself.** The program observes the
signal, stops intake and lets the tree stop in reverse order: `api` first,
then `store` with a ten-second bound, then `journal` with none. Under a
platform grace period of thirty seconds, the ten seconds of Finish, at most
fifteen seconds of bounded stops and five seconds for the journal fit inside
it: the deadline bounds Finish only, and `stop:` bounds the rest (§5.9.4).

```hew,ignore
import std.os;

actor Journal {
    var entries: i64 = 0;

    receive fn record() {
        entries += 1;
    }

    #[on(stop)]
    fn sync() {
        println(f"journal synced at {entries}");
    }
}

actor Store {
    let journal: Journal;

    init(backing: Journal) {
        self.journal = backing;
    }

    receive fn put(key: string) {
        let _ = journal.record();
    }
}

actor Api {
    let store: Store;

    init(upstream: Store) {
        self.store = upstream;
    }

    receive fn handle(key: string) {
        let _ = store.put(key);
    }
}

supervisor Service {
    strategy: rest_for_one;
    intensity: 5 within 60s;

    child journal: Journal stop: none;
    child store: Store stop: 10s wired_to: { backing: journal };
    child api: Api stop: 5s wired_to: { upstream: store };
}

fn main() {
    let stop = os.shutdown_signal();
    let service = spawn Service;
    let _ = service.api.handle("first");
    let _ = stop.recv();              // wait for SIGTERM or Ctrl-C
    shutdown(within: 10s);
}
```

**Leaving at once.** Two different intents have two spellings. A helper that
should never keep the program open is `#[background]`: the program below ends
as soon as `main` returns, with status 0.

```hew
#[background]
actor Refresher {
    receive fn run() {
        loop {
            sleep(1h);
            // refresh a cache ...
        }
    }
}

fn main() {
    let refresher = spawn Refresher;
    let _ = mailbox(refresher).run();
    println("report written");
}
```

Ending with `shutdown(within: 0s)` instead cancels the sleeper without
`#[background]`, runs the other actors' stop hooks, closes resources, reports
the cancelled turn and exits 1. `exit(0)` leaves now and runs nothing.

### 5.10 Actor End of Life (normative)

This section is the one statement of how an actor ends, what its supervised
role answers while it ends, and what each observer sees. §5.3, §5.6, §5.7.1
and §5.9 refer to it. Native threads, the deterministic driver, WASI and the
sandbox follow it alike.

#### 5.10.1 States of an incarnation

A state belongs to one incarnation. A restart creates a new incarnation, which
begins in `Running`.

| State | Meaning |
|---|---|
| `Running` | Admits messages; idle, runnable, in a turn or suspended. |
| `Draining` | A stop was requested: admission is closed, and the running turn and the turns queued behind it finish. |
| `Hooks` | The queue is empty: the `#[on(stop)]` hooks run, then the `#[resource]` closes (§9.1.2). |
| `Cutting` | The actor is terminated: its turn or hook is cancelled at its next suspension or safepoint (§4.5), its queue is discarded, and its hooks do not run or do not finish. State release and `#[resource]` closes still run. |
| `Crashing` | A fault is recorded: `#[on(crash)]` runs and the supervisor's ruling is pending. |
| `Ended` | Cleanup has finished. The end is `Stopped`, `Terminated` or `Crashed(kind)` and never changes. |
| `Left` | Cleanup still waits after `Cutting` in a stall (§5.10.5): its waiters are released, the actor is never freed and the program exits 1. |

**The cause of an end.** An incarnation's end has one cause, fixed when the end
begins, before admission closes. A later cause may only escalate it: a stop
becomes a cut when its bound passes, when it is terminated, when it waits on
its own stop or when a stall cuts it, and any end becomes a crash when a fault
occurs. The end is settled when cleanup finishes: a stop gives `Stopped`, a cut
gives `Terminated` and a fault gives `Crashed(kind)`. That end is the
`DownReason` of §5.2.

**The ruling of a role.** A supervised role has one ruling, and every answer
in §5.10.3 reads it:

| Ruling | When |
|---|---|
| `Live` | The role holds a `Running` incarnation and no fault that restarts it is unsettled. |
| `Returning` | The occupant is ending, or the slot is vacant, and the restart kind, the budget and the crash hook, once it has answered, bring the role back. This includes a backoff delay, a crash hook that has yet to answer, and a group restart that takes the role. |
| `Gone` | The budget is spent, the restart kind declines, a requested stop or termination of the role is one its restart kind does not bring back, the crash hook answered `GiveUp`, or the supervisor or any supervisor above it is ending. |

An unsupervised actor reads as `Gone` once it has begun to end.

The supervisor alone writes a role's ruling, at one point per event, and
every waiter that depends on it is woken after the write. A fault writes
`Returning` before the faulting turn's caller is answered, so a request that
follows that answer always finds the role `Returning`.

#### 5.10.2 Transitions

| From → to | Trigger |
|---|---|
| `Running` → `Draining` | `stop(x)`, `stop(self)`, a supervisor's stop, a group restart that takes the role, or the program's end (§5.9.4) |
| `Draining` → `Hooks` | the queue is empty |
| `Hooks` → `Ended(Stopped)` | the hooks and closes return |
| `Draining` or `Hooks` → `Cutting` | the child's `stop:` bound passes (§5.10.4); under `stop: 0s` the stop is a cut from the start |
| any live state → `Cutting` | `terminate(x)`; a `#[background]` actor at the program's end (§5.9.1); a `within` cut (§5.9.3) |
| `Draining` or `Hooks` → `Cutting` | the ending actor's turn, or a task the turn started, waits with `restarted` on a role that the same stop takes, and so would wait on its own stop; this includes a stop that a nested supervisor passes on to its children |
| `Cutting` → `Ended(Terminated)` | cleanup returns |
| any state → `Crashing` → `Ended(Crashed(kind))` | a fault; a wait cycle is `CrashKind.WaitCycle` (§5.7) |
| role `Returning` → `Live`, or → `Gone` | the occupant reached `Ended` and the supervisor ruled (§5.2–§5.4) |
| a turn is cancelled and the actor stays `Running` | a stall, first step (§5.10.5) |
| `Hooks` → `Cutting` | a stall, second step |
| `Cutting` → `Left` | a stall, third step |

#### 5.10.3 What each observer sees

The role answers apply to a supervised role; for an unsupervised actor the
ruling is `Gone`. "By the ruling" means `Restarting` while the ruling is
`Returning` and `Dead` once it is `Gone`; the envelope that carries each
answer is given in §5.6.

| Observer | `Running` | `Draining`, `Hooks` | `Cutting` | `Crashing` | `Ended`, role `Returning` | `Ended`, role `Gone` | `Left` |
|---|---|---|---|---|---|---|---|
| A new call or submission | runs | by the ruling | by the ruling | by the ruling | `Restarting` | `Dead` | `Dead` |
| A call queued before the end began | runs | runs, within the bound | discarded unrun, by the ruling | as `Cutting` | answered already | answered already | `Dead` |
| The caller of the running turn | — | its reply | `Dead` | `Trapped(info)` | — | — | `Dead` |
| `stopped` (§5.10.4) | waits | waits | waits | waits | returns | returns | returns |
| `restarted(role)` | returns | waits unless `Gone` | waits unless `Gone` | waits unless `Gone` | waits until `Live` or `Gone` | returns | returns |
| A `monitor` `DOWN` | — | — | — | — | the end: `Stopped`, `Terminated` or `Crashed(kind)`, whether the monitor was made before or after | the end, as before | `Terminated` |
| An `#[on(link)]` hook, or a linked actor with none | — | — | — | — | notified only of `Crashed(kind)`, whether the link was made before or after; nothing for `Stopped` or `Terminated` | as before | nothing |
| Its report line (§5.9.5) | by its turn | `Type#id: stopping` while it drains; a hook that waits prints what it waits on, with no handler name | as before | `role: restart pending` once the slot is vacant | `Cache#4/cache: restart pending` | — | its last wait line, in the one stall report |

Five rules make every answer independent of scheduling:

1. **The ruling is settled before anything it explains is released.** When a
   supervised incarnation begins to end, its ruling is set before its mailbox
   closes or drains, from the cause that began the end. The supervisor's
   later ruling only confirms it or changes it to `Gone`, never from `Gone`
   back to `Returning`: a turn queued before a requested stop that faults
   while the actor drains does not turn the stop into a restart, although
   monitors and links see `Crashed(kind)`. A discarded request is answered
   from the ruling, never from the actor's state. A call or submission that
   an incarnation refused answers `Restarting` once the role holds a newer
   incarnation, never `Dead`: only a `Gone` role answers `Dead`.
2. **A stopping tree is closed to the outside.** A supervisor is ending when
   it, or any supervisor above it, has begun to stop. From that moment, before
   its own fault settles and before any waiter wakes, every role under it is
   `Gone`, and every incarnation under it refuses a call or send from outside
   the tree with `Dead`. Members of the tree keep serving one another until
   each one's own end begins (§5.9.4), so a dependent's stop hook can still
   call the sibling it is wired to. A call admitted before the supervisor
   began to stop was queued before the end began, and runs.
3. **A turn that a stall cancels answers `Dead`** and its queued messages are
   discarded, although the actor lives on and serves later messages. The
   ruling is not consulted, because nothing ended.
4. **A fault inside a stop hook** ends the incarnation as `Crashed(kind)` for
   monitors, links and the exit status (§5.8), whether the monitor or link was
   made before the stop or while the hook ran, but the ruling stays the one
   the stop set: a requested stop is not turned into a restart. The fault is
   not passed to a caller waiting in `stopped`, which returns (§4.10).
5. **`stop(role)` and `terminate(role)` are addressed to the role**, not to
   whichever incarnation the caller last saw. By the role's ruling when the
   request arrives:
   - `Live`: the running incarnation ends by the request, and the ruling
     follows the request. A nested supervisor that restarts children below
     it holds a stop until that restart settles (§5.3); a `terminate` ends it
     at once.
   - `Returning` with no delay to wait out (a crash not yet ruled on, a crash
     hook yet to answer, a group restart): the request is held and applied to
     the incarnation the return installs, which runs its `#[on(start)]` and
     then its stop. A later `terminate` escalates a held stop. If the return
     turns into one through a restart delay instead, because a replacement
     faults in `init`, the held request settles then as the next case says.
   - `Returning` through a restart delay (a backoff):
     the request settles at once. A transient or temporary role becomes
     `Gone`, its armed restart is cancelled and the crash that armed it is
     unrecovered; a permanent role keeps its delayed return.
   - `Gone`: nothing happens.

   A role below a supervisor that is being replaced is `Returning` with it.
   The request is held for the incarnation that the new supervisor starts in
   that role, and `stopped` waits for that incarnation's end.
   So is a request that was already held there when the supervisor above it
   began to end. A role keeps its history through the replacement: `stopped`
   on one that ended before, with no request held, returns at once. A member of
   a `children` set belongs to the supervisor it joined and does not come back
   with the new one, so it is `Gone`, and a request held for it is dropped.
   The same holds when the role, or that of a supervisor above it, turns
   `Gone` while a request waits: a supervisor further up that is replaced
   later starts the role without it.

#### 5.10.4 Waiting for an end, and stop bounds

`stopped(actor)` and `stopped(sup)` wait for that value's own end: the actor's
`Ended` or `Left`, or the whole tree's terminal cleanup.

`stopped(role)` waits for the most recent incarnation of the role that began
to end, by any cause, or whose end a held request will begin (§5.10.3 rule 5),
to reach `Ended` or `Left`. A role that has never had an
ending incarnation waits for the incarnation it holds. It therefore returns
once that incarnation's hooks have finished, or once its cleanup after a cut
has finished, and it never waits for a replacement, whether or not the
replacement is already live. A role that has ended before returns at once;
code that waits for a live incarnation's later end monitors it (§5.7.1).
`stopped` returns the `DownReason` of the incarnation it waited for, so a cut
reads `Terminated` and a finished stop `Stopped`.

```hew
actor Worker {
    receive fn quit() {
        stop(self);
    }

    #[on(stop)]
    fn finish() {
        sleep(50ms);
        println("worker stop");
    }
}

supervisor Root {
    child w: Worker;
}

fn main() {
    let root = spawn Root;
    let w = root.w;
    stop(w);
    restarted(w);          // the permanent role is back
    println("replaced");
    w.quit().expect("quit");
    stopped(w);            // waits for the incarnation that is quitting now
    println("after stopped");
    restarted(w);          // the replacement of the quitter is live
    stop(root);
    stopped(root);
    println("done");
}
// Output:
// worker stop
// replaced
// worker stop
// after stopped
// worker stop
// done
```

`restarted(role)` returns when the ruling is `Live` or `Gone`; §5.6 says
which crashes it counts as pending.

A stop bound belongs to a supervised child's `stop:` clause (§5.1); a child
with no clause has none.

| Case | `stopped(role)` | `monitor` | Report |
|---|---|---|---|
| The hook finishes | returns after the hook and the closes | `Stopped` | none |
| The bound passes | returns once the cut incarnation's cleanup has finished; the hook did not finish | `Terminated` | none: the bound is the program's own limit |
| `stop: none`, and the hook waits on something that can still happen, such as a sleep loop or a socket | keeps waiting, and the program is held open, as `none` asks | — | the held-open report lists the hook's wait, such as `Worker#3: sleeping, wakes in 1s`; a second signal ends the program at once |
| `stop: none`, and the hook waits on something that cannot arrive | the stall is recovered (§5.10.5): `main`'s wait is cancelled, the hook is cut, and a `stopped` that is still waited for returns then | `Terminated` | one stall report naming the waits, such as `main: suspended` and `Worker#3: waiting for a reply`; exit 1 |

Waiting is never silent: either something can still wake the hook and the
held-open report names it, or nothing can and the stall report names it at
once.

#### 5.10.5 Recovering a stall

A stall is the condition of §5.9.5. Each time the program finds it, it takes
the first of these steps that changes anything, then goes on; a step that
changes nothing passes to the next.

1. Write the stall report, once per program. Cancel `main` if it waits, and
   every handler turn that nothing can wake, together with the messages queued
   behind each (rule 3 of §5.10.3). A `main` wait that is cancelled resolves as
   cancelled even if what it waited for finishes first.
2. Cut every incarnation in `Hooks` whose hook waits.
3. Every incarnation in `Cutting` whose cleanup waits becomes `Left`. Its
   waiters wake: `stopped` returns, a supervisor's stop goes on to the next
   child, and the tree that held it is not freed.
4. When nothing changes, nothing more can move: the program exits 1 with the
   report already written.

One actor that never ends is handled by these steps without a further rule.
One that can never be woken is cut and then left, while its siblings, the
remaining supervisors and the unsupervised actors stop in order. One that is
merely slow, or loops on a timer under `stop: none`, is not stalled: its own
tree waits for it, and supervisors spawned before it wait for that tree,
because they are its dependencies; supervisors spawned after it have already
stopped. The held-open report names it and a second signal ends the program.

In the run below, `main` spawns a `#[background]` actor `Cache`, a
supervisor `First`, a supervisor `App` with the children `a`, `holder` and
`c`, and an unsupervised actor `loose`, then calls `stop(app); stopped(app);
println("main after stop")`. `holder` has `stop: none` and an `#[on(stop)]`
hook that waits on a stream nothing feeds:

```text
stdout: c stop / holder stop begins / a stop / loose stop / first stop
stderr: hew: program cannot finish: 1 actor waits on work that cannot arrive
        hew:   main: suspended
        hew:   Holder#N: waiting on a stream
exit 1; one report; "main after stop" is never printed
```

`c` and `holder` stop in reverse start order and `holder`'s stop hook stalls.
The first step cancels `main`, the second cuts `holder`'s hook (and leaves it
behind if teardown cannot proceed), and `a` still stops. The program's end then
cancels `Cache` quietly, stops `loose`, and then `First`.

---

## 6. Backpressure and bounded queues

Every mailbox is bounded unless its actor says otherwise. An actor with no
`mailbox` declaration has a bounded mailbox of the default capacity with
`overflow: block;`. `mailbox N` sets the queued capacity, and
`mailbox unbounded` removes the bound; an unbounded mailbox is never implied.
Both queued messages and callers parked waiting for admission are bounded so
backpressure under `overflow: block;` cannot accumulate unbounded waiters — a
full queue parks callers up to the waiter bound rather than collapsing into
`overflow: fail;`, and callers beyond that waiter bound are rejected. Queued
and waiter bounds may be set explicitly by the actor (or configured at run
time) while remaining bounded unless `mailbox unbounded` is declared.

Capacity and the overflow policy belong to the receiving actor. A sender
view may only tighten admission for that sender's own request: it can refuse
where the declaration would wait, and never wait where the declaration
refuses. Neither changes a completion call into a submission or makes its
result unit.

### 6.1 Mailbox Declaration

```hew
actor Worker {
    mailbox { capacity: 256; waiters: 32; overflow: block; }
    receive fn record(value: i64) {
        println(value);
    }
}
```

```hew
actor Firehose {
    mailbox unbounded;
    receive fn record(value: i64) {
        println(value);
    }
}
```

An actor may declare one mailbox. The default, including for lambda actors,
is `mailbox { capacity: 1024; waiters: 1024; overflow: block; }`.
A block requires `capacity`. The optional fields are `waiters`, `overflow`
and, only with `coalesce(key)`, `fallback`. Fields may appear once in any
order. Each ends with `;` and the closing brace ends the declaration.
The overflow policy defaults to `block`. The other choices are `fail`,
`drop_new`, `drop_old` and `coalesce(key)` (§6.3).

`mailbox N;` abbreviates `mailbox { capacity: N; }`. Capacity and waiters
are `i64` expressions. They can read constants, spawn-supplied `let` fields
and `init` parameters. Construction evaluates them once before creating
the mailbox and entering `init`. Capacity must be from 1 to 2,147,483,647
and waiters from 0 to 2,147,483,647. Invalid constants are compile-time
errors. Invalid computed bounds fail construction. Only the standalone
declaration `mailbox unbounded;` removes both limits.

Omitting `waiters` copies the initial capacity. With `waiters: 0;` no
caller parks. A caller leaves the waiter count when admitted or when it
stops waiting. With no waiter place left, a bare completion returns
`ActorError.Full`. A refused submission through `mailbox(target)` or
completion through `policy(target, on_full: .Reject)` keeps its sealed
request in `ActorError.Rejected` with reason `SendError.Full` (§2.1.1).

The prelude namespace `Mailbox` controls the current actor's mailbox.
All five operations are non-suspending.

| Operation | Result |
| --- | --- |
| `Mailbox.capacity()` | `Option<i64>` |
| `Mailbox.waiters()` | `Option<i64>` |
| `Mailbox.set_capacity(capacity: i64)` | `Result<(), MailboxError>` |
| `Mailbox.set_waiters(waiters: i64)` | `Result<(), MailboxError>` |
| `Mailbox.set_limits(capacity: i64, waiters: i64)` | `Result<(), MailboxError>` |

The single setters leave the other limit unchanged. Both
`Mailbox.set_limits(256, 32)` and `Mailbox.set_limits(capacity: 256, waiters: 32)`
publish the pair atomically. The open enum `MailboxError` has three cases.
`InvalidLimit(string)` reports a value outside the declaration ranges.
`Unbounded` reports an unbounded mailbox. `NoContext` reports that there
is no current turn with open admission. All errors leave both limits
unchanged. The getters return `None` for an unbounded mailbox or missing
context.

The context includes `init`, start hooks, handlers, interceptors, lambda
actors and helpers running on that turn. A direct call in `main` is
`E_ACTOR_CONTEXT_REQUIRED`. A helper reached outside an actor turn and
terminal stop or crash hooks after admission closes have no context.

Shrinking a limit preserves queued messages and parked callers. While
occupancy meets or exceeds capacity the queue follows its full policy.
A dequeue promotes a waiter only if the new occupancy is below the
current capacity. Growth wakes waiting senders immediately in order,
up to the new room available. A smaller waiter limit admits no new
waiters until their count falls below it. Restart creates fresh limits
from the declaration.

### 6.2 Admission and Overflow Policies

| Call surface | Full-mailbox behaviour | Result |
| --- | --- | --- |
| actor handle | wait for admission, then handler completion | completion envelope |
| `policy(actor, on_full: .Reject)` | refuse without accepting the request | completion envelope with rejection |
| `mailbox(actor)` | the destination's declared admission: `overflow: fail;` refuses, `block` waits, a discarding policy discards | submission envelope |
| `mailbox(actor, on_full: .Reject)` | follow the declaration, refusing where it would wait | submission envelope |

`.Reject` is the one sender policy. It tightens: a sender that may not wait
is told at once that there is no room, and keeps its request. No sender
policy turns a declared refusal into waiting, and no sender policy discards:
a sender that wants a full mailbox to count as success uses the prelude's
`shed` helper:

```hew,ignore
pub fn shed<Req>(consume outcome: Result<Delivery, ActorError<Never, Req>>)
    -> Result<Delivery, ActorError<Never, Req>>
```

`shed` consumes `outcome`. When `outcome` is `Err(ActorError.Rejected(failure))`
with `failure.reason == SendError.Full`, `shed` disposes of the rejected
request payload and returns `Ok(Delivery.Discarded)`. Every other outcome,
including `Dead` and any other rejected request, passes through unchanged.

```hew,ignore
shed(mailbox(gauge, on_full: .Reject).set(reading))?;
```

A declared policy governs one-way submission only. A completion call is
obligated work: it waits for admission under `block`, `fail`, `drop_new`,
`drop_old` and `coalesce` alike, subject to the waiter bound (§6.1) and any
`.Reject` on its view. A sender cannot evict other senders' work. The
destination applies its declared overflow policy first. `.Reject` applies
only where that policy would wait.

A timer follows the destination's policy without suspending a turn, holding
a blocked delivery until admission or cancellation, recording and counting
a refusal under `fail`, and counting a discard if `.Reject` rules out waiting.

Waiting for capacity suspends the calling execution context. It must not
silently become dropping or a blocking wait on a scheduler worker. A terminal
destination reports failure irrespective of capacity. Unbounded capacity
removes the Full condition, not lifecycle or transport failures.

### 6.3 Coalesce Overflow Policy

Coalescing replaces queued submissions with newer work for the same handler
and exactly equal key. The actor declares the policy:

```hew
actor LatestReading {
    mailbox { capacity: 100; overflow: coalesce(sensor); fallback: drop_new; }
    receive fn update(sensor: string, reading: i64) {
        println(reading);
    }
}
```

The key names a receive parameter of integer, `bool` or `string` type.
Strings compare by value. Every handler declaring that parameter must use a
supported key type; a handler without it never coalesces. Keys on
value-returning or streaming handlers are rejected. Completion calls and
stream-start requests are never superseded, discarded or evicted.

Coalescing runs only when the bounded queue is full. It replaces the oldest
queued submission with the same handler and key in its existing position.
The incoming submission reports `Delivery.Accepted`; acceptance does not
promise handler execution. The destination owns cleanup of the displaced
payload, including any cleanup fault.

With no match, the fallback governs admission. The default `drop_new`
discards the incoming submission and reports `Delivery.Discarded`.
`drop_old` evicts the oldest non-obligated submission and accepts the new
one; if every queued request is obligated, admission is refused. `fail`
refuses admission. `block` is not a coalescing fallback. A refusal returns
the sender's request in `ActorError.Rejected`, as every refusal does
(§2.1.1).

### 6.4 Pipes: `Stream<T>` and `Sink<T>`

One pipe family carries data between actors, sockets and files.
`Stream<T>` is the read half and `Sink<T>` the write half; the same two
types name an in-memory pipe, an open file, a split socket and the output
of a `receive gen fn`. There is no separate channel type.

**Items (normative).** A pipe carries any value type whose layout the compiler
can describe: primitives, `string`, `bytes`, collections (`Vec`, `HashMap`,
`HashSet`), opaque resources such as `net.Connection`, pipe halves, actor
handles, function values, machines, and value records, enums and tuples. A
resource or single-owner item moves: a successful send gives it to the pipe,
the receiver owns each one it receives, and a stream that closes or is
released with items still queued closes or drops those items with it. A
listener's `incoming()` stream yields each accepted `Connection` the same
way and buffers none (§6.4.5). A half is itself a
handle. It moves between actors as a message payload or a state field,
and it is `Send` exactly when `T` is `Send`. `sink.clone()` adds a
producer on the same pipe and a `Stream<T>` has one consumer. Neither
half has a structural copy, so a record, tuple or collection holding
one is not cloneable.

#### 6.4.1 Constructors (`std.stream`)

```
stream.pipe<T>(capacity: i64) -> Result<(Sink<T>, Stream<T>), PipeError>
stream.open(path: string)     -> Result<Stream<Result<bytes, fs.IoError>>, fs.IoError>
stream.forward<T>(consume from: Stream<T>, consume to: Sink<T>)
stream.forward_io<T>(consume from: Stream<Result<T, fs.IoError>>, consume to: Sink<T>) fails fs.IoError
stream.from_generator<T>(consume g: Generator<T, ()>) -> Stream<T>
conn.split()                  -> (Stream<Result<bytes, fs.IoError>>, Sink<bytes>)   // std.net
```

The element type of `pipe` comes from use or from the binding's
annotation. `open` reads a file as chunks of bytes. `forward` drains
`from` into `to` and finishes `to` at EOF; it stops early once `to` takes
no more. `forward_io` forwards successful items and propagates a read error.
Bytes already read are forwarded even if Close takes effect while
either end is waiting. A deadline cut still aborts an unfinished transfer.

`split` consumes a `Connection` and gives its two directions
separate owners. The `Generator<T, ()>` in the signature of the
`from_generator` intrinsic describes the required yield and return types.
The compiler checks `Send` on the generator supplied at the call (§4.12).
The generator may wait. The stream supplies its items on demand.

#### 6.4.2 Operations

| Half        | Operation                              | Meaning                                                            |
| ----------- | -------------------------------------- | ------------------------------------------------------------------ |
| `Stream<T>` | `recv() -> Option<T>`                  | waits for an item; `None` is end of data                           |
|             | `try_recv() -> Option<T>`              | never waits                                                        |
|             | `for item in input { }`                | drains to end of data                                              |
|             | `lines(consume) -> Stream<string>`     | on `Stream<bytes>`: newline-delimited text frames                  |
|             | `chunks(consume, n) -> Stream<bytes>`  | on `Stream<bytes>`: frames of `n` bytes                            |
|             | `take(consume, n) -> Stream<T>`        | ends after `n` items                                               |
|             | `close(consume)`                       | discards unread items and releases the half                        |
| `Sink<T>`   | `send(item) -> Result<(), SendError>`  | waits for capacity; `Err(SendError.Closed)` once the reader is gone |
|             | `try_send(item) -> Result<(), SendError>` | never waits; adds `Err(SendError.Full)`                         |
|             | `clone() -> Sink<T>`                   | another producer on the same pipe                                  |
|             | `finish()`                             | publishes end of data and keeps the handle; FIN on a socket        |
|             | `close(consume)`                       | finishes and releases the half                                     |

`send` and `recv` are ordinary suspending calls (§4.0); they carry no
`await`. A `send` result is a delivery outcome: a discarded one is
`E_RESULT_DROPPED`, the same rule as every discarded `Result`.

```hew
import std.stream;

type Order {
    id: i64;
    note: string;
}

fn main() {
    let (orders, input): (stream.Sink<Order>, stream.Stream<Order>) = match stream.pipe(4) {
        .Ok(pair) => pair,
        .Err(error) => panic(to_string(error)),
    };
    let more = orders.clone();
    orders.send(Order { id: 1, note: "first" }).expect("send");
    more.send(Order { id: 2, note: "second" }).expect("send");
    orders.finish();
    more.close();
    for order in input {
        println(f"{order.id} {order.note}");
    }
}
```

#### 6.4.3 Lifecycle

- A pipe reaches end of data when its last sink finishes or is released.
  A clone keeps the pipe open until it finishes too.
- Scope exit releases a live half the same way `close` does; there is no
  user `Resource` or `Drop` implementation to write. `close` consumes the
  half.
- Zero-length `bytes` and empty `string` values are items, never end of
  data.
- Resource users finish or are cancelled and drained before their owning
  half is released (§3.7.8).

#### 6.4.4 Failure disclosure (normative)

A read distinguishes three outcomes: an item, a clean end of data, and a
transport error. On an in-memory pipe only the first two occur, and `recv`
returns `Option<T>`, where `None` means end of data only. A read from a
socket, a file or a child process pipe can also fail in transport — a reset,
an I/O error after `open` — and that failure is returned to the reader as a
typed error value, as a write failure is; it never traps the reading actor.
A `for` loop over a stream that can fail binds `Result` items: `Ok` items,
then at most one `Err` with the transport error, the producer's declared
failure or the reader's deadline, then the end (§4.12).

A file opened with `stream.open`, a socket read half and a child output pipe
yield `Result<bytes, fs.IoError>`. A receive gives `Some(Ok(chunk))` for
data, `None` at clean EOF and `Some(Err(error))` on failure. The reader's
deadline gives `IoError.TimedOut` when the read would wait. Ready data or
EOF wins over an expired deadline. If a synchronous file read crosses its
deadline after reading a chunk, the chunk arrives first and the next read
reports the timeout. Taking the error ends the stream. Later
reads return `None` without polling the transport. An in-memory pipe carrying
the same item type can send more items after an `Err`.

On these transports, `lines()` yields `Result<string, fs.IoError>` and
`chunks(n)` yields `Result<bytes, fs.IoError>`. Only clean EOF flushes
a partial line or chunk. A line that is not UTF-8, including one that EOF
cuts off partway through a character, is the stream's
`Err(IoError.InvalidUtf8(error))`, and the stream then ends. Collecting the lines returns `string fails fs.IoError`.

Every actor stream reports errors in the same domain as
a completion call. Its final `Err` carries `ActorError<E>`. The producer's
declared error is `.Failed(e)` and its crash is `.Trapped(info)`. A crash
leaves earlier items available and the reader continues through the error
item to end of data. Reading that final error releases the producer's turn.
The next read returns `None` without further producer work. Delivery
failures include `.Dead`, `.Partition` and `.ConnectionDropped`. The
reader's deadline gives `.TimedOut`.

For an ordinary pipe with no failure edge, a sink released by a crashing
actor faults the pipe. Reading past its accepted items traps the reader.
A sink released by a normal return, a stop or `close` publishes a clean
end of data. A `send` never traps for a missing reader; it reports
`SendError.Closed`. A socket `send` whose peer reset or closed the
connection also reports `SendError.Closed`, and one whose write timeout
passes reports `SendError.WriteTimedOut(n)`, where `n` is how many bytes of the
item reached the operating system first; the peer's view of the stream is
then unknown, so the caller retires the stream rather than resending. Any
other socket write failure traps.

#### 6.4.5 Selection

`Stream<T>` is a select source. `item from input.recv() => ...` binds
`Option<T>` and `None` is a normal winning value (§4.11.1). Observing a
stream takes nothing: a losing arm leaves every element, and every byte
of a socket, for the next receive. A direct `Connection.recv()` arm also
observes readiness only. The winner performs the read and binds
`Result<Option<bytes>, fs.IoError>`. A regular file stream is ready at
once, since its next read never waits.

`_ from os.wait_for_shutdown() => ...` observes Close (§5.9.3) and binds unit.

Runtime sources give waits on things other than data the same stream
shape:

```
listener.incoming(consume)  -> Stream<Connection>                 // std.net
io.watch_readable(fd: i32)  -> Result<Stream<()>, io.WatchError>  // std.io
io.watch_writable(fd: i32)  -> Result<Stream<()>, io.WatchError>
os.shutdown_signal()        -> Stream<()>                         // std.os, §5.9
```

`incoming` owns the listener and accepts one connection per receive, so a
losing arm accepts nothing and a pending client waits for the next receive.
Each `Connection` it yields is owned by the receiver, and it buffers none:
`try_recv` accepts a connection already waiting and otherwise returns
`None` at once. It ends once a shutdown request
(§5.9.3) closes listener admission, so `for conn in listener.incoming()` stops
cleanly; an accept failure traps the accepting actor.

`watch_readable` and `watch_writable` observe foreign descriptors on Unix.
Each returns a `Stream<()>` that yields when a read or write could make
progress, including an end-of-stream or error. A receive leaves the data
transfer to the caller. `try_recv` checks the current state immediately.
A losing `select` arm withdraws its wait.

For example, when a nonblocking pipe is full, wait for `watch_writable`
before retrying the write. Another writer can take the available space
between notification and the retry.

Keep the original descriptor open until watch construction returns. Each
watch holds a close-on-exec duplicate, so the program and any watches can
close their handles independently. `WatchError.NotOpen` identifies a closed
descriptor. `Unsupported` covers an incompatible access mode, a regular
file or directory, or a platform without descriptor readiness, including
Windows. `System(detail)` carries an operating-system error such as
descriptor exhaustion.

```hew,ignore
import std.io;
import std.net;
import std.os;

fn serve(radio_fd: i32) {
    let listener = net.listen("0.0.0.0:7000").expect("listen");
    let clients = listener.incoming();
    let radio = io.watch_readable(radio_fd).expect("watch the radio");
    let stop = os.shutdown_signal();
    loop {
        select {
            next from clients.recv() => match next {
                .Some(conn) => greet(conn),
                .None => break,
            }
            ready from radio.recv() => read_frame(radio_fd),
            request from stop.recv() => break,
        }
    }
}
```

A child process's stdout or stderr stream (§6.4.7) is a select source on
every native host, for data, EOF or an I/O failure. A losing selection leaves
the next item available, and a cancelled receive returns without waiting for
the child to produce data. A line, chunk or take adapter over a socket or child
pipe stream is also a select source: its checked producer advances without
discarding a partial buffer when another arm wins. A file stream over a pipe,
device or terminal, whose next read can wait, is not a select source in edition
2026 (§2.1.1). The set of select sources only grows: admitting another stream
kind refuses no program that compiles today and changes the meaning of none.

#### 6.4.6 Codecs

`trait Codec<T>` frames bytes into items and back:

```hew,ignore
enum Decoded<T> {
    Frame(T, bytes);
    Incomplete(bytes);
}

trait Codec<T> {
    fn decode(self, buf: bytes) -> Result<Decoded<T>, CodecError>;
    fn encode(self, item: T) -> bytes;
}
```

`decode` returns the first complete frame with the bytes that follow it,
or `Incomplete` with the bytes to keep when more bytes are needed (the
buffer unchanged unless the codec discarded a malformed record); `encode`
returns one item's frame. The shape follows value semantics: a `var`
parameter is the callee's own copy, so a codec hands the remaining bytes
back instead of advancing the caller's buffer in place. `std.stream` ships
`Lines` (`Codec<string>`), whose line holds at most 1 MiB (1,048,576
bytes) before its newline and is otherwise
`FrameTooLarge { declared: 1048577, max: 1048576 }` whether or not the
newline has arrived, and three `Codec<bytes>` framings:
`FixedWidth.new(width)`, records of exactly `width` bytes;
`LengthPrefixed { width, order, max }`, a 1-, 2- or 4-byte length in
either byte order whose declared length above `max` is
`FrameTooLarge { declared, max }` (a length-prefixed stream cannot
resynchronize; `CodecError` also distinguishes `InvalidConfig(string)`,
`UnexpectedEof`, and `Malformed(string)`), and `Slip { max }` (RFC
1055), which skips an empty, malformed or oversized record to the next
END and never errors. Because `encode` returns `bytes`, an item past a
codec's bound panics and names the codec. The `lines()` convenience
retains its existing line-normalization and EOF behaviour; `frames(Lines {})`
delivers typed codec errors. On a file, socket or child stream, a line that
is not UTF-8, including one that real EOF cuts off partway through a
character, is the stream's one `Err(IoError.InvalidUtf8(error))`; the lines
after it are not read and the stream ends (§6.4.4). On a `Stream<bytes>`,
whose items cannot carry an error, `lines()` faults on such a line. A character split across Close decodes normally.

`input.frames(codec)` consumes a `Stream<bytes>` and a `Codec<T> + Send`
value, returning `Stream<Result<T, CodecError>>` for `T: Send`. The adapter
buffers across chunk boundaries and yields every complete frame in order.
On a `Stream<Result<bytes, fs.IoError>>` the same adapter reports a read
failure as one terminal `Err(CodecError.Io(error))` and preserves the
underlying `fs.IoError` even when a frame is incomplete.
Malformed input, a complete frame that consumes no buffered bytes, or EOF
with an incomplete frame produces one terminal `Err`, then EOF. Input and
codec cleanup finishes before that error is delivered. A clean EOF with no
buffered bytes produces EOF directly. Decode never suspends: `Codec` is a
runtime-called hook (§3.6), so an impl whose `decode` or `encode` could
suspend is refused at the impl. Closing or cancelling the adapter drains any active poll
and releases its input, buffered bytes and codec. `try_recv()` performs one
nonblocking poll; pending work belongs to the retained stream after the
calling function returns.

`output.framed(codec)` consumes a `Sink<bytes>` and a `Codec<T> + Send`
value, returning `Sink<T>` for `T: Send`. Encode never suspends (§3.6).
Encode is infallible, so send retains the
ordinary `SendError` admission contract. Accepted partial-write remainders
are flushed before another item is admitted.

Encoding retains ordinary cooperative compute polling. `try_send()` never
waits for sink readiness and does not report `Full` because encoding is
unfinished; after encoding it makes one capacity attempt.

Cloning a sink shares one sender owner. Framed clones share its codec,
pending frame and underlying sink without requiring `C: Clone`; concurrent
admission is serialized and `try_send()` returns `Full` when that owner is
busy. Finishing an endpoint retires that producer, and the last open
endpoint finishes the underlying sink. The final endpoint release closes
the codec exactly once through ordinary affine cleanup.

```hew
import std.stream;

fn main() {
    let (output, input): (Sink<bytes>, Stream<bytes>) = stream.pipe(2).expect("pipe");
    let sender: Sink<string> = output.framed(stream.Lines {});
    let frames: Stream<Result<string, stream.CodecError>> = input.frames(stream.Lines {});
    sender.send("hello").expect("send");
    sender.close();
    assert(frames.recv().expect("frame").expect("decode") == "hello");
    assert(frames.recv().is_none());
    frames.close();
}
```

#### 6.4.7 Sockets

`std.net.Connection` provides `recv() -> Option<bytes> fails IoError`,
`send(bytes) -> Result<(), SendError>`, `finish()`, `close()` and
`split()`. A direct receive returns `Ok(Some(chunk))` for data, `Ok(None)`
for clean EOF and `Err(error)` for a read failure. The error type is
`std.fs.IoError` (§6.4.4). A receive across Close waits for data or peer EOF (§5.9.3). A peer that has gone away is `SendError.Closed` and a passed write
timeout is `SendError.WriteTimedOut(n)` on `send`, on the connection and on its
split sink alike (§6.4.4). The write timeout is `set_write_timeout` on the connection before `split()`.
A socket send cancelled by `scope within` also leaves the stream position
unknown. See `std/net/net.hew` for the full API.

A child process started by `std.process.start` with `Stdio.Piped` hands its
pipes out once each: `child.stdin()` is a `Sink<bytes>` whose `finish()`
gives the child end of input, and `child.stdout()` and `child.stderr()` are
`Stream<Result<bytes, fs.IoError>>` values. A second take, or a take of a stream that was not
piped, is `Err(ProcessError.NotPiped)`. A child that closed its stdin makes
`send` report `SendError.Closed`. `child.wait()` suspends the calling task
and yields `ExitStatus.Exited(code)` or `ExitStatus.Signalled(signal)`.
While the child runs, a wait holds no thread: neither a scheduler worker
nor a blocking-pool thread. It holds one exit watch registered for that
wait alone, which the I/O reactor observes like a pipe (a pidfd on Linux,
a kqueue `EVFILT_PROC` filter on FreeBSD and macOS), and on Windows a
registration with the system thread pool's wait on the process handle. The
`Child` owns the process until it is reaped and keeps the status, so a
second `wait` returns it again and a later `terminate()` or `kill()`
signals nothing. A wait cancelled by `scope within` releases its watch and
leaves the child running and unreaped. Releasing a `Child` that is still
running kills and reaps it.

#### 6.4.8 Actor streams

`receive gen fn f() -> Y` produces a `Stream<Result<Y, ActorError<Never>>>`.
Adding `fails E` changes the error type to `ActorError<E>` (§6.4.4).
Each yield delivers `Ok(y)`. When `Y` is itself a `Result`, yielding
`Err(e)` delivers `Ok(Err(e))` and the producer can continue.
An outer `Err` ends the stream after that item.

`ActorError<E, Req>.split(consume self) -> Result<E, ActorError<Never, Req>>`
returns `.Ok(e)` for `.Failed(e)`. Every other variant and its payload,
including a rejected request, pass through in `.Err`.

The first pull submits the request. Closing an unopened stream releases
its arguments without running the handler. The producer holds its actor
until the consumer closes the stream, reads its end or reads its terminal
failure. An `Err` yielded as ordinary data leaves the turn held. Plain
`for` waits per item. These waits and calls through joined tasks participate
in cycle detection (§4.12, §5.7). Closing preserves writes the producer
already made.

---

## 7. Wire types and network contracts

Hew introduces `wire` definitions for network-serializable data.

### 7.1 Wire type requirements

A `#[wire] type` / `#[wire] enum`:

- has stable field tags (numeric IDs)
- permits `optional` fields only when their declared type resolves to `Option<T>`
- records field presence independently from the field value's null encoding
- supports forward/backward compatibility checks

Record fields receive numbers starting at 1; enum variants start at 0.
Explicit `@N` numbers are preserved. Missing numbers are assigned in
source order, skipping all explicit and `reserved` numbers, including later
explicit declarations. Duplicate explicit numbers and reuse of reserved
numbers are errors. Reordering automatically numbered members can change
wire identities; explicitly numbered members retain them.

Generic declarations are wire schema families. Concrete instantiations must
satisfy ordinary data admission when encoded, decoded or used across a remote
actor boundary. Parameter names are local binders: compatibility compares
parameter positions, preserving alpha-renaming but rejecting changes of
arity or rebinding a member to a different parameter. Nested `Option` values
remain ambiguous under null encoding and are rejected after substitution.

`#[wire] machine M` applies this policy to every generated ordinary declaration:
state configurations, events, outputs, reports, regions, remembered history,
scopes, subtrees and snapshots. `version` and `min_version` metadata propagate
to those declarations. `hew wire check` expands machines and compares the
resulting schemas; there is no separate machine codec or numbering policy.

### 7.2 Compatibility rules (normative)

Hew adopts Protobuf-style invariants:

- **Field numbers (tags) must never be reused**. ([protobuf.dev][4])
- Deleted fields must have their tags **reserved** to prevent reuse. ([protobuf.dev][5])
- Changing a tag is treated as delete+add (breaking unless carefully managed). ([protobuf.dev][4])
- Changing an existing field between required and `optional` is rejected in
  either direction. It changes both map-key emission and missing-key decode
  behaviour; no directional compatibility is assumed.

Hew tooling provides:

- `hew wire check --against <schema>` to enforce these rules during builds or CI.
  When the baseline publishes service operations, the check also compares
  their parameters, replies and declared failure behaviour, by the same
  structural rule the runtime applies at admission (below).
- `hew wire emit file.hew --actor Name` writes the selected public service
  declaration and its wire types as a Hew module. A simple name selects
  an actor in the entry module. A qualified name selects a public actor
  by its checked declaration path in the entry's module graph. For example,
  `hew wire emit main.hew --actor original.Worker` preserves the qualified
  owner in the interface when the actor exports its own handlers. For an
  actor implementing a named interface, the declared contract governs.
  `hew wire check` can compare the provider entry with that qualified view.

**Structural compatibility at admission (normative).** A remote call, a
lookup and a session offer are admitted when the two sides' contracts are
structurally compatible, not when their schemas are identical. Contracts are
compared operation by operation and payload type by payload type, by field
and variant number. These changes are compatible, so old and new versions of
a service can exchange messages during a rolling upgrade:

- adding an `optional` field with a fresh number;
- removing an `optional` field and reserving its number;
- adding a receive handler or interface operation;
- adding a variant to an `#[open]` enum (§3.1).

Every other change to a contract a peer uses is breaking: changing a field's
type or number, adding a required field, changing a field between required
and `optional`, removing an operation the peer calls, changing an operation's
parameters, reply or declared failure, and adding a variant to a closed enum.
A field or variant is matched by its number and its text key together. The
text key is the `#[serial(key = "...")]` value, or else the declared name
after any `#[serial(case = "...")]` convention (§7.3.2.2), so it is the key that
must keep its number. A key found at another number on the other side is a
changed number, even when both numbers are still in use, as when two fields of
one type exchange numbers. Changing a member's key while it keeps its number
is compatible at admission;
`hew wire check --against` still reports it. A payload type is named by its
declaration name, without its module and whatever other operations the
service has, and one contract cannot reach two types with the same name:
a contract that reaches both `orders.Event` and `audit.Event` is refused at
compile time (`E_WIRE_SERVICE_CONTRACT`). A `#[serial(skip)]` field never
reaches the contract, so the types only it names are not counted.
A breaking difference is refused with a typed error before any handler or
interceptor runs: `LookupError.TypeMismatch` at lookup, and the
incompatible-offer error at a session offer (HEW-DIST-SPEC §7.1). A handle
that lookup or an offer produced has passed this check, so its calls are not
refused for their contract. Compatibility does not establish that the
implementation keeps its business promises.

### 7.3 Encoding Formats

Hew supports multiple encoding formats. The runtime envelope (actor-to-actor transport) uses CBOR (ratified in R62; the CBOR path is the sole internode encoding, HBF retired and migration complete). The `std.encoding` surface provides user-level wire type serialization for cross-service and file I/O use cases.

#### 7.3.1 CBOR — Default Binary Encoding

CBOR is the shipped binary encoding for Hew wire types and actor transport.
`#[wire]` record bodies are maps keyed by unsigned field tags; enum bodies are
bare tags or map-of-one payloads. The exact schema is
`hew-runtime/schemas/wire-body.cddl`.

Design goals: compact representation, fast encode/decode, language interoperability, forward/backward compatibility.

**Implementation reference:** The canonical type descriptor is defined in `hew-types/src/type_descriptor.rs` (`TypeDescriptor = ResolvedTy`). Wire codec consumers use `TypeDescriptor::canonical_string()` and the wire-kind surface in `hew-types`.

##### 7.3.1.1 Wire Type–to–CBOR Mapping

Hew wire types map to CBOR values as follows:

| Hew type | CBOR representation | Notes |
| --- | --- | --- |
| integers, floats, `bool` | corresponding CBOR scalar | fixed-width integer decoders reject out-of-range values |
| `string` | text string | UTF-8 |
| `bytes` | byte string | raw bytes |
| `#[wire] type` | map | unsigned field-tag keys |
| `#[wire] enum` | unsigned tag or map-of-one | unit variant: bare tag `N`; payload variant: `{ N: value }` (one positional field), `{ N: [...] }` (several), or `{ N: { "field": ... } }` (named fields) |
| `Option<T>` | null or `T` value | value shape only; field presence is separate |
| `Vec<T>` | array | element-wise encoding |
| `HashMap<K, V>` | map | recursively encoded keys and values in canonical key order |
| `HashSet<T>` | array | elements in canonical order |

##### 7.3.1.2 Wire Type Map Encoding

A `#[wire]` type is encoded as a CBOR **map**. Field numbers are unsigned
integer keys, and values use the table above.

```hew
#[wire]
type User {
    id: u64 @1;
    name: string @2;
    email: Option<string> @3 optional;
}

// User { id: 42, name: "alice", email: Some("alice@example.com") } encodes as:
// CBOR map: {
//   1 (uint): 42 (uint),
//   2 (uint): "alice" (text),
//   3 (uint): "alice@example.com" (text)
// }

// User { id: 42, name: "alice", email: None } encodes as:
// CBOR map: {
//   1 (uint): 42 (uint),
//   2 (uint): "alice" (text)
// }
// (optional field 3 omitted)
```

##### 7.3.1.3 Wire Enum Encoding

Unit wire enum variants are encoded as bare unsigned CBOR tags. Payload
variants use a single-entry map from the variant's tag to its payload: the
value itself for one positional field, a CBOR array for several positional
fields, or a text-keyed CBOR map for named fields.

`#[wire] enum` codec lowering is fully implemented: encode and decode are
emitted alongside the wire type codec path, unified on the CBOR body format.

```hew
#[wire]
enum Status {
    Pending @0;
    Active @1;
    Completed @2;
}

// Status.Pending   -> CBOR integer: 0
// Status.Active    -> CBOR integer: 1
// Status.Completed -> CBOR integer: 2
```

A closed wire enum refuses a tag it does not know. An `#[open]` wire enum
decodes an unknown tag, with whatever payload it carries, into the enum's
built-in unknown-variant value instead. The value retains the tag and any
payload bytes. Unknowns with different tags or payloads are distinct values,
including as map keys and set elements. A program cannot name or construct
that variant. A wildcard or an irrefutable binding matches the value at any
pattern depth. The final unguarded `_` arm remains mandatory for a direct
match outside the declaring package (§3.1). Inside the declaring package,
a match covering only known variants faults on this value. Encoding the
value also raises a recoverable fault.

Only the binary wire format carries unknown tags. Text formats such as JSON
and YAML name variants, so decoding an unknown name fails with
`UnknownVariant` for open and closed enums alike.

##### 7.3.1.4 Optional Field Handling

Field presence is independent of `Option<T>`'s null/value representation:

```hew
#[wire]
type Config {
    timeout_ms: u64 @1;
    proxy_url: Option<string> @2 optional;
}

// Config { timeout_ms: 5000, proxy_url: None } encodes as:
// CBOR map: { 1: 5000 }

// Config { timeout_ms: 5000, proxy_url: Some("http://proxy:8080") } encodes as:
// CBOR map: { 1: 5000, 2: "http://proxy:8080" }
```

| Field declaration | Encode | Absent key | Present null |
| --- | --- | --- | --- |
| required `T` | emit key and value | reject | reject |
| required `Option<T>` | emit key; `None` is null | reject | `None` |
| `optional Option<T>` | omit `None`; emit `Some` | `None` | `None` |

The text codecs use the same table. Their compiler descriptor carries explicit
required/optional presence for every field and is rejected if that metadata is
missing. It never derives presence from an `Option<T>` value descriptor.

##### 7.3.1.5 List (Array) Encoding

Lists are encoded as CBOR **arrays**. Each element is encoded according to the element type:

```hew
#[wire]
type Data {
    values: [i64] @1;
    tags: [string] @2;
}

// Data { values: [1, 2, 3], tags: ["a", "b"] } encodes as:
// CBOR map: {
//   1: [1, 2, 3] (array of 3 ints),
//   2: ["a", "b"] (array of 2 strings)
// }
```

##### 7.3.1.6 Nested Structure Encoding

Nested `#[wire]` types are encoded recursively as CBOR maps:

```hew
#[wire]
type Inner {
    x: i32 @1;
}

#[wire]
type Outer {
    inner: Inner @1;
    nested_list: [Inner] @2;
}

// Outer { inner: Inner { x: 150 }, nested_list: [Inner { x: 200 }] } encodes as:
// CBOR map: {
//   1: { 1: 150 } (nested map),
//   2: [{ 1: 200 }] (array of nested maps)
// }
```

##### 7.3.1.7 Forward and Backward Compatibility

Unknown fields are tolerated and discarded by the decoder. This lets an older
reader accept a newer sender without pretending that a decoded Hew value owns
data for fields absent from its type. Re-encoding that value does not preserve
unknown fields.

##### 7.3.1.8 Field Ordering and Determinism

To enable deterministic encoding (important for hashing, signatures, and comparison):

- **Encoding:** Fields SHOULD be written in ascending field-number order.
- **Decoding:** Decoders MUST accept fields in any order.
- **Duplicate fields:** Duplicate CBOR map keys are rejected as ambiguous.

##### 7.3.1.9 Versioning Guarantees

Wire types produced by the current compiler are compatible with any decoder that implements this §7.3.1 specification. Future versions may increment the descriptor version to signal breaking changes.

#### 7.3.2 JSON Encoding — External Interop

JSON encoding provides human-readable serialization for HTTP APIs, debugging, and external system integration.

##### 7.3.2.1 Mapping Rules

| Hew Type                               | JSON Representation                                         |
| -------------------------------------- | ----------------------------------------------------------- |
| `bool`                                 | JSON boolean                                                |
| integers (`i8`..`i64`, `u8`..`u64`)    | JSON number; decode refuses a fraction or an out-of-range value |
| `f32`, `f64`                           | JSON number (special: `"NaN"`, `"Infinity"`, `"-Infinity"`) |
| `string`                               | JSON string                                                 |
| `bytes`                                | JSON string (base64-encoded)                                |
| Lists                                  | JSON array                                                  |
| `#[wire] type`                         | JSON object with field names as keys                        |
| `#[wire] enum`                         | JSON string (variant name)                                  |
| required `Option<T>` `None`            | present JSON key with `null`                                |
| `optional Option<T>` `None`            | field omitted                                                |
| any `Option<T>` `Some(v)`              | JSON value of `v`                                            |

A JSON integer literal beyond 128 bits decodes as a float, so decoding it
into an integer field reports a type error rather than a range error.

##### 7.3.2.2 Field Names

JSON field names are determined by the following rules, in priority order:

1. **Per-field override** — `#[serial(key = "name")]` on the field sets the exact text key.
2. **Type-level convention** — `#[serial(case = "convention")]` on the type declaration transforms all field names. Valid conventions: `camelCase`, `PascalCase`, `snake_case`, `SCREAMING_SNAKE`, `kebab-case`.
3. **Default** — field name is used as-is (no transformation).

Per-field override always wins over the type-level convention.

```hew
#[serial(case = "camelCase")]
#[wire]
type User {
    user_name: string @1; // JSON: "userName"
    email_address: string @2; // JSON: "emailAddress"
    #[serial(key = "id")]
    internal_id: string @3; // JSON: "id"  (override wins)
}
```

JSON representation:

```json
{
  "userName": "alice",
  "emailAddress": "alice@example.com",
  "id": "u-42"
}
```

Without the type-level attribute, names are preserved exactly:

```hew
#[wire]
type User {
    user_name: string @1;
    email_address: string @2;
}
```

```json
{
  "user_name": "alice",
  "email_address": "alice@example.com"
}
```

##### 7.3.2.3 Enum Encoding

Wire enums encode as the string name of the variant:

```hew
#[wire]
enum Status {
    Pending @0;
    Active @1;
    Completed @2;
}
```

```json
"Active"
```

Payload variants encode as a single-key JSON object mapping the variant name to
its payload (the value itself for one positional field, a JSON array for
several positional fields, or a JSON object for named fields):

```json
{ "Error": { "code": 500, "message": "Internal error" } }
```

##### 7.3.2.4 Unknown Fields in JSON

JSON decoders SHOULD ignore unknown fields (permissive parsing). This enables forward compatibility when newer services send fields unknown to older clients.

##### 7.3.2.5 Enum Variant Names in JSON

Enum variant names are used as-is by default. Apply `#[serial(case = "camelCase")]` (or another convention) to the enum declaration to transform variant names consistently.

```hew
#[serial(case = "camelCase")]
#[wire]
enum Status {
    PendingReview @0;
    ActiveNow @1;
    Completed @2;
}
```

```json
"activeNow"
```

#### 7.3.2a YAML Encoding

`std.encoding.yaml` is shipped for parsing, constructing, inspecting, and
stringifying YAML values. Wire types can also serialize to and from YAML using
`yaml.encode` and `yaml.decode<T>` (the codec surface below).

YAML follows the JSON mapping and the same required/optional presence table in
§7.3.1.4. Missing required fields and null for bare required fields are errors;
an absent or explicitly-null `optional Option<T>` reconstructs `None`.

#### 7.3.4 Encoding Selection

Encoders select format based on context:

| Context                 | Default Format |
| ----------------------- | -------------- |
| Actor-to-actor (local)  | Direct in-memory transfer (unserialized) |
| Actor-to-actor (remote) | CBOR           |
| HTTP API response       | JSON           |
| File storage            | user choice (`std.encoding`) |
| Debugging/logging       | JSON           |

Explicit format selection:

```hew
import std.encoding.cbor;
import std.encoding.json;
import std.encoding.yaml;

#[wire]
type MyMessage {
    id: u64 @1;
    text: string @2;
}

fn main() {
    let msg = MyMessage { id: 1, text: "hello" };
    let binary = cbor.encode(msg); // CBOR bytes
    let json_str = json.encode(msg); // JSON string
    let yaml_str = yaml.encode(msg); // YAML string
    println(f"{binary.len()} {json_str} {yaml_str}");
}
```

Decoding:

```hew
import std.encoding.cbor;
import std.encoding.json;
import std.encoding.yaml;

#[wire]
type MyMessage {
    id: u64 @1;
    text: string @2;
}

fn main() {
    let msg = MyMessage { id: 1, text: "hello" };
    let msg1 = cbor.decode<MyMessage>(cbor.encode(msg)); // Result<MyMessage, wire.DecodeError>
    let msg2 = json.decode<MyMessage>(json.encode(msg));
    let msg3 = yaml.decode<MyMessage>(yaml.encode(msg));
    println(f"{msg1.expect("cbor").id} {msg2.expect("json").id} {msg3.expect("yaml").id}");
}
```

Codec surface:

- Each of `std.encoding.cbor`, `json`, `yaml`, `toml` and `msgpack` offers
  `encode<T: Serializable>(value: T)` and
  `decode<T: Serializable>(document) -> Result<T, wire.DecodeError>`. The
  document is `string` for the text formats and `bytes` for `cbor` and
  `msgpack`.
- `T` must be named by the call or its context; an unsettled value type is
  `E_TYPE_ANNOTATION_NEEDED`.
- A `#[wire]` type has no codec methods of its own; `#[wire]` supplies the
  `@N` schema every format module reads.
- `wire.DecodeError` names the path of the value that failed. A malformed
  document returns `Err`; it does not trap.
- An `f32` field reads its number as the nearest `f64` and narrows that to
  the nearest `f32`; a finite number past the `f32` range is
  `DecodeError.Range`. In a text format the decimal is rounded twice, so a
  value within half an `f64` unit of the midpoint between two `f32` values
  may round differently from direct decimal-to-`f32` parsing, including a
  `Range` error for a value just below the overflow midpoint. Binary formats
  carry an exact `f64` and round once.
- `toml.encode` and `toml.decode` refuse a non-record root and a `#[wire]`
  record with a required `Option` field (`E_FORMAT_CANNOT_REPRESENT`).

---

## 8. Compilation model

Edition 2026 specifies the language. This section describes the
compiler's structural commitments at the level a language specification
needs to make — the names and responsibilities of the IR stages — and
leaves the implementation details (file paths, crate boundaries, dump
formats) to the compiler's own documentation.

### 8.1 The IR ladder

A Hew compiler accepts source files and produces native object code and
WASM modules. Between source and machine code, the compiler maintains
the following named intermediate representations:

```text
source → lexer → parser → type checker → typed HIR
                                         ↓
                                    ownership SIR
                                     ↙         ↘
                          sandbox backend    physical MIR
                                                 ↓
                                                LLVM
                                                 ↓
                                         object + runtime
                                                 ↓
                                            executable
```

The sandbox consumes the same verified semantics before native layout. This
is the shared compiler architecture, not a statement that sandbox execution
parity is complete.

**What each stage guarantees:**

- **AST.** Concrete syntactic structure. No name resolution; no type
  information. Comments and whitespace stripped.
- **Typed HIR.** Every name binding has a stable identifier; every
  use site resolves to a binding or to a `NameNotFound` diagnostic.
  Capabilities (Send, Copy) attach here. Module structure is
  fully resolved.
- **Ownership SIR.** Semantic SSA: typed values, effects, and the CFG.
  Concrete instances have resolved types. Generic functions are specialized
  under substitution; static trait dispatch resolves to concrete implementations,
  while dynamic dispatch retains its checked trait-object contract. Closure signatures are
  explicit; aggregate initialiser type arguments are carried.

  SIR is the ownership authority, and it is where the semantic
  fail-closed boundary sits. Every program that survives it is
  guaranteed to be free of:
  - Use after consume (affine value moved and then used).
  - Aliasing violations (read-shared XOR mutate-unique).
  - Use after move.
  - Invalid owner lifetimes across generator suspension.
  - Actor-send escape (a value captured into an outgoing message that
    aliases live state in the sending actor).
  `#[linear]` must-consume obligations are discharged here; unconsumed
  `#[linear]` values surface as `MustConsumeAtScopeExit`. No later stage
  re-derives an ownership decision; each one consumes SIR's facts.
- **Checked physical MIR.** The function body is a control-flow graph of
  basic blocks, concrete storage, call carriers and transfer operations.
  Cleanup edges (fault,
  cancellation) are real edges; every CFG exit runs the right destructor
  sequence in the right order, and `#[resource]` types' implicit `close()`
  calls are emitted here. MIR verifies its own contract against the
  ownership facts it is given rather than deciding ownership itself.
- **LLVM IR.** Produced via the `inkwell` Rust binding to LLVM. LLVM's
  coroutine intrinsics handle generator state machines; LLVM's target
  machine handles native and WASM emission; LLVM's pass manager
  handles standard optimisations.

The compiler may collapse adjacent stages into a single in-memory
representation as an implementation detail, but the **responsibilities**
above are structural: a Hew compiler that skips the ownership check is
not a conforming compiler. `hew tool compile --dump-sir` and
`--dump-mir physical` are the inspection points for the two middle
stages.

### 8.2 WASM target capabilities

The authoritative WASM capability matrix lives in
[`docs/wasm-capability-matrix.md`](../wasm-capability-matrix.md). The
specification tracks three target tiers:

- **Tier 1** (`wasm32-unknown-unknown` via `wasm-bindgen`, crate `hew-wasm`):
  editor analysis and verified SIR package compilation. The same shared
  frontend checks source for native and sandbox execution.
- **sandbox-vm** (`hew-sandbox-vm` TypeScript worker): admits and executes
  verified SIR packages using deterministic scheduling and virtual time.
  Its loader reports native-only capabilities and missing implementations
  before executing the package.
- **Tier 2** (`wasm32-wasip1`): WASI execution runtime with a
  single-threaded cooperative actor scheduler. Actor failures use §5.7.

The Tier 2 checker admits supported operations and rejects those requiring
native services. An admitted operation may require a host grant. For
example, opening a file outside the guest's preopened directories returns an
I/O error. The [capability matrix](../wasm-capability-matrix.md) lists the
checker decision and runtime conditions for each feature.

### 8.3 Linking

The compiler links emitted object code with `libhew_runtime` (the
runtime library), platform threading (e.g. `pthread`), and the math
library `-lm`, producing a standalone native executable. WASM
linking uses LLVM's WASM linker and a WASI libc; thread-dependent
runtime modules are gated out for Tier 2.

### 8.3.1 Explicit C host exports

Native same-build libraries may select public monomorphic root-source functions
with repeated `hew build --emit-obj --export-c SOURCE=SYMBOL` options. The compiler
emits a matching C11/C++17 header. Selection does not grant source authority:
ordinary confinement, effects, ownership and cleanup checks still apply.

Fixed-width scalars cross directly; `bool` is a `uint8_t` zero or one, and unit
needs no C slot. Other concrete values use typed opaque owners. An opaque
consuming parameter takes an owner-slot pointer and clears it at handoff, even
when the checked call subsequently faults. For a const opaque pointer, the
generated header defines `hew_borrows_argN_SYMBOL` using the zero-based
parameter index and the selected export symbol. It is 1 for a borrowed owner
and 0 for a read-only value without an ownership obligation. The host keeps
the pointed-to storage alive until the call completes. Mutable borrows
require exclusive host access. Text
inputs preserve the public text API's borrowed-copy contract. Results and errors
are independent owners. Scalar result slots are written only on success.

Synchronous calls and generated typed release functions complete before returning, including
suspension and mandatory cleanup. Cleanup uses the compiler's existing value
descriptors and combines cleanup faults with the primary fault. Actor and I/O
components require the process-default runtime. All owners must be released
before runtime shutdown or unloading their descriptor code. This experimental
boundary requires one host thread and matching compiler/runtime builds; it adds
no cross-version or independent-runtime isolation guarantee. The C preconditions
and an executable supplied-directory component are documented in `tests/host`.

An explicit `--export-c-async SOURCE=SYMBOL` selection generates a typed opaque
call owner and `SYMBOL_start`, `_poll`, `_cancel`, `_result` and `_release`
operations. Start requires the existing process runtime and a retained wake
descriptor. Start and poll run the checked callable cooperatively on the host
thread; poll returns pending without waiting for readiness. Wake callbacks may
arrive from runtime threads and schedule a future host poll. Operations on a
call must remain on its owning host thread and must not overlap or re-enter.

Consuming inputs hand off at successful start admission. Borrowed inputs and
mutable slots must remain valid until poll reports ready, after all mandatory
cleanup. Cancel requests cancellation; the host continues polling to completion.
A terminal result wins late cancellation. Result transfers the value or fault
once, including combined body and cleanup faults. Early or repeated result and
release before result transfer return `HEW_INVALID_STATE`, preserving the call
owner and result storage. Successful release clears the call slot; releasing a
null slot succeeds. The call keeps its runtime and wake target alive through
completion, and late operation callbacks keep only the wake target alive.
Explicit runtime shutdown and code unloading still require all calls and values
to have finished. Async selection preserves the synchronous C signatures.

### 8.4 Runtime contract

`libhew_runtime` exports a stable C ABI consumed by every compiled Hew
program. It provides:

- An M:N work-stealing scheduler.
- Actor lifecycle (spawn, dispatch, stop, destroy) with the dispatch
  signature documented at §9.1.1.
- Bounded mailboxes with configurable overflow policies.
- Supervisor trees with restart strategies (§5).
- Built-in collection runtimes for `string`, `bytes`, `Vec<T>`, `HashMap<K, V>`,
  and `HashSet<T>`.
- Timer wheels and platform I/O integration (`epoll` / `kqueue` /
  `io_uring`).

The runtime ABI is committed to within a compiler major version. Edition
2026 does not specify the ABI's exact symbol set, but a compiler that
emits code calling a runtime symbol must link against a `libhew_runtime`
that provides it.

---

## 9. Runtime model

> **Detailed design:** The full M:N runtime architecture (C struct layouts, Chase-Lev deque,
> I/O poller integration, timer wheel, blocking pool, shutdown protocol) is documented in
> [`docs/dev/runtime-handle-api.md`](../dev/runtime-handle-api.md).

### 9.0 Scheduler Design

Hew uses an **M:N work-stealing scheduler** inspired by Go, Tokio, and BEAM:

**Thread model:**

- Worker threads (typically one per CPU core)
- Each worker has a local run queue of ready actors
- Idle workers steal from busy workers' queues
- Actors are scheduled as units (process messages until yield/await)
- A worker that runs out of work, and a thread blocked on a reply outside the
  pool, spins briefly before it parks. The spin adapts per thread: a spin that
  finds work lengthens the next one, and a wasted spin shortens it to nothing,
  with a periodic retry.
  Spinning is off on a single hardware thread or when the workers outnumber
  the hardware threads, and it stops when the runtime shuts down. A parked
  worker uses no CPU until work arrives.

**Environment:**

- `HEW_WORKERS` sets the worker count (default: available hardware threads).
- `HEW_SPIN` sets the maximum spin iterations before a park (default 512, at
  most 16384);
  `0` or `off` parks at once.

**Fairness and suspension:**

The scheduler bounds an activation's message work and resumes parked
continuations when their readiness source fires. Suspending calls, task waits
and timer operations use this mechanism without a public yield keyword.
Compute-only loops and recursive calls share a 4000-poll scheduling budget
(§4.5). A spent budget yields only when another continuation or actor is runnable.
This physical scheduling does not change a function's written suspension effect.
The deterministic native driver and sandbox advance virtual time by one tick
per spent budget, allowing deadlines to interrupt compute-only work.
On x86_64 and aarch64 Linux, macOS and FreeBSD, each turn runs on a pooled
stack of its own. A turn that waits in an ordinary function, at a sleep, an
ask, I/O, an offloaded call, a stream, a task join or a scope, parks its
stack and leaves the worker free; the turn resumes on that worker once its
wait is woken or cancelled, and a spent poll budget parks the same way.
Generator bodies, and code that a runtime callback or a runtime-run release
reaches, keep coroutine suspension so that a selection can still abandon
them. So does code that a generator's tasks reach, because only a coroutine can
move to another actor while it waits. WebAssembly keeps coroutine suspension
throughout. The observable behaviour, including cancellation (§4.5), deadlines
and the program-end reports, is the same either way.
Message traffic between other actors never starves a runnable actor: the
actor a turn has just woken runs next on that worker, every other runnable
actor waits in arrival order, and actors woken from outside the worker pool
get a turn at a bounded interval.

**Memory management:**

- Per-actor ownership of mutable state; immutable storage may be retained safely
- RAII with deterministic destruction (no garbage collector)
- User-facing `Rc<T>` and `Weak<T>` provide single-actor shared ownership and
  cycle-breaking; neither can cross an actor boundary
- Terminal cleanup releases state and resources before their storage is reclaimed

**I/O integration:**

- Platform-specific event loops (epoll/kqueue/IOCP)
- Timer wheels for supervision windows and timeouts

### 9.1 Actor lifecycle state machine

> **Visual diagrams:** See [`docs/diagrams.md`](../diagrams.md) for state machine diagrams of actor lifecycle, supervisor, and distributed node states.

The actor state machine governs the lifecycle of an actor instance within the runtime scheduler. This is distinct from the **task state machine** (§4.1), which governs individual tasks spawned within an actor. These are scheduling states; the language-level end of an actor, and what callers, waiters and supervisors observe, is §5.10. `Stopping` covers `Draining`, `Hooks` and `Cutting` there.

**Actor states** (discriminants match `HewActorState` in `hew-runtime/src/internal/types.rs`):

`Idle(0)`, `Runnable(1)`, `Running(2)`, `Suspended(3)`, `Stopping(4)`, `Crashed(5)`, `Stopped(6)`, `Sleeping(7)`, `Crashing(8)`, `Constructing(9)`

**Transitions:**

```
(spawn) ───► Constructing   actor allocated; init and #[on(start)] run (messages queue without dispatch)
Constructing ► Idle / Runnable   construction finished (Runnable if messages queued during init)
Idle ──────► Runnable       message arrives in mailbox or timer fires
Runnable ──► Running        scheduler picks actor for execution on a worker thread
Running ───► Idle           message budget exhausted or no more messages; yields to scheduler
Running ───► Suspended      dispatch suspends at a non-final coro.suspend
Suspended ─► Running        readiness source fires; executor resumes the continuation
                            (a turn parked on its stack stays Running; the
                            program-end census counts it as Suspended)
Running ───► Stopping       cooperative close or supervisor shutdown is requested
Running ───► Sleeping       actor parks in the cooperative WASM sleep queue
Sleeping ──► Runnable       sleep timer fires
Stopping ──► Stopped        cleanup finished, normal exit
Running/Idle/Stopping ──► Crashing   unrecoverable trap caught; per-activation cleanup pending
Crashing ──► Crashed        cleanup complete; the crash path publishes the terminal state
Crashed ───► Stopped        crash finalized, supervisor notified
```

Actors start in `Constructing` while `init` and `#[on(start)]` run, then enter
`Idle` (or `Runnable` if messages arrived during construction). There is no
separate `Blocked` state — actors waiting for messages are `Idle` (or
`Suspended` during a cooperative suspension) and become `Runnable` when a
message arrives.

Cooperative termination is requested through `stop(pid)` or supervision.
`stopped(pid)` waits for terminal cleanup without requesting termination. A
repeated stop of a terminal actor changes nothing and returns unit (§2.1).

**Key distinctions from task states (§4.1):**

| Aspect          | Actor State Machine                                                        | Task State Machine (§4.1)                     |
| --------------- | -------------------------------------------------------------------------- | --------------------------------------------- |
| **Entity**      | Entire actor instance                                                      | Individual task within an actor               |
| **Managed by**  | Runtime scheduler (Level 1)                                                | Actor-local coroutine executor (Level 2)      |
| **States**      | Idle/Runnable/Running/Suspended/Stopping/Crashing/Crashed/Stopped/Sleeping | Pending/Running/Completed/Cancelled/Trapped   |
| **Granularity** | One per actor                                                              | Many per actor (one per `fork` child)         |

Supervisor observes actor terminal states `Stopped` or `Crashed`.

#### 9.1.1 Actor Dispatch Interface

Actor dispatch is a compiler/runtime ABI, defined by `HewDispatchFn` in
`hew-runtime/src/internal/types.rs`. It carries execution context, actor state,
message identity, payload, size and transfer mode, and returns a continuation
pointer when execution suspends. It is not a Hew source-call signature.

The compiler's actor descriptor supplies dispatch and payload cleanup together.
State access is exclusive for the turn, and the message payload has one checked
lifetime. A resumed turn retains the same state and ownership contracts; the
actor cannot dispatch another message over that live state seat.

#### 9.1.2 Lifecycle Hooks

Actors expose user-defined startup, cleanup, and crash-observation logic
through **lifecycle hook annotations** on plain `fn`
declarations inside the actor body. The hook surface uses a single annotation
`on` with the hook kind as a positional argument, so additional hooks can be
added in later editions without growing the annotation vocabulary.

**Hooks defined in this edition:**

| Annotation       | Signature                                 | Runs when                                                                                       |
| ---------------- | ----------------------------------------- | ----------------------------------------------------------------------------------------------- |
| `#[on(start)]`   | `fn name()`                               | Once, after the actor's fields are initialized and before any message is dispatched.            |
| `#[on(stop)]`    | `fn name()`                               | Once per actor instance, on cooperative actor termination or supervisor shutdown (§5.9.4). |
| `#[on(crash)]`   | `fn name(info: CrashInfo) -> CrashAction` | After a child trap is classified and before restart-policy handling.                            |

`#[on(link)]` and `#[on(down)]` are the two further accepted kinds; they
deliver link and monitor notifications and their payload types are not
specified in this section.

Unknown hook kinds (e.g. `#[on(restart)]`, `#[on(upgrade)]`) are rejected with a
diagnostic listing the valid set. There is no actor `upgrade` hook. Experimental
live execution prepares a separate code generation and targets explicit
deployment-owned subtree quiescence, snapshot migration and conditional
activation; it does not replace code underneath an active stack. That host
lifecycle is distinct from the actor hooks defined here.

`#[on(crash)]` runs on the crashing incarnation's last valid state, before
that state's cleanup. Completed changes from earlier turns and valid changes
made before the current turn's failure remain visible to the hook. A subsequent
restart constructs fresh state from the supervisor's configuration; the hook
does not run on that restart state. Stop hooks do not run on a crash.

A handler that consumes a state field leaves that field empty until it stores
a replacement, and a crash in between leaves it empty for the hook. An
`#[on(crash)]` hook therefore may not read a state field that any handler,
method or hook of the actor consumes; the compiler reports the read and names
the consuming handler. It also may not call a method that uses a field a
failed turn can have left empty, unless it assigned that field first. The hook
may assign such a field: the assignment releases the old value only where one
is present. A field the hook must inspect is held as an `Option` and moved out
with `take()`, which leaves `None` in the field rather than
consuming it. The crashing incarnation's cleanup releases only the fields that
are still initialized.

The crash hook returns a `CrashAction`. `Restart` requests the supervisor's
ordinary restart handling, including the child's restart policy and
restart budget; it does not restart a `temporary` child. `GiveUp`
permanently spends the child's role: the child stays down as the hook chose,
also when a group restart took its slot while the hook ran (§5.3), and the
crash does not fail the run (§5.8). `Escalate` gives the failure up as
an exhausted budget does: the supervisor stops and transfers the failure to its
parent once, instead of restarting locally (§5.5); at a top-level supervisor,
where no parent can recover it, the child's role is spent, the tree fails and
stops, and the program is asked to shut down (§5.9.2).

The answer also counts for a crash that follows a requested `stop` or
`terminate` of the child, where the request would let the role return:
`GiveUp` then leaves the child down and `Escalate` gives the failure up. Where
the request already leaves the role down, it stays down, and `Escalate` does
not end the supervisor.

**Signature rules (normative):**

1. A hook is a plain `fn` declaration inside an actor body carrying exactly one `#[on(...)]` annotation whose kind is `start`, `stop`, `crash`, `link`, or `down`.
2. `#[on(start)]` and `#[on(stop)]` hooks take **no parameters**. Actor fields are in scope by bare name (the same convention as `init(...) { ... }` and ordinary actor methods).
3. `#[on(crash)]` hooks take exactly one `CrashInfo` parameter and declare `CrashAction` as the return type. The supervisor applies the returned action as described above. A crash hook may suspend, including through helpers. Its invocation is bounded by the child's `stop:` bound when it declares one (§5.1); without one it runs until it returns. Expiry or a hook failure drains the hook's cleanup and falls back to `Restart`; actor-state cleanup then runs with fresh, shielded cancellation state before restart-policy handling.
4. `#[on(start)]` and `#[on(stop)]` hooks return `()`.
5. A hook is **not** generic and has no `where` clause.
6. Hook functions are not invocable from message handlers; the runtime is the sole caller.
7. Multiple `#[on(stop)]` hooks are permitted and execute in **lexical order**.
   `#[on(start)]` and `#[on(crash)]` each appear **at most once** per actor.

**Cancellation and resource ordering (normative):**

8. Task-scope cancellation does not itself make an independent actor a child task. Actor terminal cleanup follows its own stop or supervision protocol.
9. The runtime sequence for cooperative stop is:
   - (a) the actor reaches cooperative termination;
   - (b) the `#[on(stop)]` hook runs with field access live, if present;
   - (c) cleanup follows the ownership plan, whose linear obligations were checked at compile time;
   - (d) `#[resource]` field `close()` methods run in reverse declaration order.
     A `close` that fails does not stop the fields behind it: every remaining
     field is still released, the first failure becomes the actor's failure and
     the later ones are secondary diagnostics (§3.7.8.5).
   Hooks therefore run BEFORE `#[resource]` `close()`, so user logic in a hook can still use resources for goodbye flushes.
10. A panic in any lifecycle hook is an ordinary crash of the actor, with cleanup, visible to its supervisor (§5.7); it never ends the program. A panic in `#[on(start)]` aborts actor startup: the supervisor is notified, and `#[on(stop)]` does NOT run, because the actor never reached the *started* state.
11. A supervisor shutdown bound belongs to its child specification (§5.1), not an invented hook argument.

**Compilation:** `#[on(start)]` bodies are appended to the synthesized `_init`
function after any `init(...) { ... }` block. `#[on(stop)]` hooks lower to one
resumable stop sequence that terminal cleanup runs on the live state before
releasing it, so a stop hook may suspend. `#[on(crash)]` lowers to the crash hook
slot used by supervisor crash routing; its `CrashAction` result selects the
supervisor's recovery path after the crashing incarnation's cleanup.

Cleanup logic is expressed as `#[on(stop)]` declarations; no free-standing
`terminate { }` block exists.

### 9.2 Supervisor state machine

States: `Healthy`, `Restarting`, `Escalating`, `Stopped`

Events:

- `ChildExit(child, reason)`
- `RestartBudgetExceeded`

Transitions:

- `Healthy --ChildExit--> Restarting` if policy says restart
- `Restarting -> Healthy` after successful restart
- `Healthy --RestartBudgetExceeded--> Escalating`
- `Escalating -> Stopped` if no parent; otherwise parent receives escalation

### 9.3 Actor mailbox delivery state machine

Every mailbox is bounded unless its actor declares `mailbox unbounded` (§6).
A bounded mailbox is open with space, open and full, or terminal. Dequeueing
work creates capacity and wakes registered admission waiters. Closure ends
admission; queued and in-flight requests retain their cleanup obligations.

- A handle call waits for admission and then completion.
- A completion-policy view may reject instead of waiting for admission.
- A mailbox view reports acceptance, a discard the declaration chose, or failure.
- A completed handler returns its success value or declared failure. A trapped
  handler produces the corresponding completion error without transferring
  its actor's fault ownership to the caller.

Capacity, coalescing and overflow follow §6. The result types and sealed-request
contract are defined once in §2.1.1; there is no unit-typed delivery variant of
this state machine.

---

## 10. Debugging, profiling, and observability

Per-line compiler cost inspection (§1.1 Tenet 7) is exposed by
`hew check --show-costs` (native and WASI targets), reporting every verified
wait, copy (`bit_copy`, `retain`, `structural_copy`, `element_copy`,
`deep_copy`, `user_clone`, `conditional_detach`) and resource close
(`scope_exit_close`, `early_return_close`, `replacement_close`,
`temporary_close`, `explicit_close`, `abandon_close`, `exceptional_close`)
projected from verified SIR without invoking LLVM. Concatenation reports what
codegen emits: `bytes` concatenation and literal-prefix `string` concatenation
(`"a" + x`) report `deep_copy`, whereas variable-prefix `string` concatenation
(`x + "!"`) reports `conditional_detach` (with a `retain` when `x` stays live).
Adding `--format json` emits the `{ "events": [...], "diagnostics": [...] }`
JSON envelope on both success and failure. `hew lsp` caches the same report to
display cost details on hover and opt-in inline hints controlled by the boolean
setting `hew.inlayHints.costs` (default `false`).

> Tooling contracts are described in [observability](../observe.md),
> [troubleshooting](../troubleshooting.md), the
> [language guide](../hew-language-guide.md) and the
> [LSP editor setup guide](../dev/lsp-editor-setup.md).

---

## 11. Distributed computing

The distributed contract is specified in
[`HEW-DIST-SPEC.md`](./HEW-DIST-SPEC.md). The intended source surface below
uses the same calls and error rules as local actors. Runtime transport support
does not by itself establish final-core source support or execution parity.

**Node setup (normative).** Starting a node is one call, and it reports failure
in the type system:

- `Node.start(config: NodeConfig) -> Result<(), NodeError>` is the only start.
  `NodeConfig { listen: Vec<string>, key: string, cluster: string,
  seeds: Vec<string> }` is a prelude record, and
  `NodeConfig.at(uri)` creates a single listener. Set `key`
  before starting. A file path loads or creates the node's stable signing key,
  which signs with [ML-DSA-65 and Ed25519 together](HEW-DIST-SPEC.md#25-node-signatures).
  Its public key determines `Node.id()` across transport changes
  and TLS certificate renewals. `Node.identity_key()` returns that public key
  in lowercase hexadecimal.
- An empty `cluster` isolates the node. An enrolment file binds the local
  signing key to a cluster authority. A `spiffe:/absolute/path` selector
  instead names a [workload admission policy](../spiffe.md). Only this mode
  permits `key = ":ephemeral:"` for a new signing identity on every start.
  Unix domain sockets, TCP and QUIC require TLS 1.3
  with `X25519MLKEM768` and a node signature bound to the connection.
- `listen` accepts concrete endpoint URIs with schemes `unix`, `tcp` and
  `quic`. Empty means dial only. A dial or seed can use a concrete endpoint
  or a deployment-resolved `hew://` name. All listeners start atomically.
  The effective transport set intersects the compiled capabilities with the
  deployment restriction. See [node endpoints](HEW-DIST-SPEC.md).
- `Node.start` validates identity and admission before supervising configured
  `seeds`. It skips its own listeners and duplicate targets.
  For an absent seed, refused handshake or lost connection, the node retries
  with capped exponential backoff until shutdown. A node can start while
  seeds are unavailable. Rejoin never replays actor calls.
- `NodeError` carries eight distinct typed variants, each with an owned `string`
  diagnostic detail (`Display` formats `<Variant>: <detail>`): `Config(string)`
  (invalid configuration, URI syntax, or `HEW_ROUTES`), `Key(string)` (invalid
  identity, journal, enrolment, or workload policy), `BindFailed(string)`
  (listener bind failure), `Unreachable(string)` (failed dial or no active peer
  session), `Refused(string)` (denied admission or refusal),
  `TransportUnavailable(string)` (disabled or uncompiled carrier on `start` or
  `connect`), `AlreadyRunning(string)` (`Node.start` while active), and
  `NotRunning(string)` (`Node.connect`/`Node.peer` without an active node).
- `Node.connect(addr) -> Result<(), NodeError>` makes an explicit dial.
  `Node.shutdown()` returns `()`.

**Publishing and lookup (normative).** One verb names an actor for others to
find:

```hew,ignore
let publication = Node.publish("counter", counter, visibility: .Cluster)?;
// ...
publication.close();
```

`Node.publish(name, actor: A, visibility: ...) -> Result<Publication<A>, PublishError>`
returns a `Publication<A>` resource on success. The visibility says who may
look the name up: this process only (local), every admitted member of the
cluster, or the members a peer filter admits. Publishing works whether or not
a node has started; a name published before `Node.start` becomes visible to
the cluster when the node starts. It fails with `PublishError.InvalidName` for
an empty name, one holding a NUL or a cluster-visible name longer than 1,024
bytes of UTF-8, and `PublishError.Dead` for an actor that
has ended. There is no separate registration verb.

Each `Node.publish` call returns an independent lease. Publishing the same
name again for the same live actor, type and non-filtered visibility (`.Local`
or `.Cluster`) keeps both independent leases and selects the newest entry for
future lookups; closing one duplicate lease leaves the name available while
another lease stays open. Publishing the same name with a different actor, a
different visibility or `.Filter(...)` replaces the active binding for future
lookups while existing leases remain live until closed or the actor ends.

`Node.lookup<A>(name) -> Result<A, LookupError>` is the one lookup. It returns
an ordinary actor value of type `A`, whether the publication is on this node
or another, and works the same for both. It enforces the publication's
visibility: a caller outside it gets `LookupError.NotFound`, exactly as for a
name that does not exist, so lookup never reveals more than the publisher
chose. The registry records `A`'s contract beside the name; a lookup whose
`A` is incompatible with it (§7.2) answers `LookupError.TypeMismatch`.
Instantiations of one generic actor are different types. `A` must be an actor
type or an interface.

`Visibility.Filter` takes a `fn[nowait, send](PeerInfo) -> bool` predicate,
where `PeerInfo { id: NodeId; region: string; }` carries the requesting peer's
authenticated node identity and admitted region (`""` when admission metadata
is absent).
It runs once per lookup on a bounded admission worker on the publishing
node. It cannot wait or declare a failure, and every capture must be
`Send`. Do any waiting before publishing and capture the result.
A trap or an evaluation that exceeds the node's filter budget denies
the lookup with `LookupError.NotFound`. The budget is the CPU time the
predicate uses, counted from the call. Waiting for a processor on a busy
host is never charged. A lookup still undecided 30 seconds plus one budget
after it reaches the publisher is denied as an overrun, whether its predicate
is blocked or it is waiting behind other lookups. The publisher queues up to
256 lookups for its admission workers and denies more with
`LookupError.NotFound`. After a trap or an overrun, it abandons the result,
records a local publication-filter event and continues serving requests. A
full queue records one event for each publication it denies, and no more for
that publication until the queue has emptied. The publisher also denies a
lookup when it cannot start a thread to run the predicate. It records one
such event for each publication until a worker runs again.
`std.net.cluster.watch()` signals the change. The publisher's
`cluster.snapshot().filter_events` holds the latest 64 events in order.
Each `PublicationFilterEvent` carries the publication `name`, the requesting
`peer` in `NodeId.display()` form and a `reason` of `"trap"`, `"budget"`,
`"queue_full"` or `"no_worker"`.

The node reads these deployment settings once at startup.

- `HEW_NODE_FILTER_BUDGET_MS` sets the per-evaluation budget in milliseconds
  of CPU time (default 50). Windows measures CPU time in ticks of about
  16 ms and allows one more tick.
- `HEW_NODE_GRANT_LIMIT` sets the maximum simultaneous grants per recipient
  node identity (default 64, capped at 255). Lookup grants and explicit
  session exports share the node's 256 slots. Opening another connection
  does not increase a recipient's quota. The end of a recipient's session
  frees its grants.

Both settings accept positive 32-bit unsigned integers. Missing, malformed
or zero values select the defaults. Only after visibility and type admission
can a remote lookup return `LookupError.AtCapacity`, meaning the publication
exists but the recipient or node has no free grant slot. An excluded peer
still receives only `LookupError.NotFound`.

The `Publication` is the publisher's control over what it granted. Closing it,
or letting it leave scope, withdraws the name and revokes every handle that
lookups through it produced: their later calls answer `ActorError.Dead`. An
actor that ends withdraws its publications. `peer.export` remains the grant to
one authenticated session (HEW-DIST-SPEC §7.1); it is not a second way to
publish.

**Distributed operations:**

- Remote actor completion calls and explicit mailbox submissions use the
  envelopes of §2.1.1; there is no remote-only call operator. In a select,
  `reply from actor.method()` is a completion source.
- Cross-node actor monitoring (`monitor` / `MonitorRef.close()`) with exactly-once
  `DOWN` delivery; pruning on watcher-node death.
- Explicit cross-node links that crash together, with a per-link partition
  choice (`LinkPartition`).
- Fail-fast and partition-detected-dead resolution for pending remote asks.
- SWIM-based membership with quarantine and incarnation-gated readmission.
- Two-process CI harness covering cross-node send/ask, monitor/link
  semantics, partition handling, and SWIM membership as the distributed
  proving gate.

Peers prove possession of their node signing keys and satisfy the configured
admission policy. Actor calls across nodes also need a grant: a publication
whose visibility admits the caller, or a session export (HEW-DIST-SPEC.md §3,
§7 and §7.1). The transport's own evidence must be distinguished from
source-language execution evidence.

**Scale (normative).** The distributed core serves small clusters of
long-lived services: tens of nodes, with a design bound of about 64. Its
membership, failure detection and lookup are specified and tested at that
scale. Larger meshes, service discovery systems and virtual-actor platforms
are packages built on these primitives (§1.1).

---

## 12. Syntax (edition 2026)

**Accepted syntax and intended semantics.** `hew-parser` defines the syntax
accepted by the current compiler. This specification states the edition's
intended contracts; explicitly labelled implementation limitations remain
pending even when their design is settled. A parser limitation is not permission to implement a
superseded spelling as the language's permanent public surface.

Grammar fragments illustrate the source forms beside their semantic rules.
The parser and downstream grammars must converge on that same surface. They
do not establish separate language variants when an implementation lags.

### Metadata scopes (experimental, §1.2 and §2.1.4)

```ebnf
with_expression = "with", "(", bindings, [","], ")", block ;
bindings        = meta_binding, { ",", meta_binding } ;
meta_binding    = identifier, { ".", identifier }, ":", expression ;
```

A `with` expression can stand alone as a statement ending at the closing
brace. The parenthesized binding list admits any expression as a value,
including record literals.

### Member terminators and list separators

Inside a declaration body, a member with its own `{ }` body ends at `}`.
Every other member ends with `;`, including the last before the closing brace.
This covers type and wire fields, enum variants, actor state and mailbox
config, machine events and bodyless routes, and supervisor settings and
children. Actor state fields start with `let` or `var`; bare field declarations
are invalid there. A newline is whitespace and never ends a member.

Commas separate elements of lists and values: arguments, parameters, tuple and
array elements, record and map literals, record patterns, import selections,
and attribute arguments. A trailing comma is optional. A block-bodied `match`
or `select` arm, including a block-bodied `after` arm, may have one comma after
its closing brace. The formatter omits that comma. An expression arm requires
a comma before the next arm and may omit its final comma. Statements and
bodyless signatures still end with `;`.
An array's `[T; N]` size syntax retains its semicolon.

```hew
type Point { x: i64; y: i64; }
enum Reply { Ready; Value { label: string; count: i64; } Failed(string); }

actor Counter {
    var count: i64 = 0;
    mailbox { capacity: 64; overflow: drop_new; }
    receive fn bump() { count += 1; }
}

machine Switch {
    events { Toggle; }
    state Off;
    state On;
    on Toggle: Off => On;
    on Toggle: On => Off;
}

supervisor App {
    strategy: one_for_one;
    intensity: 5 within 60s;
    child counter: Counter restart: permanent;
}

trait Reader { fn read(self) -> i64; }
extern "C" { fn read_value() -> i64; }
```

An actor's `var count: i64 = 0;` state member and an executable block's
`var count = 0;` local statement share the same terminator. A machine state
with a body ends at its brace (`state Active { n: i64; }`); its `entry` and
`exit` blocks contain ordinary statements. A bodyless route ends with `;`.
The `events { ... }`, `emits { ... }` and `default { ... }` blocks take no
extra terminator. Supervisor child clauses such as `restart:` and
`stop:` remain parts of one child member, which ends with `;`.

Directly bound closure literals can infer generic signatures, as in `let identity = |value| value;`. Explicit type parameters use `|<T: Bound> value: T| -> R { body }`, and quantified function types use `fn[qualifiers]<T: Bound>(T) -> R` (see §3.8.6). The retired `<T>(params) => body` spelling remains invalid.

### Lexical structure

**Source text (normative).** A source file is UTF-8. A byte-order mark
(U+FEFF) as its first character is ignored, and `hew fmt` removes it. Anywhere
else between tokens, including inside an `f"..."` interpolation, U+FEFF is an
error. Inside a string, raw string, `f"..."`,
character or regex literal it is the character itself, inside a byte-string
literal it is its three UTF-8 bytes, and inside a comment it draws a warning,
as other invisible characters there do. Spaces, tabs, carriage
returns and newlines separate tokens and are otherwise insignificant; a
newline never ends a statement or member. A line ends at a newline (LF). A
carriage return is whitespace, so a CR LF ending reads as a newline, and a
lone CR ends neither a `//` comment nor a character literal. Inside the body
of a string, raw string, byte-string, `f"..."` or regex literal a carriage
return is part of the value: a string literal that spans a CR LF line end
holds both characters.

**Comments.** `//` starts a comment that runs to the end of its line. `/*`
starts a block comment that ends at its matching `*/`; block comments nest, so
`/* a /* b */ c */` is one comment, and an unclosed `/*` is an error at the
comment.

`///` starts a doc comment for what follows it: an item, or a field, variant
or member inside a type, enum, trait, `impl`, actor or supervisor body.
Machine bodies, `extern` blocks and the fields of a struct variant take none.
`//!` starts a module doc comment, written at the top level of a file, outside
any item and not between a doc comment and its item. Both run to the end of
the line. Four or more slashes, as in a `////////` rule, make an ordinary
comment. Inside a block of statements, such as a function body, a `match` arm
or a closure, a `///` line is an ordinary comment too: statements are not
documented. Elsewhere a doc comment that documents nothing, such as one before
a parameter, after the last member of a body or with nothing after it at the
end of a file, is an error, as is a `//!` inside an item. Write `//` there.

**Identifiers.** An identifier is an ASCII letter or `_` followed by ASCII
letters, digits and `_`. The keywords below are not identifiers. A loop label
is `@` followed by an identifier (§12.4).

**Integer literals.** An integer literal is decimal digits, or digits of
another radix after a prefix: `0x` or `0X` for hexadecimal, `0o` or `0O` for
octal, and `0b` or `0B` for binary. After the first digit, which follows any
prefix, `_` may appear anywhere and any number of times and is ignored:
`1_000_000`, `0xFF_FF`, `1__0` and `1_` are literals, and `0x_FF` is an
error. A sign is not part of a literal; `-5` applies unary minus to `5`. A
literal directly under unary minus, parenthesized or not, is range-checked as
the negated value, so `-9223372036854775808` is the least `i64` although
`9223372036854775808` alone does not fit; literal types (§12.1) give the type
a literal takes. A digit outside the literal's radix, such as `0xFG` or
`0b102`, is an error at the literal.

**Float literals.** A float literal is digits, a `.`, at least one digit, and
an optional exponent: `e` or `E`, an optional `+` or `-`, and decimal digits.
`1.5`, `1_000.000_5`, `2.5E-2` and `6.02e+23` are float literals. Both sides of
the point need a digit, so `.5` and `5.` are not literals, nor are `.5e3` and
`5.e3`; each is an error whose hint gives the literal, such as `0.5`, `5.0`
or `5.0e3`. An exponent
needs the fractional part: `1e10` is an error at the literal, written
`1.0e10`. The digits before the point and those after it each take `_` after
their first digit, as an integer literal's do, so `1_.5`, `1.5_` and
`1.0__5` are literals. A `_` directly after the point is not part of a
number: `1._5` names the field `_5` of `1`. The exponent's digits take no
`_`, so `1.5e1_0` and `1.5e_1` are errors at the literal.

**No suffixes.** Numeric literals take no type suffix. `1u8` and `2.0f32` are
errors at the literal; annotate the binding (`let x: u8 = 1;`) or cast
(`1 as u8`) instead. A literal's type comes from its context; with none, an
integer literal is an `i64` and a float literal an `f64` (§12.1). Duration
literals (§12.3) are the one unit-bearing numeric form.

**Escapes (normative).** String, byte-string, character and `f"..."` literals
share one escape table:

| Escape | Meaning |
| --- | --- |
| `\n`, `\r`, `\t` | newline, carriage return, tab |
| `\0` | NUL (U+0000), an ordinary character: `"a\0b"` holds three characters |
| `\\`, `\"`, `\'` | backslash, double quote, single quote |
| `\xHH` | exactly two hexadecimal digits: any byte `00` to `FF` in `b"..."`; elsewhere the ASCII character U+00HH, `00` to `7F` only |
| `\u{H}` … `\u{HHHHHH}` | one to six hexadecimal digits naming a Unicode scalar value |
| `\{`, `\}` | a literal brace, in `f"..."` only |

Any other backslash sequence is an error at the escape, as is a `\u{...}` that
names a surrogate (U+D800–U+DFFF) or a value above U+10FFFF. Outside
`b"..."`, `\x80` through `\xFF` are errors too: there the byte and the
character U+0080–U+00FF differ, so `"caf\xE9"` is refused with a hint to
write `"caf\u{E9}"`. A backslash cannot continue a line; join two literals
with `+` to split a long one.

**Literal forms.**

- `"..."` is a `string`. Its body may span lines; a newline in the body is
  part of the value.
- `f"..."` is an interpolated `string`: `{expr}` embeds an expression. The
  expression is read by the ordinary lexical rules: a quoted literal inside
  the braces, a nested `f"..."` included, keeps its own quoting, and a `//`
  comment runs to the end of its line and a `/* */` comment to its close, so
  a brace or quote in any of them belongs to it: `f"{'}'}"` is `}`. Outside an
  interpolation `{` always opens one, so a literal `{` is written `\{` and
  `{{` is an error; a `}` there is literal text, so `f"a } b"` and
  `f"a \} b"` are the same string.
- `r"..."` is a raw `string`: its body is taken verbatim with no escapes, so
  it cannot contain `"`.
- `b"..."` is a `bytes` value: `\xHH` is one byte, and every other character
  or escape contributes its UTF-8 encoding.
- `'c'` is a `char`: exactly one character or escape, on one line.
- `re"..."` is a regex literal. Only `\"` is decoded; every other backslash
  reaches the regex engine as written, so `re"\d+"` matches digits.

Every other place that takes quoted text, such as an import path (§3.5), an
attribute argument, an `extern` ABI name or a wire name, takes a `"..."`
literal with its escapes decoded or an `r"..."` literal taken as written.

**Tuple indexes.** `t.0` reads a tuple element, and `t.0.1` reads element `1`
of element `0`, although `0.1` elsewhere is a float literal. An index is `0`
or decimal digits without a leading zero; `t.00`, `t.01`, `t.0x1` and `t.1_0`
are errors at the index. A tuple has no named fields, so `t.name` is an error
at the access, as is an index past the last element.

```hew
fn main() {
    /* block comments /* nest */ until the matching close */
    println(f"{0xFF} {0o17} {0b1010} {1_000_000} {-0x10}");
    println(f"{2.5e-1} {1_000.5} {6.02E+23}");
    let newline = '\n';
    let nul = '\0';
    let byte = '\x41';
    let scalar = '\u{e9}';
    println(f"{newline as u32} {nul as u32} {byte as u32} {scalar as u32}");
    let bytes = b"A\xFF\0";
    println(f"{bytes.len()}");
    println("quote \" and backslash \\");
    println(r"raw \n {kept}");
    println(f"\{braces\} {1 + 1}");
    let nested = ((1, 2), 3);
    println(f"{nested.0.1}");
}
// Output:
// 255 15 10 1000000 -16
// 0.25 1000.5 6.02e+23
// 10 0 65 233
// 3
// quote " and backslash \
// raw \n {kept}
// {braces} 2
// 2
```

### Keywords

The keyword set is closed. A word in the table below is tokenized as a keyword
by the lexer: core language keywords may not be used as identifiers, while
domain-specific keywords (`after`, `init`, `child`, `restart`, `strategy`,
`permanent`, `transient`, `temporary`, `one_for_one`, `one_for_all`,
`rest_for_one`, `optional`, `deprecated`, `reserved`, `state`, `event`, `on`,
`when`, `entry` and `exit`) are accepted in ordinary identifier positions
where unambiguous. Every other word may be used freely as an identifier.
`docs/syntax-data.json` is exported from the compiler and is the
machine-readable form of the active keyword table — downstream highlighters
generate from it, not from this section.

| Group | Keywords |
| --- | --- |
| Control flow | `if`, `else`, `match`, `loop`, `for`, `while`, `break`, `continue`, `return`, `in`, `yield`, `defer` |
| Declarations | `let`, `var`, `const`, `fn`, `gen`, `pub`, `import`, `package`, `extern`, `where`, `type`, `indirect`, `enum`, `trait`, `impl`, `as`, `macro` |
| Actors and concurrency | `actor`, `supervisor`, `spawn`, `receive`, `init`, `scope`, `with`, `fork`, `move`, `select`, `after`, `await` |
| Wire | `reserved`, `optional`, `deprecated` |
| Supervision | `child`, `restart`, `strategy`, `permanent`, `transient`, `temporary`, `one_for_one`, `one_for_all`, `rest_for_one` |
| Machines | `machine`, `state`, `event`, `on`, `when`, `entry`, `exit` |
| Literals | `true`, `false` |
| Other | `dyn`, `unsafe`, `is` |
| Reserved | `mut` (foreign pointer types, §3.9.3) |
| Retired, still reserved | `race` (§4.11.2), `simple_one_for_one` (§5.3) |

**Contextual keywords** are words the lexer produces as identifiers and the
parser recognises only in the position that gives them meaning. Using one as
an ordinary name is legal everywhere else:

| Word | Position that gives it meaning |
| --- | --- |
| `default` | a machine's fallthrough transition arm |
| `emit` | a machine transition body's emit statement |
| `children`, `count`, `max`, `backoff`, `stop` | a supervisor body's children-set declaration and its child clauses (§5.1) |
| `pool` | none: the retired supervisor pool clause, replaced by `children` sets (§5.1) |
| `events`, `emits`, `reenter`, `initial`, `always`, `completion`, `final`, `parallel`, `region`, `history` | machine declaration headers, state modifiers, and transition triggers and modifiers (§3.11) |
| `interface` | a service interface declaration (§2.1.1) |
| `mailbox`, `unbounded`, `capacity`, `waiters`, `overflow` | actor mailbox configuration (§6.1) |
| `intensity`, `within` | supervisor configuration clauses, and `within` a scope deadline (§4.11.3) |
| `handle` | the error-recovery and scope-failure clause (§2.2.1, §4.11.3) |
| `fails`, `error`, `err` | a function's failure clause, `return error`, and `defer err` (§2.2.1) |
| `block`, `drop_new`, `drop_old`, `fail`, `coalesce`, `fallback` | mailbox overflow policies (§6.2, §6.3) |
| `from` | a `select` arm's source (§4.11) |
| `policy`, `on_full` | a sender's mailbox-policy view (§2.1.1) |
| `suspends`, `once`, `nowait`, `send` | qualifiers in a written callable type, as in `fn[suspends](T) -> U`, `fn[once]() -> T`, `fn[nowait](T)` and `fn[send]() -> T` (§3.8.6, §4.0) |
| `self`, `consume` | receiver and transfer positions (§3.6, §3.9) |
| `clone` | the prefix-clone expression (§3.4.4) |
| `resource`, `linear`, `opaque`, `wire`, `json`, `yaml` | attribute names (§12.6) |
| `wired_to` | a supervisor child spec's sibling-handle clause (§5.1) |
| `expr`, `items`, `method` | macro rule categories and fragment kinds (§12.9) |
| `private` | a module-private record field (§3.5) |
| `repeated`, `since` | wire field qualifiers (§7) |

**Words that are not keywords.** `try`, `catch`, `join`, `cooperate`,
`foreign`, `super`, `send`, and `async` are ordinary identifiers. Each was reserved
against a surface that either shipped under another spelling or was refused:

- `async` marked nothing. Functions are colourless — suspension is inferred
  from the body and written only on a callable type (§4.0), and `await`
  joins a Task or vector of Tasks (§4.4). Neither `async fn` nor
  `async gen fn` parses (§4.12).
- `try` and `catch` have no construct: fallible operations return `Result`
  and propagate with `?` (§2.2.1). `catch` never reached the parser at all.
- `join` is retired. Waiting for every operand is batch `fork`
  (`await fork [ .. ]`, `await fork ( .. )`, §4.4), which needs no keyword
  of its own.
- `cooperate` names a compiler-inserted safepoint (§4.7, §9.0), not a
  source-level expression.
- `foreign` is spelled `extern` (§3.9.1).
- `super` has no path form; an import names a module by its path from a
  module root (§3.5.2), never relative to the importing module.

`try`, `catch`, and `foreign` keep an identifier-position hint, so a program
written against the earlier reservation gets a diagnostic naming the
replacement rather than a bare parse error.

**`mut` stays reserved** because `*mut T` uses it in foreign declarations
(§3.9.3). `mut` is not a binding modifier: `let mut x = 0` is a single error
carrying the `var` fix-it, not a parse cascade. Mutable bindings are `var`
(§3.2).

`send` is reserved nowhere: it is a qualifier only inside the brackets of a
written callable type (§3.8.6) and an ordinary identifier everywhere else, so
a method may still be named `send`. `this` has no receiver role, and neither `join` nor
`for await` is a language construct. `for await` is `E_FOR_AWAIT` (User) with
a fix-it that deletes `await` (§4.12). Parser diagnostics for old spellings do
not make them recommended alternatives.

### 12.1 Built-in Numeric Types

> Primitive integer annotations require explicit width (`i8`–`i64`, `u8`–`u64`) or
> platform width (`isize`/`usize`). The `int` and `uint` aliases are not valid types and
> are rejected. Integer literals default to `i64`; literal defaulting is not a
> user-nameable alias and does not affect wire shape or ABI.

| Type                      | Size          | Description             |
| ------------------------- | ------------- | ----------------------- |
| `i8`, `i16`, `i32`, `i64` | 1/2/4/8 bytes | Signed integers (fixed-width) |
| `u8`, `u16`, `u32`, `u64` | 1/2/4/8 bytes | Unsigned integers (fixed-width) |
| `isize`                   | 4/8 bytes     | Pointer-width signed integer: 64-bit on 64-bit native targets and in the sandbox, 32-bit on `wasm32-wasi`. Distinct from any fixed-width integer type. |
| `usize`                   | 4/8 bytes     | Pointer-width unsigned integer: 64-bit on 64-bit native targets and in the sandbox, 32-bit on `wasm32-wasi`. Distinct from any fixed-width integer type. |
| `f32`, `f64`              | 4/8 bytes     | IEEE 754 floating point |
| `bool`                    | 1 byte        | Boolean (true/false)    |
| `char`                    | 4 bytes       | Unicode scalar value    |

A literal checked against `isize` or `usize` must fit the width of the target
being compiled, so `let n: isize = 9223372036854775807;` builds natively and
is refused for `wasm32-wasi`.

A `char` holds one Unicode scalar value: `U+0000` to `U+D7FF` or `U+E000` to
`U+10FFFF`. A surrogate code point is not a `char`, so `'\u{D800}'` is
refused. `char` values order by scalar value.

**Type aliases** (compile-time synonyms only — the aliased type is what the checker sees):

> **No active aliases.** There is no `byte` alias — using `byte` as a type name is a compile-time error. Use `u8` directly.

**Literal types (normative).** A numeric literal takes its type from all the contexts
that constrain it, including uses through a binding, aggregate, function result
or closure. Source order does not affect the type. Method lookup, conversion to
a `dyn` trait and inference of a `-> _` result use the settled type. An open
integer literal can take an integer or float type. An open float literal can
take a float type. With no constraint they default to `i64` and `f64`,
respectively. A value outside the selected type's range is refused at the
literal. A float literal is rounded to the nearest value of its type, and it fits
unless it rounds to infinity or, being non-zero, rounds to zero. So `1.0e309`
and `1.0e-400` are errors for any float type, and `1.0e39` and `1.0e-46` are
errors for `f32`. A subnormal value fits: `5.0e-324` is an `f64` and
`1.0e-40` an `f32`. The usual spellings of the limits, such as
`3.40282347e38` and `1.17549435e-38` for `f32` or `1.7976931348623158e308`
for `f64`, round to them and are accepted.

An immutable `let` bound to an integer literal whose type is still open can
supply several integer widths. Omitting the annotation and writing `: _`
both leave the type open. Its type is the narrowest required type whose entire range
fits each required type. For platform-sized integers the conversion must be
lossless on both 32-bit and 64-bit targets. Each wider use receives that
conversion. An annotation, parameter, record field or function result can
require a width. The other operand of arithmetic or a comparison supplies
a preference. If there are only preferences, the binding takes the widest
peer width that can represent all the peers losslessly. With required widths,
preferences affect the common operand width at the operation.
For example, passing the same binding to parameters of type `i32` and `i64`
gives it type `i32` in either call order. Requirements such as `i32` and
`u32`, or an integer and a float, require an explicit cast. A `var` binding
has one type throughout. A constant declared `i64` or `f64` from a literal
converts to a contextual type its value fits, as its literal would: with
`a: i32`, `a + LIMIT` is an `i32` when `LIMIT`'s value fits `i32`, and
`if c { a } else { LIMIT }` is an `i32` in either order, as it is in a
`match`. When it does not fit, the constant keeps its declared type and meets
the operand beside it by the operand rule of **Numeric conversions** below,
so with `const BIG: i64 = 5000000000;`, `a + BIG` is an `i64`.

In a float context, arithmetic on open literals uses float operands. Both
`let half: f64 = 7 / 2;` and `let n = 7; let half: f64 = n / 2;` produce
`3.5` when no integer use constrains `n`. A typed integer operand needs an
explicit cast for float arithmetic. In integer arithmetic a typed operand
supplies the operation's width. For example, if `n` has settled at `i32`
from an immutable literal and `x` is `i64`, `n + x` widens `n` and adds at
`i64`, while `n + 1` adds at `i32`. Checked arithmetic reports overflow at
the width of the operation. Unary operations and methods use the binding's
settled width. A destination of another width requires a cast on their result.

For numeric operands, bitwise operations, shifts, wrapping arithmetic,
integer methods, range bounds, indexes and integer literal patterns require an
integer type. This applies to open literals in a
floating-point context. For example, `let x: f64 = 1 << 3;` requires an
explicit conversion, as in `let x: f64 = (1 << 3) as f64;`.

Remainder applies to integers, floats and a `T: Num` parameter. A float
remainder truncates the quotient toward zero and takes the sign of the
dividend, so `7.5 % 2.0` is `1.5` and `-7.5 % 2.0` is `-1.5`; untyped literal
remainder in a float context is float remainder, so `let t: f64 = 10 % 4;`
gives `2.0`. The `duration % duration` overload is defined in §12.3. A literal pattern's
value must fit its scrutinee's settled type, including a field or variant
payload.

```hew
type Cell<T> {
    value: T;
}

fn cell() -> Cell<i32> {
    let cell = Cell { value: 42 };   // Cell<i32>, from the return type
    cell
}

fn main() {
    let total = 40 + 2;              // i32, from the use below
    let narrow: i32 = total;
    println(f"{cell().value + narrow}");
}
```

**Numeric conversions (normative).** A value keeps its numeric type when it
is bound, assigned, passed as an argument or returned, even where the target
is wider: an `i32` is not accepted where an `i64` or `f64` is expected. The conversion is
written with `as`, or with a `try_to_*` method when it must be exact.

An operator's two operands meet at one type. Integers of the same signedness
and different widths meet at the wider type, and an `f32` meets an `f64` at
`f64`, so with `a: i32` and `b: i64`, `a + b` and `a << b` are `i64` and
`a < b` compares as `i64`; the two bounds of a range meet the same way. The
narrower operand is converted exactly, so no value is lost. The same rule
gives the two places where a value meets a fixed type as an operand: the
right side of a compound assignment `x op= v`, which is `x = x op v` and must
give `x`'s type, so `wide += small` is accepted and `small += wide` is not;
and an index, which meets `i64`. Widening applies where the narrower type is
known at the operation. A value whose type is not yet settled there, such as
an element of a `Vec.new()` that nothing has been pushed to yet, takes the
other operand's type, as an untyped literal does, and its later uses must
agree: after `var zs = Vec.new(); let q = v[zs[0]];` the elements are `i64`,
so a later `zs.push(small)` with `small: i16` is refused, while the same push
before the index is accepted and widens. The values of an
`if` or `match` are not operands: like a binding they keep their types, so
two concrete numeric types must be equal there, and only a literal value, or
a constant declared from one, takes the type of the others. Signed with
unsigned integers, an integer with a float, and `isize` or `usize` with any
other integer type do not meet: `a + b` with an `i32` and a `u32`, or `x < y`
with an `i64` and an `f64`, is an error. A literal adapts to its context, as
**Literal types** above describes; one that no use constrains is an `i64` or
an `f64`. Example:

```hew
fn main() {
    let x: i32 = 1;
    let wide: i64 = 2;
    let sum = x + wide;          // i64: the operands meet at the wider type
    // let y: i64 = x + 1;       // ERROR: `x + 1` is an i32 and a binding does not widen
    let z: i64 = x as i64 + 1;   // OK
    // let u: u32 = 3; x + u;    // ERROR: signed and unsigned do not meet
    var total: i64 = 10;
    total += x;                  // OK: `total + x` is an i64
    // x += wide;                // ERROR: `x + wide` is an i64, `x` an i32
    let v = [5, 6, 7];
    println(f"{sum} {z} {total} {v[x]}");   // an i32 index widens to i64
}
```

`isize` and `usize` are also distinct from each other and from any fixed-width type:

```hew
fn main() {
    let v: Vec<i64> = [1, 2, 3];
    let n: usize = v.len() as usize;
    let i: i32 = n as i32;       // explicit conversion required
    let j: i64 = n as i64;       // explicit conversion required
    println(f"{i} {j}");
}
```

All numeric types support `as` casts to every other numeric type:

```hew
fn main() {
    // Integer → f64
    let x: i32 = 42;
    let f: f64 = x as f64;        // 42.0

    // Float → integer (saturating)
    let pi: f64 = 3.14;
    let n: i32 = pi as i32;       // 3: truncates toward zero

    // Out-of-range and non-finite values saturate.
    let big: f64 = 1.0e30;
    let clamped: i32 = big as i32;          // 2147483647
    let neg_big: f64 = -1.0e30;
    let neg_clamped: i32 = neg_big as i32;  // -2147483648
    let nan: f64 = 0.0 / 0.0;
    let nan_as_int: i32 = nan as i32;       // 0

    println(f"{f} {n} {clamped} {neg_clamped} {nan_as_int}");
}
// Output:
// 42 3 2147483647 -2147483648 0
```

**`as` conversion semantics:**

| Conversion | Result |
| --- | --- |
| Integer → wider integer | Sign-extends signed sources and zero-extends unsigned sources. |
| Integer → narrower integer | Truncates to the target width's low bits. |
| Integer → float | Produces the nearest representable IEEE 754 value for the target float type. |
| Float → wider float | Extends precision. |
| Float → narrower float | Rounds to the nearest representable value for the target float type. |
| Float → integer | Truncates toward zero for in-range finite values, then saturates for out-of-range and non-finite values as specified below. |
| `char` → integer | The scalar value, to `u32`, `i32`, `u64`, `i64`, `usize` or `isize`. A narrower target does not hold every scalar and is refused; write `c.as_u32().try_to_u8()`. |
| integer → `char` | Refused, because most integers are not scalars; `n.try_to_char()` returns `Option<char>`. |
| `bool` → integer | `true` is `1`, `false` is `0`. |
| integer → `bool` | Zero is `false`; every other value is `true`. |

Floats do not convert to or from `char` or `bool`.

**Float-to-integer `as` semantics:**

| Source value    | Signed result      | Unsigned result            |
| --------------- | ------------------ | -------------------------- |
| In-range finite | Truncated toward 0 | Truncated toward 0         |
| `+Inf` or > MAX | Integer `MAX`      | Integer `MAX` (`UINT_MAX`) |
| `-Inf` or < MIN | Integer `MIN`      | `0`                        |
| `NaN`           | `0`                | `0`                        |

These semantics are guaranteed on all Hew targets (x86_64, aarch64, wasm32). The underlying LLVM lowering uses `llvm.fptosi.sat` / `llvm.fptoui.sat`, which produce defined behaviour for all input values. Plain `fptosi` / `fptoui` (which produce LLVM poison for out-of-range inputs) are never emitted.

All numeric types also support exact fallible conversion methods:

```hew
fn main() {
    let n: i64 = 2147483647;
    assert(n.try_to_i32().expect("fits i32") == 2147483647);

    let past: i64 = 2147483648;
    assert(past.try_to_i32().is_none());

    let precise: i32 = 16777216;
    assert(precise.try_to_f32().expect("exact f32") == 16777216.0);

    let inexact: i32 = 16777217;
    assert(inexact.try_to_f32().is_none());
}
```

The methods `.try_to_i8()`, `.try_to_i16()`, `.try_to_i32()`, `.try_to_i64()`, `.try_to_u8()`, `.try_to_u16()`, `.try_to_u32()`, `.try_to_u64()`, `.try_to_isize()`, `.try_to_usize()`, `.try_to_f32()`, and `.try_to_f64()` return `Option<W>`. The result is `Some(w)` iff the source value round-trips through target type `W` exactly. The result is `None` for out-of-range values, negative values converted to unsigned targets, `NaN`, `+Inf`, `-Inf`, nonzero fractional parts in float-to-integer conversions, and inexact integer-to-float or float-to-float conversions.

### 12.2 Operator Precedence (highest to lowest)

1. Postfix: `?`, `.field`, `(args)`, `[index]`
2. Unary: `!` (logical NOT, bool-only), `-` (negate), `~` (bitwise complement, integer-only), `await`, `fork`, `clone` (contextual prefix — see §3.4.4)
3. Cast: `as` (left-associative: `x as T as U` is `(x as T) as U`)
4. Multiplicative: `*`, `/`, `%`, `&*` (wrapping multiply)
5. Additive: `+`, `-` (`+` also concatenates strings), `&+` (wrapping add), `&-` (wrapping subtract)
6. Shift: `<<`, `>>`
7. Bitwise AND: `&`
8. Bitwise XOR: `^`
9. Bitwise OR: `|`
10. Relational: `<`, `<=`, `>`, `>=`
11. Equality: `==`, `!=`, `is` (`is` is **handle identity only** — it admits the pid, counted, opaque, and resource handle categories of §3.4.3 and answers whether two names denote the same actor, count, or resource. Every value-category and callable-category operand is rejected with `E_IS_VALUE_TYPE`, including scalars, `string`, `bytes`, tuples, records, enums, `Vec`, `HashMap`, and `HashSet`: these are copy-on-write values with no identity to compare, so `==` is their comparison. Two `HashMap`s are equal when they have the same length and every key of one is present in the other with an equal value, which needs `V: Eq`; two `HashSet`s are equal when they have the same length and every element of one is in the other. Iteration and insertion order never matter. A fixed array has no `==`; compare its elements. On an actor reference `==` and `!=` compare that same handle identity, so `a == b` agrees with `a is b`, and a record, option, tuple or result that carries actor references compares them by identity; an actor's state is never compared. There is no `expr is TypeName` form; regex matching is via `Pattern.is_match`)
12. Logical AND: `&&`
13. Logical OR: `||`
14. Range: `..`, `..=`. A range's bounds are integers, which meet at one type as an arithmetic operator's operands do (§12.1, Numeric conversions); a `char`, float, generic type parameter or other bound is an error, so `'a'..='e'` and `1.0..2.5` are not range values, although `'a'..='z'` is a range pattern (§12.12). Bounded integer ranges are ordinary `Range<T>` values that can be stored, passed to functions and iterated. `.rev()` and `.step_by(positive_step)` transform their selected sequence in source order. The `.start` and `.end` properties expose the original bounds and are read-only; construct a new range to change its bounds. Open endpoints are admitted for range selectors, including indexing and string `get(range)`. At the start of a literal item, `..expr` is the spread of §3.1
15. Coalescing: `??`
16. Assignment: `=`, `+=`, `-=`, `*=`, `/=`, `%=`, `&=`, `|=`, `^=`, `<<=`, `>>=`. A compound assignment `x op= v` stores `x op v` in `x`: its operands meet as an operator's do (§12.1, Numeric conversions), so `v` may be a narrower integer of `x`'s signedness, or an `f32` where `x` is an `f64`, and the result must have `x`'s type. It applies to these targets: every operator to an integer; `+=`, `-=`, `*=`, `/=` and `%=` to a float; `&=`, `|=` and `^=` to a `bool`; and `+=` alone to a `string` or `bytes`. On a `duration`, `instant` or `timestamp` an operator applies when `x op v` is defined for the two types (§12.3) and gives `x`'s type: `d += 1s`, `d %= 1s`, `d *= 2` and `d /= 2` on a `duration`, and `t += 5ms` and `t -= 5ms` on an `instant` or `timestamp`; `d *= 2s` and `d /= 2s` are refused, since `d * 2s` has no meaning and `d / 2s` is an `i64`. On a type that implements the arithmetic traits (§3.6), `+=`, `-=`, `*=`, `/=` and `%=` apply when the matching operator does; the target place is evaluated once and may be updated in place. Any other target is refused at compile time

> **User types and operators:** on a type that is not built in, `+`, binary and unary `-`, `*`, `/` and `%` mean what that type's explicit `Add`, `Sub`, `Neg`, `Mul`, `Div`, `Rem`, `MulBy<N>` or `DivBy<N>` impl says (§3.6); `==`, `!=` and the ordering operators dispatch to `Eq`, `Ord` and `PartialOrd`, and `[]` to `Index`. No other operator dispatches to user code, and precedence never changes.

> **Prefix operators and casts:** a prefix operator applies before `as`, so `-x as i64` is `(-x) as i64`, `-1.5 as u32` is `(-1.5) as u32`, and `!flag as i32` is `(!flag) as i32`. Postfix forms still bind first: `-v.len() as i32` is `(-(v.len())) as i32`. A cast applies to the operand next to it, so `a * b as i64` is `a * (b as i64)`. Write `-(x as i64)` to negate after widening: with `x: i8 = -128`, `-x as i64` traps on the `i8` negation while `-(x as i64)` yields `128`.

> **Bool bitwise operators:** `&`, `^` and `|` take two integers that meet at one type (§12.1, Numeric conversions), or two `bool`s. On `bool` they are logical operators that always evaluate both operands and yield `bool`; `&&` and `||` are the short-circuiting forms. A `bool` mixed with an integer is refused.

> **Overflow behaviour and compile-time checks:** the plain `+`, `-`, `*` operators on integer types are checked — they lower to the `llvm.{s,u}{add,sub,mul}.with.overflow.iN` intrinsics and trap with `TrapKind.IntegerOverflow` on overflow. `&+`, `&-`, `&*` are the two's-complement **wrapping** versions of `+`, `-`, `*`: they lower directly to the plain `IntAdd`/`IntSub`/`IntMul` instructions (no overflow check; LLVM integers wrap by default) and exist as explicit source forms for opting into wraparound. All three wrapping operators have the same precedence as their plain counterparts. `.checked_*`/`.saturating_*`/`.wrapping_*` methods (see the language guide) provide the same three overflow policies as callable methods. Provably invalid constant operations are rejected at compile time: integer or duration division/remainder by zero (`E_DIVISION_BY_ZERO`, excluding IEEE 754 float `/ 0.0` and dead short-circuited branches), out-of-range shift counts (`E_SHIFT_OVERFLOW`), non-positive `scope within` or negative `select { after }` / `mailbox(self, after:, overdue:)` durations (`E_INVALID_DURATION`), constant negative or out-of-bounds array indices (`E_INDEX_OUT_OF_RANGE`), and out-of-range protobuf field numbers (`E_INVALID_STDLIB_ARG`). Provably invalid constant arguments to fallible stdlib APIs emit the `invalid_stdlib_literal` lint warning, and `handle` or `?` on an uninhabited error type (`Never` or an empty enum) emits `dead_error_handler`.

> **Comparison associativity:** comparison operators are left-associative. `a < b < c` parses as `(a < b) < c`, which compares a bool against an integer and is almost certainly a bug. Use `a < b && b < c` for chained comparisons.

> **Float context widening:** In a float-typed context, an integer literal widens to the contextual float type. `let f: f64 = 1;` is accepted and `1` is treated as `1.0`. This does not affect type annotations or wire shapes.

> **Block-like statements (normative):** a block-like form at the start of a
> statement ends that statement at its closing `}`. The forms are a block
> (`{ … }`, but not a map literal `{"k": v}`), `unsafe { … }`, `scope`,
> `select`, `fork { … }`, `gen { … }`, a lambda `actor`, and the
> statements `if`, `if let`, `match`, `for`, `while`, `loop` and `defer`. What
> follows starts the next statement, so a contextual variant tail such as
> `.Ok(x)` on the next line is its own expression. Only a `handle` clause still
> attaches. To use the value as an operand at statement start, parenthesize it:
> `(unsafe { f() }) != 0`. Written directly after the `}`, a method call or a
> binary-only operator on any line, or on the same line any token that would
> continue an expression (`-`, `*`, `|`, `(`, `[`, `..`), is refused with
> `E_BLOCK_STATEMENT_OPERAND` and that fix-it. A block-like statement that is
> not the block's tail and has no `;` must have type `()`; a value it would
> drop is `E_BLOCK_STATEMENT_VALUE`, fixed by parenthesizing or by
> `let _ = …`. The same forms in operand position (`let n = { s }.len();`) are
> ordinary expressions.

### 12.3 Duration Literals

Duration literals have source type `duration`; their native carrier stores
nanoseconds in an `i64`:

```hew
fn main() {
    let timeout = 100ms;     // duration: 100_000_000 nanoseconds
    let interval = 5s;       // duration: 5_000_000_000 nanoseconds
    let period = 1m;         // duration: 60_000_000_000 nanoseconds
    let precise = 500us;     // duration: 500_000 nanoseconds
    let fraction = 0.25s;   // duration: exactly 250_000_000 nanoseconds
}
```

**Supported suffixes:**

| Suffix | Unit         | Conversion to nanoseconds |
| ------ | ------------ | ------------------------- |
| `ns`   | nanoseconds  | value (no conversion)     |
| `us`   | microseconds | value × 1_000             |
| `ms`   | milliseconds | value × 1_000_000         |
| `s`    | seconds      | value × 1_000_000_000     |
| `m`    | minutes      | value × 60_000_000_000    |
| `h`    | hours        | value × 3_600_000_000_000 |

**Type safety:**

`duration` is a distinct type — it does not implicitly convert to or from integers.

Every literal requires a unit suffix. Decimal fractions are evaluated exactly
at compile time, without a floating-point intermediate: `1.5ms` is `1500us`.
The value must fit the carrier and represent a whole number of nanoseconds;
`0.1ns` is rejected rather than rounded. Underscores may separate digits in
either part, as in `2_000.000_001ms`.

Runtime integer counts use explicit unit constructors such as
`duration.from_millis(count)` and `timestamp.from_unix_secs(count)`.
No bare numeric literal acquires a time unit from its expected type.

Duration arithmetic operators and accessor methods are fully implemented.
Duration literals compile to `i64` nanosecond values;
arithmetic results are `duration`, except `duration / duration`, which yields
an `i64` ratio.

```
duration + duration → duration
duration - duration → duration
duration * i64      → duration      i64 * duration → duration
duration / i64      → duration
duration / duration → i64 (the ratio)
duration % duration → duration
duration * duration → COMPILE ERROR
duration + i64      → COMPILE ERROR (type mismatch — enforced)
```

The count that scales a duration is an `i64`: a literal takes that type and a
narrower signed integer widens to it, as an operand does (§12.1, Numeric
conversions), while an unsigned count needs `as i64`. A compound assignment on
a `duration` applies the same table and must give a `duration`: `d *= 2` and
`d /= 2` are accepted, `d *= 2s` and `d /= 2s` are refused.

**Accessor methods** (return `i64`): `.nanos()`, `.micros()`, `.millis()`,
`.secs()`, `.mins()`, `.hours()` truncate toward zero. `.millis_ceil()` rounds
up to whole milliseconds, keeping positive sub-millisecond deadlines positive
at millisecond-grained APIs. `duration` implements `Display`: it prints
exactly, in its largest unit, as `999ns`, `1.5us`, `10ms`, `1.156299313s`,
`1m30s` or `1h2m5.5s`, with a leading `-` when negative and `0s` for zero.

**`instant`:** a monotonic timestamp in nanoseconds read with
`instant.now()` (no import required). `instant + duration` and
`instant - duration` produce an `instant`, `instant - instant` produces a
`duration`, and `.elapsed()` and `.duration_since(earlier)` return the
`duration` since an earlier stamp.

**`timestamp`:** a wall-clock value represented by signed `i64` Unix seconds
and a normalized `u32` nanosecond fraction less than one billion. Read the
wall clock with `timestamp.now()`; under a virtual clock it reads virtual wall
time (§5.9.5). Construct values with
`timestamp.from_unix_parts(seconds, nanos)` (which can fail with
`TimestampError.InvalidNanoseconds`), or with `from_unix_secs`,
`from_unix_millis`, `from_unix_micros` and `from_unix_nanos` taking an explicit
`i64` unit count. `unix_parts()` returns the normalized pair;
`unix_secs_floor()` returns its seconds component. `unix_millis_floor()`,
`unix_micros_floor()` and `unix_nanos()` fail with `TimestampError.OutOfRange`
when the chosen `i64` count cannot represent the value. Negative unit
conversions round down: minus one nanosecond has parts `(-1, 999999999)`.

`timestamp + duration`, `duration + timestamp` and `timestamp - duration`
produce a timestamp. Subtracting two timestamps produces a duration and fails
with integer overflow when the difference exceeds the duration range. Timestamp
arithmetic also checks the full seconds range. These failures follow ordinary
structured failure and cleanup rules. Timestamps support equality, ordering,
hashing and data codecs, whose representation is a two-element sequence of
seconds and nanoseconds. Fields and record construction are sealed; timestamps
never implicitly convert to integers, durations or monotonic instants. Use
`instant` for elapsed-time measurements and scheduling deadlines.

**Suspension:** `sleep(d)` waits a span and `sleep_until(t)` waits until a
monotonic deadline; both suspend the calling task or actor handler instead of
blocking its worker, so sibling work continues while the timer runs and a
deadline already in the past returns immediately. Neither can fail, and
neither observes a handler's incoming deadline; a lexical `scope within` or a
`select` `after` arm still ends one (§4.5.1).

**Deadlines:**

A select timer and `scope within d` use `duration`. Socket timeout setters
use their declared API units; current `net.Connection` setters accept an
integer count of milliseconds. Neither form adds a timeout operator to calls.

```hew,ignore
let result = scope within 5s {
    let task = fork calculate(input);
    await task
} handle failure {
    fallback
};
```

The scope and recovery body produce the same type (or recovery diverges).
The deadline covers the region; its structured failure is separate from an
ordinary Result returned by `calculate` (§4.2).

```ebnf
DurationLit = Digits [ "." Digits ] ( "ns" | "us" | "ms" | "s" | "m" | "h" ) ;
Digits      = Digit { Digit | "_" } ;
Digit       = "0" | "1" | "2" | "3" | "4" | "5" | "6" | "7" | "8" | "9" ;
```

### 12.4 Labelled Loops

Loops (`loop`, `while`, `for`) may carry an optional **label** prefixed with `@`. Targeted `break @label` and `continue @label` are fully supported and transfer control to the enclosing loop that carries the matching label.

**Syntax:**

The fixed booleans below illustrate label targets; this loop does not terminate.

```hew,no_run
fn main() {
    let condition = true;
    let done = false;
    let skip = false;
    @outer: loop {
        @inner: while condition {
            if done {
                break @outer;
            }
            if skip {
                continue @outer;
            }
        }
    }
}
```

Labels are scoped to the loop they annotate.

A `for` binding must be irrefutable for the iterator's item type. Identifiers,
`_`, tuples and record destructures compose recursively; literal and enum
variant tests require an explicit `if let` or `match` inside the body. A loop
never silently skips an item because its binding pattern failed:

```hew
fn main() {
    let values: Vec<Option<i64>> = [.Some(1), .None, .Some(3)];
    for item in values {
        if let .Some(value) = item { println(value); }
    }
}
```

**Loop evaluation (normative).**

- `for x in a..b` evaluates `a`, then `b`, once each, before the first
  iteration. Assigning to a variable a bound read does not change the
  iterations. `a..b` stops before `b` and is empty when `a >= b`; `a..=b`
  includes `b`, also when `b` is the largest value of its type.
- `for x in values` visits the items `values` held when the loop started;
  changing the collection in the body does not change the items visited.
- A destructuring binding such as `for (k, v) in pairs` takes each item apart
  without copying its parts. An item is copied at most once, when the loop
  reads it from a collection that another holder keeps, so an authored
  `Clone` runs at most once per item and not at all when the loop consumes
  the collection.
- `while condition` evaluates its condition before every iteration, the
  first included.
- Each iteration binds a fresh variable, so a closure that captures it keeps
  that iteration's value.
- `continue` ends the current iteration: a `for` loop moves to its next item
  and a `while` loop evaluates its condition again. `break` leaves the loop.
  `continue @label` and `break @label` do the same for the enclosing loop with
  that label and leave every loop nested inside it. When two enclosing loops
  carry the same label, the innermost one is the target.
- `break` or `continue` outside a loop, or naming a label that no enclosing
  loop carries, is a compile error. `return` leaves the function from any
  depth.
- A closure, a `gen` block and a `fork` body are bodies of their own. A loop
  around one does not enclose its body, so `break` and `continue` inside it
  reach only loops in that body; one that names or needs an outer loop is
  outside a loop.

```hew
fn bound(label: string, value: i64) -> i64 {
    println(label);
    value
}

fn main() {
    var limit = 3;
    for i in bound("start", 0)..bound("end", limit) {
        limit = 10;
        println(f"i={i} limit={limit}");
    }

    var values = [1, 2];
    for value in values {
        values.push(value * 10);
    }
    println(f"{values.len()}");

    @rows: for row in 0..3 {
        for column in 0..3 {
            if column == 1 { continue @rows; }
            if row == 2 { break @rows; }
            println(f"{row},{column}");
        }
    }
}
// Output:
// start
// end
// i=0 limit=10
// i=1 limit=10
// i=2 limit=10
// 4
// 0,0
// 1,0
```

**Loops are statements, not expressions.**

`loop`, `while`, and `for` are statements — they do not produce a value. To carry a result out of a loop, declare a `var` binding before the loop and assign to it inside the body:

```hew
fn main() {
    let found = true;
    let computed_value: i64 = 42;
    var result: i64 = 0;
    loop {
        if found {
            result = computed_value;
            break;
        }
    }
    // use result here
    println(f"{result}");
}
```

`break` and `continue` are pure control-flow statements. A `break` carries no
operand: `break expr;` is `E_BREAK_VALUE` (User), with the hint "assign to a
`var` before `break`". A loop never produces a value, so an operand on
`break` has nowhere to go — accepting it and discarding the value taught a
loop-as-expression model the language does not have. Loop-as-expression
(`let x = loop { break 42; }`) is not supported and has no reserved spelling.

This is orthogonal to where `break`, `continue`, and `return` may be *written*.
All three are `!`-typed (`Ty::Never`) and may appear wherever an expression is
expected — a match-arm body, an `else` block's tail, an operand of `&&`/`||` —
not only as the last statement of a block. A diverging arm's `!` type unifies
with any other arm's type, so `match d { 0 => break, _ => d }` type-checks
exactly like `match d { 0 => { break; } _ => d }`; the two spellings parse to
the identical tree. This does not make loops value-producing — `break`'s
`Never` type describes control flow leaving the match, not a value the loop
itself returns.

**Grammar:**

```ebnf
LabelledLoopStmt = Label? LoopStmt ;
LabelledWhileStmt = Label? WhileStmt ;
LabelledWhileLetStmt = Label? WhileLetStmt ;
LabelledForStmt = Label? ForStmt ;
Label          = "@" Ident ":" ;
LoopStmt       = "loop" Block ;
WhileStmt      = "while" Expr Block ;
WhileLetStmt   = "while" "let" Pattern "=" Expr Block ;
ForStmt        = "for" Pattern "in" Expr Block ;
BreakStmt      = "break" ("@" Ident)? ";" ;
ContinueStmt   = "continue" ("@" Ident)? ";" ;
```

The lexer tokenizes `@outer`-style labels as a dedicated label token; the
fragment above shows their surface spelling.

### 12.5 `if let`, `while let` and `let … else`

`if let`, `while let` and `let … else` are pattern-matching constructs that
bind the parts of one value without a full `match`. They work on any type
`match` accepts: `Option<T>`, `Result<T, E>`, enums, records, tuples, literals
and `machine` values.

**`if let`** — execute a block when a pattern matches, binding what it
extracts. The `else` arm is any `if`-shaped expression, exactly as for `if`,
so `if let`, `if` and blocks chain freely and are formatted as written:

```hew
fn describe(first: Option<i64>, second: Result<string, string>, flag: bool) -> string {
    if let .Some(n) = first {
        f"first {n}"
    } else if let .Ok(text) = second {
        text
    } else if flag {
        "flagged"
    } else {
        "nothing"
    }
}
```

**Chained conditions (normative).** A condition may join `let` patterns and
boolean expressions with `&&`. Each `let` binds its names for the operands to
its right and for the then block; nothing bound in the condition is visible in
the `else` arm. `||` cannot join a `let` pattern with anything. The condition
is evaluated left to right and stops at the first operand that fails.

```hew
fn describe_chain(first: Option<i64>, second: Result<string, string>) {
    if let .Some(n) = first && n > 10 && let .Ok(text) = second {
        println(f"{n}: {text}");
    } else if let .None = first {
        println("empty");
    }
}
```

**Value and scope (normative).** An `if let` with an `else` arm has the
type both arms share, like `if … else`. Without `else` it has type `()`: when
the pattern does not match nothing runs, and a value left at the end of its
block is discarded, so `let v = if let .Some(n) = o { n };` binds `()`. Write
the `else` arm, or `o ?? fallback`, to get a value either way. The names a
pattern binds are in scope only in the block it guards: the then block of
`if let` and the body of `while let`, never the `else` arm or the code after
the statement.

**`while let`** — loop as long as the condition holds; the same chaining rules
apply. The scrutinee is evaluated again before every iteration, and the loop
ends the first time the pattern does not match:

```hew
fn next(count: i64) -> Option<i64> {
    println(f"check {count}");
    if count < 2 { .Some(count * 10) } else { .None }
}

fn main() {
    var count = 0;
    while let .Some(value) = next(count) {
        println(f"got {value}");
        count += 1;
    }
}
// Output:
// check 0
// got 0
// check 1
// got 10
// check 2
```

**`let … else` (normative).** A `let` statement with a refutable pattern takes
an `else` block that runs when the pattern does not match. The block must
diverge: it ends in `return`, `break`, `continue`, `panic` or a call that
returns `Never`; a block that can fall through is `E_LET_ELSE_FALLTHROUGH`.
The bindings of the pattern are in scope after the statement.

```hew
import std.string;

fn port(config: HashMap<string, string>) -> Result<i64, string> {
    let .Some(raw) = config.get("port") else {
        return .Err("port missing");
    };
    let .Ok(port) = (raw).to_int() else {
        return .Err(f"port is not a number: {raw}");
    };
    .Ok(port)
}
```

**Patterns (normative).** Every pattern `match` accepts is accepted here:
payload and unit variants, records, tuples, literals, ranges, or-patterns and `_`, with
the variant spelling rule of §3.1 (a bare `Some(x)` pattern is
`E_BARE_VARIANT_PATTERN`). A refutable pattern in a plain `let` without `else`
is `E_REFUTABLE_LET`. All three forms lower through the same pattern path as
`match`; `if let P = expr { body }` has the meaning of
`match expr { P => { body }, _ => {} }`.

```ebnf
LetCondition = "let" Pattern "=" Expr ;
Condition    = (LetCondition | Expr) ("&&" (LetCondition | Expr))* ;
IfExpr       = "if" Condition Block ("else" (IfExpr | Block))? ;
WhileStmt    = "while" Condition Block ;
LetElseStmt  = "let" Pattern "=" Expr "else" Block ";" ;
```

### 12.6 Attributes

**Attribute resolution is closed after macro expansion (normative).** The
following tables define the built-in attributes and their legal positions.
Other names retain balanced argument tokens during parsing and must resolve to
an attribute macro (§12.9.1); otherwise they are `E_UNKNOWN_ATTRIBUTE`.
Built-in names retain their argument and position checks and cannot be used as
user macro names.

A silently ignored attribute is a fail-open in the shape the language least
tolerates: a misspelled `#[test]` produces a function nothing calls, the test
runner reports a green run over the tests that remain, and the program exits
0. The attribute a reader cannot see is the one that matters, so the compiler
refuses the name it does not know rather than dropping it.

**Attributes available to any program:**

| Attribute | Legal positions | Meaning |
| --- | --- | --- |
| `#[resource]` | type declaration | Affine handle: drop glue closes it at scope exit (§3.7.8). |
| `#[linear]` | record type declaration | Linear value: must be consumed by a `consume self` method before every normal exit; implicit release runs its `#[on(abandon)]` method (§3.7.8.2). Not combinable with `#[resource]`. |
| `#[opaque]` | type declaration | Opaque handle whose internal representation is not accessible (§3.10.7). |
| `#[wire]`, `#[wire(...)]` | type declaration, enum, machine, field, actor receive handler, interface | Wire contract and per-field tag/naming metadata (§7.1, §7.3). An interface accepts only `#[wire(owner = "...")]` (§2.1.1). |
| `#[serial(...)]` | type declaration, field | Text-key case (`case = ".."`) on a type; text key (`key = ".."`) or `skip` on a field (§7.3.2). On a `#[test]` fn, runs it alone. |
| `#[open]` | enum declaration | The enum may gain variants: a `match` outside its package must end with `_`, and on the wire an unknown tag decodes to the unknown-variant value (§3.1, §7.3.1.3). |
| `#[deprecated]`, `#[deprecated("reason")]` | type declaration | Accepted (with an optional single quoted reason string; invalid or extra arguments produce `E_ATTRIBUTE_ARGUMENT`); no phase consumes it today. Wire field deprecation is the `deprecated` field modifier of §7.2, not this attribute. |
| `#[test]` | free function | Test entry point (the language guide's Testing chapter). Exempt from the dead-code lint. |
| `#[bench]` | free function | Optimized host-clock benchmark taking one `std.bench.Bencher`; run with `hew bench`. Exempt from the dead-code lint. |
| `#[ignore]` | `#[test]` function | Discovered but not run; accepts an optional reason string. |
| `#[should_panic]` | `#[test]` function | Passes on a Hew panic, assertion or checked trap; an optional string must match the fault report. Normal return, error return, process exit and signals do not satisfy it. |
| `#[timeout(D)]` | `#[test]` function | A positive duration literal sets the per-test wall-clock hang guard. |
| `#[serial]` | `#[test]` function | Runs mutually exclusively with other serial tests; non-serial tests may run concurrently. |
| `#[real_time]` | `#[test]` function | Runs on the threaded scheduler with the host clock instead of the deterministic single-thread driver and virtual clock. |
| `#[on(kind)]` | actor member `fn` | Lifecycle hook; `kind` is one of `start`, `stop`, `crash`, `link`, `down` (§9.1.2). |
| `#[on(abandon)]` | inherent `impl` method of a `#[linear]` type | The type's abandonment action, `fn name(consume self)`, run on implicit release (§3.7.8.2). |
| `#[every(<duration>)]` | actor `receive fn` | Periodic receive handler (§2.1.2). |
| `#[intercept]` | actor or supervisor method | Typed receive interceptor (§2.1.4). |
| `#[nowait]` | `fn` or `gen fn` declaration, including receive handlers | The function, and everything it calls including callbacks, never waits (§4.0, §4.12). Takes no arguments. |
| `#[confined]` | actor declaration, free function | Rejects transitive ambient authority acquisition and opaque raw escapes; supplied-service operations remain permitted (§4.7.1). |
| `#[max_heap(N)]` | actor declaration | Actor-owned managed-payload budget in bytes; excess faults with `HeapExceeded` (§2.2). |
| `#[background]` | actor declaration | The actor's turns, waits and timers are not work; it is cancelled quietly when the program is done (§5.9.1). Takes no arguments. |
| `#[extern_symbol(name)]` | `fn` inside an `extern "C"` block or an `impl` block | Binds the declaration to a named C-ABI symbol (§3.9.1). Not legal on an actor member. |
| `#[offload]` | `fn` inside an `extern "C"` block | A call parks its task while the function runs on the blocking pool (§3.9.1, §4.7). Takes no arguments. |
| `#[blocking_on(param, interrupt: hook)]` | `fn` inside an `extern "C"` block | Borrows one resource on a separate pool (§3.9.1). The interrupt is optional. |
| `#[export]`, `#[export("name")]` | free `fn` | Exposes the function with its C signature (§3.9.4). |
| `#[repr(C)]` | named record | Uses C field order, alignment and padding (§3.9.2). |

`#[background]` is a property of the actor type, so every instance of the
type is background: one spawned directly, a supervisor child and a member of a
`children` set alike. An argument produces `E_ATTRIBUTE_ARGUMENT`; any other position, a
supervisor declaration included, is a compile-time error.

Testing attribute arguments are positional. `test`, `bench`, `serial` and `real_time`
accept no arguments; `ignore` and `should_panic` accept at most one quoted
string; `timeout` requires one positive duration literal. Named arguments,
extra arguments and other literal shapes produce `E_ATTRIBUTE_ARGUMENT` with
an actionable correction. Test modifiers require `#[test]` or `#[bench]` on the same
free function.

**Substrate attributes** carry compiler-internal identity and are legal only
inside `std/`. A program that names one outside the standard library gets
`E_UNKNOWN_ATTRIBUTE` in the same way an invented name does:
`#[lang_item(...)]`, `#[intrinsic(...)]`, `#[runtime_capability(...)]`, `#[runtime(...)]`.

**Unsupported attributes:**

- `#[noncancellable]` is not supported. Cancellation is scope-structural
  (§4.5); there is no user-visible cancellation token.
- `#[on(upgrade)]` is not supported; Hew does not provide hot code upgrade
  (§9.1.2).

### 12.7 Calls and named arguments

Parameter names within a declaration must be distinct. The parser reports
`E_DUPLICATE_PARAMETER` at a repeated name. A parameter written `_` takes its
argument without naming it and may repeat; `_` is never read as a value, so
an expression that reads it is `E_WILDCARD_VALUE`. A call may name its arguments
with the callee's parameter names. Positional arguments come first, then
named ones in any order.

```hew
fn connect(host: string, port: i64, timeout_ms: i64, retry: bool) -> string {
    f"{host}:{port} timeout={timeout_ms} retry={retry}"
}

fn main() {
    println(connect("db.local", 5432, timeout_ms: 5000, retry: true));
    println(connect(host: "db.local", port: 5432, retry: false, timeout_ms: 250));
    println(connect("db.local", 5432, 5000, true));
}
```

**Binding and evaluation (normative).** Each argument binds to the parameter
it names; a positional argument binds to the parameter at its position. The
arguments are evaluated left to right as written, after the receiver of a
method call, and then passed in parameter order. A variable, or a field of
one, that the call takes by `consume` moves after the other arguments are
evaluated. They can read it wherever they stand, so `keep(t.id, t)`,
`keep(t, t.id)` and `req.respond_text(200, req.path())` are valid. Another
argument that changes or moves a value after reading it, or a closure that
captures it, is refused (`E_OWN_USE_AFTER_MOVE`). A copyable variable that
another argument may change is passed where it is written instead, so the
call receives the value the variable had: `eat(v, v.pop())` passes `v` as it
was before the `pop`. This holds for the receiver of a `consume self` call
through a generic bound or a `dyn` object too, so `d.consume_it(d.label())`
is valid. Actor state, which a call may change without naming it, is passed
where it is written. When a later argument faults, the owners that earlier arguments produced are released. Every
parameter without a default must be supplied exactly once. A parameter with
`= expression` may be omitted; a name alone does not make it optional.

```hew
fn connect(host: string, port: i64 = 5432) -> string {
    f"{host}:{port}"
}
```

Default expressions are checked in their declaration's scope, including its
imports and generic bounds. They cannot refer to value parameters or `self`.
At each call, written arguments evaluate first in source order, followed by
omitted defaults in parameter order. A supplied argument prevents its default
from running. Defaults may allocate, suspend, fail or perform effects under the
ordinary rules for calls; their values have ordinary ownership and cleanup.
Actor receive defaults run in the caller before mailbox submission. Actor
`init` and supervisor header parameters may also declare defaults. Construction
evaluates written keys in source order, then omitted state-field defaults in
field order, then omitted `init` parameters in parameter order, before starting
the actor. Supervisor defaults follow written header arguments in parameter
order. Foreign `extern` declarations reject source defaults.

The trait declaration owns a trait method's defaults. Implementations inherit
them and cannot redeclare them. Concrete, bound and dynamic calls use the same
trait defaults; inherent methods own their independent defaults. Function
values and closures carry no default-argument contract.

| Refusal | Code |
| --- | --- |
| A positional argument after a named one | parse error |
| A name that matches no parameter | `E_NAMED_ARG_UNKNOWN` |
| A parameter supplied twice, by name or by name after position | `E_NAMED_ARG_DUPLICATE` |
| A call that names arguments and leaves required parameters unsupplied | `E_NAMED_ARG_MISSING` |
| A name on a callee whose parameters carry none | `E_NAMED_ARG_UNNAMED_CALLEE` |
| A positional, unknown or repeated argument to `shutdown` | `E_SHUTDOWN_ARG` |

**Callees.** Free and module functions, generic functions, `extern` functions
with named parameters, inherent methods, `var self` methods, trait methods
(through a bound, a `dyn` object or the concrete type) and actor
`receive fn` calls accept names. Closures and function values do not,
because a function type carries no parameter names; nor do tuple-record and
tuple-variant constructors, or builtin methods whose parameters are
positional. `self` is never named. The prelude's `shutdown` takes each of its
parameters by name, and each may be omitted.

**Names are part of the API.** An `impl` of a trait method keeps the trait's
parameter names (`E_IMPL_PARAM_NAME_MISMATCH`), so a named call binds alike
through the trait and on the concrete type. Renaming a parameter is a
breaking change for callers that name it.

---

### 12.8 Compile-time inputs

The compiler-provided invocations `include_str!(path)`, `include_bytes!(path)`,
`stringify!(expression)`, `location!()` and `embed!(path)` are expressions. Their names remain ordinary
identifiers outside invocation syntax. Invocations accept a trailing comma.

`include_str!` and `include_bytes!` take exactly one string literal path and
produce a constant `string` or `bytes` value. The path is relative to the
file containing the invocation. After normalization and symbolic-link
resolution it must stay inside that file's package: the nearest ancestor
containing `hew.toml`, or the file's own directory for a standalone source.
Absolute paths are rejected. Dependencies can include their own package
files. Missing files and invalid UTF-8 in `include_str!` are compile errors;
`include_bytes!` accepts arbitrary bytes.

With `sql/schema.sql` and `assets/icon.png` relative to the source file:

```hew,ignore
const SCHEMA: string = include_str!("sql/schema.sql");
const ICON: bytes = include_bytes!("assets/icon.png");

fn main() {
    println(ICON.len());
    println(stringify!(unknown_value + 1));
}
```

`stringify!` takes one expression and returns its canonical Hew source as a
constant string. It neither resolves nor evaluates that expression. In the
example, `unknown_value` therefore need not be declared.

Included files are compilation inputs. Their contents become part of the
compiled value; subsequent changes to those files do not affect an existing
executable. A published package must contain every package file consumed by
its frontend check.

`location!()` takes no arguments and produces a constant `SourceLocation`
record with `file: string`, `line: i64` and `column: i64`. The file is
package-relative using `/` separators. Line and column are one-based;
columns count Unicode characters. A constant initializer records its own
invocation, rather than the place where the constant is later used.

`embed!` takes one string literal path ending in `.json`, `.yaml`, `.yml` or
`.toml`. It decodes the file against its concrete expected type during
compilation, using the ordinary typed data decoder and `#[serial]` schema.
It may appear in a constant initializer or an expression. Without an
expected type it is an error; embedding does not infer types from data.
The resulting records, variants and collections follow ordinary value and
ownership semantics. Data errors are attributed to the consumed file.
An aggregate constant is materialized as a fresh value at each use; consuming
one materialization does not consume the constant declaration. A reference
to a constant is therefore a value expression, rather than a mutable or
consumable binding place.
Duplicate map keys and set elements are errors. Keys using user-defined
equality require runtime decoding, since compile-time embedding does not
execute user methods. The input obeys the same package confinement and
compilation dependency rules as `include_str!`.

### 12.9 Declarative macros

Macros occupy a separate module namespace. A declaration has the form
`[pub] macro name { (pattern) => expr { expression } ... }`; an `items`
rule instead produces ordinary declarations. `name!(...)` invokes an expression
or item rule; module qualification and named imports apply. The first rule whose
pattern matches the complete input wins. A category or type error never selects
a later rule.

Captures use `$name:ident`, `expr`, `ty`, `pat`, `block` or `literal`.
Fragments are parsed syntax: substituting an expression preserves its precedence.
Other pattern tokens match literally. `$(...),*`, `$(...),+` and `$(...)?`
express non-nested repetition. The optional form has no separator. An expression
capture may be followed only by `,`, `;` or a closing delimiter; a type capture
additionally permits `=`; a pattern capture permits `=>`, `,`, `|`, `if` or a
closing delimiter. These follow sets are checked at definition. A template
repetition must reference repeated captures from one pattern repetition group.

Captured identifiers retain their caller context. Template identifiers carry an
expansion context: introduced bindings are fresh, and free references resolve in
the defining module. Caller-supplied identifiers may deliberately name generated
declarations, fields and parameters. A public macro may reference only public
items. Unbound template names and invalid public references are errors even when
the macro is unused.

Expansion does not evaluate arguments. Each occurrence evaluates where it is
inserted and receives the ordinary ownership and suspension checks. A captured
jump retains its caller target. Template-written `return`, `?`, `break` and
`continue` may target only a function or loop introduced by the template.

Expansion follows module resolution and precedes type checking for every host.
It is bounded to 64 nested invocations and one million generated nodes per
outermost invocation. Macro definitions cannot execute code, inspect types,
read files or access the network. Built-in compile-time input operations retain
their separately specified host capabilities.

The formatter preserves macro bodies and invocation arguments as token trees.
`hew tool expand file.hew [--at LINE:COL]` displays expanded syntax and syntax
context annotations; this display is not guaranteed to recompile. The language
server's `hew/expandMacro` request and browser's `expand_macro` export share that
view. Diagnostics retain caller and definition origins.

#### 12.9.1 Attribute rules

`#[(argument pattern)] $f:fn => items { template }` defines an attribute
rule. `$m:method` requires a receiver; either fragment may add `fails` to require
a fallible function. Invocation uses `#[name(arguments)]`, `#[name]` for empty
arguments, or a module-qualified name. Attribute and `!` rules may coexist;
each invocation form considers only its own rules in declaration order.

An item capture inserts the function without held-aside attributes. Projections
are `.vis`, `.name` (caller context), `.generics`, `.params` (without parentheses),
`.args` (non-receiver forwarding arguments), `.ret` (the complete return and
`fails` clause), `.where`, and `.body`. A `method` capture additionally supports
`.receiver`. Missing optional clauses insert no tokens. Projections apply only
to function captures; member access on expression captures is unchanged.

A projected `.body` forms the body of a function written by the template, or
occurs directly as a statement or tail within it, at most once per function. Its `return`, `?` and `return error`
target that function. Placement inside a closure, loop or nested block is
`E_MACRO_BODY_PLACEMENT`, checked at definition. Exactly one output function
must carry the caller's `.name` (`E_MACRO_NAME_CARRIER`). Attribute rules must
produce `items` (`E_MACRO_BAD_CATEGORY`).

Attribute macros are legal on free functions, impl methods, default trait
methods with bodies and plain actor methods. Receive handlers, lifecycle hooks,
extern functions, bodiless trait signatures and declaration headers are refused
with `E_ATTRIBUTE_MACRO_POSITION`; receive diagnostics recommend `#[intercept]`.

The nearest attribute expands first. Every other attribute is held aside and
reattached to the unique caller-name carrier before continuing outward. Built-in
attribute names, substrate names and built-in macro names are reserved
(`E_MACRO_RESERVED_NAME`). A missing macro or matching attribute rule is
`E_UNKNOWN_ATTRIBUTE` after expansion.

See [Declarative macros](../guides/macros.md) for examples.

### 12.10 Build-time source generation

An ordered `[[generate]]` manifest table names a step, a Hew source or
dev-dependency `run`, optional argument strings, input globs and one exclusively
owned output directory. Paths are package-relative. Overlapping outputs and
input-dependency cycles are errors. A consumer step runs after its producer.

`hew generate` runs stale steps. Build, run, check and test commands prepare
them before reading generated modules. Stamps cover tracked compiler inputs,
lockfiles, data, arguments and compiler version. `--check` regenerates in scratch
space and refuses differing output. Publication requires that check and ships
the generated sources; registry dependencies never execute generators. Local
path dependencies prepare their own steps.

The generate admission profile refuses native packages, user extern declarations
and host capabilities outside generation, including network, process and
environment access. Runtime filesystem checks allow declared input reads and
reads of the generator's package, with writes confined to its output directory.
They resolve symlinks and map output paths to staging. Refused filesystem access
returns `IoError.PermissionDenied`. Clocks return the Unix epoch, randomness is
seeded, and actor work uses the deterministic driver. This is not an OS sandbox.

Output files must be `.hew` source, parse successfully and start with
`// @generated by hew generate (<step>) from <inputs>; do not edit`. The driver
formats them before publication. The formatter preserves marked files. The LSP
analyses them normally and reports their provenance and stale stamps; it runs
generation only for an explicit editor command. Browser and VM compilation
accept supplied generated source without executing generators.

### 12.11 Evaluation order

**Left to right (normative).** Hew evaluates the operands of an expression
left to right as written, each exactly once. Precedence (§12.2) groups
operands; it does not reorder them, so `a() + b() * c()` calls `a`, `b` and
`c` in that order.

- A binary operator evaluates its left operand, then its right.
- `&&` and `||` evaluate the right operand only when the left one does not
  decide the result. `&` and `|` on `bool` always evaluate both.
- `a ?? b` evaluates `b` only when `a` is `None`.
- A call evaluates the callee, or the receiver of a method call, then the
  arguments left to right as written (§12.7): `pick()(note())` calls `pick`
  before `note`. A variable that the call consumes moves last.
- Tuple, array and `Vec` literal elements, record literal fields and the
  parts of an `f"..."` string are evaluated left to right as written, whatever
  order the record type declares its fields in. A record literal's `..base`
  is evaluated before its fields, wherever it is written, so `R { a: f(), ..r }`
  reads `r` before calling `f`. A base that the literal moves out of a
  variable, because a field it supplies has no copy, moves last, as a
  consumed argument does.
- An assignment evaluates the target's index and field expressions, then the
  right-hand side, then stores. A compound assignment reads its target before
  the right-hand side, as its expansion does: `v[i] += x` evaluates `i`, reads
  `v[i]`, evaluates `x` and stores, like `v[i] = v[i] + x` with `i` evaluated
  once. Its operands meet as the expansion's do (§12.1, Numeric conversions), and the result must
  have the target's type.
- `if` evaluates its condition, then exactly one branch; `match` evaluates
  its scrutinee once, before any arm (§12.12).

**Faults stop evaluation (normative).** An operation that traps, such as an
integer overflow, an integer division or remainder by zero or an index out of
bounds, traps after its own operands are evaluated and before anything to its
right. `v[i] = x` evaluates `i` and `x` before the bounds check of its store,
while `v[i] += x` checks the bounds when it reads `v[i]`, before `x`. Effects
that happened before the trap remain; the trap then ends the program as §5.8
describes, unless a supervisor recovers it. Float arithmetic does not trap:
`1.0 / 0.0` is `inf`, `-1.0 / 0.0` is `-inf`, and `0.0 / 0.0` and `x % 0.0`
are `nan`.

```hew
type Pair { first: i64; second: i64; }

fn note(label: string, value: i64) -> i64 {
    println(label);
    value
}

fn main() {
    let sum = note("a", 1) + note("b", 2) * note("c", 3);
    let pair = Pair { second: note("second", 2), first: note("first", 1) };
    var slots = [0, 0];
    slots[note("index", 1)] = note("value", 5);
    let skipped = note("left", 0) > 0 && note("right", 1) > 0;
    println(f"{sum} {pair.first} {slots[1]} {skipped}");
}
// Output:
// a
// b
// c
// second
// first
// index
// value
// left
// 7 1 5 false
```

### 12.12 `match`

**Selection (normative).** `match` evaluates its scrutinee exactly once, then
tests the arms from top to bottom and runs the first arm whose pattern
matches and whose guard, if any, is true. A guard is evaluated only when its
arm's pattern matches, at most once, and a false guard moves on to the next
arm. No later arm is tested once one is selected. Patterns may overlap; where
a literal and a range, or two ranges, both match a value, the earlier arm
takes it. An arm written after an unguarded wildcard or binding arm can never
be selected, and the compiler warns that it is unreachable.

**Discarded values (normative).** When every arm is `_`, a scrutinee that names
a place stays with its owner. A value the match took, such as a temporary, that
a selected `_` arm ignores is released whole, a resource through its `close`.

```hew
fn note(value: i64) -> i64 {
    println("scrutinee");
    value
}

fn check(label: string, result: bool) -> bool {
    println(f"guard {label}");
    result
}

fn main() {
    let text = match note(2) {
        1 => "one",
        2 if check("first", false) => "two, first guard",
        2 if check("second", true) => "two, second guard",
        2 => "two, unguarded",
        _ => "other",
    };
    println(text);
}
// Output:
// scrutinee
// guard first
// guard second
// two, second guard
```

**Patterns.** An arm's pattern is one of:

- `_`, which matches anything and binds nothing, or a name, which matches
  anything and binds it;
- a literal: an integer (including a negative one), float, `bool`, `char`,
  string or duration literal;
- a range of integers or `char`s: `lo..=hi` includes both bounds and
  `lo..hi` stops before `hi`, as in `1..=5`, `-10..0` and `'a'..='z'`. Both
  bounds are integer or character literals of the scrutinee's type, not
  floats, strings, names or constants, and the range must hold at least one
  value: `5..=5` holds one, while `5..=1` and `3..3` are errors. `1..`, `..5`,
  `1...5` and `1..=5..=9` are not patterns, and `...` is no operator in an
  expression either. A range stands wherever a literal
  may;
- an enum variant, `.Variant`, `.Variant(p, ...)` or `.Variant { field: p, ... }`,
  or the same qualified by its type (§3.1), as described below;
- a tuple `(p, ...)` or a record `Type { field: p, ... }`, with the nesting
  limits below;
- an or-pattern `p | q`, which matches when either side does; both sides
  bind the same names;
- a regex literal `re"..."` against a `string`, optionally followed by
  `as name` to bind its match object (§3.10.8).

```hew
fn grade(score: u8) -> string {
    match score {
        90..=100 => "A",
        80..90 => "B",
        0..80 => "C",
        _ => "invalid",
    }
}

fn class(c: char) -> string {
    match c {
        'a'..='z' | 'A'..='Z' => "letter",
        '0'..='9' => "digit",
        _ => "other",
    }
}

fn main() {
    println(grade(95));
    println(grade(80));
    println(grade(200));
    println(class('q'));
    println(class('7'));
    if let 1..=9 = 4 {
        println("one digit");
    }
}
// Output:
// A
// B
// invalid
// letter
// digit
// one digit
```

**Variant and record patterns (normative).** A variant written without a
payload, `.Hop`, matches that variant whatever it carries and binds nothing.
A written payload follows the variant's declaration:

- A tuple variant's `.Hop(p, ...)` lists one subpattern for each value the
  variant carries. On `Hop(i64, i64)`, `.Hop(a, _)` matches, while `.Hop(a)`
  and `.Hop(a, b, c)` are errors.
- A unit variant takes no payload: `.Stay(_)` is an error.
- A struct variant's `.Moved { field: p, ... }` names every declared field or
  ends with `..`, as a record pattern does: on `Moved { to: i64; tint: Tint; }`,
  `.Moved { tint, .. }` matches every `Moved` and binds its `tint`, while
  `.Moved { tint }` is an error. Naming a field the variant does not declare is
  an error. A machine state's pattern names only the fields the state
  declares; state the compiler keeps for `history` is not part of it.
- Braces on a tuple or unit variant, and parentheses on a struct variant, are
  errors.

A record pattern `Type { field: p, ... }` names a record type, the
scrutinee's own. It names every field or ends with `..`: on
`type Point { x: i64; y: i64; }`, `Point { x }` is an error and
`Point { x, .. }` matches. An enum's name written as a record pattern, as in
`Shape { .. }`, is an error; match its variants.

**Exhaustiveness (normative).** Every `match` must cover every value of its
scrutinee's type; a match that does not is a compile error naming a missing
case. `bool` is covered by `true` and `false`, an enum by each of its
variants, `Option` by `.Some(_)` and `.None`, and `Result` by `.Ok(_)` and
`.Err(_)`. Integer, float, `char` and string scrutinees have too many values
to list. A float or string match needs a wildcard or binding arm. An integer
or `char` match is also covered by literals and ranges that together span
every value of the type, as `0..=127` and `128..=255` do for `u8`; when they
leave a gap, the error names it, as in `missing 6..=255`. The values of `char`
are the Unicode scalars, `'\u{0}'..='\u{D7FF}'` and `'\u{E000}'..='\u{10FFFF}'`.
Tuples, records and variant payloads are covered position by position; a
variant written without a payload and a `..` rest cover every value in their
place. An arm with a guard
covers nothing, because its guard may be false. Since every match is
exhaustive, a compiled program never reaches a `match` that no arm takes.

**Current implementation limitation.** Tuple and record patterns nest freely
in `let` and `for` bindings, which admit only patterns that cannot fail. In a
`match` arm, `if let`, `while let` or `let … else` pattern, nesting is limited
as below. A record pattern may name its type bare or qualified by its module,
as in `geo.Point { x, y }`. Each refused form is a compile error at the nested
part; test that part with a guard instead.

- A tuple variant's payload (`.Some(p)`) holds a binding, `_`, a literal, a
  constructor such as `.Some(.Red)`, or a tuple or record destructure such as
  `.Some((n, flag))` or `.Some(Point { x, y })`.
- A struct variant's field (`.Moved { to: p }`) holds the same, whether the
  variant is written `.Moved` or `Move.Moved`: `.Moved { tint: .Red, .. }`
  matches.
- A destructure inside a payload holds only bindings, `_` and further
  destructures: `.Some((n, (a, b)))` matches, while `.Some((1, flag))` and
  `.Some((.Red, n))` are refused. Write `.Some((n, flag)) if n == 1` instead.
- A constructor nested in a payload, as in `.Some(.Some(p))`, holds a binding,
  `_`, a literal or another constructor, but no destructure:
  `.Some(.Some((a, b)))` is refused.
- At the top of a pattern, a tuple element or record field holds a binding,
  `_`, a literal or a constructor, but no tuple or record: `(a, (b, c)) =>` is
  refused. Bind the inner value and destructure it with `let`.
- An or-pattern or a regex literal stands only at the top of a pattern, never
  inside a payload, tuple or field: `.Some(1 | 2)` and `(n, re"^a")` are
  refused. Write `.Some(n) if n == 1 || n == 2` instead.
- Record shorthand `{ x, y }` stands only where a binding cannot fail: in a
  `let` or `for` binding, at the top or nested inside a tuple or record
  destructure there, as in `for { x, y } in points` and
  `let (n, { x, y }) = pair;`. It is refused at the top of a `match` arm,
  `if let`, `while let` or `let … else` pattern and in any nested position
  there. Name the type, as in `Point { x, y } =>` or `.Some(Point { x, y })`.

---

## Appendix A. Implementation status

This specification states the rules of edition 2026. The current compiler and
runtime, as of release 0.15.0, do not yet enforce every one of them. Each row below names a
rule, the section that states it, and what the current toolchain does instead.
A row is removed when the toolchain enforces its rule.

| Rule | Section | Current behaviour |
| --- | --- | --- |
| Packages on different editions depend on each other | [Editions and release alignment](#editions-and-release-alignment) | Only edition 2026 exists, so no build mixes editions yet. |

[1]: https://tutorial.ponylang.io/index.html "Pony Tutorial"
[2]: https://www.erlang.org/docs/17/design_principles/sup_princ "Supervisor Behaviour - Restart Strategy"
[4]: https://protobuf.dev/programming-guides/proto3/ "Language Guide (proto 3) | Protocol Buffers Documentation"
[5]: https://protobuf.dev/best-practices/dos-donts/ "Proto Best Practices"
