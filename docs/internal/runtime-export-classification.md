# Runtime export classification

This file defines the runtime export classification used by native linking,
source `extern "rt"` admission, generated-code hosts, and C ABI surface generation.
Source-declarable exports form the stable API; every other runtime export is
classified as non-declarable and remains available only to compiler-generated
code or AOT runtime support.

## Source of truth

Runtime methods marked `#[runtime(...)]` in the stdlib own their operation,
export classification and FFI ownership contracts. The compiler derives these
facts during its build; `make cabi-surface` writes the same projection to
`scripts/generated-runtime-declarations.toml` for the Python tooling. Remaining
exports and contracts are owned by `scripts/runtime-export-classification.toml`.
The two sources must not duplicate a symbol.

The combined classification feeds these consumers:

- the stable runtime-symbol set consumed by `hew-mir::runtime_symbols` and
  codegen-rs runtime lowering
- the C ABI surface generator (`make cabi-surface`) and the FFI ownership
  contract projection

## Two-tier model

### `stable`

Handle-oriented, user-visible runtime operations that `extern "rt"` declarations
in Hew source code may name. Generated-code hosts expose these symbols. The type-checker
enforces this boundary: a symbol named in an `extern "rt"` block must occur in
`stable` or `stable-stdlib`.

### `non-declarable` and `non-declarable-stdlib`

The suffix identifies exports implemented in `hew-std`; both tiers have the
same restriction on source declarations.

Every runtime export that user source cannot name through `extern "rt"`. This
tier combines compiler-emitted protocol functions such as safepoints,
task-scope wiring, actor-state locking, execution-context access, and scheduler
bootstrap with lifecycle, session, shutdown, reset, drain, and runtime-control
functions. The checker rejects all of them in user declarations.

Hosts that execute compiler-generated modules expose the runtime symbols
they link; AOT-only lifecycle and process-global functions remain outside the
generated-module symbol map. The shared tier name records the one property relevant to source
admission: user code cannot declare these exports.

## Classification decision flowchart

```
Is this a source-declarable runtime operation?
  Yes → stable (or stable-stdlib for a stdlib export)
  No  → non-declarable
```

## The system lane is not user-declarable

The system message queue is the privileged half of the sys/user channel split:
nodes dequeued with `Origin::Sys` are routed to the actor's `sys_dispatch`
entry point, which reclaims children, restarts them, and delivers `Exit` /
`Down`. The split makes provenance STRUCTURAL inside the queue — a user-queue
node can never be dispatched as a system message — but the queue is not the
only ingress. This classification table is the other one: a symbol in `stable`
can be named by an `extern "rt"` declaration and called directly from a Hew
program, so a privileged operation classified `stable` re-opens by symbol
exactly what the queue split closed by type.

The rule is therefore a first-class part of the provenance boundary and takes
precedence over the rest of the flowchart:

> No `stable` symbol may produce, install, mutate, observe, or destroy
> system-lane state.

OBSERVATION and DESTRUCTION are ingress in the same sense as production: a
caller that can distinguish an empty mailbox from one holding a queued `Exit`
has read privileged state, and a caller that can free a mailbox has silently
discarded every pending lifecycle signal before the scheduler dispatched it. A
general receive that happens to pop the system queue first is a drain even
though its name says nothing about the lane.

The simplest way to meet the rule is not to export the operation at all. The
mailbox family, the raw actor destructor, the crash trap, the scheduler and
runtime teardown entry points and the stable-pid forwarders are ordinary Rust
functions inside the runtime, with no C symbol: the compiler never emits calls
to them, so there is nothing for a declaration to name. The same applies to
any helper that only the runtime's own tests used to reach.

Two exported symbols reach the lane by design and are listed as audited
exceptions in `SYSTEM_LANE_ALLOWLIST`. `hew_actor_spawn` allocates a mailbox,
but the actor it returns is runtime-tracked (the live-actor registry, the
scheduler and the supervision tree all hold it), so the mailbox is never
stranded. `hew_supervisor_stop` frees its children, but it does so through the
supervisor's own ownership of them, after it has stopped them.

Validating that a caller picked one of the seven `HewSysMsg` kinds checks the
VALUE, not the ORIGIN, and is not a substitute. The legitimate producers are
runtime paths whose event is authenticated by a transition they perform
themselves (the crash path CAS-transitions the child terminal before notifying
its supervisor), not entry points that accept a composed event.

Capability-scoped requests are NOT ingress: stopping an actor latches a stop
flag on an actor the caller already holds, and `link` / `monitor` install a
watcher whose `Exit` / `Down` is minted later by the runtime from a real death.
That is the general case, but not the whole of it. When the peer is ALREADY
terminal, installation has no later death to wait for, so it synthesizes the
signal the contract owes immediately — and the destination is the runtime
ABI's first argument. The raw 2-arg `hew_actor_link` / `hew_actor_monitor` are
therefore `non-declarable`, not `stable`: the user surface is 1-arg, and the
compiler's runtime-call lowering (`compiler/hew-types/src/runtime_call/family_row.rs`,
`ActorLink` / `ActorMonitor`) synthesizes the calling actor handle as arg0 so
a program can only cause its own actor to receive a signal it requested.

The test is whether the caller can put the system channel into a state the runtime
did not derive from an authenticated event, read it, or destroy it.

### The property is transitive

A symbol does not have to touch the lane itself to breach the invariant; it
only has to *call* something that does. `hew_supervisor_stop` names no lane
state in its body, yet it reaches the actor destructor and, below it, the
mailbox release that destroys the lane. A symbol is therefore disqualified from `stable` if it, or
**anything it can reach**, produces, installs, mutates, observes, or destroys
system-lane state. `make architecture-contracts`
(`scripts/check-architecture-contracts.py --only system-lane-provenance`)
enforces this transitive boundary across `runtime/hew-runtime/src/` on every lint run.

## Host requirements

A compliant host exposes the stable symbols required by its generated module.
The non-declarable tier is never a source declaration surface; AOT-only symbols
remain outside a generated-module symbol map.
