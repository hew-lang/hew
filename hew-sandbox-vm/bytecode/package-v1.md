# Sandbox Bytecode package `hew.sandbox.bytecode.v1`

**Status:** the package the browser sandbox VM executes. It is a projection of
verified ownership SIR (`hew_sir::SemModule`, produced by
`hew_compile::Session::lower_hir_module`), not a lowering of the AST.

The compiler decides. The VM executes. The package carries verified SIR
semantics and MIR's physical release order.

## What the VM owes the package

| Fact                        | Carried as                                                                   | The VM's obligation                                                                                                                                                           |
| --------------------------- | ---------------------------------------------------------------------------- | ----------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| Copies, transfers, releases | `copy_value`, `move`, `destroy_value`, `abandon`                             | `copy_value` is a deep clone, `move` an alias transfer that invalidates its source, `destroy_value` a release, `abandon` an explicit release that runs the abandonment action |
| Borrow scopes               | `begin_borrow` / `end_borrow`, `load.borrow`                                 | A borrow aliases its referent; it is not a clone                                                                                                                              |
| Cleanup on the failing path | every call's `unwind` edge, `cleanup.dispatch`, `resume_unwind`              | Follow the edge the package names; never synthesize one                                                                                                                       |
| Checked arithmetic outcomes | `checked.binary` with `normal` and one edge per failure                      | Take the named failure edge; never trap implicitly                                                                                                                            |
| Enum dispatch               | `switch.variant` with one edge per tag plus `otherwise`                      | Dispatch on the tag the package records                                                                                                                                       |
| Runtime behaviour           | `runtime.call` by family identity, `extern.call` by declared symbol identity | Resolve to a shim by identity or reject the package at load; the VM's shim table is the admission authority                                                                   |
| Suspension and resumption   | `suspend` with `resumes`, `cancel` and `unwind` edges                        | Park `(function, block, args)`; the scheduler owns readiness                                                                                                                  |
| Process exit                | `entry.exit`, `ProcessShutdown`, `ProcessExit`                               | Run until work is done, then stop in order and publish the status (see Program end)                                                                                           |

## Source locations

The optional `source_sites` table stores a file name, a one-based line and a
one-based Unicode scalar column for each distinct source point. A function's
`source_site` indexes its declaration. An operation or terminator's
`source_site` indexes its own location, including locations in imported files.
An omitted index means that location is unknown. The VM validates references
before execution. The existing `span` byte offsets still refer to the root
buffer only.

## Admission

Admission is a load-time decision, before any instruction runs, and the VM's
package validator is its only authority. The package declares what it needs:
`runtime_families` names every runtime-call family the instruction stream
reaches, and `externs` names every declared C-ABI symbol. The validator matches
each against the table of shims it implements. A family or symbol it has no
shim for is rejected as a `sandbox.rejected` trace event naming the family or
symbol, and the program does not start. Unknown is rejected, never allowed.

The package carries no verdict of its own. Putting an "allowed" flag in the
package would make the emitter a second admission authority, and the two would
drift; the VM knows what it can execute, so the VM decides.

The validator keys on the family identity and the declared extern symbol the
compiler recorded. It never inspects an instruction stream to guess a
capability, and it never matches a symbol prefix.

## Top-level shape

```jsonc
{
  "schema_version": "hew.sandbox.bytecode.v1",
  "hew_version": "0.15.0-rc2",
  "compiler_version": "hew-wasm-0.15.0-rc2",
  "profile": "sandbox.sandbox-vm-export.v0",

  "entry": { "function": 0, "exit": "unit" },

  "strings": ["hello", ", world"],
  "bytes": [[104, 105]],
  "regex_patterns": ["^a+$"],

  "aggregates": [{ "id": 0, "name": "Point", "fields": ["x", "y"] }],
  "variants": [
    {
      "id": 0,
      "name": "Option",
      "runtime_tags": { "OptionNone": 0, "OptionSome": 1 },
      "cases": [
        { "name": "None", "fields": [] },
        { "name": "Some", "fields": ["0"] },
      ],
    },
  ],

  "runtime_families": [
    {
      "id": 0,
      "family": "Print",
      "detail": { "kind": "Str", "newline": true },
    },
  ],
  "externs": [{ "id": 0, "symbol": "hew_io_read_line" }],

  "functions": [
    /* see below */
  ],
}
```

### `entry`

`function` is the index into `functions` of the process entry SIR selected.
`exit` is `"unit"` when the entry returns nothing and `"status"` when it
returns the integer process status. A `Result` entry never reaches the package:
SIR consumes it in the entry adapter and publishes the integer the body
returns.

A package with no entry (a library compilation) omits `entry`; the VM rejects
it at load rather than choosing a function to run.

### Physical release and coalescing

The ordered `release` lists on aggregate and variant managed types contain
storage indices. Each variant tag has its own list. The VM retains its
position in the recipe through a suspending or faulting child release.
`release_order` supplies the traversal of live sequence elements and of
boundary groups that have no managed type. Older v1 packages use the same
default order from the compiler's generated bindings.

Each newly emitted coalescing key carries its handler, parameter index and
`equality` operation (`integer`, `bool` or `string`). String keys compare
their contents. Legacy keys without an operation compare their primitive
values.

### Literal pools

`strings`, `bytes` and `regex_patterns` are dense arrays. `const.str`,
`const.bytes` and the regex externs index them. SIR interns them per module, so
two equal literals share one index.

### Shapes

`aggregates` are named record shapes; `fields` is the declaration-order field
name list, and a field index in an instruction is an index into it.
`variants` are enum shapes; `cases` is in declaration order, and a case index
is the tag. `fields` on a case names its payload fields (a tuple variant names
them `"0"`, `"1"`, ...).
`runtime_tags` publishes the SIR-selected numeric tag for every closed role
that the runtime may construct in that exact shape. The VM uses these tags
directly; display names are never lookup keys.

Tuples are structural and carry no shape entry: `tuple.make` records its arity
and `tuple.get` its index.

### `runtime_families`

One entry per distinct `hew_types::RuntimeCallFamily` a `runtime.call` in this
package names. `family` is the variant name; `detail` carries the variant's
payload as JSON when it has one (`Print` carries `kind` and `newline`;
`Vector` carries its operation). A `runtime.call` instruction names the entry
by `id`, never by the spelling of `family`. The table is the manifest the VM's
validator reads at load; it carries no verdict.

### `suspend_kinds`

Every suspension or structural poll kind the instruction stream reaches.
The VM checks this list and each required host registration at load time.

`Offload` retains the suspension's cancellation and unwind edges. Its
`detail.endpoint` indexes `externs`. An input with decision `borrow_mut`
identifies a `#[blocking_on]` call. The browser VM accepts a registered
synchronous shim and refuses the `blocking-on` capability before execution
for other endpoints. The VM uses the checked `result_shape`
and `error_shape` tags to return `Ok(value)` or `Err(OffloadError.TimedOut)`.
`detail.observes_deadline` excludes infallible file predicates. Standard I/O
and file operations start with the earliest request, scope or per-call expiry
on the virtual clock. A borrowed operation drains before its owner resumes.

`Safepoint` carries the SIR scheduling budget in `detail.budget`. It has no
inputs, a unit result, one resume edge, a cancellation cleanup edge and no
operation-failure edge. Invocations share their caller's budget; new tasks
start a fresh budget. A spent budget advances virtual time by one replay tick
and yields only when another frame is ready. Deferred regions suppress polls
through their call chain.

### `value_capabilities`

The checker's selection for each `(type, capability)` pair the module demands.
An entry with a `callable` is a user implementation; without one it is the
derived structural operation. `value.call` names an entry by its `id`.

### `closures` and `vtables`

`closures` names each concrete environment with an `id`, its captured `fields`
count, and an `entries` array. Each entry names a `body` function and a
`specialization`: `null` for an ordinary closure or a package-local integer
for a generic invocation. All entries share the same environment. Specializing
a callable selects an entry without copying that environment.
`vtables` names each demanded trait-object table. `dyn.call` selects a slot by
the checker's index, which SIR never recomputes, so a slot is found by its
`slot` field and not by its position. Each slot carries the `receiver` decision
the concrete type was erased under, and `dyn.call` passes the wrapped value to
the callee's `self` parameter under it.

### `externs`

One entry per C-ABI symbol an `extern.call` or `Offload` names, with the declared
signature's per-operand ownership already applied to the instruction's
`boundary` args. `symbol` is the declared identity from the `extern`
declaration, not a name the emitter invented. `native_capability`, present
only for a runtime endpoint the capability manifest marks native-only, is that
row's label; a refusal names it, and admission still keys on `symbol`.

An opaque constructor returning an owned value carries `result_resource`.
A numeric index selects the resource's close method. Explicit `null` marks
a raw affine handle with no automatic close. Only a bit-copyable handle
omits the field.

## Functions

```jsonc
{
  "id": 0,
  "name": "main",
  "params": [{ "value": 0, "own": "owned" }],
  "entry": 0,
  "places": [{ "id": 0 }],
  "blocks": [
    {
      "id": 0,
      "params": [],
      "ops": [{ "op": "const.str", "dst": 1, "str": 0, "span": null }],
      "term": {
        "op": "runtime.call",
        "family": 0,
        "args": [{ "value": 1, "decision": "borrow" }],
        "result": null,
        "normal": { "to": 1, "args": [] },
        "unwind": null,
        "span": null,
      },
    },
  ],
}
```

Bodies are SSA with block arguments, exactly as SIR carries them. A value is
defined once, by an op's `dst`, by a block parameter or by a call result on its
normal edge.

`own` on a parameter or block argument is the §1.2 ownership obligation SIR
proved: `"owned"` (exactly one consuming use per path), `"guaranteed"` (a loan
that must not outlive its borrow scope) or `"none"`.

`places` are the semantic storage locations this body addresses. Each carries
its `origin`, which says where its storage comes from:

| `origin`      | Storage                                                                 | Fields                                                                                                           |
| ------------- | ----------------------------------------------------------------------- | ---------------------------------------------------------------------------------------------------------------- |
| `local`       | A cell of its own, created by `alloc_place` and ended by `end_lifetime` | -                                                                                                                |
| `aggregate`   | One field of its base, in place                                         | `base` (`{"place": id}` or `{"value": id}`), `shape` (a `variants`-style record id, absent for a tuple), `field` |
| `capture`     | One field of this closure body's receiver                               | `environment`, `field`                                                                                           |
| `runtime`     | Storage the runtime owns                                                | -                                                                                                                |
| `actor_state` | One seat of the actor's state, held by the enclosing turn               | `environment` (the state value id), `field`, `initialized`                                                       |

Only a `local` place is allocated. Every other origin resolves through
something the body already holds, so a load or store of it reaches that storage
directly and no `alloc_place` names it. A nested field read chains: a place
whose base is another `aggregate` place resolves through it to the root.

A place has no layout; the VM holds one slot per `local` place per activation
and reaches the rest through their bases.

### Operands

An ordinary operand is a value id. **An operand carries no mode**: what a use
does to its value is the op it feeds (SIR §1.3). `copy_value`, `move`,
`begin_borrow`, `load.*` and `store.*` are operations, not annotations on a
read.

A value crossing a call or suspension boundary is a `boundary operand` and does
carry the decision the boundary owns:

| `decision`   | The VM does                                    |
| ------------ | ---------------------------------------------- |
| `borrow`     | Pass an alias; the caller keeps the obligation |
| `borrow_mut` | Pass an alias the callee may write through     |
| `copy`       | Pass a deep clone                              |
| `move`       | Pass the value and invalidate the source       |
| `snapshot`   | Pass a deep clone taken at the boundary        |

### Edges

An edge is `{ "to": <block id>, "args": [<value id>, ...] }`. Its argument
count and ownership kinds match the target block's parameters exactly; SIR
verification proved that, and the VM binds them positionally without checking.

A call's `result` is defined on its `normal` edge, like a block parameter.

## Determinism

The package is a deterministic function of the verified SIR module: every table
is in SIR's own module-local id order, and no table is keyed by a name the
emitter chose. Regenerating a package from the same source and compiler
produces a byte-identical file.

## Pointer width

SIR is pointer-width neutral, so nothing in this package depends on a target
pointer size. `isize` and `usize` are 64-bit in the VM, matching native
execution, and the divergences document records that as a promise, not an
accident.

### Resumable actor frames

The `actors` table projects SIR state seats, lifecycle callables, receive
members and mailbox policy. `supervisors` projects declared children and their
spawn callables; a child role resolves its current incarnation on every use.
The optional `startup_order` lists child declaration indices in the compiler's
construction order. Each child's optional `dependencies` lists its prerequisite
declarations; the loader checks that the supplied order places them first.
Restart groups restrict this order to their existing members, and supervisor
shutdown stops children serially in reverse startup order. A supervisor
record also carries its optional type `name` for role reports.

A child with `is_set` contributes one count and maximum pair after the stop
bounds, in declaration order. The absence of `spawn` marks a set with no
initial template. A `supervisor_children` value identifies a supervisor and
declaration. Its length reads the current membership. A `supervisor_start`
names a constructor taking that supervisor and the supplied keys. The VM
reserves capacity before invoking it, publishes the member only on success,
and keeps the keys of restartable members for that constructor. During
initial construction, `supervisor_replay` saves each restartable member's
evaluated template keys and its constructor for later restarts. A refusal
returns the keys and constructor together for `retry_start`. A member crash
selects that member alone. A sibling's group restart first selects the
affected declarations, then expands their current members.

A current child constructor takes the owning supervisor role followed by the
borrowed configuration parameters. Earlier v1 packages have config-only
constructors and omit startup/dependency fields. They retain declaration-order
construction. The VM distinguishes the two callable ABIs by their actual
parameter counts against the supplied config; any other arity is invalid.
A pending constructor remains owned by its supervisor until it completes or
cancellation drains it, before child/configuration cleanup proceeds.

An `actor_state` place reaches the `environment` value's field. A parked turn
retains that state receiver and its activation stack; a reply queues its resume
edge without recursively invoking another actor. The deterministic scheduler
records each resume as `actor.scheduler-step`, including root resumes.

Operations carry their result's `own` fact. A boundary transfer of an SSA value
with `own: "none"` does not invalidate it: SIR permits subsequent uses of that
trivial value. Owned transfers still invalidate their source.

Actor calls and suspensions carry `result_shape` and `error_shape` for the
checked completion envelope. Runtime-produced `Ok`, `Err`, `Trapped` and `Dead`
values use those descriptors' declaration-order tags. A call with a reject
policy also carries the request shapes from its checked completion type.
A selected call can be refused at `call_start`, before any `call_take`,
so it must be able to return its owned request immediately.

### Program end

Returning from the entry ends the root task, not the program. The VM runs
until no work remains, on the virtual clock and with no limit of its own.
Work is a handler turn that is queued, running or suspended, an actor
stop or restart in progress, a pending one-shot timer, an armed restart
backoff, or the entry still running. An idle actor and a periodic handler
between ticks are not work; periodic handlers keep ticking while other work
remains.

Work that remains with nothing ready, no timer of any kind armed, a shutdown
deadline included, and no host operation in flight is a stall. The VM writes
the stall report once and cancels what is stuck: the entry unwinds, and each
stuck turn is cancelled and its actor's queue discarded. The stop order then
runs with every hook, and the run fails. A stop hook that nothing can wake is
a stall of the stop order: it is reported, and the stuck actors are terminated.

`ProcessShutdown` is a request that returns at once. Its operands are the
labelled arguments the call wrote, in `within`, `code` order, as its `detail`
records. The first request closes admission:

- root calls are refused with `LocalShutdown` or `NodeNotRunning`, and a root
  stream call faults. Main may spawn an actor and give it its first handler turn;
- periodic handlers and one-shot timers that are not yet due are cancelled;
- `NativeIo(WaitForShutdown)` resumes every observer. Later observations
  return immediately. A turn parked solely on this operation permits Close
  once the entry has returned and other accepted work has finished.

Accepted work continues through Close. Pipes and streams keep reading and
writing until their producer or consumer closes. Supervisors honour armed
restart backoffs and recover crashes within their budgets. A `within`
deadline is checked between scheduler steps: at its instant, due timers fire
and the cut then comes before any ready frame. With work remaining, the VM
writes the cut report, cancels the entry at its next suspension or safepoint,
then terminates each actor with work and abandons each restart, and the run
fails. With none, the deadline changes nothing. `ProcessExit` ends the run at
once, without the stop order or any hook.

The stop order is unsupervised actors in reverse spawn order, awaited
together, then each top-level supervisor in reverse spawn order, repeated
while stop hooks spawn. A child without a `stop:` clause has no limit on its
stop or crash hook. The exit status is the entry's non-zero status, else the
first non-zero requested code, else 1 when a fault went unrecovered or work
was cut or stalled, else 0. It is the low byte of that code, or 1 when a
non-zero code has a low byte of zero.

Reports carry the native runtime's text. An actor's activity is `runnable`
when its turn is ready, `suspended` when it waits, and `running on the main
thread` for the turn an exhausted step budget interrupts, which writes the
held-open report. The entry is `running` when it is ready and `suspended` when
it waits. A crashed child whose restart backoff is armed, or whose restart is
under way, counts as an actor and prints its role path.

### Checked arithmetic

A signed `Divide` or `Modulo` `checked.binary` names a `signed_min_div_neg_one`
edge for the signed minimum divided by -1. Packages emitted before that trap
kind joined the v1 vocabulary carry only `divide_by_zero` and
`integer_overflow` edges; for those the VM takes the `integer_overflow` edge,
so they keep reporting `IntegerOverflow` as their compiler did.

### Selected value operations and resources

`runtime.call.callbacks` lists the selected value-capability plan IDs demanded
by the canonical runtime family. A map or set operation uses its checked
`Hash` and `Eq` plans; vector membership uses its checked `Eq` plan.
`value_capabilities.components` and `variants` project the selected plans for
derived fields and enum payloads. User implementations execute in ordinary
resumable frames, including during table growth.

`result_member_shapes` carries variant descriptors for tuple result members,
so operations such as map removal construct their checked `Option` result.
`variant_result_shapes` projects the verified runtime variant contract's error
record and optional error length descriptors. UTF-8 decode uses those exact
shapes to return either text or the first invalid byte position and length.

The `resources` table projects SIR release obligations. An authored record
close carries its callable and exact `aggregates` shape index; the VM compares
that index with the record value's shape, never its display name. Built-in
resource kinds use their VM lifecycle protocol.
Close can run while a frame is suspended in cleanup, and its failure follows
the original SIR fault edge after the remaining owners drain.

## Instruction contract generation

The concrete Rust package types in hew-wasm/src/sandbox/package.rs and
instruction types in hew-wasm/src/sandbox/bytecode.rs own the wire representation.
Make sandbox-bytecode generates the TypeScript discriminated unions, opcode
admission identities, the complete JSON Schema and standalone loader
validators. Codec shapes derive from hew-codec/src/property.rs while retaining
their JSON-string wire representation. Make sandbox-bytecode-check verifies freshness and runs in lint and
baseline checks. There is no separate handwritten envelope schema.

The SIR projection and VM dispatches are exhaustive over their typed inputs.
External packages are copied, structurally validated, and checked for table,
callable, value, shape and control-flow references before capability admission
and execution. Table IDs follow their module-local array indexes; edge argument
counts match block parameters. Embedded codec graphs are checked at this same
boundary. These checks establish representation and reference validity, not
source typing, dominance or ownership of arbitrary imported bytecode. The
compiler's ownership and cleanup proofs remain in SIR. Runtime-family and suspension-detail registration
are separate contracts. Existing v1 optional fields, including the distinction
between omitted and null fields, remain compatible.
