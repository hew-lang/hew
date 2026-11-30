# Runtime ownership and concurrent protocols

These validators check production Rust: Kani harnesses over the runtime's
own files, and Loom models that run them concurrently. Run
`make prove-runtime-protocols`; it runs every selected check, then names each
one that failed, with logs and concrete counterexamples. They supplement the
readiness-gate and request-deadline proofs.

The target uses Kani 0.68.0, Rust with the `wasm32-wasip1` target, Python 3,
Node.js, and Loom 0.7.2. The nightly workflow runs `make prove-runtime`. Every
PR compiles each host feature in `make lint-rust`, with its Kani harnesses
type-checked against a stub of Kani's interface, so a hosted item that moves, is
renamed or changes signature fails before merge. That check runs no proof and
needs no proof tools. No verification code runs in Hew.

## Core contracts

Kani compiles the production files directly, including private timer-wheel
state through a proof-only child module. Semaphore conservation is checked
with Loom. Supervisor, read-slot, and managed-budget contracts combine Kani
and Loom. A feature with no verified harness, an unreached cover property,
an unsupported reachable operation, a timeout and a solver failure each fail
the target.

| Contract                                 | Checked property                                                                                                                                                                                       | Quantification and bounds                                                                                                                                                                                                                                                                      |
| ---------------------------------------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------ | ---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| Retained wakers                          | Each owner holds one retained reference; clone/wake/drop cannot access a logically released target                                                                                                     | Every four-operation sequence over two owned slots, including creator release; an independent callback monitor supplies the reference-count contract                                                                                                                                           |
| Cancellation publication                 | Zero normalizes to a nonzero reason; the first published reason survives; only one requester gains publication authority                                                                               | Every signed 32-bit token state, every existing signed 32-bit reason, two arbitrary signed 32-bit requests                                                                                                                                                                                     |
| Await settlement                         | A pending await selects one terminal outcome and its cleanup/wake policy; later requests preserve it                                                                                                   | Every signed 32-bit await state, every signed 32-bit cancellation input, completion choice, and wake flag                                                                                                                                                                                      |
| Timer registration and payload ownership | Registration preserves deadlines and bucket placement; consumes unique generations until exhaustion; removal respects generation and sibling links; removal and collection cannot both claim a payload | Production registration: two operations from an empty wheel, arbitrary 64-bit generation/cursor/clock/deadline/duration and absolute/relative choice. List removal: three nodes, every removal position and wrong generation. Handoff: one node, every 64-bit deadline/tick/nonzero generation |

| Contract                       | Checked property                                                                                                                                                                                                                                                                                       | Quantification and bounds                                                                                                                                                                                                                                                                                          |
| ------------------------------ | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------ | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------ |
| Semaphore permits              | Release, timeout, abandonment, and take conserve permits; abandoning a reserved permit hands it to a successor; operations retain backing after the original handle is freed; teardown detaches deadlines and releases wakers                                                                          | Two queued operations, one release, one optional timer, three workers, two preemptions; take/abandon and timed/untimed cases. Completed results are taken only after observing a terminal status                                                                                                                   |
| Read-slot lifecycle            | A retained registration survives creator teardown; terminal status cannot be replaced; competing producers and cancellation have one wake authority, including through the real shared await registration                                                                                              | Kani: both cancellation/deposit orders, every signed 32-bit cancellation reason and deposited status, two references. Loom: two depositors and cancellation, two preemptions; both standalone and shared-await attachment                                                                                          |
| Supervisor reclamation gate    | Closure refuses new pins; live pins prevent a drained result; close and destructor admission have one winner; teardown handoff rollback does not reopen access                                                                                                                                         | Kani: every native-word admission state and every nonzero pin release count, including closure and final-pin notification. Loom: two pin workers and two closers, two preemptions, exact-once claim and rollback. Uses the production gate that `SupervisorControl` delegates to                                   |
| Managed-heap transactions      | Aliases charge once per account; refused admission leaves the account unchanged; acquisition and allocation/growth guard drops refund abandoned work; outstanding reservations count against quota                                                                                                     | Kani: every 64-bit live/reserved/request/optional limit. Loom: two concurrent alias acquisitions at sizes/limits (0,0), (8,8), (9,8), (MAX,MAX), (MAX,MAX−1); concurrent reservation/growth rollback at an 8-byte live / 16-byte capped account, two preemptions                                                   |
| Root/host frame ownership      | Readiness authorizes resume; completed owners are destroyed and cleared before result observation; later polls access no retired frame; invalid boundary states reject                                                                                                                                 | Every public outcome, frame-presence/completion/readiness combination and signed 32-bit result; two consecutive polls with real modeled allocation/deallocation. Generated frame operations supply explicit boundary contracts                                                                                     |
| General heap realloc ownership | Allocation and reallocation ask the allocator for exactly each valid layout and refuse the rest; realloc preserves the prefix and transfers the exact owner; invalid growth leaves the old owner intact; shrink-to-empty frees; grow-from-null allocates; free/realloc use the original size/alignment | Kani: every native-word size/alignment a C ABI allocation or reallocation is given; actual C ABI lifecycle with an eight-byte original block, every new size 0–16 and MAX, at alignments 1, 2, 4, and 8. An allocator monitor forces relocation, checks exact layout pairing, preserves bytes, and records release |

The production kernels are `waker_target.rs`, `cancel_state.rs`,
`await_state.rs` and `timer_entry.rs`. The full production `timer_wheel.rs`
also participates directly. The managed ledger moved intact from `owned_value_budget.rs` to
`owned_value_budget/account.rs`; actor/context adapters retain the original
public API. `SupervisorControl` uses `lifetime/pin_state.rs` for the original
admission/closure atomics. Read slots use the original `BytesTriple` type,
shared through `bytes_value.rs`. These are not
parallel implementations maintained for the verifier.

The module extractions introduce no extra runtime locks, atomics, or
allocations.

## Root and host frame ownership

The shared root driver is the code that decides when a process root or
asynchronous host may resume and retire its coroutine. Kani compiles the
production [`poll_root`](../../hew-runtime/src/coro_root/poll.rs), moved intact
into a module used by both callers.

| Boundary state                                                                                           | Required behavior                                                             |
| -------------------------------------------------------------------------------------------------------- | ----------------------------------------------------------------------------- |
| Pending, live suspended frame, no readiness                                                              | Keep the frame; return pending                                                |
| Pending, live suspended frame, readiness consumed                                                        | Resume once, then keep the frame or finish according to the published outcome |
| Complete/fault/cancelled, complete frame                                                                 | Destroy once, clear the handle, then read the private result                  |
| Complete/fault/cancelled, null handle                                                                    | Return the result without any frame operation                                 |
| Pending with no frame or an already complete frame; yielded root; terminal outcome with unfinished frame | Abort before an unsafe resume or destruction                                  |

The harness chooses each public outcome, readiness/completion bit and frame
presence independently. Resume may publish any of the five public outcomes and
any signed 32-bit private result. Two consecutive polls use the same concrete
allocation: destruction actually deallocates it in Kani's memory model.
Cover properties establish that waiting, resuming, completion, rejection,
and polling after real destruction are reachable; an unreachable cover fails
the runner. Implementation mutations test the guards, abort policy, result
routing, release, clearing and post-release access.

Abort is a checked terminal outcome. Its host stub first asserts that the
independent state table requires rejection, then terminates that model path.
Returning from a rejected case also fails. This checks both missing and
spurious aborts. A pending publication with a completed prefix immediately
after resume returns pending; a subsequent poll rejects it before another
resume. Immediate diagnosis of that producer defect is not claimed.

The boundary assumes an exclusively owned live handle on entry, stable state
reads between synchronous callbacks, storage retained across resume, and a
state object that outlives frame destruction. Modeled frame operations enforce
their documented contracts. The actual LLVM entry dispatch, adapter's returned
handle, generated cleanup bodies, host readiness acquisition, and simultaneous
polling are outside this proof. The separate LLVM handle-return obligation
therefore remains open. No runtime instrumentation is added.

## Concurrent models

The four new lifecycle models above supplement these three compositions.
Loom executes the actual cancellation-tree, observer, await, sleep, readiness
gate, and **complete production timer wheel**, including its bucket delegation,
locks and callback pipeline. `runtime_sync` selects standard types in Hew and
Loom mutex/publication atomics in the host. Standard `Arc`, `Weak`, and
`SmallVec` are used directly and their library contracts remain trusted.

| Composition                                 | Checked outcomes                                                                                                                                                                                   | Exploration bound                                                                                                                                         |
| ------------------------------------------- | -------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- | --------------------------------------------------------------------------------------------------------------------------------------------------------- |
| Hierarchical cancellation delivery          | Racing subscription/requesters cannot lose cancellation; detach releases its target; observers retain the parent chain after creator release; notification during a poll survives for another poll | Two tokens, three workers, two preemptions; attached and early-detached prefixes                                                                          |
| Completion/cancellation/timeout arbitration | One terminal authority for cleanup/wake; cleanup sees published status; reentrant completion loses; settled awaits detach timers, including cancellation without wake                              | One registration/token/timer, three workers, two preemptions; pending, precompleted, cancelled-without-wake prefixes                                      |
| Deadline sleep teardown                     | Inherited deadline rounds to a future tick; drop racing firing releases the target once; drop after collection cannot notify cancelled work                                                        | One sleep, two workers, no preemption bound; an additional two-entry batch forces collection before drop before callback; inherited deadline 1,000,001 ns |

There is no permutation/time sampling cutoff or checkpoint resumption. These
checks are exhaustive within the stated scenarios and bounds. The timer's
calendar and cascade behavior at arbitrary times, arbitrary thread counts,
scheduler fairness and real-time delivery are not proved.

## Worker wake handshake

Loom runs the production `scheduler_wake.rs`, the handshake the scheduler makes
after it publishes to a deque, the global queue or the task queue, and as a
worker parks or stops spinning. A first wake's LIFO-slot store reaches peers
through the slot watcher instead, which these models do not cover. The host
supplies a one-item queue and a parker that clears its flag under its mutex.
The item is published as `crossbeam_deque::Worker::push` publishes it, a
release fence and a relaxed store, and probed with one acquire load: the
weakest pair the scheduler uses, so the handshake's fences alone must exclude a
lost wake.

| Model          | Checked outcome                                                                                                                                             | Exploration bound                              |
| -------------- | ----------------------------------------------------------------------------------------------------------------------------------------------------------- | ---------------------------------------------- |
| `park`         | A worker that parks while an item is published sees it in its final probe or is woken for it                                                                | One worker, one publisher, no preemption bound |
| `spin`         | The same after one spin round and the search that follows it                                                                                                | One worker, one publisher, no preemption bound |
| `refused_spin` | The same after the spinning set refused the worker                                                                                                          | One worker, one publisher, no preemption bound |
| `pass_on`      | A spinner leaving the set with its own work passes on a wake for an item whose publisher skipped the wake for it, so the item does not wait behind its turn | Two workers, one publisher, four preemptions   |

Run them with `python3 proofs/runtime_protocols/run.py worker_wake`. The
mutation runner removes each of the three fences in turn, and leaves a refused
spinner counted, and requires a named `worker wake:` counterexample for each.
The host stands in for the scheduler's own calls: that every publication and
every park goes through the handshake, and that its final probe looks at every
queue, is not checked here.

## Content channels

Loom runs the production `channel_core.rs` over byte envelopes that own a
resource. Typed Pipe transfer is a protocol of its own, which the host refuses
to enter; so are a producer's actor-stream cancellation, a send abandoned at
shutdown and a suspending release. No model bounds preemption.

| Model                                                                       | Checked outcome                                                                                                                 | Quantification and bounds                                                                                                   |
| --------------------------------------------------------------------------- | ------------------------------------------------------------------------------------------------------------------------------- | --------------------------------------------------------------------------------------------------------------------------- |
| `order`                                                                     | A channel of two accepts two messages, refuses a third and delivers the two in order                                            | Each of four ways to send (poll, try, read-slot wait, blocking) with each of three ways to receive (poll, pop, blocking)    |
| `order_race`                                                                | A receiver beside a sender of two messages receives them in order                                                               | The same pairs; one sender, one receiver                                                                                    |
| `two_senders`                                                               | Two senders at a channel with room for one message: it accepts one                                                              | Each way to send but the blocking one                                                                                       |
| `blocked_sender`                                                            | A blocking sender at a full channel waits until a receiver makes room                                                           | Each way to receive                                                                                                         |
| `promotion`, `promotion_race`                                               | Two senders parked on read slots at a full channel are promoted in arrival order, one for each message received, and woken once | Each way to receive; one thread, then a receiver beside both senders                                                        |
| `delivery`                                                                  | A message sent as a receiver begins to wait reaches it                                                                          | Each way to send with each of five ways to wait (poll, readiness observer, read slot, blocking receive, blocking readiness) |
| `closed_reader`, `closed_writer`                                            | The last sink's close, and the stream's, notify whoever waits at the other end, and nothing is delivered after the stream's     | Each way to wait for a message; each way to wait for room (poll, observer, read slot, blocking)                             |
| The eight models of one message at a time, [`channels.rs`](src/channels.rs) | Handoff, backpressure, close, fault, detach, observation, the last sink and a reentrant wake keep one owner for each message    | Capacity one, two threads                                                                                                   |

The mutation runner requires a counterexample for each site that queues, takes
or promotes a message, with its order reversed, for each send's capacity check,
and for a send or a close that leaves one kind of waiter waiting. Run the
models with `python3 proofs/runtime_protocols/run.py channel`.

## Actor wait slot

The host runs two sets of Loom models against the production slot: the slot's
own, [`actor_native_wait_graph_loom.rs`](../../hew-runtime/src/actor_native_wait_graph_loom.rs),
which the runtime's test suite also runs, and what a walk reads,
[`wait_slot.rs`](src/wait_slot.rs). The host supplies only the actor identity
value the slot records. The models assume that only the actor's own turn
registers, arms, confirms and ends its waits, so those never race each other;
walks and wakes run on other threads.

| Model                                                                                             | Checked outcome                                                                                             |
| ------------------------------------------------------------------------------------------------- | ----------------------------------------------------------------------------------------------------------- |
| `loom_concurrent_cycle_is_seen_by_one_member`                                                     | Two actors closing a cycle at once: at least one sees the other pending                                     |
| `loom_wake_never_leaves_a_satisfied_wait_pending`                                                 | A wake that satisfies the predicate never leaves its wait pending                                           |
| `loom_snapshot_never_reads_a_torn_registration`                                                   | A walk reading a slot while its owner registers again sees one registration's first target or none          |
| `loom_re_pend_after_a_read_is_not_pending_throughout`                                             | A wake and re-pend between a read and its claim refute the read                                             |
| `loom_claim_and_wake_have_one_winner`                                                             | A cycle claim and a wake on one pending wait: exactly one wins                                              |
| `loom_*_replacing_*_is_read_whole`: ask to select, select to ask, and to and from an escaping one | A walk sees every target and the blocking rule of one registration, or none                                 |
| `loom_unconfirmed_registration_is_never_read_as_pending`                                          | A registration that replaces a pending one is not pending until it is confirmed                             |
| `loom_wait_without_a_target_cannot_block`                                                         | A wait on no actor never blocks                                                                             |
| `loom_ended_wait_is_read_whole_or_not_at_all`                                                     | A walk during the end of a wait sees all of it or none; afterwards it is neither pending nor armable        |
| `loom_wait_pends_once_per_arming`                                                                 | One arming confirms one pending period; a woken or claimed wait is armed anew                               |
| `loom_replaced_registration_cannot_touch_its_successor`                                           | Arming, confirming or ending a replaced registration leaves the newer one's arming and waiting as they were |

The slot's own models run with three preemptions, the others without a bound.
An escaping wait is one an outside source can also complete. Run them with
`python3 proofs/runtime_protocols/run.py wait_slot`. The mutation runner
requires a counterexample for 19 slot defects, at least one for each model:
among them an unbumped epoch, a missing sequence recheck, flags stored before
the old wait is withdrawn, lost or stale alternatives, a pending state that
outlives its registration, and operations that ignore which registration they
name.

The sequence counter, the state word and the second checks repeat one another,
so removing one of some pairs changes no outcome under the rule above: the
rechecks that follow arming and confirmation, the odd-sequence and second state
checks of a read, the filter on alternatives and a claim's sequence check. The
seqlock fences in `install` and `snapshot_if_pending`, and the release order of
the published sequence, are not covered: a torn read also needs the slot to
stay pending in the same epoch, which the `SeqCst` state word already excludes
in every execution Loom explores.

## Vectors

Kani and the vector histories run the production `vec.rs` over a host that
supplies element callbacks and fails closed on quota accounting, strings,
closures, executable leases and suspending releases. A vector whose elements
own something is freed by the host's walker, which runs the vector's own steps
last in, first out, at once even where the free would join a walk in progress.
Joining a walk, searching and comparing vectors, operations that trap or end
the process, backings shared between threads, and the element accesses
generated code performs itself are outside both.

| Check                                                    | Checked property                                                                                                                                                                                                                | Quantification and bounds                                                                                                                                                                                       |
| -------------------------------------------------------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- | --------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| Kani harnesses, [`vector.rs`](src/vector.rs)             | Reads, writes, growth, truncation and copy-on-write keep element sequences and owners; buffer extents and growth never wrap                                                                                                     | Up to six elements of arbitrary value on 64-bit words; arbitrary capacity, element width and alignment for the extents                                                                                          |
| Index bounds, [`vector_bounds.rs`](src/vector_bounds.rs) | A signed 64-bit index or range is accepted exactly when it lies in the vector, and unchanged                                                                                                                                    | Every index, range and length, with the length as a 32- and a 64-bit word                                                                                                                                       |
| Histories, [`vector_width`](examples/vector_width.rs)    | Both vectors hold exactly their model's elements in order; each resource has one reference per element that holds it; every block is freed once with the layout it was allocated with; an index outside the vector does nothing | Executed, not proved, on 64-bit and on 32-bit (WASI) words: every three operations on two vectors that begin as copies, from lengths 0, 1, 3 and 4, over the fifteen element kinds below; seven outside indices |

The histories call each entry point alone, as its callers do:

- Vectors with a value descriptor run the entry points compiled Hew calls:
  `push`, `set`, `append` and `get` through the wrapper that checks an
  invocation's quota, with no invocation; `push` and `set`, copied and moved;
  and `pop`, `take`, `remove`, `swap`, `clear`, `clone`, `slice`, the detach
  before a write and both frees. Their elements own a counted resource, are
  plain 96-byte records aligned to 32 bytes, or have no size.
- Vectors of `bool`, `i8`, `u8`, `i16`, `u16`, `i32`, `i64`, `f32`, `f64` and
  pointers run that type's entry points, with the sort, reversal and removal by
  value it has. Records by type layout and elements by size alone run theirs.
  These entry points serve runtime and library code.

Each operation runs on a backing the other vector shares, and some history
grows a backing and reclaims a consumed prefix, or the run fails. The allocator
overwrites a block before it frees it and moves one on every growth. The run
stops at the first history that breaks a rule, because a broken vector may no
longer be safe to use. Run both with
`python3 proofs/runtime_protocols/run.py vector`.

The mutation runner requires a counterexample on both words for each site that
detaches a shared backing before a write, with that detach gone, and for a
wrapper that confuses a moved element with a copied one, a copy that takes no
reference to the backing, an overwrite that releases the wrong element and a
removal that leaves later elements in place. An index narrowed to the target
word needs only a 32-bit counterexample, since 64-bit words cannot show it.

## Trusted boundaries

The host supplies sampled clocks, a valid installed execution context, actor
incarnation lookup, and a wake-request counter. Cancellation/sleep callbacks
exercise the production readiness gate; actual actor dispatch and frame
access are outside these checks. FFI pointers and foreign callbacks must obey
their lifetime contracts, and wheels must outlive their operations.

The host compiles the runtime's own trap codes (`failure_kinds.rs`), fault
codes (`fault/codes.rs`) and coroutine status (`coro_state/status.rs`) rather
than copies. The cancellation and await harnesses take every signed 32-bit
value as the prior state, and the read-slot harness every `ReadStatus` but
`Pending`, so a state added to the runtime is explored without an edit here.
Kani ends a path
that reaches C `abort` without reporting it, so the host resolves the vector
code's `libc::abort` to `c_abort`, whose process abort fails any harness that
reaches it outside the stubbed `abort_vector`.
Unexpected Kani panics become failing assertions, never successful assumptions.
Kani's compiler/solver, Loom, Rust/LLVM, library contracts, and the environmental
boundaries above remain trusted. Passing these checks is not a whole-runtime
correctness proof.

The general-heap monitor models a successful allocator primitive for blocks
up to 32 bytes, enforcing the primitive's documented layout/lifetime contract.
The wrappers under verification are unchanged; the OOM abort path and 32-bit
WASM conversion behavior are not proved. The read-slot model carries readiness
signals, with null byte payloads. Trying to drop a real bytes payload in this
host fails explicitly. Bytes-buffer reclamation and external producer pointer
validity are outside its claim.

The supervisor proof establishes pin/close/drain authority. The OS wait loop,
condition-variable timing, actual destructor body, and every caller's adherence
to the reclamation precondition remain outside it. Managed-budget models call the admission and guard APIs used by Rc, byte/vector
backing changes, stream construction, and reply operations. They do not use the
utility-only `ValueOwner::transfer` method as evidence of production transfer
correctness. Models use canonical supplied storage lists; descriptor traversal and provider freeze/
rebind callbacks are outside those models. Standard `HashMap`, `Arc`, and
`Weak` implementations remain trusted. No model proves unbounded fairness.

## Counterexamples and maintenance

Logs are saved in `target/proof-logs` and uploaded by daily CI. Kani failures
rerun with concrete playback and name a `protocol:`, `wheel:`, or `heap:`
assertion. Rerun one contract with:

```sh
python3 proofs/runtime_protocols/run.py timer
```

`python3 proofs/runtime_protocols/run.py --help` lists the selectable
contracts. A Loom binary runs each of its models in a process of its own, or
the one named as its argument. Selecting a lifecycle contract runs its Kani checks where
applicable and its Loom model. For a Loom counterexample, run:

```sh
LOOM_LOG=trace cargo run --manifest-path proofs/runtime_protocols/Cargo.toml \
  --locked --features loom --bin protocols -- await_race
```

Other model names are `cancellation_delivery`, `sleep_teardown`, `semaphore`,
`supervisor`, `read_slot`, and `managed_budget`.

The mutation runner (`check_mutations.py`) applies each named implementation
defect to a temporary copy of the runtime source, runs the harness that
covers it and requires a named counterexample. It runs every selected defect,
`--jobs` at a time with a copy of the source each and the proofs that need
gigabytes only as memory holds them, and then lists each one that survived; a
rejection is evidence only where `run.py` passes the same harness on the
unmodified source.
Kani witnesses require a named contract or recognized memory-safety violation
and concrete playback. Tool errors do
not count as counterexamples. Mutated files exist only in a temporary tree.

Refactors should preserve these contracts. Intentional policy/state changes
need review of the assertions and bounds; mutation-site changes require an
updated witness. Mutation rejection demonstrates sensitivity to selected
bugs, not specification completeness. The assertions are maintained separately
from the implementation and are not regenerated to make it pass.
