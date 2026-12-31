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

Kani compiles the production files, including private timer-wheel state through
a proof-only child module. It replaces two pieces of production code: the
timer index with a [stand-in](#timer-index) in the wheel and entry proofs, and
the recycling caches in `recycle.rs` with direct allocation in the read-slot
proofs. Semaphore
conservation is checked with Loom. Supervisor, read-slot, and managed-budget
contracts combine Kani and Loom. A feature with no verified harness, an unreached cover property,
an unsupported reachable operation, a timeout and a solver failure each fail
the target.

| Contract                                 | Checked property                                                                                                                                                                                       | Quantification and bounds                                                                                                                                                                                                                                                                      |
| ---------------------------------------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------ | ---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| Retained wakers                          | Each owner holds one retained reference; clone/wake/drop cannot access a logically released target                                                                                                     | Every four-operation sequence over two owned slots, including creator release; an independent callback monitor supplies the reference-count contract                                                                                                                                           |
| Cancellation publication                 | Zero normalizes to a nonzero reason; the first published reason survives; only one requester gains publication authority                                                                               | Every signed 32-bit token state, every existing signed 32-bit reason, two arbitrary signed 32-bit requests                                                                                                                                                                                     |
| Await settlement                         | A pending await selects one terminal outcome and its cleanup/wake policy; later requests preserve it                                                                                                   | Every signed 32-bit await state, every signed 32-bit cancellation input, completion choice, and wake flag                                                                                                                                                                                      |
| Timer registration and payload ownership | Registration preserves deadlines and bucket placement; consumes unique generations until exhaustion; removal respects generation and sibling links; removal and collection cannot both claim a payload | Production registration: two operations from an empty wheel, arbitrary 64-bit generation/cursor/clock/deadline/duration and absolute/relative choice. List removal: three nodes, every removal position and wrong generation. Handoff: one node, every 64-bit deadline/tick/nonzero generation |

| Contract                       | Checked property                                                                                                                                                                                                                                                                                                                                                                                     | Quantification and bounds                                                                                                                                                                                                                                                                                                                                                                                  |
| ------------------------------ | ---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- | ---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| Semaphore permits              | Release, timeout, abandonment, and take conserve permits; abandoning a reserved permit hands it to a successor; operations retain backing after the original handle is freed; teardown detaches deadlines and releases wakers                                                                                                                                                                        | Two queued operations, one release, one optional timer, three workers, two preemptions; take/abandon and timed/untimed cases. Completed results are taken only after observing a terminal status                                                                                                                                                                                                           |
| Read-slot lifecycle            | A retained registration survives creator teardown; terminal status cannot be replaced; competing producers and cancellation have one wake authority, including through the real shared await registration                                                                                                                                                                                            | Kani: both cancellation/deposit orders, every signed 32-bit cancellation reason and deposited status, two references. Loom: two depositors and cancellation, two preemptions; both standalone and shared-await attachment                                                                                                                                                                                  |
| Supervisor reclamation gate    | Closure refuses new pins; live pins prevent a drained result; close and destructor admission have one winner; teardown handoff rollback does not reopen access                                                                                                                                                                                                                                       | Kani: every native-word admission state and every nonzero pin release count, including closure and final-pin notification. Loom: two pin workers and two closers, two preemptions, exact-once claim and rollback. Uses the production gate that `SupervisorControl` delegates to                                                                                                                           |
| Managed-heap transactions      | Aliases charge once per account; refused admission leaves the account unchanged; acquisition and allocation/growth guard drops refund abandoned work; outstanding reservations count against quota                                                                                                                                                                                                   | Kani: every 64-bit live/reserved/request/optional limit. Loom: two concurrent alias acquisitions at sizes/limits (0,0), (8,8), (9,8), (MAX,MAX), (MAX,MAX−1); concurrent reservation/growth rollback at an 8-byte live / 16-byte capped account, two preemptions                                                                                                                                           |
| Root/host frame ownership      | Readiness authorizes resume; completed owners are destroyed and cleared before result observation; later polls access no retired frame; invalid boundary states reject                                                                                                                                                                                                                               | Every public outcome, frame-presence/completion/readiness combination and signed 32-bit result; two consecutive polls with real modeled allocation/deallocation. Generated frame operations supply explicit boundary contracts                                                                                                                                                                             |
| General heap realloc ownership | Allocation, reallocation and release ask the allocator for exactly each valid layout; an invalid one is refused without a request, and an unpaired free or an allocator without memory aborts; realloc preserves the prefix and transfers the exact owner; invalid growth leaves the old owner intact; shrink-to-empty frees; grow-from-null allocates; free/realloc use the original size/alignment | Kani: every native-word size/alignment a C ABI allocation, reallocation (old and new) or release is given, a null or a held block, and an allocator with or without memory; actual C ABI lifecycle with an eight-byte original block, every new size 0–16 and MAX, at alignments 1, 2, 4, and 8. An allocator monitor forces relocation, checks exact layout pairing, preserves bytes, and records release |

The production kernels are `waker_target.rs`, `cancel_state.rs`,
`await_state.rs` and `timer_entry.rs`. Kani checks the registration entry points
of `timer_wheel.rs`; Loom runs the whole wheel. The managed ledger moved intact
from `owned_value_budget.rs` to `owned_value_budget/account.rs`; actor/context adapters retain the original
public API. `SupervisorControl` uses `lifetime/pin_state.rs` for the original
admission/closure atomics. Read slots use the original `BytesTriple` type,
shared through `bytes_value.rs`. None of these is a copy kept for the verifier.

The module extractions introduce no extra runtime locks, atomics, or
allocations.

## Timer index

The wheel finds a live timer by its entry's address in `RadixIndex`, the
compressed binary radix tree in
[`timer_index.rs`](../../hew-runtime/src/timer_index.rs). In the Kani builds of
this host, the wheel and entry proofs use a second type instead: `Index`, a flat
table of four slots, whose tree-free lookups keep those proofs solvable. It
follows the tree's contract but visits entries in slot order, not key order, and
panics on a fifth. No proof relates the two types: the wheel and entry
proofs establish nothing about the tree, and depend on it behaving as the table
does. Loom and the runtime's own tests run the wheel over `RadixIndex`.

Separate harnesses check `RadixIndex` itself, with byte values:

| Harness (`core_timer_index_radix_*`) | Keys                          | Checked property                                                                                                                                     |
| ------------------------------------ | ----------------------------- | ---------------------------------------------------------------------------------------------------------------------------------------------------- |
| `two_keys_full_width`                | Two, any 64-bit values        | Both are found and any other key is not; removing either keeps the other; removing both empties the tree                                             |
| `three_keys_full_width`              | Three, any 64-bit values      | Any key finds its own entry or none, before and after the second key's removal                                                                       |
| `duplicate_key_panics`               | One or two, any 64-bit values | Inserting a live key again always panics                                                                                                             |
| `three_keys_branching`               | Three below eight             | Any key below eight finds its own entry or none, before and after the removal of any one of the three                                                |
| `four_keys_nested_drop`              | Four below eight              | `get` and `get_mut` find each key's own entry or none; dropping the tree frees every branch once, including a tree with branches under both children |
| `visits_each_entry_in_key_order`     | Three below eight             | A visit yields each entry once, in key order                                                                                                         |

Every order of insertion is covered. The run checks for leaked memory, so each
harness that returns also establishes that its tree freed its branches. Trees of
five or more entries, trees of four whose keys differ above the third bit, and
values with destructors are not proved; the unit tests in `timer_index.rs`
exercise them, up to a tree with a branch at every bit, against an ordered map
and under Miri and AddressSanitizer.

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
| Cancellation inherited by a new child       | A child made while an ancestor is cancelled finds the request or is found by its sweep; a lost race on the parent never masks the ancestor's reason; detach releases the target                    | Three tokens, three workers, two preemptions                                                                                                              |
| Cancellation of a moved token               | A token that moves to a new parent while both parents are cancelled hears the new one, also through its descendants, and drops the former one's reason; detach releases the target                 | Four tokens, three workers, two preemptions                                                                                                               |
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
| `another_left` | The same while another worker parks and finds work in its own final probe                                                                                   | One worker, one publisher, no preemption bound |
| `pass_on`      | A spinner leaving the set with its own work passes on a wake for an item whose publisher skipped the wake for it, so the item does not wait behind its turn | Two workers, one publisher, four preemptions   |

Run them with `python3 proofs/runtime_protocols/run.py worker_wake`. The
mutation runner removes each of the three fences in turn, leaves a refused
spinner counted and stops counting two parked workers for one, and requires a
named `worker wake:` counterexample for each.
The host stands in for the scheduler's own calls: that every publication and
every park goes through the handshake, and that its final probe looks at every
queue, is not checked here.

## Turn wake handshake

Loom runs the production `turn_wake_handshake.rs`, the targeted wake handshake
between `WorkerInbox` (`turn_poll_wait.rs`) and `Parker::notify_one_if_parked`
/ `park_worker` (`scheduler.rs`). Both production and the model pair
`Release`/`Acquire` accesses with `fence(SeqCst)`, matching `scheduler_wake.rs`
so pinned `loom 0.7.2` checks the real source directly without downgrading
`SeqCst` accesses to `AcqRel`.

| Model                                  | Checked outcome                                                                                                        | Exploration bound                              |
| -------------------------------------- | ---------------------------------------------------------------------------------------------------------------------- | ---------------------------------------------- |
| `deliver_races_park`                   | A ticket delivered as the worker drains an empty inbox and parks is either seen in the final probe or wakes the worker | One worker, one publisher, no preemption bound |
| `drain_races_second_deliver_then_park` | Clearing `pending = false` under `inbox.woken` while a second ticket is delivered never strands the second ticket      | One worker, one publisher, no preemption bound |
| `two_deliverers_race_park_and_wake`    | Two concurrent deliverers racing with park/wake (where the first clears `parked`) deliver both tickets without loss    | One worker, two publishers, three preemptions  |
| `all_asleep_drop_reacquire_race`       | A ticket delivered across `park_worker`'s `all_asleep` mutex drop/reacquire window is never stranded                   | One worker, one publisher, no preemption bound |
| `close_races_deliver`                  | Closing the inbox while a delivery races never runs `notify` after `close` returns and preserves lock order            | One worker, one publisher, no preemption bound |

Run them with `python3 proofs/runtime_protocols/run.py turn_wake`. The mutation
runner mutates `turn_wake_handshake.rs` directly: checks `parked` before
publishing `pending`, removes the `SeqCst` fence in delivery and in park, and
clears `pending` after releasing `inbox.woken`, requiring a named `turn wake:`
counterexample for each.

The host stands in for `park_worker` and `Parker`: that a worker marks itself
parked before it probes its inbox, and that every wait on the parker follows
that probe, is not checked here.

## Content channels

Loom runs the production `channel_core.rs` over byte envelopes that own a
resource. Typed Pipe transfer is a protocol of its own, which the host refuses
to enter; so are a producer's actor-stream cancellation, a send abandoned at
shutdown, dynamic code leases and a suspending release. Elements of one channel
share one layout here. No model bounds preemption. Each wake, and each release
of a message or a registration that the channel makes, re-enters the channel,
so one made under the channel's lock is a deadlock; the one scenario of two
blocked senders at a closing stream leaves that to the others.

Senders enter by a poll that retains its waker, a poll that lends it, a
non-blocking call, a read-slot wait or a blocking call. Receivers take a message
by either poll, a non-blocking poll, a pop or a blocking call, and wait by either
poll, a readiness observer, a read slot, a blocking receive or a blocking
readiness wait. A channel ends when its last sink closes, when a sender's crash
faults it, or when its stream closes.

| Model                                                                                      | Checked outcome                                                                                                                                                                  | Quantification and bounds                                                                                      |
| ------------------------------------------------------------------------------------------ | -------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- | -------------------------------------------------------------------------------------------------------------- |
| `order`, `order_race`                                                                      | A channel of two accepts two messages, refuses a third and delivers the two in order, alone and beside the receiver                                                              | Each way to send with each way to receive; one sender, one receiver                                            |
| `least_capacity`                                                                           | A channel of capacity zero has room for one message                                                                                                                              | Each way to send with each way to receive                                                                      |
| `two_senders`                                                                              | Two senders at a channel with room for one message: it accepts one                                                                                                               | Each way to send but the blocking one                                                                          |
| `room`, `blocked_sender`                                                                   | A receive tells every poll waiting for room, and the room admits one; a blocking sender at a full channel waits until a receiver makes room                                      | Two polls, retained or lent, with each way to receive; one blocking sender with each                           |
| `promotion`, `promotion_race`                                                              | Two senders parked on read slots at a full channel are promoted in arrival order, one for each message received, and woken once                                                  | Each way to receive; one thread, then a receiver beside both senders                                           |
| `delivery`                                                                                 | A message sent as a receiver begins to wait reaches it, and an open channel answers neither an end nor a message that is not there                                               | Each way to send with each way to wait                                                                         |
| `ended_drain`, `ended_promotion`                                                           | Messages queued when a channel ends are delivered in order and before the end, and no receiver waits for either; a sender parked as the last sink closes is promoted in its turn | Two messages; each way to send, to receive and to wait; the last sink's close, and a fault for queued messages |
| `refused_send`                                                                             | A channel that ended accepts nothing and keeps no sender waiting                                                                                                                 | Each way to send after each end, with an empty and a full queue                                                |
| `closed_reader`                                                                            | The last sink's close, or a fault, notifies every receiver that waits, once, and each then finds the end                                                                         | Each way to wait alone, and every two a channel keeps at once                                                  |
| `closed_writer`                                                                            | The stream's close, or another sender's fault, notifies every sender that waits, once; their messages are released undelivered, as are those queued at the stream's close        | Every ordered pair of ways to wait for room                                                                    |
| `detached_sender`, `detached_receiver`, `replaced_receiver`, `cancelled_wait`, `abandoned` | Detaching, replacing, cancelling or abandoning one waiter releases what it held once and leaves the others as they were                                                          | Two waiters; one thread, but for the cancelled wait                                                            |
| The eight models of one message at a time, [`channels.rs`](src/channels.rs)                | Handoff, backpressure, close, fault, detach, observation, the last of two sinks and a reentrant wake keep one owner for each message                                             | Capacity one, two threads                                                                                      |

The mutation runner requires a counterexample for each site that queues, takes
or promotes a message, with its order reversed, for each send's capacity check
and each of its checks for an end, for each receive that answers an end over a
queued message, for an end that forgets queued messages or notifies only the
first waiter of a kind, and for a send, a close or a fault that leaves one kind
of waiter waiting. Run the models with
`python3 proofs/runtime_protocols/run.py channel`.

A blocked sender's or receiver's notification after a transfer could wake one
thread instead of all: one transfer satisfies one of them, so the models cannot
tell. Dropping the registrations of observers that are gone from a full
channel's list changes no outcome either.

## Actor wait slot

The host runs two sets of Loom models against the production slot: the slot's
own, [`actor_native_wait_graph_loom.rs`](../../hew-runtime/src/actor_native_wait_graph_loom.rs),
which the runtime's test suite also runs, and what a walk reads,
[`wait_slot.rs`](src/wait_slot.rs). The host supplies only the actor identity,
an id and the token that locates it, which the slot records. The continuation
that owns a slot registers, arms and confirms its waits. Another continuation
of the turn, such as a task a generator moved to, can end one while the owner
registers the next. Walks and wakes run on other threads.

| Model                                                                                                          | Checked outcome                                                                                                                        |
| -------------------------------------------------------------------------------------------------------------- | -------------------------------------------------------------------------------------------------------------------------------------- |
| `loom_concurrent_cycle_is_seen_by_one_member`                                                                  | Two actors closing a cycle at once: at least one sees the other pending                                                                |
| `loom_wake_never_leaves_a_satisfied_wait_pending`                                                              | A wake that satisfies the predicate never leaves its wait pending                                                                      |
| `loom_snapshot_never_reads_a_torn_registration`                                                                | A walk reading a slot while its owner registers again sees one registration's first target or none                                     |
| `loom_re_pend_after_a_read_is_not_pending_throughout`                                                          | A wake and re-pend between a read and its claim refute the read                                                                        |
| `loom_claim_and_wake_have_one_winner`                                                                          | A cycle claim and a wake on one pending wait: exactly one wins                                                                         |
| `loom_*_replacing_*_is_read_whole`: ask and select both ways, cleanup and back, a resumed ask, a wait on tasks | A walk sees every target of one registration and whether a report may fault it, or none; a report then finds that registration's waker |
| `loom_unconfirmed_registration_is_never_read_as_pending`                                                       | A registration that replaces a pending one is not pending until it is confirmed                                                        |
| `loom_wait_on_tasks_alone_cannot_fault`                                                                        | A wait on no actor, such as one on the turn's own tasks, is no step of a cycle a report may fault                                      |
| `loom_ended_*_is_read_whole_or_not_at_all`: a select, a resumed ask, an ask                                    | A walk during the end of a wait sees all of it or none, and no waker; afterwards it is neither pending nor armable                     |
| `loom_wait_pends_once_per_arming`                                                                              | One arming confirms one pending period; a woken or claimed wait is armed anew                                                          |
| `loom_replaced_registration_cannot_touch_its_successor`                                                        | Arming, confirming or ending a replaced registration leaves the newer one's arming and waiting as they were                            |
| `loom_ended_wait_is_never_revived`                                                                             | Ending a wait, with or without alternatives, revives no earlier wait, and the slot then takes the next wait                            |
| `loom_end_from_another_continuation_spares_*`: an ask, a resumed ask                                           | An end from another continuation while the owner pends its next wait withdraws none of it and releases the ended wait's waker          |
| `loom_concurrent_cycle_is_walked_by_one_member`                                                                | Two actors closing a cycle at once: at least one's walk reads the other's registration                                                 |

The slot's own models run with three preemptions, the others without a bound.
A cleanup wait is shielded: its operation finishes mandatory cleanup, which no
report may fault. A resumed wait keeps a waker for a report to resume it. Run
them with `python3 proofs/runtime_protocols/run.py wait_slot`. The mutation
runner requires a counterexample for 33 slot defects, at least one for each
model: among them an unbumped epoch, a read that does not find its state word
unchanged or compares only its mode, a read of the sequence before the state
or of one an end holds, flags stored before the old wait is withdrawn, lost
alternatives, a lost or kept waker, a stale target token, a pending state that
outlives its registration, an end that withdraws before it holds the sequence
or keeps a replaced wait's waker, and operations that ignore which registration
they name.

The seqlock fences in `install` and `snapshot_if_pending` and the release order
of the published sequence are not covered: Loom explores no execution in which
a read takes a newer registration's field while its final load still finds the
old state word.

## Vectors

Kani and the vector histories run the production `vec.rs` over a host that
supplies element callbacks and fails closed on quota accounting, strings,
closures, executable leases and suspending releases. A vector whose elements
own something is freed by the host's walker, which runs the vector's own steps
last in, first out, at once even where the free would join a walk in progress.
Joining a walk, searching and comparing vectors, operations that trap or end
the process, backings shared between threads, and the element accesses
generated code performs itself are outside both.

| Check                                                    | Checked property                                                                                                                                                                                                                | Quantification and bounds                                                                                                                                                                                  |
| -------------------------------------------------------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- | ---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| Kani harnesses, [`vector.rs`](src/vector.rs)             | Reads, writes, growth, truncation and copy-on-write keep element sequences and owners; buffer extents and growth never wrap                                                                                                     | Up to six elements of arbitrary value on 64-bit words; every signed 64-bit truncation length on one owned element; arbitrary capacity, element width and alignment for the extents                         |
| Index bounds, [`vector_bounds.rs`](src/vector_bounds.rs) | A signed 64-bit index or range is accepted exactly when it lies in the vector, and unchanged                                                                                                                                    | Every index, range and length, with the length as a 32- and a 64-bit word                                                                                                                                  |
| Histories, [`vector_width`](examples/vector_width.rs)    | Both vectors hold exactly their model's elements in order; each resource has one reference per element that holds it; every block is freed once with the layout it was allocated with; an index outside the vector does nothing | Executed, not proved, on 64-bit and on 32-bit (WASI) words: every three operations on two vectors that begin as copies, from lengths 0, 1, 3 and 4, over the 12 element kinds below; seven outside indices |

The copy-on-write, append and interior-input harnesses allocate vector headers
from four typed statics instead of the allocator. Each serves one allocation. A
fresh one holds arbitrary values, so a field left unset is an arbitrary value; a
freed one is overwritten and must stay as it was left. The descriptor's ownership
kind is plain and its owner and callback pointers are null in both, so a
constructor that failed to set one of those would not be noticed.

The histories drive the descriptor-backed operations used by compiled Hew.
The two vectors begin as separate owners of the same backing. The model
checks reference counts once per physical slot, including after a write
detaches shared storage. Each mutator receives a writable handle slot.

- The operations cover copied and moved `push` and `set`, `append`, `get`,
  `pop`, `remove`, `swap`, `truncate`, `clear`, `clone`, `slice`, explicit
  detach and both frees. Checked wrappers run without an invocation.
- The elements are `bool`, `i8`, `i16`, `i32`, `i64`, `f32`, `f64`,
  pointers, zero-sized values, 96-byte records aligned to 32 bytes and
  records that own a counted resource. An owner of 16 bytes is released
  through a cursor, and one of 136 bytes in place.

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
The wrappers under verification are unchanged. `handle_alloc_error` is a
boundary: the proofs establish when it is called, not what it then does. The
32-bit WASM conversion is not proved. The read-slot model carries readiness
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
covers it and requires a counterexample. It runs every selected defect,
`--jobs` at a time with a copy of the source each, and then lists each one it
did not reject. A proof that reaches its time limit is reported as timed out,
which fails the run and is neither a rejection nor a survival. A rejection is
evidence only where `run.py` passes the same harness on the unmodified source.
Kani witnesses require a failed named contract or a recognized memory-safety
violation; the runner does not ask for the concrete values, whose trace costs
several times the proof. Tool errors do not count as counterexamples. Mutated
files exist only in a temporary tree.

Refactors should preserve these contracts. Intentional policy/state changes
need review of the assertions and bounds; mutation-site changes require an
updated witness. Each defect names its site by source text that must occur
exactly once. The runner checks every anchor before it runs anything, and
`make mutation-anchors-check`, part of `make lint` and of every PR, runs only
that check, so a refactor that moves a site fails before merge. Mutation rejection demonstrates sensitivity to selected
bugs, not specification completeness. The assertions are maintained separately
from the implementation and are not regenerated to make it pass.
