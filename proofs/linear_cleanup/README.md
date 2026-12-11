# Exactly-once cleanup of linear values

**Rule:** every `#[linear]` value a checked program creates is finalized
exactly once: by an explicit consuming call, or by its `#[on(abandon)]` action
where a fault, cancellation, lost message or ended actor leaves no call to
write. This holds across actors: a value in a mailbox, a vector or actor state
is in exactly one place until it is finalized. A heap-limited actor's cleanup
is admitted up to its limit plus the reserve while a failure is being settled.

Run `make prove-linear-cleanup`. The Lean check needs Lean 4.19 and nothing
else. It runs with the runtime proofs in the daily/manual advisory workflow;
normal PRs do not run it.

## What is proved

`LinearCleanup.lean` defines a small language and a system of actors that run
it. A frame can create a linear value, consume it, abandon it, hold vectors of
linear values (`push`, `pop`, a full `for … in v.into_iter()`, `abandon(v)`),
fork a task that owns a value, move a value into or out of actor state, and
send it, with or without the payload handed back on failure. A fault or
cancellation may strike before any command, a consuming call may fault
part-way, and a message may be refused. Actors take turns: a turn delivers one
queued message to its handler or runs an entry body; an actor may be stopped
at any point, may crash when a turn faults, and may be restarted. Stopping or
crashing abandons the actor's state and every message still queued for it.

Over every program, every interleaving and every terminating turn:

1. `step_inv`: inside a turn, each identity issued is held in one place or
   finalized once, never both and never twice. This holds for programs the
   linear check would refuse.
2. `sound`: a normal exit holds exactly the values and vectors the linear
   check computed, so a checked body ends its turn holding nothing.
3. `system_inv`: in every reachable state of a checked system, each value
   ever created is in exactly one actor's state or one mailbox, or has been
   finalized exactly once.
4. `system_exactly_once`: once every actor of a checked system has stopped or
   crashed, every value ever created has been finalized exactly once.
5. `cleanup_fits_open`, `closed_over_limit_refuses`, `alloc_bounded`: the
   reserve admits cleanup that fits under limit plus reserve, admits nothing
   to a closed account at its limit, and is never exceeded.

The check has no rule for `clear`, element assignment, an early exit from the
draining loop, a map insert, or erasure into a trait object. The compiler
refuses each of those; the model shows that without them the rule holds.

Concrete executions (commit, abandon on a fault, and a value sent between two
actors, kept as state and released by a stop) show the model is inhabited.

## What is trusted or missing

The Lean proof is about the rules. The cases below run real programs against
it, which is evidence for the listed programs and no proof that the checker,
the lowering or the runtime follow the rules in general.

- Only terminating turns are covered.
- An abandonment action is atomic; a fault inside one is not modelled.
- A vector holds linear values directly. Nested aggregates, `Option` and enum
  payloads, records with linear fields, maps and closures are not modelled.
- The draining loop's body may still name the vector, which the language does
  not allow; the model is more permissive there.
- Actor state is one bag of values per actor; field assignment is not
  modelled. Receiver protection inside a consuming method is modelled only as
  "a faulting consuming call does not abandon again".
- Generators, streams, `select`, replies to a caller that has gone, and
  interceptor `Call`/`Outcome` tokens are not modelled.
- Delivery order, supervision strategy and restart intensity are abstracted:
  any queued message may be delivered next, and any actor may be stopped or
  restarted at any time.
- The reserve theorems are arithmetic; they do not show that the actions of
  the first part run within the bound.
