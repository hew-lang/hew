# Exactly-once cleanup of linear values

**Rule:** every `#[linear]` value a checked program creates is finalized
exactly once: by an explicit consuming call, or by its `#[on(abandon)]` action
where a fault, cancellation, lost message or ended actor leaves no call to
write. This holds across actors: a value in a mailbox, a vector or actor state
is in exactly one place until it is finalized. A heap-limited actor's cleanup
is admitted up to its limit plus the reserve while a failure is being settled.

Run `make prove-linear-cleanup` for the Lean proof; it needs Lean 4.19 and
nothing else. Run `make prove-linear-conformance` to run the rules as programs;
it builds the compiler and the sandbox VM. Both run in the daily/manual
advisory workflow; normal PRs run neither. `make proof-status` reports the
Lean proof only; the conformance run has no recorded evidence.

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
- A turn is atomic: actors interleave whole turns, and an actor is stopped,
  crashes or restarts only between turns. A send therefore never races the
  end of its receiver; that race is covered only by the compiled cases.
- A handler's reply to its caller is not modelled, so a linear value returned
  from a call has no rule and no case. Only one-way sends are covered.
- An abandonment action is atomic; a fault inside one is not modelled.
- A vector holds linear values directly. Nested aggregates, `Option` and enum
  payloads, records with linear fields, maps and closures are not modelled.
- The draining loop's body may still name the vector, and a payload handed
  back by a refused send is an ordinary value where the language returns it
  sealed. The model admits more programs than the language there.
- A `handle` body is closed: it may not consume a value bound outside it. The
  checker accepts that when nothing before the consuming call can fault; the
  model does not cover it.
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

## Checked against the implementation

`make prove-linear-conformance` runs `run.py`, which builds each accepted case and
runs it natively at O0 and O2 and on the sandbox VM. Its stdout must equal the
trace in its header, and, read on its own, every `new N` must be followed by
exactly one `commit N` or `rollback N`. Each refused case must be rejected by
`hew check` and by the sandbox compiler with the code its header names.

| Case                              | Model rule                                                                                                                           |
| --------------------------------- | ------------------------------------------------------------------------------------------------------------------------------------ |
| `accept/abandon.hew`              | `Step.abandon`                                                                                                                       |
| `accept/consume-fault.hew`        | `Step.consumeFault`, `Step.handleFault`                                                                                              |
| `accept/consume.hew`              | `Trans.run`, `Step.seqOk`, `Step.new`, `Step.call`, `Step.choiceL`, `Step.choiceR`, `Step.loopStep`, `Step.loopDone`, `Step.consume` |
| `accept/crash-queued.hew`         | `Step.sendOk`, `Trans.crash`                                                                                                         |
| `accept/fault-before-consume.hew` | `Step.interrupt`, `Step.loopStep`, `Step.loopFault`, `Step.seqFault`, `Trans.runCrash`                                               |
| `accept/fork-complete.hew`        | `Step.forkOk`                                                                                                                        |
| `accept/fork-deadline.hew`        | `Step.forkFault`, `Step.interrupt`                                                                                                   |
| `accept/fork-trap.hew`            | `Step.forkFault`                                                                                                                     |
| `accept/handle.hew`               | `Step.handleFault`, `Step.handleOk`                                                                                                  |
| `accept/queued-at-end.hew`        | `Step.sendOk`, `Trans.stop`                                                                                                          |
| `accept/restart-queued.hew`       | `Step.sendOk`, `Trans.crash`, `Trans.restart`, `Trans.stop`                                                                          |
| `accept/send-live.hew`            | `Step.sendOk`, `Trans.deliver`, `Trans.stop`                                                                                         |
| `accept/send-stopped.hew`         | `Step.sendLost`                                                                                                                      |
| `accept/state-crash.hew`          | `Trans.crash`                                                                                                                        |
| `accept/state-stop.hew`           | `Step.stash`, `Trans.deliver`, `Trans.stop`                                                                                          |
| `accept/state-take.hew`           | `Step.stash`, `Step.unstashSome`, `Step.unstashNone`, `Trans.deliver`                                                                |
| `accept/state-terminate.hew`      | `Step.stash`, `Trans.deliver`, `Trans.stop`                                                                                          |
| `accept/stop-queued.hew`          | `Step.sendOk`, `Trans.deliver`, `Trans.stop`                                                                                         |
| `accept/supervisor-restart.hew`   | `Trans.crash`, `Trans.restart`, `Trans.stop`                                                                                         |
| `accept/try-send-reject.hew`      | `Step.trySendFail`, `Step.trySendOk`, `Trans.deliver`                                                                                |
| `accept/vec-abandon.hew`          | `Step.abandonVec`                                                                                                                    |
| `accept/vec-drain-fault.hew`      | `Step.drainFault`, `Step.handleFault`                                                                                                |
| `accept/vec-drain.hew`            | `Step.drainStep`, `Step.drainDone`                                                                                                   |
| `accept/vec-fault-live.hew`       | `Step.interrupt`, `Trans.runCrash`                                                                                                   |
| `accept/vec-push-pop.hew`         | `Step.newVec`, `Step.push`, `Step.popSome`, `Step.popNone`, `Step.drainStep`, `Step.drainDone`                                       |
| `reject/double-consume.hew`       | `Typed.consume` needs `x ∈ Γ`; refused with `E_USE_AFTER_CONSUME`                                                                    |
| `reject/drain-break.hew`          | `Typed.drain` exits only at the cursor's end; refused with `E_MUST_CONSUME`                                                          |
| `reject/drain-return.hew`         | `Typed.drain` exits only at the cursor's end; refused with `E_MUST_CONSUME`                                                          |
| `reject/dyn-erasure.hew`          | no `Typed` rule for trait objects; refused with `E_OWN_LINEAR_ERASURE`                                                               |
| `reject/map-insert.hew`           | no `Typed` rule for maps; refused with `E_OWN_ELEMENT_RELEASE`                                                                       |
| `reject/state-overwrite.hew`      | `Typed.stash` adds to state; no rule replaces it; refused with `E_MUST_CONSUME`                                                      |
| `reject/use-after-send.hew`       | `Typed.send` erases `x` from `Γ`; refused with `E_USE_AFTER_CONSUME`                                                                 |
| `reject/value-live-at-exit.hew`   | no `Typed` derivation ends holding `t` (`Checked` needs `[] []`); refused with `E_MUST_CONSUME`                                      |
| `reject/vec-clear.hew`            | no `Typed` rule for `clear`; refused with `E_OWN_ELEMENT_RELEASE`                                                                    |
| `reject/vec-element-assign.hew`   | no `Typed` rule for element assignment; refused with `E_OWN_ELEMENT_RELEASE`                                                         |
| `reject/vec-live-at-exit.hew`     | no `Typed` derivation ends holding `v` (`Checked` needs `[] []`); refused with `E_MUST_CONSUME`                                      |

## Beyond the model

These cases cover shapes the model has no rule for. Their headers read
`// Rule: unmodelled: <shape>`, and `run.py` checks them as it checks the
others: the expected trace and exactly-once finalization on native O0, O2
and the sandbox VM, or the named refusal from both compilers.
`send-stop-race.hew` is marked `// Order: not fixed`: which sends are
delivered varies by run, so only its untraced output and exactly-once
finalization are checked.

| Case                                | Shape                                | Checks                                                                                                                                                                    |
| ----------------------------------- | ------------------------------------ | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `accept/reply-caller-cancelled.hew` | reply                                | The caller's deadline ends its wait before the handler replies: the reply, a value and a vector, is abandoned when it finds no caller.                                    |
| `accept/reply-caller-dead.hew`      | reply                                | The calling actor is terminated while it waits for a reply: the reply finds no caller and is abandoned.                                                                   |
| `accept/reply-handler-fault.hew`    | reply                                | A handler builds its reply and then faults: the reply is abandoned once and the caller sees the crash.                                                                    |
| `accept/reply-txn.hew`              | reply                                | A handler returns a value and a vector of values to its caller, which consumes them.                                                                                      |
| `reject/reply-ignored.hew`          | reply                                | A reply holding a value, ignored by its caller. Refused with `E_MUST_CONSUME`.                                                                                            |
| `accept/action-fault-secondary.hew` | fault inside an abandonment action   | An abandonment action faults while a primary fault unwinds: the action's fault is secondary, the primary fault is reported, and every other live value is abandoned once. |
| `accept/action-fault.hew`           | fault inside an abandonment action   | An abandonment action faults: the scope fails, and every other live value is still abandoned once.                                                                        |
| `reject/action-moves-self.hew`      | fault inside an abandonment action   | An abandonment action that moves its receiver whole. Refused with `E_ABANDON_MOVES_SELF`.                                                                                 |
| `accept/finish-awaits-actor.hew`    | consuming method awaiting an actor   | A consuming call waits for a reply. A fault runs the non-suspending abandonment action.                                                                                   |
| `reject/action-awaits-actor.hew`    | abandonment action awaiting an actor | An abandonment action that awaits a reply is refused with `E_RESOURCE_CLOSE_SUSPENDS`.                                                                                    |
| `accept/option.hew`                 | Option                               | `Option<Txn>`: matched, taken with `if let`, and left `Some` at a fault.                                                                                                  |
| `reject/option-live-at-exit.hew`    | Option                               | An `Option<Txn>` left live at a normal exit. Refused with `E_MUST_CONSUME`.                                                                                               |
| `accept/record.hew`                 | record field                         | A record with a linear field: consumed by its own method, destructured, and live at a fault.                                                                              |
| `accept/enum-payload.hew`           | enum payload                         | An enum payload holding a value: matched, and live at a fault.                                                                                                            |
| `accept/tuple.hew`                  | tuple                                | A tuple of values: destructured and consumed, and live at a fault.                                                                                                        |
| `accept/vec-option.hew`             | Vec of Option                        | `Vec<Option<Txn>>`: drained with each slot matched, and live at a fault.                                                                                                  |
| `accept/vec-vec.hew`                | Vec of Vec                           | `Vec<Vec<Txn>>`: drained level by level, and faulted mid-drain of an inner vector.                                                                                        |
| `accept/map-replace-field-key.hew`  | HashMap                              | `HashMap.replace` keyed by a field of the value it stores.                                                                                                                |
| `accept/map.hew`                    | HashMap                              | `HashMap<i64, Txn>`: `replace` hands back the displaced value, `remove` takes one out, `abandon` releases the rest, and a fault releases a non-empty map.                 |
| `reject/map-key.hew`                | HashMap                              | A linear type as a `HashMap` key. Refused with `E_OWN_ELEMENT_RELEASE`.                                                                                                        |
| `reject/set-element.hew`            | HashSet                              | A linear type as a `HashSet` element. Refused with `E_OWN_ELEMENT_RELEASE`.                                                                                                    |
| `accept/closure.hew`                | move closure                         | A `move` closure capturing a value: called to consume it, abandoned, and live at a fault.                                                                                 |
| `reject/closure-erased.hew`         | move closure                         | A closure capturing a value, erased to a plain function type. Refused with `E_OWN_LINEAR_ERASURE`.                                                                        |
| `accept/receiver-abandon-self.hew`  | receiver protection                  | `abandon(self)` in an ordinary consuming method runs the action once.                                                                                                     |
| `accept/receiver-field-moved.hew`   | receiver protection                  | A consuming method faults after moving a field out of its receiver: the field is abandoned once and the receiver, already being consumed, is not.                         |
| `accept/receiver-passed-on.hew`     | receiver protection                  | A consuming method passes its receiver on to a callee that faults: the receiver is an ordinary value from then on and is abandoned once.                                  |
| `accept/state-fields-crash.hew`     | actor state fields                   | Actor state held as `Option`, `Vec` and map fields, released when a handler crashes.                                                                                      |
| `accept/state-fields-stop.hew`      | actor state fields                   | Actor state held as `Option`, `Vec` and map fields, one value taken out and replaced, the rest released by `stop`.                                                        |
| `accept/state-fields-terminate.hew` | actor state fields                   | Actor state held as `Option`, `Vec` and map fields, one value taken out and replaced, the rest released by `terminate`.                                                   |
| `accept/generator-cancel.hew`       | generator                            | A generator held by a task cancelled by its scope's deadline.                                                                                                             |
| `accept/generator.hew`              | generator                            | A generator holding a value: run to its end, abandoned unfinished, and destroyed by a fault.                                                                              |
| `reject/generator-dropped.hew`      | generator                            | A generator holding a value, dropped unfinished. Refused with `E_MUST_CONSUME`.                                                                                           |
| `accept/stream.hew`                 | stream                               | A `Stream<Txn>` read to its end, and one faulted mid-read: the value in hand and the values still queued are abandoned once each.                                         |
| `reject/stream-break.hew`           | stream                               | `break` out of a `for` loop over a `Stream<Txn>` that may still hold values. Refused with `E_MUST_CONSUME`.                                                               |
| `accept/select-loser.hew`           | select                               | A `select` whose losing arm is work holding a value, and one whose losing arm is a call that would deliver a value as its reply.                                          |
| `accept/task-result.hew`            | task with a linear result            | A task whose result is a value: awaited and consumed, abandoned, and cancelled by a deadline before it finishes.                                                          |
| `reject/task-dropped.hew`           | task with a linear result            | A task with a linear result, neither awaited nor abandoned. Refused with `E_MUST_CONSUME`.                                                                                |
| `accept/send-stop-race.hew`         | send racing stop                     | Sends racing their receiver's stop, many times over: each payload is committed by the handler or abandoned undelivered, exactly once.                                     |
