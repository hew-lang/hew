# Exactly-once cleanup of linear values

**Rule:** every `#[linear]` value a checked program creates is finalized
exactly once: by an explicit consuming call, by delivery in a message, or by
its `#[on(abandon)]` action where a fault, cancellation or lost message leaves
no call to write. A heap-limited actor's cleanup is admitted up to its limit
plus the reserve while a failure is being settled.

Run `make prove-linear-cleanup`. It needs Lean 4.19 and nothing else. It runs
with the runtime proofs in the daily/manual advisory workflow; normal PRs do
not run it.

## What is proved

`LinearCleanup.lean` defines a small language for one actor: create a linear
value, consume it, send it, call something that may trap, branch, loop, and a
frame boundary that settles a fault. A fault or cancellation may strike before
any command, a consuming call may fault part-way, and a sent message may be
lost. Over every program and every terminating execution of that language:

1. `step_inv`: each identity issued is held once or finalized once, never both
   and never twice. This holds for programs the linear check would refuse.
2. `sound`: a normal exit holds exactly what the linear check computed, so a
   checked program ends holding nothing.
3. `exactly_once`: a checked program inside a frame boundary ends with every
   value it created finalized exactly once.
4. `cleanup_fits_open`, `closed_over_limit_refuses`, `alloc_bounded`: the
   reserve admits cleanup that fits under limit plus reserve, admits nothing
   to a closed account at its limit, and is never exceeded.

Two concrete executions of one program, one committing and one abandoning,
show the model is inhabited.

## What is trusted or missing

The proof is about the rules. Nothing connects the model to the checker, the
lowering or the runtime, so it shows the design is sound and does not show the
implementation follows it.

- Delivery counts as a finalization; the receiving actor's handling of the
  value is a separate run and is not composed with the sender's.
- Only terminating executions are covered.
- An abandonment action is atomic; a fault inside one is not modelled.
- Frame bodies are closed, so `fork` with a linear argument is not expressible.
- Receiver protection, collections and nested members, actor state, maps,
  trait-object erasure and generators are not modelled.
- The reserve theorems are arithmetic; they do not show that the actions of
  the first part run within the bound.
