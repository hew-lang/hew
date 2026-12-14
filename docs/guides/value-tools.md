# Preview, commit, search and retain Hew values

| Task                          | Module                                               | Runnable example                                        | Expected result                                     |
| ----------------------------- | ---------------------------------------------------- | ------------------------------------------------------- | --------------------------------------------------- |
| Inspect one possible future   | [std.machine.preview](../../std/machine/preview.hew) | [preview.hew](../../examples/value_tools/preview.hew)   | The candidate is Held and the original remains Free |
| Accept a reviewed event       | [std.machine.plan](../../std/machine/plan.hew)       | [plan.hew](../../examples/value_tools/plan.hew)         | One committed confirmation                          |
| Find a failing event sequence | [std.machine.explore](../../std/machine/explore.hew) | [explore.hew](../../examples/value_tools/explore.hew)   | One event violates the property                     |
| Keep undo history             | [std.timeline](../../std/timeline.hew)               | [timeline.hew](../../examples/value_tools/timeline.hew) | Undo restores draft                                 |

## Set up the checkout

A stock Hew 0.13.1 installation predates these four modules. In the Hew repository root, point the compiler at the checked-out standard library for this shell.

```sh
export HEW_STD="$PWD/std"
hew run examples/value_tools/plan.hew
```

If you also use packages from the [ecosystem checkout](https://github.com/hew-lang/ecosystem), supply its root with `--pkg-path`. For example, run `hew run --pkg-path ../ecosystem main.hew` from this directory.

## Preview a machine

`preview.run(initial, event)` returns a result containing `next` and `report`. Try different events against the same starting value to compare independent outcomes. For a single path use `preview.sequence(initial, events)`. The report field then holds one report per event in order. An empty sequence keeps the starting state. A failed step returns its `MachineStepError` and discards the entire trial.

All three machine modules take a final optional `limit` argument, defaulting to 1024. This is the machine's stabilization limit per external input. The evaluator collects emitted values as data. Only the application can turn those values into actions.

## Review and commit a proposal

Use `plan.track(initial, valid, limit: 64)` to set a custom stabilization limit on both preview and commit. Each call starts at revision zero and uses `std.uuid.v4()` to identify the owner. Supply a valid initial state and a deterministic, side-effect-free validator. It runs on candidate states. Keep a single owner inside an actor or other serialized scope.

1. Read `owner.state()` or `owner.version()`. Call `owner.propose(event)` and inspect its read-only snapshots with `before()`, `after()`, `event()`, `report()` and `revision()`. Editing a returned value leaves the proposal unchanged.
2. Reject by dropping the proposal. To accept, authorize the event and call `owner.commit(proposal)` in a single turn. Commit checks both the owner ID and revision and evaluates the event and validator again. It ignores caller-provided snapshots and reports.
3. Dispatch outputs only from the successful commit report. Each successful commit advances the revision once, including an ignored event. Failure leaves state and revision unchanged.

Handle `Stale` by reviewing a fresh proposal, `Invalid` by revising the action and `Step(error)` by inspecting the evaluator failure. `Exhausted` prevents revision wraparound. A proposal from another owner returns `Stale` even if the revisions match. The owner ID prevents accidental cross-commit. The application must still authorize the action. Commit supplies no persistence or external delivery guarantee.

## Search for a counterexample

`explore.run(initial, events, valid, depth, max_states)` checks the root and then explores breadth first. Supply deterministic predicates and an ordered, finite list of events for each state. The first violation has a shortest trace for this generator. Ties follow event order. Replay the returned events from the initial value with the same per-step limit.

| Result                     | Meaning                                                   |
| -------------------------- | --------------------------------------------------------- |
| `Complete`                 | All generated paths ended without a violation             |
| `Violation(trace)`         | The property failed. An empty trace identifies the root   |
| `StepFailed(trace, error)` | The last event in the trace failed to evaluate            |
| `DepthLimit`               | At least one path could continue past the requested depth |
| `StateLimit`               | The next node would exceed the budget                     |

The root consumes one state. Negative depth and nonpositive state budgets return their corresponding limit. Every path counts, including revisits and ignored events. There is no state deduplication, so cycles require bounds. Memory depends on two adjacent breadth-first frontiers, the machine values and their full paths. Budgets do not bound callback work or the size of the event lists. Search covers a single machine and the supplied event domain.

## Keep a bounded history

`timeline.start(initial, capacity)` requires a positive capacity including the initial value. `record(value)` returns the next revision and evicts the oldest entry if full. An exhausted revision counter fails before editing history. `undo()` and `redo()` return false at the ends. Recording after undo drops redo entries without recycling their revision numbers. Copy the timeline before recording to keep both branches.

- `current()`, `revision()` and `checkpoint()` read the cursor. A checkpoint keeps both value and revision independently of eviction.
- `previous()` looks back one entry without moving. `at(revision)` searches all retained entries including redo.
- `changes_since(revision)` returns checkpoints strictly after the baseline through the cursor. An empty vector means no changes. An absent result means the baseline is unavailable on the active path.

For example, record revisions 1 and 2 and undo to revision 1. Then `at(2)` still finds a redo entry, `changes_since(2)` is absent and `changes_since(1)` returns an empty vector. Recording a new value creates revision 3, discards 2 and makes `changes_since(1)` return only revision 3. Once 1 is evicted, the same query is absent.

This vector-backed history stores full values. Lookup and eviction can take linear time in capacity. Use snapshot-capable values. A stored actor reference still points at a live actor. For selected departed subtrees see `std.machine.history`. For live subscribers see `std.machine.watch`.

## Reproduce tests and benchmarks

Run from the Hew checkout in Bash.

```sh
hew run examples/value_tools/plan.hew
hew test std/machine/plan.hew std/timeline.hew tests/hew/{preview,plan,explore,timeline}_value_test.hew
hew bench tests/hew/{preview,plan,explore,timeline}_value_bench.hew
```

The benchmarks measure one reservation preview, construction and proposal for one owner, a search through two outgoing events, and 32 history writes at capacity 16. Each uses the standard calibrated benchmark runner.
