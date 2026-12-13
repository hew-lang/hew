# Supervision protocol

`Supervision.tla` models the supervisor runtime in
`hew-runtime/src/supervisor/` as it is implemented today. It covers restart
budgets, the four strategies' group restarts, crash hooks, escalation, role
requests, supervisor teardown and fault records. `RoleSend.tla` models calls
through a role while that role restarts. TLC checks every property on small
trees, and each rule that can be broken has a deliberate defect TLC must
reject.

The rules are those of spec §5, §5.8, §5.10 and §9.2:

- restart intensity is never exceeded within its window;
- a supervisor escalates once;
- each fault record gets exactly one ruling (handled, accepted as the
  program declared it, or unrecovered), and an open record always has an
  authority that will rule on it;
- an `Escalate` answer past a top-level supervisor fails and stops its tree;
- no record is ruled unrecovered while a restart that brings its role back
  is in flight;
- a stopping tree publishes no restart, and its roles read Gone;
- a requested stop is not a failure: a supervisor whose stop was requested
  never escalates, and a stop requested while it restarts a crashed child is
  held until that restart settles;
- a `terminate` is never held: it cuts the restart it meets;
- a shutdown request or a signal waits for no restart: it cancels a
  replacement still in its `init` and applies at once the stops held behind
  it, while `main` returning cuts nothing and a restart under way finishes;
- a crash hook's `GiveUp` leaves its role down, also when a group restart
  took the role while the hook ran;
- each strategy restarts exactly the children it names;
- a stopped or temporary child does not come back;
- a call never hears Dead from a role that is returning, and runs at most
  once, only in the incarnation that admitted it.

## Running

```sh
make prove-supervision          # every check; exits 1 while a rule fails
make prove-tla                  # both TLA+ protocols, recorded as evidence
python3 proofs/tla_check.py proofs/supervision/checks.json --only nested_hooks
```

`TLA2TOOLS` names `tla2tools.jar`. It defaults to
`~/.local/share/tlaplus/tla2tools.jar`, and CI installs the pinned v1.7.4 jar
with `.github/actions/setup-tla`. TLC output and one counterexample per
violated property go to `proofs/target/tla/supervision/`. Each `.trace` file
lists every step's action and the state fields it changed.

## Guarantees

`checks.json` names each model's constants and the property every check
expects. A rule must hold on its model. A mutation check must be rejected with
a counterexample for the property it names, on a model where that property
holds unmutated.

| Model                        | Tree and bounds                                                                                                                                                                   | Distinct states |
| ---------------------------- | --------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- | --------------- |
| `flat_one_for_one`           | R over a (permanent), b (transient), c (temporary); intensity 2 within 1 tick; 2 ticks; 3 crashes; 1 role stop; 1 constructor suspension; root stop, `main`'s return, program end | 18,542,680      |
| `flat_one_for_all`           | as above, `one_for_all`                                                                                                                                                           | 4,590,370       |
| `flat_rest_for_one`          | as above, `rest_for_one`                                                                                                                                                          | 4,986,021       |
| `group_hooks`                | flat `one_for_all`, b permanent; every crash hook may answer Restart, GiveUp or Escalate; 1 tick; 2 crashes; no role stops                                                        | 227,534         |
| `nested_hooks`               | R over N (transient) and c; N over a (permanent) and b (temporary); every crash hook may answer Restart, GiveUp or Escalate; intensities 1 and 1; 1 tick; 2 crashes               | 5,374,205       |
| `nested_budget`              | R over N and c; N's intensity 0, so every crash below N escalates; 2 crashes; no role stops                                                                                       | 46,884          |
| `nested_stop`                | R over N (transient) and c; N over a and b (temporary); 1 crash; 2 role stops, so `stop(R.N)` can meet N's own restart and be held behind it; `main`'s return                     | 3,147,212       |
| `live_one_for_*`             | flat, weak fairness on every supervisor, teardown, construction and terminal step; no clock; 1 or 2 crashes                                                                       | 848 to 6,279    |
| `live_nested_hooks`          | as `nested_hooks` with b permanent, under the same fairness; no clock, role stops or suspensions                                                                                  | 92,242          |
| `live_nested_stop`           | R over N and c, N over a and b (temporary), under the same fairness; 1 crash, 1 role stop, 1 suspension, so `stop(R.N)` can be held behind N's restart                            | 23,950          |
| `live_end`                   | as `live_one_for_all_single`, where a replacement's `init` may never finish before the program's end; `main`'s return                                                             | 1,978           |
| `live_nested_end`            | as `live_nested_stop`, where a replacement's `init` may never finish before the program's end; `main`'s return                                                                    | 58,582          |
| `init_fault_group`           | flat `one_for_all`, all permanent; 1 crash; up to 3 replacements fault in `init`; intensity 2; 1 suspension                                                                       | 27,667          |
| `init_fault_nested`          | R (intensity 2) over N (`one_for_all`, intensity 1) and c; 1 crash; up to 3 faults in `init`, of N's children or of N's own rebuild                                               | 9,366           |
| `live_init_fault`            | as `init_fault_nested`, under weak fairness; no clock                                                                                                                             | 2,644           |
| `live_nested_stop_permanent` | as `live_nested_stop` with N permanent, so a stopped N is restarted; 1 fault in `init`                                                                                            | 47,536          |
| `send_restart`               | one role below a nested supervisor, 2 callers, 2 crashes or subtree ends, budget 2 (`RoleSend.tla`)                                                                               | 449             |

Properties per model: `IntensityBound`, `EscalateAtMostOnce`,
`OneRulingPerRecord`, `NoRestartAfterCancel`, `StoppedRoleStaysStopped`,
`StoppingTreeIsGone`, `StrategyRestartsItsRoles`, `TemporaryNeverRestarted`,
`EveryOpenRecordHasAnOwner` and `NoRecordLostToARestart`; on the nested models
`RequestedStopIsNotAFailure`, on `nested_stop` `HeldStopRecovers`, and on the
hook models `GiveUpStaysDown`, and on the flat, `group_hooks`, `nested_stop`,
`live_nested_hooks` and `live_nested_stop` models `RootStopWaits`, and on
`group_hooks` and `nested_stop` `TerminateCuts` (`terminate(R)` and
`terminate(R.N)` take effect at once). `nested_budget` has no role stops, so it
does not check `StoppedRoleStaysStopped`. The fairness is stated over a guard
for each fair action, and `FairGuardsExact` checks on every fair model, and
under each mutation checked there, that the guard holds exactly where the
action is enabled. Liveness under weak fairness:
`EveryRecordSettles`, `CrashIsRuled` (a crashed role is ruled Live or Gone),
`ShutdownCompletes`, `HeldRootStopApplies` (a held stop of R applies),
`HeldStopSettles` (a held stop of N applies, or the tree's stop takes it over)
and, on `live_end` and `live_nested_end`, `EndDoesNotWait` (after the
program's end no `init` stays stuck and no stop stays held). On the flat,
`nested_stop` and end models, `EndAppliesHeldStops`: in the step a shutdown or
a signal arrives, no stop is still held over a running supervisor unless
another stop already ends it. On `flat_one_for_one`, `nested_stop` and the end
models, where `MainReturn` lets `main` return first, `MainReturnCutsNothing`:
until a shutdown or a signal arrives, no construction is cut. On the `init_fault` models, `InitFaultCharged` (each retry of a replacement that
faulted in `init` is a charge) and `InitFaultRetriedWithinIntensity` (a fault
in `init` makes the supervisor give up only when its intensity is spent). On
`live_nested_stop_permanent`, `StoppedNestedIsRuled`: a nested supervisor that
stopped by request, held or not, is ruled on by its parent. Calls: `NoFalseDead`, `AtMostOnce`, `NoDeliveryToAnotherIncarnation`
and `EveryCallAnswered`.

Mutation witnesses, each rejected: `budget_le` and `window_exclusive`
(intensity), `no_running_check` (escalation), `no_publish_cancel_check`
(restart after cancel), `settle_joined_twice` (one ruling), `rest_prefix`
(strategy), `restart_temporary`, `ending_not_gone`, `stop_restarts`,
`no_group_wake` (liveness), `nested_left_running` (`ShutdownCompletes`),
`root_held_never_applies` (`HeldRootStopApplies`), `held_stop_never_applies`
(`HeldStopSettles`), `init_fault_uncharged` (`InitFaultCharged`), and `rerun`, `redeliver` and `drop_fallback` for calls.
Each of these keeps a rule the runtime once broke from returning:

| Mutation                      | Rule it breaks                                    | What it restores                                                                     |
| ----------------------------- | ------------------------------------------------- | ------------------------------------------------------------------------------------ |
| `classify_by_ruling`          | `NoFalseDead`                                     | a refusal classified by the ruling read afterwards, so a returning role answers Dead |
| `detached_new_record`         | `EveryOpenRecordHasAnOwner`, `EveryRecordSettles` | a second record for a crashing child whose slot a group took                         |
| `no_group_join`               | `NoRecordLostToARestart`                          | that child's crash settled unrecovered instead of joining the group                  |
| `hook_escalate_keeps_running` | `EscalateAtMostOnce`                              | an `Escalate` hook answer that leaves its supervisor running                         |
| `no_hand_over`                | `NoRecordLostToARestart`                          | a crash under an escalated supervisor settled unrecovered instead of joining         |
| `group_restarts_temporary`    | `TemporaryNeverRestarted`                         | a group restart that starts a temporary sibling again                                |
| `group_restarts_stopped`      | `StoppedRoleStaysStopped`                         | a group restart that starts a sibling stopped by request again                       |
| `stop_during_build_escalates` | `RequestedStopIsNotAFailure`                      | `stop(R.N)` during N's restart escalating, so R rebuilds N and charges its budget    |
| `group_rebuilds_given_up`     | `GiveUpStaysDown`                                 | a group restart that starts a role whose hook answered `GiveUp` again                |
| `close_before_ruling`         | `NoFalseDead`                                     | a subtree end that closes a role to callers before writing its ruling                |
| `stop_not_held`               | `HeldStopRecovers`                                | `stop(R.N)` cutting N's restart after a crash, so the crash is left unrecovered      |
| `root_stop_not_held`          | `RootStopWaits`                                   | `stop(R)` cutting R's restart after a crash, so the crash is left unrecovered        |
| `late_crash_unrecovered`      | `NoRecordLostToARestart`                          | a taken child's crash, reported after its group started the role again, unrecovered  |
| `terminate_held`              | `TerminateCuts`                                   | `terminate` held behind a restart like `stop`, so it waits on a replacement's `init` |
| `end_waits_for_init`          | `EndDoesNotWait`                                  | the program's end waiting for a restart whose `init` never finishes                  |
| `end_skips_held_stops`        | `EndAppliesHeldStops`                             | the program's end cutting the restart but leaving its held stops to wait for it      |
| `main_return_cuts`            | `MainReturnCutsNothing`                           | `main` returning cutting a restart still in its `init`, as a shutdown does           |
| `init_fault_gives_up`         | `InitFaultRetriedWithinIntensity`                 | a replacement's fault in `init` ending the restart with intensity left               |
| `held_stop_no_notify`         | `StoppedNestedIsRuled`                            | a held `stop(R.N)` applied without telling R, so a permanent N never comes back      |

## Structure and connection to production

One state record `st` holds the runtime state. Each action is one critical
section or one supervisor turn, and its comment cites the code it follows.

- `InitFault` is `restart.rs` `answer_faulted_replacement`, for an actor's
  `init` and for a nested supervisor's rebuild.
- `Crash` is the crash frame (`activation.rs:1919`, `role.rs:724`).
- `CrashEnd` is the terminal publication (`free.rs`
  `publish_supervised_crash_ruling` and `publish_terminal_notification`).
- `Settle` is `exit_status.rs` `settle_supervised_fault`, with the hand-over
  joins of `hand_over_subtree` and `join_handed_over`.
- `Dispatch` is one supervisor mailbox turn (`lifecycle.rs:241`). The
  construction buffer admits only `GroupRestart` while a constructor is
  suspended (`lifecycle.rs:132`).
- `BuildStep` and `ParkBuild` are `NativeReconstruction::poll` and its
  suspension (`native.rs:774-860`).
- `RoleStop` and `StopRoot` are role and supervisor stop requests
  (`role.rs:487`, `lifecycle.rs` `hew_supervisor_stop_native`).
  `RoleStopHeld` and `HeldStopApplies` are a stop of N that meets the pending
  mark of a crash below it: the role book holds it and applies it once the
  restart settles (`role_book.rs` `requested` and `settled`). `StopRoot`
  holds a stop of R the same way while one of R's roles holds a crash's mark
  and is not gone, and `RootHeldApplies` applies it (`lifecycle.rs`
  `hold_stop_for_restart` and `apply_held_stop`, signalled by the book write
  that settles the last mark). `TerminateRoot` and `RoleTerminateN` are
  `terminate`, never held (`lifecycle.rs` `hew_supervisor_terminate_native`,
  `role_book.rs` `requested`). `EndArrives` is a shutdown request or a
  termination signal (`program_end.rs` `request`, `end_arrived`,
  `cut_for_program_end`): it applies held stops and marks a construction
  suspended in `init` cut, which `BuildStep` then abandons (`native.rs`
  `poll`, `restart.rs` `advance_native_construction`). `MainReturns` is
  `main` returning (`program_end.rs` `finish_root`) on the models that set
  `MainReturn`; it cuts nothing.
  `StickBuild` is an `init` that never finishes. `EndProgram` stops R once the
  program's end arrived, taking over any restart, or once `main` returned and
  no restart or held stop remains.
- `TdStep` is `SupervisorTeardown::step` (`teardown.rs:638`).

## Working with failures

Read the `.trace` for the failing rule first. Then reproduce on the real
runtime with a small program whose crash hook, stop hook or `init` sleeps to
widen the window, and run it beside a control without the race. Under
`HEW_DETERMINISTIC=schedule=fifo` those sleeps run on virtual time, so the
reproduction is exact and can become a core acceptance case. When the runtime
changes what a step does, update the step and its citation in the same
change, and keep the old behaviour as a mutation the rule rejects.

## Operating contract and limits

- **Trusted:** that each action matches the cited code's atomicity, and that
  a group stop of an occupant that has already ended completes at once. Role-book
  writes and roster updates are modelled as atomic with the step that makes
  them.
- **Not modelled:** restart backoff and delayed restarts,
  `simple_one_for_one` pools, circuit breakers, `stop:` bounds and kill
  escalation, link and monitor delivery, timers beyond an abstract tick, and
  more than two levels of supervision.
- **Bounds:** at most 3 crashes, 3 faults in `init`, 2 role stops, 1 constructor
  suspension and 2 ticks. Liveness models drop the clock, and all but `live_nested_stop` and
  `live_nested_end` drop role stops, to stay finite.
- **Call model:** `RoleSend.tla` abstracts the supervisor to crash, vacate and
  install steps, plus the end of a nested supervisor above the role, whose
  ruling and close are separate steps (`SubtreeEnd`, `SubtreeClosed`). It
  checks classification and delivery, not budgets.
- **Cancellation during a synchronous constructor:** a stop of a supervisor
  that another thread publishes while that supervisor's restart turn polls a
  constructor that has not suspended is not modelled: `BuildStep` is atomic.
  Two guards cover that window: `group_restart_ruling` reads the supervisor's
  cancellation before it escalates a group that came back without its roles,
  and the parent declines an escalation from a nested role whose stop was
  requested (`stop_declined`). Hew source cannot open the window on demand,
  because a constructor that waits hands the group back to the supervisor's
  mailbox; only the runtime unit tests
  `a_restart_cancelled_by_a_requested_stop_does_not_escalate` and
  `an_escalation_from_a_stopped_nested_role_is_declined` exercise it.
