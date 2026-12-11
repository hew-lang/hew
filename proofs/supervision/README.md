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
- each fault record gets exactly one ruling, and an open record always has an
  authority that will rule on it;
- a stopping tree publishes no restart, and its roles read Gone;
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
lists every step's action and the state fields it changed. `traces/` keeps the
counterexample for each rule that fails on this branch's runtime; a parallel
TLC run may find a different but equivalent one.

## Guarantees

`checks.json` names each model's constants and the property every check
expects. A rule must hold on its model. A mutation check must be rejected with
a counterexample for the property it names, on a model where that property
holds unmutated.

| Model               | Tree and bounds                                                                                                                                     | Distinct states |
| ------------------- | --------------------------------------------------------------------------------------------------------------------------------------------------- | --------------- |
| `flat_one_for_one`  | R over a (permanent), b (transient), c (temporary); intensity 2 within 1 tick; 2 ticks; 3 crashes; 1 role stop; 1 constructor suspension; root stop | 1,451,191       |
| `flat_one_for_all`  | as above, `one_for_all`                                                                                                                             | 4,879,369       |
| `flat_rest_for_one` | as above, `rest_for_one`                                                                                                                            | 4,965,965       |
| `nested_hooks`      | R over N (transient) and c; N over a, b; every crash hook may answer Restart, GiveUp or Escalate; intensities 1 and 1; 1 tick; 2 crashes            | 2,437,224       |
| `nested_budget`     | R over N and c; N's intensity 0, so every crash below N escalates; 2 crashes; no role stops                                                         | 13,014          |
| `nested_stop`       | R over N (transient) and c; 1 crash; 2 role stops, so `stop(R.N)` can meet N's own restart                                                          | 367,076         |
| `live_*`            | flat, weak fairness on every supervisor, teardown, construction and terminal step; no clock; 1 or 2 crashes                                         | 348 to 3,103    |
| `send_restart`      | one role, 2 callers, 2 crashes, budget 2 (`RoleSend.tla`)                                                                                           | 492             |

Properties per model: `IntensityBound`, `EscalateAtMostOnce`,
`OneRulingPerRecord`, `NoRestartAfterCancel`, `StoppedRoleStaysStopped`,
`StoppingTreeIsGone`, `StrategyRestartsItsRoles`, `TemporaryNeverRestarted`
and `EveryOpenRecordHasAnOwner`. Liveness under weak fairness:
`EveryRecordSettles`, `CrashIsRuled` (a crashed role is ruled Live or Gone) and
`ShutdownCompletes`. Calls: `NoFalseDead`, `AtMostOnce`,
`NoDeliveryToAnotherIncarnation` and `EveryCallAnswered`.

Mutation witnesses, each rejected: `budget_le` and `window_exclusive`
(intensity), `no_running_check` (escalation), `no_publish_cancel_check`
(restart after cancel), `settle_joined_twice` (one ruling), `rest_prefix`
(strategy), `restart_temporary`, `ending_not_gone`, `stop_restarts`,
`no_group_wake` (liveness), and `rerun`, `redeliver` and `drop_fallback` for
calls. `EveryOpenRecordHasAnOwner`, `EveryRecordSettles`, `CrashIsRuled` and
`NoFalseDead` fail on the unmodified runtime. Each also has a fix variant on
which it must hold, so none of them is unsatisfiable by construction:

- `fix_find_detached_record` (finding B);
- `fix_classify_by_incarnation` (finding A, the rule `answer_unrun` already
  applies).

## Findings

Each failing rule is named in `checks.json` with the finding below. Runtime
confirmation used `hew run` with the compiler built at this branch's base, and
compared each program against a control that removes the race.

- **A. A returning role answers Dead** (`NoFalseDead`). A call resolves the
  crashed or vacant occupant and is refused Closed. It then classifies the
  refusal by reading the ruling (`mailbox_native.rs:332-339`,
  `actor_call_native.rs:246`, `reply_channel_native.rs:444-452`). If the
  replacement was published in between, the ruling reads Live, not Returning,
  so the call gets `ActorError.Dead` for a permanent role that never went
  Gone. Confirmed: two callers polling a permanent role through 300 restarts
  saw 10, 13 and 14 Dead answers in three runs; the control saw 0.
  `answer_unrun` (`actor_call_native.rs:282`) already treats Live with another
  incarnation as Restarting; the admission paths do not. This is a disagreement
  between the code and spec §5.10.3.
- **B. A crashing child taken from its slot opens a second fault record**
  (`EveryOpenRecordHasAnOwner`, `EveryRecordSettles`, `CrashIsRuled`). The
  crash frame opens record k1 and marks the roles its strategy takes
  (`role.rs:677-760`). If a group restart or teardown takes the child's slot
  before its terminal edge (for example while its `#[on(crash)]` hook runs),
  `publish_crash_fault_record` no longer finds the occupant. It opens record
  k2 (`free.rs:2995-3001`), whose event finds no slot and is settled
  unrecovered (`restart.rs:971-987`).
  - Confirmed at runtime, group case: with `one_for_all`, a's hook sleeping
    300 ms and b crashing meanwhile, both roles return, but the program exits
    1 in three of three runs. The control without the sleep exits 0. Spec
    §5.3 has a's crash join the group restart, so this is code against the
    spec.
  - The teardown case exits 1, as spec §5.10 requires.
  - Model only: in the model k1 and its pending marks stay open, so the
    marked roles read Returning for ever. At runtime `restarted` returned for
    both roles, and I found no step that settles k1 (`take_child_slot_by_identity`
    and `faulted`/`settled` in `role_book.rs` match the model). Either the
    run missed the window, or the model lacks a settlement. Treat this part as
    unconfirmed.
  - With `fix_find_detached_record`, the terminal edge finds the crash frame's
    record by incarnation, and all three rules hold. That is the recommended
    fix.
- **C. Hook Escalate escalates twice** (`EscalateAtMostOnce` on
  `nested_hooks`). An `Escalate` answer sends the failure to the parent but
  does not stop the nested supervisor (`restart.rs:831-850`). A second
  escalating crash escalates again. The parent restarts N on the first, and
  the second fails the token check and is settled unrecovered
  (`lifecycle.rs:96-105`). Confirmed: two escalating crashes under one N leave
  both roles restored, yet the program exits 1 in three of three runs; one
  crash exits 0. Code against spec §5.5 and §5.8.
- **D. A group restart rebuilds a temporary sibling**
  (`TemporaryNeverRestarted` on `one_for_all` and `rest_for_one`).
  `choose_roles` keeps every unspent role (`restart_policy.rs:21-48`), and the
  reconstruction builds them all. Confirmed: a temporary sibling's `init` runs
  again and it answers with fresh state. Spec §5.2 says a temporary child is
  never restarted, while §5.3 says `one_for_all` restarts all children. The
  spec is ambiguous here. I recommend OTP's reading: a group restart stops a
  temporary sibling and does not start it again.
- **F. A stopped transient sibling is rebuilt** (`StoppedRoleStaysStopped` on
  `one_for_all` and `rest_for_one`). `stop(sup.t)` rules t Gone while its stop
  drains. A sibling's group restart then takes t's slot, so t's stop event
  finds no slot and t is never spent. Reconstruction builds t again, and the
  role book stops the new incarnation at once (`role_book.rs:356-368`).
  Confirmed: with t's `#[on(stop)]` hook sleeping, `init t` and `stop t` run a
  second time; readers still see t Gone. Code against spec §5.2.
- **E. `stop(R.N)` during N's suspended construction restarts N**
  (`StoppedRoleStaysStopped` on `nested_stop`). The stop cancels N, its
  construction fails, and N ends as a crash and escalates
  (`restart.rs:95-110`, `mod.rs:2766-2793`). The parent's token for N is still
  current, so the parent charges its own budget and rebuilds N and its
  children before the role book stops them (`lifecycle.rs:82-113`). This is
  model-only. A program that stopped N while a child's `init` slept did not
  show the rebuild, so the window may need a construction that suspends inside
  publication. Same mechanism as F, plus a charge to the parent's budget.

## Structure and connection to production

One state record `st` holds the runtime state. Each action is one critical
section or one supervisor turn, and its comment cites the code it follows.

- `Crash` is the crash frame (`activation.rs:1919`, `role.rs:677`).
- `CrashEnd` is the terminal publication (`free.rs:2968`, `free.rs:3040`).
- `Dispatch` is one supervisor mailbox turn (`lifecycle.rs:225`). The
  construction buffer admits only `GroupRestart` while a constructor is
  suspended (`lifecycle.rs:115`).
- `BuildStep` and `ParkBuild` are `NativeReconstruction::poll` and its
  suspension (`native.rs:744-833`).
- `RoleStop` and `StopRoot` are role and supervisor stop requests
  (`role.rs:440`, `lifecycle.rs:889`).
- `TdStep` is `SupervisorTeardown::step` (`teardown.rs:638`).

## Working with failures

Read the `.trace` for the failing rule first. Then reproduce on the real
runtime with a small program whose crash hook, stop hook or `init` sleeps to
widen the window, and run it beside a control without the race. A fix to the
runtime should turn the named rule's check to `ok` without touching the model.
If the runtime changes what a step does, update the step and its citation in
the same change.

## Operating contract and limits

- **Trusted:** that each action matches the cited code's atomicity, and that
  a group stop of an occupant that has already ended completes at once. Role-book
  writes and roster updates are modelled as atomic with the step that makes
  them.
- **Not modelled:** restart backoff and delayed restarts,
  `simple_one_for_one` pools, circuit breakers, `stop:` bounds and kill
  escalation, link and monitor delivery, timers beyond an abstract tick, and
  more than two levels of supervision.
- **Bounds:** at most 3 crashes, 2 role stops, 1 constructor suspension and 2
  ticks. Liveness models drop the clock and role stops to stay finite.
- **Call model:** `RoleSend.tla` abstracts the supervisor to crash, vacate and
  install steps. It checks classification and delivery, not budgets.
