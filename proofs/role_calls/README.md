# Calls through a restarting role

`RoleSend.tla` models calls through a supervised role while that role
restarts, or while a nested supervisor above it gives up and is restarted. It
checks the caller's side of spec §5.10.3:

- a call never hears Dead from a role that is returning;
- a request runs at most once, only in the incarnation that admitted it;
- every call is answered.

What the supervisor itself decides is not modelled here. The decision function
the runtime calls (`hew-runtime/src/supervision`) is explored directly, in
every ordering of small trees, by the `supervision::explore` tests.

## Running

```sh
make prove-role-calls
make prove-tla                  # both TLA+ protocols, recorded as evidence
python3 proofs/tla_check.py proofs/role_calls/checks.json --only live
```

`TLA2TOOLS` names `tla2tools.jar`. It defaults to
`~/.local/share/tlaplus/tla2tools.jar`, and CI installs the pinned v1.7.4 jar
with `.github/actions/setup-tla`. TLC output and one counterexample per
violated property go to `proofs/target/tla/role_calls/`. Each `.trace` file
lists every step's action and the state fields it changed.

## Guarantees

`checks.json` names each model's constants and the property every check
expects. A rule must hold on its model. A mutation check must be rejected with
a counterexample for the property it names.

| Model               | Bounds                                                   | Properties                                                    |
| ------------------- | -------------------------------------------------------- | ------------------------------------------------------------- |
| `send_restart`      | 2 callers, 2 crashes or subtree ends, 2 restarts allowed | `NoFalseDead`, `AtMostOnce`, `NoDeliveryToAnotherIncarnation` |
| `send_restart_live` | as above with 1 restart allowed, under weak fairness     | `EveryCallAnswered`                                           |

| Mutation              | Rule it breaks                   | What it does                                          |
| --------------------- | -------------------------------- | ----------------------------------------------------- |
| `classify_by_ruling`  | `NoFalseDead`                    | classifies a refusal by the ruling read afterwards    |
| `close_before_ruling` | `NoFalseDead`                    | closes a role to callers before writing its ruling    |
| `rerun`               | `AtMostOnce`                     | leaves a request queued after it ran                  |
| `redeliver`           | `NoDeliveryToAnotherIncarnation` | moves a dead incarnation's queue to its replacement   |
| `drop_fallback`       | `EveryCallAnswered`              | discards a dead incarnation's queue without answering |

## Limits

The model trusts that each action matches the atomicity of the code its
comment cites. The supervisor is reduced to crash, vacate and install steps,
plus the end of a nested supervisor above the role, whose ruling and close are
separate steps (`SubtreeEnd`, `SubtreeClosed`).
