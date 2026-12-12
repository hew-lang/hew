# Run a worker without sharing its implementation

From the repository root, with Hew and Python 3.9 or later on your path, run

```sh
python3 examples/distributed/closed_worker/run.py
```

On Windows, use `py -3` in place of `python3`. Pass `--hew PATH` to choose a
compiler. For a development build, set `HEW_STD` to the absolute path of this
checkout’s `std` directory. The launcher uses only the Python standard library.
It creates a temporary cluster authority, enrols each node separately, runs
the binaries over loopback TCP and removes the temporary packages on exit.

## What each package gets

The launcher copies [reference.hew](reference.hew) into a temporary publisher
directory. It configures the example’s author and licence in the publisher’s
Hew home and points the local registry at a separate directory. It then runs

```sh
hew wire emit reference.hew --actor Worker --package contract
cd contract
hew key generate
hew publish --local
```

The launcher compares the generated module with [contract.hew](contract.hew)
and removes the publisher directory, including the signing key, before building
any clients. The archive contains the public module, README, operation
identities in `contract.json` and `hew.toml`.

The first coordinator, A, B and the upgraded and fallible workers declare the
published version in `hew.toml` and run `hew install --offline` against the
local registry.

```toml
[dependencies]
contract = "0.1.0"
```

Each build uses an empty Hew home. The first coordinator uses the published
interface. The second gets a standalone interface emitted from the upgraded
worker. The launcher gives the incompatible worker a copy of the original
module with a single changed field tag.

## Compare the offline and live decisions

For each pairing, the launcher runs `hew wire check engine.hew --against`
with the path to the interface the coordinator compiled. The workers then
run as separate processes using [worker.hew](worker.hew). Work starts on
[A](engine.hew), then moves to [B](alternative.hew).

| Worker                   | Coordinator                 | Offline check                           | Live result                          |
| ------------------------ | --------------------------- | --------------------------------------- | ------------------------------------ |
| B                        | [Original](coordinator.hew) | Exact match                             | Completes jobs 2, 3, 4 and 6         |
| [Upgraded](upgraded.hew) | Original                    | Extra operation allowed                 | Completes jobs 5 and 8               |
| B                        | [Next](next.hew)            | Missing `Worker.capacity`               | Refuses the grant                    |
| Upgraded                 | Next                        | Exact match                             | Reports one slot and completes job 7 |
| Incompatible             | Original                    | `Operand.value` moved from `@1` to `@9` | Refuses the grant, zero calls        |
| [Fallible](fallible.hew) | Original                    | `Worker.compute` added `fails string`   | Refuses the grant, zero calls        |

The upgraded worker declares `Worker: Compute + Status`. Both parents inherit
`Identity.name`. The emitted interface includes `name()` once. One actor
owns the mailbox and state for all three operations.

Each registration locates a node. The cluster credentials authenticate the
peer, and the worker explicitly offers that peer a grant. Only then does the
coordinator check whether the offered operations satisfy its interface.
The launcher expects `ServiceError.Incompatible` for a mismatch. A discovery,
peer or grant error fails the example. The detailed schema differences in
the table come from the local files supplied to `hew wire check`.

## What to look for

The coordinator starts alone. The launcher starts A, waits for its first
result, then starts B. Once A enters the third job the launcher kills A.
The coordinator receives a connection error and sends the same job ID to B.
Squaring a number is safe to repeat. A lost reply leaves the original
outcome unknown, so a job with external effects would need its own protection
against duplicate work.

```text
READY coordinator
DONE A 1 16
DONE B 2 25
IN_FLIGHT A 3
RETRY 3
DONE B 3 36
DONE B 4 49
REFUSED incompatible
REFUSED fallible
DONE upgraded 5 64
DONE B 6 81
READY next
REFUSED B missing capacity
DONE capacity=1 7 100
DONE upgraded 8 121
STOP B calls=8
STOP upgraded calls=6
STOP incompatible calls=0
STOP fallible calls=0
```

Each job makes two calls, one to `name()` or `capacity()` and one to
`compute()`. The workers count both so even an unexpected query changes
the final total. After both refusals the same listener accepts a new
connection from the upgraded worker for job 5. B then completes job 6
through its original grant.

## Upgrade and roll back the coordinator

The second coordinator requires `capacity()`. B has a handler with that
name, but its public contract omits it. The second coordinator refuses B
without sending it a job. The upgraded worker grants access to the new
coordinator separately. It reports one available slot and completes job 7.

The launcher stops the new coordinator and sends traffic back to the first.
Job 8 uses the original handle to the same running worker. Its six calls
cover jobs 5, 7 and 8 across both coordinator versions.

The launcher checks each event and exits with an error on a mismatch or
timeout. Run `cargo test -p hew-cli --test closed_worker` for the repository
acceptance test.
