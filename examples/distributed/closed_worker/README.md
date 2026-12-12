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

The coordinator and workers A and B each declare the published version in
their own `hew.toml` and run `hew install --offline` against the local registry.

```toml
[dependencies]
contract = "0.1.0"
```

Each build uses an empty Hew home and its own installed dependencies. The
other packages use local revisions of the public module to test compatibility.

| Package             | Entry point                        | Implementation                     | Contract                                  |
| ------------------- | ---------------------------------- | ---------------------------------- | ----------------------------------------- |
| `demo_coordinator`  | [coordinator.hew](coordinator.hew) | No worker code                     | Emitted module                            |
| `demo_next`         | [next.hew](next.hew)               | No worker code                     | Requires `capacity()`                     |
| `demo_a`            | [worker.hew](worker.hew)           | [engine.hew](engine.hew)           | Emitted module                            |
| `demo_b`            | [worker.hew](worker.hew)           | [alternative.hew](alternative.hew) | Emitted module                            |
| `demo_upgraded`     | Same as B                          | Same as B                          | Adds `capacity()`                         |
| `demo_incompatible` | Same as B                          | Same as B                          | Changes `Operand.value` from `@1` to `@9` |

Workers A and B use different private state and handler order. Each registers
its name for discovery and offers a grant to the coordinator. The coordinator
needs that grant to call the worker.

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
DONE upgraded 5 64
REFUSED incompatible
DONE B 6 81
READY next
REFUSED B missing capacity
DONE capacity=1 7 100
DONE upgraded 8 121
STOP B calls=4
STOP upgraded calls=3
STOP incompatible calls=0
```

The coordinator keeps running unchanged throughout. It can use the upgraded
worker’s original operations. It refuses the changed nested tag while acquiring
the grant, before any job runs there. B still completes job 6.

## Upgrade and roll back the coordinator

The second coordinator requires `capacity()`. B has a handler with that
name, but its public contract omits it. The second coordinator refuses B
without sending it a job. The upgraded worker grants access to the new
coordinator separately. It reports one available slot and completes job 7.

The launcher stops the new coordinator and sends traffic back to the first.
Job 8 uses the original handle to the same running worker. Its final count
of three includes jobs 5, 7 and 8 across both coordinator versions.

The launcher checks each event and exits with an error on a mismatch or
timeout. Run `cargo test -p hew-cli --test closed_worker` for the repository
acceptance test.
