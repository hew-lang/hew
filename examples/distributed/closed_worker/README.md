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
hew pkg key generate
hew pkg publish --local
```

The launcher compares the generated module with [contract.hew](contract.hew)
and removes the publisher directory, including the signing key, before building
any clients. The archive contains the public module, README, operation
identities in `contract.json` and `hew.toml`.

The first coordinator, A, B and the upgraded and fallible workers declare the
published version in `hew.toml` and run `hew pkg install --offline` against the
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

Each worker uses the coordinator as a seed and publishes its actor with
`.Cluster` visibility. The node retries an interrupted handshake and
advertises the publication when the session opens. The coordinator waits
for the name to appear and calls `Node.lookup<Worker>(name)`. At
lookup the worker checks the coordinator's contract before granting a
handle. The launcher expects `LookupError.TypeMismatch` for incompatible
contracts. A worker that stops answering for a few seconds is declared dead,
and a lookup in flight reports `LookupError.Partition`. Both coordinators look
workers up through [`workers.acquire`](workers.hew). After a `Partition` it
watches membership until the worker is Alive again, pauses briefly and repeats
the lookup. Each coordinator's 60-second deadline bounds that wait. Other lookup failures fail
the example. The schema differences in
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
CONNECTED next
REFUSED B missing capacity
CONNECTED next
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
without sending it a job. The second coordinator looks up the same
publication and gets an independent handle. It reports one available slot and completes job 7.

The launcher stops the new coordinator and sends traffic back to the first.
Job 8 uses the original handle to the same running worker. Its six calls
cover jobs 5, 7 and 8 across both coordinator versions.

The launcher checks each event and exits with an error on a mismatch or
timeout. Run `cargo test -p hew-cli --test suite closed_worker::` for the repository
acceptance test.

## Drain and retire one view

Run the smaller retirement trial with

```sh
python3 examples/distributed/closed_worker/run.py --retire
```

Use `--hew PATH` for the two clients and optionally `--provider-hew PATH`
for the provider. When comparing installed SDKs, leave `HEW_STD` unset so
each compiler finds its own standard library. The launcher creates three
independent packages. Each client gets its own emitted `Worker` interface
and no provider implementation.

The [provider](retire/provider.hew) keeps one upgraded engine running.
Both views declare `compute(value: i64) -> i64 fails string` so the
provider can decline a job before it reaches the engine. The
[updated view](retire/updated.hew) adds `capacity()`. The launcher checks
compatibility in both directions, then matches the node ID printed by
each client to the peer the provider authenticated. The legacy client gets
a session export. The updated client looks up a publication restricted to
its node ID.

1. The [original view](retire/original.hew) admits job 9 and waits on a
   stream. The provider stops admitting original jobs and reports one
   outstanding call. Job 10 returns 100 through the updated grant while
   job 9 is still waiting.
2. The launcher releases job 9 and waits for its client to receive 81.
   The same client tries job 12 and receives the declared `draining`
   error. The grant still works at this point.
3. With zero outstanding calls, the provider closes only the original
   export. The old handle now returns `RoutingFailed` both before and
   after a fresh TCP connection to the same client. A separate read-only
   grant lets that client verify that only two requests reached the old
   view, the admitted job and the declined one.
4. The other client completes job 11 with 121 through its existing
   handle. The engine saw four calls in total, three jobs and one
   capacity query.

The admission check and the wait for the reply belong to this application.
Closing the export revokes access. It does not drain jobs for the provider.

## Recover an order after losing its reply

What if the job changes stock? Run the same recovery with an inventory
that starts at ten units.

```sh
python3 examples/distributed/closed_worker/run.py --recover
```

Three orders arrive together. The [coordinator](reservations/dispatch.hew)
has two slots in its [inbox](reservations/inbox.hew). It saves orders 27
and 29 in a single write before printing the first `QUEUED`. Order 30
gets `BUSY` and stays with the caller. A single order gets its own write
immediately, even when a slot remains free.

The [worker](reservations/engine.hew) reserves two units for order 27.
It writes the new balance and a receipt together with `fs.write_atomic`.
The launcher kills the worker after the commit and before the reply.
The coordinator sees `CallOutcome.Unknown`. Now the launcher kills the
coordinator too.

Watch the restarted coordinator load both orders from its own file.
It sends the first order's original number and quantity to the replacement
worker, which reads the committed receipt. Only then does the coordinator
remove order 27 from its inbox. Order 29 stays queued. The launcher reads
both files to check what survived.

Follow both upgrade orders in the output. The launcher builds each
binary once. The newer coordinator gets both published interfaces.

**Worker first.** The newer interface needs `available()`. The original
worker keeps that operation private, so the first attempt prints
`REFUSED warehouse missing available`. Once the replacement publishes it,
the new coordinator can check stock and reserve order 28. Stop that
coordinator and the restarted one places order 29 with its own grant.
Four units remain. Asking for order 27 again still returns eight, the
balance when it committed. Changing the quantity returns an error.
The caller resubmits order 30 after rollback. Three units remain.

**Coordinator first.** The [new coordinator](reservations/next.hew) uses
the original contract to reserve order 31. Two units remain. It keeps
reading orders while it waits for the next worker. Watch the first three
requests arrive while no worker owns the file.

```text
QUEUED 32
QUEUED 31
BUSY 33
```

The caller sends orders 33 through 48 in one burst. All sixteen get
`BUSY`. The two saved orders stay in place until the worker replies.
The upgraded worker reserves one unit for order 32. Replaying order 31
returns its original receipt for two units remaining. The new
`available()` operation confirms the balance is still one.

While the worker rolls back, the caller submits order 33 again and asks
for the receipt for order 32. The warehouse has the same node identity
and a new incarnation. The old handle returns `Dead`. With a grant for
the [new session](reservations/reconnect.hew), order 33 takes the last
unit and order 32 still returns one.

With stock at zero, the caller keeps asking for earlier receipts, waiting
for each reply before sending the next request. The launcher verifies
each original balance, both empty inboxes, all seven receipts and the
worker call counts. It reports time to the first reply after restart,
upgrade and rollback, and the time for the steady requests.

This example gives one actor exclusive access to the inventory file.
The launcher waits for each worker to exit before handing the file to
its successor. For concurrent writers, put the unique order key, receipt
and stock update in one database transaction. Preserve the receipt for
as long as callers can retry.
