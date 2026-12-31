# Does Hew behave the same in a browser?

Yes, with one exception: a browser has less room for very deep calls than
native code, so they can fail sooner. When a Hew function finds too little stack at entry, it now reports
`StackOverflow` at the function's declaration. Callers can run cleanup and
a supervisor can restart a crashed actor.

The original comparison covered 3,901 acceptance programs. Of these, 3,769
matched native execution in Chromium, 17 exhausted the engine stack and
115 required unavailable services or had other documented differences.
We repeated the 17 cases with the new check. Ten matched in every browser
we tested. The [other seven](../hew-wasm-host/test/browser-stack-limited.txt)
make finite calls that can still exceed the space a worker provides.

## What we measured

On Linux x86-64, using the tree based on `e6a5a537ee`, we compiled Hew to
machine code and to WASI with LLVM. We also compiled to WASI with the browser
package. We ran both WASI outputs in Node 24.13 with identical inputs,
runtime and schedule. We required identical stdout, exit status and **all
stderr**. We then recompiled matching acceptance cases in Chromium 153 and
checked the same three outputs against LLVM.

| Input                                      | Compared | Matching executions before Chromium replay |
| ------------------------------------------ | -------: | -----------------------------------------: |
| Core acceptance                            |    3,901 |                                      3,786 |
| Hew tests and six standalone test programs |    1,413 |                                      1,333 |
| Other vertical-slice programs              |       13 |                                         11 |
| Other examples                             |      291 |                                        245 |
| Generated seeds                            |    5,000 |                                      5,000 |
| Boundary and hand-written probes           |      147 |                                        147 |

For native O0 and O2 we used the acceptance suite’s expectations and reran
661 cases with stderr, reports or discrepancies. On other inputs we compared
executions directly. Across targets we checked stdout, exit, ordered fault
kinds and positions, and program-end reports. Thread labels, backtraces and
log timestamps can differ. So can a program-end report on worker threads, where
the suite itself states that timing decides what the report says. The VM now supplies each reported fault’s location,
including actor crashes and secondary cleanup faults.

Each eligible `tests/hew` body ran in a fresh guest. We excluded 64 real-time
tests and one requiring generated arguments. We fixed missing imports,
fixtures, arguments and clock selection in the comparison.

Seeds 930000 through 934999 produced 4,975 distinct programs. Each ran on
native O2 and both WASI paths against predicted output and failures. The
first 500 and all 147 probes also ran on native O0, Wasmtime 47.0.2 and the
sandbox VM. They exercise numeric limits and conversions, ownership,
cancellation, scheduling, supervision, dispatch and large frames.

## What differed

Of 10,765 comparisons, 10,522 matched before Chromium replay. The other 243 are:

- **218 matching refusals** for [unavailable services](wasm-capability-matrix.md).
  Both checkers agreed on codes, messages, spans, notes, suggestions and edits.
- **Four examples** that are meant to fail the checker, and do.
- **Five [specified differences](specs/HEW-SPEC-2026.md)**. Two programs use
  pointer-sized literals too wide for wasm32 (§12.1). Two abandon a running
  foreign call. WASI “checks expiry before entry and cannot interrupt a running
  call” (§3.9.1). One shutdown report names a running handler on a native
  worker. On the single-thread driver the actor is waiting for its turn,
  so the report says `runnable` (§5.9.5).
- **16 platform differences** involving OS error numbers (nine), symbolic
  links, runtime counters, native backtraces, C package linkage, POSIX
  `usleep` and two 64-bit allocator declarations. LLVM emits modules the host
  cannot instantiate for those declarations. The browser compiler refuses them.

## Where the browser stops

In the original run, 1,285 of 1,301 WASI cases matched in Chromium. Of the
2,600 other cases, 2,485 matched in Node and 2,484 in Chromium. In all 17
engine stops, JavaScript caught an exception after the guest had lost
its stack. Even a WebAssembly exception handler around the call could
not recover those frames.

We retested the 17 on Linux x86-64 in Chromium 153, WebKit 26.6 and
Firefox 162, using a tree based on `59335388bd`. Of the 1,306 WASI cases
in that tree, 1,299 matched in Chromium and the seven finite cases matched
when replayed with more stack. The two deep trait-object
copies recovered their faults. The eight unbounded recursions produced
the expected cleanup, reports and monitor notifications. In particular,
[the unsupervised root](../tests/core-acceptance/cases/stack-overflow-unsupervised-root.hew)
now prints `main cleanup ran` and reports the declaration of `descend`.
A separate run with a shallower bounded walk exercised the crash hook,
the supervisor restart and another walk on the new actor.

In [the callback case](../tests/core-acceptance/cases/stack-overflow-callback.hew)
the next call alternates between `nest` and its closure. Native O0 ran
out of space entering the closure at 5:29, native O2 entering `nest` at
3:1. The comparison requires one of those two complete reports.

The [host](../hew-wasm-host/README.md#stack-exhaustion) tests the available
engine stack in a small chain of JavaScript calls. If these run out of room,
the check returns a failure to the guest while its frames are still live.
Both compilers retain the linear stack check. The browser compiler also
enters a coroutine directly, avoiding a second invocation of the same
body before its first suspension.

For a recursive integer walk in Chromium, this raised the measured limit
from 608 to 1,010 calls in the baseline tier and from 2,111 to 6,670 in the
optimized tier. The same old module kept its previous limits on the new
host. The probe needs room of its own, and the amount available depends
on the engine, its compilation tier and the function.

The remaining cases include three chains of 1,000 authored copies through
trait objects. The other four exercise a 10,000-call walk with map lookups,
the [depth floor](../tests/core-acceptance/cases/stack-depth-floor.hew),
a supervised actor and a wait at the bottom of a deep call. Some runs
finish after the engine optimizes the code. The browser still cannot
guarantee the floor in §2.2. A host stop fails the browser tests even when
it prints exactly the expected output. Only a located guest overflow in
one of these seven cases qualifies for a separate replay of the same
bytes on a Node worker with a 256 MiB stack.

## Reproduce

With the [test prerequisites](../hew-browser-compiler/README.md#tests),
run `make browser-parity BROWSER_PARITY_PROOF=quick` for 147 fixed probes
and 32 seeds. Use `make browser-compiler-cases` for the WASI corpus in
Chromium. The nightly comparison, `make browser-parity`, includes the
remaining acceptance programs and saves observations in
`target/browser-parity.json`.
