# Does Hew behave the same in a browser?

Yes, with one exception: very deep recursion can run out of the browser's own
stack, and Hew then can't run its cleanup. Nothing else that we compared
differs because of the browser compiler.

Of the 3,901 acceptance programs, **3,769 behaved in Chromium as they do as
machine code**, and 17 ran out of browser stack. The other 115 need a service that a
browser does not have, or behave differently on WebAssembly for a documented
reason.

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

Of the 1,301 existing WASI cases, 1,285 matched in Chromium. Of the 2,600
native-only cases, 2,485 matched in Node and 2,484 in Chromium.

Both Chromium and WebKit 26.6 exhausted the worker stack on 17 browser-compiled
programs. Chromium also stopped all 17 LLVM modules. WebKit completed seven
LLVM modules, including the 10,000-call floor. All 17 matched native O0 and
O2 in Node with a 256 MiB worker stack.

The host preserves earlier output, writes `hew: failure: StackOverflow (215)`
and exits 1. Four stops even matched all three outputs. The
host marker distinguishes them. Discarded calls cannot run defers, resource closes, crash
hooks, monitors or restarts. [This case](../tests/core-acceptance/cases/stack-overflow-unsupervised-root.hew)
prints `descending` everywhere, but the worker loses `main cleanup ran`.

Chromium’s baseline tier held 5,772 calls with eight live integer locals
and 469 with 256. Optimized code reached 21,167 for both. A guard set for the
worst case would reject calls that fit and still could not provide the floor in
§2.2. WebAssembly code cannot catch the exhaustion either: in V8 a `catch_all`
around the call never runs. We kept the existing check.

## Reproduce

With the [test prerequisites](../hew-browser-compiler/README.md#tests), run
`make browser-parity`. Unexpected results fail the command. Observations go
to `target/browser-parity.json`. Each pull request that can
change this behaviour runs 147 probes and 32 seeds, which took 34 to 60 seconds
locally. The full comparison runs every night. Locally it took 33.6 minutes
plus 5.8 minutes in Chromium.
