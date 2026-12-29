# What Hew's formal corpus establishes

The corpus gives strong evidence for named rules. Whole-subsystem coverage is
still partial. `make proof-status` gives a short subsystem overview and
shows whether the latest proof run matches the current source tree.

| Area                      | Rules in everyday terms                                                                                                                                                                                 | Confidence and largest gap                                                                                                                                                                                                                                           |
| ------------------------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- | -------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| Readiness                 | One poll owner; wakes survive a poll; frozen/completed work stays stopped; the wake handshake leaves no parked worker behind published work                                                             | Strong local gate proof. The scheduler around the handshake, queue/frame integration and scheduling fairness remain open                                                                                                                                             |
| Time                      | Deadlines tighten and cannot wrap; timer payloads have one terminal owner; periodic timers keep phase; the reactor wakes for earlier work                                                               | Strong full-width arithmetic and bounded production wheel models. Arbitrary wheel cascades and real-time delivery remain open                                                                                                                                        |
| Allocation                | The general heap refuses invalid layouts; realloc preserves or releases its owner                                                                                                                       | Strong arithmetic with bounded API lifecycle checks. Sized blocks, arbitrary histories and OS behaviour remain open                                                                                                                                                  |
| Managed ownership         | Waker references balance; aliases charge once; abandoned reservations refund quota; copied and written vectors keep elements and owners                                                                 | Bounded production protocol checks; vector histories run on both word widths. Descriptor walks, provider transfers and all drops remain open                                                                                                                         |
| Runtime lifecycle         | Await settlement happens once; permits reach waiters; content channels deliver what they accepted once, in order, and tell waiters when an end closes; crash records are never lost                     | Bounded concurrent compositions plus full-width gate arithmetic. Typed Pipes and complete shutdown/destructor coverage remain open                                                                                                                                   |
| Root/host frames          | Readiness authorizes resume; completion destroys and clears the frame owner before returning its result                                                                                                 | Exhaustive guard combinations and two consecutive polls of the production driver. Generated handle lifetime and host readiness glue remain open                                                                                                                      |
| Actor execution and waits | One worker at a time resumes a parked frame and one destroys it; a wait registration is read whole and claimed once                                                                                     | Bounded per-frame and per-slot models over a hosted actor. The wait-graph walk, scheduler, actor lifetime and identity reuse remain open                                                                                                                             |
| Supervision               | Restarts stay within intensity; escalation happens once; each fault record gets one ruling; stopping trees restart nothing; strategies restart exactly their roles; a returning role never answers Dead | Bounded TLC models of the runtime steps. Findings A-F fail seven properties: false Dead answers, a second fault record, double escalation, rebuilt temporary and stopped siblings                                                                                    |
| Generated LLVM            | After explicit frame release, generated code performs no more memory/call work or another release                                                                                                       | Kernel-checked local rule on O0/O2 artifacts, with no path-length bound. Returned handles and cross-entry lifetime remain open                                                                                                                                       |
| Linear cleanup rules      | Across actors, every linear value a checked program creates is in one place or finalized exactly once, by a consuming call or its abandonment action; cleanup fits the heap reserve                     | Lean proof for every program and turn interleaving of a rule model; compiled cases exercise each rule separately. No proof connects the model to the checker, lowering or runtime; nested aggregates, generators and faults inside an abandonment action remain open |
| Compiler lowering         | No semantic preservation contract maintained yet                                                                                                                                                        | HIR/SIR/MIR ownership preservation remains open                                                                                                                                                                                                                      |
| Distributed transport     | Requests run at most once across reconnects and restarts, only in the incarnation their PID names; one reply per call, from its own session; ids reused safely                                          | Bounded TLC reconnect-fencing model with no counterexample. Authentication, SWIM verdicts and wire correctness remain open                                                                                                                                           |

“All inputs” means every value in the stated arithmetic domain. “Bounded”
means every execution represented by the listed finite scenario and scheduling
bound. “Kernel checked” means Lean checks the certificate for the actual
extracted artifact. These strengths describe a rule's evidence, rather than a
percentage of the subsystem proved correct.

The LLVM report separately lists syntactic post-release pointer-return paths
whose handle lifetime remains unproved. That is a concrete remaining obligation,
even when terminal cleanup certificates pass.

## Run and inspect

- `make prove`: runtime, emitted-LLVM, machine and TLA+ targets, with source fingerprints.
- `make prove-runtime`: scheduling, deadlines and runtime protocols.
- `make prove-llvm-frames`: build the current compiler and certify the LLVM corpus.
- `make prove-tla`: model-check supervision and reconnect fencing with TLC.
- `make proof-status`: subsystem rules, confidence and missing coverage.
- `python3 proofs/coverage.py --rules`: expand the individual rules when needed.
- `python3 proofs/coverage.py --json`: machine-readable evidence and assessment.

A source change makes old passing evidence **stale**. Failed, missing and stale
runs remain distinct; the report never silently reuses an old green result.

Every PR compiles each proof host configuration against the runtime source in
`make lint-rust` (`proofs/check_hosts.py`), and type-checks the Kani harnesses
of each against a stub of Kani's interface (`kani_stub`). A hosted item that
moves, is renamed, changes signature or gains an import fails before merge.
The stub proves nothing. A PR that changes proven runtime code, `hew-cabi` or
the runtime proofs also runs every runtime proof and mutation control
(`runtime-proofs.yml`). All proofs run in the nightly Formal verification
workflow, which saves logs, source fingerprints, LLVM graphs and
certificates. A failing scheduled run opens or comments on the "Nightly
assurance failing" issue, and the next passing run closes it. Each proof,
mutation and program runner here runs every selected harness, model, program
and defect, then names each one that failed. A defect's rejection is evidence only where its
harness passes on the unmodified source, so read both results together. Proof
tooling adds no runtime instrumentation or dependencies.

Detailed contracts and reproduction commands:

- [Scheduling readiness](ready_gate/README.md)
- [Request deadlines](request_deadline/README.md)
- [Runtime ownership and lifecycle](runtime_protocols/README.md)
- [Emitted LLVM frame cleanup](llvm_frames/README.md)
- [Linear cleanup rules](linear_cleanup/README.md)
- [Supervision](supervision/README.md)
- [Distributed reconnect fencing](distributed_reconnect/README.md)

To call an entire subsystem covered, we need its important failure classes
represented, its production callers and cleanup paths connected, the relevant
input/concurrency bounds justified, and the largest modeled boundaries removed
or independently validated. Today the corpus meets those criteria for narrow
rules within subsystems, with the remaining gaps shown above.
