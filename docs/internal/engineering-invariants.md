# Engineering Invariants

This document records durable engineering principles for Hew. It is a compact
design aid, not an incident log or a substitute for the language and runtime
specifications.

## Boundaries fail closed

- Every boundary must represent the complete supported form or stop with a
  useful diagnostic. This includes serialization, FFI, generated code, local
  and remote execution, and tool output.
- Never turn an unsupported shape into omission, a sentinel-shaped success, or
  an uncounted diagnostic.
- Keep capability and platform differences explicit in the relevant manifest,
  specification, or diagnostic contract.

## One semantic authority

- Each fact has one authoritative owner. Downstream stages consume that fact;
  they do not reconstruct it from weaker fallbacks.
- Preserve authoritative type, ownership, and diagnostic information across
  lowering and serialization boundaries.
- Retain successful analyses with their immutable IR. HIR structural analysis
  also supplies source attribution; checked SIR carries its place and lifetime
  certificates into physical lowering. Semantic rewrites relinquish that
  verification and validate the changed result.
- When two representations disagree, reject the ambiguity or resolve it at the
  owning layer before crossing the boundary.
- Same-precedence binary runs and pattern alternatives remain flat across
  shared frontend consumers. Binary steps retain each prefix's checked type
  and source identity; flattening must preserve left-associative evaluation,
  guarded suspension, per-step overflow and temporary cleanup. Pattern
  alternatives retain source order and share checked binding identities.

## Ownership proofs and runtime work

- Settle ownership legality, transfers and cleanup selection in the compiler.
  Lower the remaining physical operations; eliminate bookkeeping whose outcome
  is already known instead of relying on LLVM to rediscover the proof.
- Derive suspended-frame visibility from verified initialization and the
  canonical suspension facts. Expose only owners that can survive a quiescent
  boundary, retaining the structural roots of active operations and cleanup.
- Runtime occupancy, sharing and budget accounting represent genuinely dynamic
  state. Preserve the required release, COW and cancellation behaviour while
  removing redundant metadata and checks.

- String interpolation selects Display semantically, evaluates each segment
  in source order and keeps its owned accumulator visible to fault and
  suspension cleanup. Scalar and literal appends reuse the ordinary checked
  string COW growth and capacity-budget contract. They must not reserve guessed
  capacity before later source expressions or Display calls run. Canonical
  append capacity may retain slack; an allocation reduction does not imply a
  lower retained payload or peak memory use.

## Declaration and type identity

- Resolve source names in the checker. Later stages consume declaration,
  binding and type identities; rendered names describe those identities.
- Before resolution, source scopes, import catalogues and external symbol
  tables may index spellings. Publishing a semantic fact ends that boundary:
  later consumers must use its declaration or binding identity. Structural
  rules should protect those published facts, not reject every string map
  used to read source, render diagnostics or select an external ABI symbol.
- Generic parameters carry their declaring `DefId` and parameter index through
  checker types, HIR and substitution. Spelling is for source lookup and display.
  An impl receiver is instantiated from its resolved parameter pattern; the
  nominal type's parameter list does not identify an impl's binders. Trait
  default bodies substitute the declaring trait's receiver binder explicitly.
- Ownership markers, opacity and recursive value classification use nominal
  IDs. Structural marker derivation uses resolved type heads; changing a
  head's display spelling cannot change its fields, bounds or capabilities.
- Capability implementations are selected by the resolved receiver and the
  trait method's declaration ID, or the compiler's Hash/Eq operation enum.
  Concrete specializations precede the generic receiver entry. Alias rendering
  and wire facts retain declaration IDs rather than joining display names.
- HIR registers callable and constant bodies under checker declaration IDs.
  Import aliases and repeated inventory visits must reuse those body entries.
- HIR record and variant construction selects the checker-published result
  declaration. A variant spelling selects a member only within that owner;
  import aliases and short type names cannot select another declaration.
- Source annotations cross the checker boundary as resolved types keyed by
  their source file and span. HIR must reject a missing annotation fact rather
  than resolve its spelling again.
- A declaration ID belongs to its compilation's declaration table. When
  embedded source checking appends rows, publish the extended table with every
  fact that can refer to those rows. Never interpret an ID through a shorter
  table or an unrelated compilation.
- Private helper reachability follows checked declaration references, including
  function values and closure bodies. A local binding that shadows a function
  does not make that function reachable.

## Lifecycle symmetry

- Every acquire, register, borrow, send, or spawn operation has a clearly
  defined release, unregister, return, or join path.
- Cleanup must cover success, error, cancellation, timeout, and partial
  initialization paths. A path that ends in `unreachable` never runs and owes
  no cleanup; the ownership and physical verifiers still refuse an active
  fault there.
- Resource ownership is transferred at explicit boundaries; aliases and
  borrowed values must not outlive their owner.
- Cleanup operations are idempotent or are guarded so that each owned resource
  is released exactly once.
- Actor values retain identity metadata independently of the target allocation.
  Retirement closes routing; the last owning value releases the retired identity
  and terminal cause. Completed actor churn must not accumulate terminal history.

## Oracles test intent

- Tests and checkers should assert observable contracts, not implementation
  details or source-text arrangements.
- Negative tests must prove that invalid input is rejected for the intended
  reason, rather than merely failing later during linking or execution.
- A regression oracle should fail when the protected behaviour regresses and
  remain independent of incidental ordering, counts, or diagnostics wording.

## Parity or an explicit gap

- Supported behaviour should have equivalent coverage across supported targets
  and execution modes.
- An intentional difference is a documented, typed capability disposition with
  a focused diagnostic or behaviour check.
- Do not treat comments, platform accidents, or an absent test as a parity
  decision.

## Attribute regressions before acting

- Establish whether a failure is caused by the change, the current baseline,
  or the environment before assigning ownership.
- Use the narrowest reproduction that proves the contract and preserves the
  failure's intent.
- Fix the underlying implementation or contract; do not weaken a checker,
  oracle, or gate to hide the failure.

## Shortcut comments say why, when and the real fix

A deliberate shortcut (a `SHIM:` or `TRANSITION:` comment) states `WHY` it
exists, `WHEN` it becomes obsolete, and `WHAT` the real fix is.
`make architecture-contracts` (`scripts/check-architecture-contracts.py --only shortcut-comments`)
enforces those three clauses on every `// SHIM:` and `// TRANSITION:` block in
`*/hew-*/src/`; delete the comment with the shortcut.
