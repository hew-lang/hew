# Hew — Breaking Changes

This is the migration guide for Hew releases. Every release from 0.6.2 on has
a section, newest first; the oldest sections record changes from the 0.6.0
and 0.5 series. A section lists what can stop an existing program,
package, build, C embedder or distributed peer from working as it did on the
previous release, and how to update it. A release with nothing to migrate
says so.

Each section has up to three parts:

- **Source changes:** code that compiled before is refused, or compiles and
  computes something different.
- **Behaviour changes:** code compiles as before, but a run, a tool or a
  report behaves differently in a way a program or script may depend on.
- **Native, ABI and wire changes:** precompiled objects, C embedders, Rust
  crates using Hew's libraries, `extern "rt"` declarations and distributed
  peers.

Two rules apply to every release and are not repeated below. Rebuild
precompiled Hew objects, native modules and C bindings with the compiler,
headers and runtime from the same release. Pair `@hew-lang/wasm` and
`@hew-lang/sandbox-vm` from the same release.

Adding a variant to a public enum is a breaking change: a `match` that named
every variant is refused until it handles the new one. Those additions are
listed here.

The [2026 specification](docs/specs/HEW-SPEC-2026.md) and the
[language guide](docs/hew-language-guide.md) describe the current language.
Old spellings and layouts quoted below are history, not current guidance.

## Unreleased

### Source changes

- The wire field qualifier `since N` and the `min_version` argument of
  `#[wire(...)]` are removed. Delete them; `hew wire check` decides whether two
  schemas are compatible from their shapes. `#[wire(version = N)]` stays. Any
  other argument on a wire type is refused with `E_ATTRIBUTE_ARGUMENT`, where
  an unknown one used to be ignored.
- `#[deprecated]` on a type is refused with `E_UNKNOWN_ATTRIBUTE`. The compiler
  accepted it and did nothing with it. Remove it, and say in the type's doc
  comment what to use instead. The `deprecated` modifier on a wire field is
  unchanged.

## Hew 0.15.0

Most programs need the changes under **Source changes** only: each entry
names the diagnostic the compiler now prints, the code that triggers it and
the code that replaces it. **Behaviour changes** lists code that still
compiles but runs, prints or exits differently. **Native, ABI and wire
changes** is for C embedders, Rust crates built on Hew's libraries, sandbox
hosts and distributed peers.

### Source changes

#### Traits and generics

- **Impls that involve `instant`.** Impl selection treats `instant` and `i64`
  as one type, so three things are refused. Wrap the value in a record, such
  as `type Deadline { at: instant; }`, and write the impl for the record.
  Displaying, comparing, hashing, copying and sending an `instant` through a
  bound still work.
  - An impl for `instant`, or for a type that holds one such as
    `Vec<instant>`, is `E_IMPL_RECEIVER`. An impl for `instant` compiled but
    its methods could not be called; one for `Vec<instant>` worked. An impl
    for a function type, `()` or `dyn Trait` was already refused and now
    reports the same code.
  - Two impls of one trait for one type that differ only in `instant` and
    `i64`, such as `From<instant>` and `From<i64>`, are
    `E_CONFLICTING_IMPL`. A program that made only direct calls, such as
    `E.from(instant.now())` and `E.from(4)`, worked and is refused too; a
    generic call ran the `i64` impl for both.
  - An impl for `i64` no longer serves an `instant`. With
    `impl Tag for i64`, calling `fn show<T: Tag>(t: T)` with `instant.now()`,
    or `type Item = instant` under `type Item: Tag`, is `E_TRAIT_BOUND`;
    both ran the `i64` impl. `impl<T: Tag> Tag for Wrapper<T>` no longer
    applies to `Wrapper<instant>`.
- **A type satisfies a trait only through an `impl`, or by matching every
  method exactly.** A type without an `impl` must declare every method the
  trait declares, defaults included, with the same receiver (`self`,
  `var self` or `consume self`). A trait whose methods all have defaults
  always needs an `impl`, and neither an actor's `receive fn` nor a built-in
  method such as `Vec.len` satisfies a trait method. Anything less is
  `E_TRAIT_BOUND`, or `E_TYPE_MISMATCH` when converting to `dyn Trait`. Move
  the methods from `impl Type` to `impl Trait for Type`, which also inherits
  the trait's defaults.
- **Impl signatures must match the trait** (`E_TRAIT_IMPL_SIGNATURE`).
  `Hash.hash` is `(self) -> i64` and `Eq.eq` is
  `(self, other: Self) -> bool`; a `consume` receiver or parameter there ran
  and is now refused, so remove the `consume`. An impl method must have as
  many type parameters as its trait method; remove extra ones.
- **Trait arguments must meet the trait's bounds.** With
  `trait Holder<T: Named>`, `impl Holder<Plain> for i64` is `E_TRAIT_BOUND`
  when `Plain` is not `Named`. Implement the bound for the argument type or
  remove it from the trait.
- **`impl Send` and `impl Sync` are refused** (`E_DERIVED_PREDICATE_IMPL`).
  The compiler derives both from a type's fields. Delete the impl. If the
  type is then refused where it crosses an actor boundary, a field holds
  shared state such as an `Rc`; hold the value itself instead. A user trait
  that happens to be named `Send` is not affected.
- **`Frozen` is no longer a built-in marker trait.** A `T: Frozen` bound is
  `E_UNDEFINED_TYPE`. Remove the bound, or use `Send` where the value crosses
  an actor or task boundary. A program may declare its own `Frozen` trait.
- **A trait method's `where Self: ..` clause is proved.** A call that runs the
  trait's default body, a call through a type parameter, and a coercion to
  `dyn` of a type that inherits such a default are `E_TRAIT_BOUND` when the
  receiver does not satisfy the clause. These were accepted and could send an
  `Rc` to another actor. A clause on an associated type, such as
  `where Self.Item: Display`, is proved the same way. The clause binds a
  method the impl writes itself as it binds an inherited default:
  `r.shout()` and `let d: dyn Shout = r;` for
  `fn shout(self) -> i64 where Self: Send;` are refused for an `r` holding an
  `Rc`. Add the bound to the type parameter, or call the method only on types
  that satisfy it.
- **A type is a subtrait only where its supertrait impls apply.** With
  `trait Shown: Display`, `impl<T> Shown for Wrap<T>` and the conditional
  `impl<T: Display> Display for Wrap<T>`, a `Wrap<Plain>` is not a `Shown`.
  Passing one to `fn use_s<U: Shown>(u: U)`, calling a `Shown` default on one
  and `let d: dyn Shown = w;` are `E_TRAIT_BOUND`, at each instance when a
  generic caller passes `Wrap<T>` on, and so is a concrete `Wrap<Plain>`
  meeting an impl condition `U: Shown`. Hew 0.14.0 ran the bound form when the
  callee did not render the value, and failed inside the compiler for a
  default. Bound the impl as the supertrait's is,
  `impl<T: Display> Shown for Wrap<T>`, or give `Plain` a `Display` impl.
- **Defaults that compare need `Eq`.** An impl that inherits a default
  comparing `Self`, a trait parameter or an associated type with `==` or `!=`
  must supply a type with `Eq` (`E_NOT_COMPARABLE`). An impl for concrete
  types is checked where it is written, even when nothing calls the default; a
  generic impl at the calls that reach it. Implement `Eq`, or override the
  default. A default with `where Self: Eq` is checked only at its calls
  (`E_TRAIT_BOUND`).
- **A default that borrows cannot call a consuming default on a value with no
  copy** (`E_OWN_CONSUME_BORROWED`). With `fn rel(consume self) -> i64` as a
  default, `fn both(self) -> i64 { self.rel() + self.rel() }` was accepted for
  a `#[resource]`. Declare the caller `consume self` and call `rel` once, or
  make `rel` borrow.
- **A call inside a trait default runs that trait's method.** When a type
  implements two traits that each declare `go`, a default in `A` that calls
  `self.go()` runs `A`'s `go`; it ran the other trait's. When the type also
  has an inherent `go`, the default runs the trait's method, as a function
  bounded by the trait already did; a direct `value.go()` still takes the
  inherent one. This compiles unchanged. To call the other method from a
  default, give it a distinct name.
- **Ordering comparisons need `PartialOrd` where the type is still open.**
  `<`, `<=`, `>` and `>=` on values whose type settles after the comparison
  are `E_NOT_COMPARABLE` without the bound: in
  `fn f<T>(x: T) { var items = Vec.new(); ... items[0] < items[1] ...; items.push(x); }`
  write `fn f<T: PartialOrd>(x: T)`.
- **`indirect enum` derives no ordering.** Comparing one with `<`, `<=`, `>`
  or `>=` is `E_NOT_COMPARABLE`, and passing one, or a value that holds one,
  where `T: Ord` or `T: PartialOrd` is required is `E_TRAIT_BOUND`, even in a
  function nothing calls. Write `impl PartialOrd` or `impl Ord`, or drop the
  bound.
- **Calls must settle every type parameter**, also in a function nothing
  calls: `f(.Ok(3))` for `fn f<T, E>(x: Result<T, E>)` is
  `E_TYPE_ANNOTATION_NEEDED`. Write `f<i64, string>(.Ok(3))` or give the
  argument a declared type.
- **Unbounded specialization is refused in uncalled code too**
  (`E_LIMIT_SPECIALIZATION`), as `wrap<i64>(3)` is with
  `fn wrap<T>(n: i64) -> i64 { wrap<Option<T>>(n - 1) }`. Keep the type the
  same across recursive calls, or remove the unused function.
- **A generic type in an annotation needs its arguments.** `fn f(v: Vec)` and
  `let b: Box = ...` for your own `type Box<T>` are `E_ARGUMENT_COUNT`. Write
  `Vec<i64>`, or leave the annotation out.
- **A type that contains itself by value through an associated type** is
  `E_RECURSIVE_TYPE`, as in `type N { p: P<i64>; }` where `P<i64>` holds
  `i64.Item` and that is `N`. No value of it could be built. Recursion through
  `Vec`, `HashMap` or `Rc` still compiles.
- **A trait method's `where` clause binds every method that fills a trait
  object's slot.** That includes a method that does not come from an impl of
  the trait. With `impl Holder { fn shout(self) -> i64 { .. } }` or `impl Loud
for Holder` supplying `shout`, and no `impl Shout for Holder`, `let d: dyn
Shout = h;` is refused with `E_TRAIT_BOUND` when `Holder` holds an `Rc`.
  Coerce only types that satisfy the clause.
- **A method that two traits implemented for an alias both provide is
  ambiguous on the alias** (`E_AMBIGUOUS_METHOD`), even when the alias's
  target has a method of that name. With `type Point = (i64, i64);`, impls of
  `Left` and `Right` for `Point` and of `PairName` for `(i64, i64)`,
  `point.name()` called `PairName.name`. Name the trait: `Left.name(point)`.
- **A trait that is its own supertrait is refused** at its declaration with
  `E_SUPERTRAIT_CYCLE`: `trait A: A`, `trait Left: Right` with `trait Right:
Left`, and longer or generic cycles such as `trait A<T>: B<T>` with `trait
B<T>: A<T>`. Such traits compiled. Keep supertraits in one direction, moving
  what the traits share into a trait both extend.

- **A generator is `Send` only if everything alive at a `yield` is.** That
  covers each parameter, each binding whose scope contains the `yield`, and
  each temporary of a statement that has not finished there. A binding whose
  value was moved away before the `yield`, on every path or on one, was
  refused already; its error (`E_NOT_SEND`) now names the binding, its type
  and the `yield`, and says how to end the binding's scope first. Three
  shapes that compiled are now refused with `E_NOT_SEND`:
  - The first value of a name bound again in the same scope. Only a name
    that starts with `_` can be bound twice in one scope; other names are
    refused there with `E_DUPLICATE_DEFINITION`. The first value stays in
    the frame until the scope ends, so after `let _r = Rc.new(1);`,
    `let _r = 5;` does not make the generator `Send`. Declare the first
    value in an inner block that ends before the `yield`.
  - A generic function that forks a block over a generator holding a value
    of its type parameter, as in `fork { g.next() }` where `g` holds a `T`,
    in each instance whose `T` is not `Send`. The task ran with the value
    on another thread. Keep the generator on the task that made it, or call
    the function only with `Send` types.
  - A generic closure, such as `|<T> consume x: T| { ... }`, that forks or
    sends a generator holding `x`. The instances of a generic closure are
    not listed, so it is refused whatever it is called with, `f(5)`
    included. Write it as a generic function, which is checked in each
    instance, or give the parameter a concrete type.

  A temporary of the statement around a `yield`, and a binding that
  `yield r;` reads, count as well: yield the result of a call instead, as in
  `yield Rc.new(1);`.

  ```hew
  // Before: the first `_r` stays in the frame until `counts` ends.
  gen fn counts() -> i64 {
      let _r = Rc.new(1);
      let _r = 5;
      yield 1;
  }

  // After: the scope of the first `_r` ends with the block.
  gen fn counts() -> i64 {
      { let _r = Rc.new(1); }
      let _r = 5;
      yield 1;
  }
  ```

- **Generic recursion is checked in every instance it builds.** A generic
  function that calls itself, directly or through another function, is
  checked for `Send` and for waiting in each instance. A function declared as
  `fn f<T>(consume x: T, n: i64)` that sends a generator holding `x` and then
  calls `f(Rc.new(1), n - 1)` is refused with `E_NOT_SEND`, and a callback
  that waits in one such instance is refused where a `fn[nowait]` is
  expected. The same holds for a generic impl method that a coercion to
  `dyn Trait` puts in the object's table. When `Holder<T>`'s `walk` sends a
  generator holding `x`, this coercion is refused:
  `let w: dyn Walk = Holder { x: Rc.new(1) };`.
  So is `through(Holder { x: Rc.new(1) })`, where `through<W: Walk>` calls
  `walk`, also when `walk` is `Holder<T>`'s own method and no `impl` names the
  trait. A `#[nowait]` method of `Holder<T>`'s own that waits in the instance
  such a bound call builds is refused too, as in
  `through(Holder { x: Slow {} })` when that `walk` calls `self.x.go()` and
  `Slow`'s `go` sleeps.
  When the instances cannot all be listed, the call is refused. Give the
  recursive call a type that is `Send`, or move the part that sends or must
  not wait into a function the recursion does not reach.

#### Closures and captures

- **A closure that takes a value with no copy out of its capture can run
  once.** Taking it by a destructuring `let`, a `match` arm that names a field
  of it, `??`, `?`, a `spawn` field, a record update, or by rebinding a
  captured enum's payload all count. The second call is
  `E_OWN_USE_AFTER_MOVE`, with a note at the place that took the value, and
  the closure no longer fits a plain `fn` type (`E_TYPE_MISMATCH`).

  ```hew
  let run = move || match held {
      .Some(lock) => { let kept = lock; kept.n },
      .None => 0,
  };
  println(run() + run()); // E_OWN_USE_AFTER_MOVE at the second call
  ```

  Read the value in place (`.Some(lock) => lock.n`), copy it with
  `lock.clone()` when the type implements `Clone`, or write the closure's
  type as `fn[once]`. A pattern that leaves the value out, as in
  `let (_, n) = pair`, does not take it, and neither does an arm that only
  reads a captured enum's payload.

- **A lambda actor cannot rename a captured payload with no copy** unless
  every path stores a replacement, because the actor keeps its captures for
  the next message: `.Some(lock) => { let kept = lock; kept.n + x }` in
  `actor move |x: i64| -> i64 { match held { ... } }` is
  `E_USE_AFTER_CONSUME`, as it already was in a named actor. Read the payload
  in place or pass it to a function that borrows it.
- **A closure that can run again needs a copy of a captured `T`.** With
  `fn konst<T>(consume x: T) -> fn() -> T { move || x }`, `konst(5)` compiles
  and `konst(resource)` is `E_TRAIT_BOUND`; it stopped the compiler before.
  Bound the parameter with `T: Clone`, declare the closure's type
  `fn[once]() -> T`, or read the value in place.
- **A callable type must say `send` to cross a task or actor boundary.**
  Write `fn[send]` on fields, parameters, messages and collection elements
  that cross one or must satisfy `Send`, keeping other guarantees in the same
  brackets (`fn[clone, send, suspends]`). A closure whose capture prevents the
  transfer is `E_NOT_SEND` at the call.
- **`HashMap.update` takes `fn(consume V) -> V`.** An explicit
  `fn(i64) -> i64` callback type is `E_TYPE_MISMATCH`; write
  `|consume value| ...`. A missing key still skips the callback and returns
  `.None`.

#### Resources, matches and results

- **A discarded `Result` is refused in more places** (`E_RESULT_DROPPED`), as
  `save();` already was: at the end of a loop body and of an `if` or `match`
  branch (`if ready { save() }`), in `fork save();` and in `defer save();`.
  Handle the failure with `?`, `match` or `handle`, keep and `await` the
  task, or write `let _ = save();`, `let _ = fork save();` or
  `defer { let _ = save(); }`. A forked call of an actor handler that
  declares no failure is still accepted.
- **Matches on open enums need a final `_` arm** (`E_NON_EXHAUSTIVE_MATCH`),
  even when they list every variant, when the enum is `#[open]` and declared
  in another package. A nested open enum needs a fallback such as `.Err(_)`.
  The standard library's error enums, `ActorError`, `TrapKind` (which gains
  `MetadataLimit`) and `CrashKind` are open; `DownReason`, `CrashAction`,
  `LinkPartition`, `CallOutcome` and `ScopeFailure` stay closed.
- **`#[opaque]` handles move.** A user `#[opaque]` handle, and a value that
  holds one, moves on assignment and no longer satisfies `Copy`, `Clone`,
  `Send` or `Sync`: reuse after a move is `E_OWN_USE_AFTER_MOVE` and a
  `T: Send` bound is `E_TRAIT_BOUND`. Borrow a live handle for repeated
  foreign calls. Mark parameters that take ownership with `consume`,
  including those returned to the caller or moved into an actor at `spawn`.
- **Cleanup hooks cannot wait.** A `close` on a `#[resource]`, `#[opaque]` or
  `#[linear]` type and a `#[linear]` type's `#[on(abandon)]` action are
  `E_RESOURCE_CLOSE_SUSPENDS` when they can suspend; move waits into a
  consuming operation such as `finish`, called before the value leaves scope.
  `Hash.hash`, `Eq.eq`, the `Ord` and `PartialOrd` comparisons,
  `Display.fmt`, `Clone.clone` and `std.stream.Codec`'s `encode` and
  `decode` are `E_RUNTIME_HOOK_SUSPENDS`; fetch the data they need first.
- **Only an inherent impl may supply `close`** on a `#[resource]`,
  `#[opaque]` or `#[linear]` type (`E_RESOURCE_TRAIT_CLOSE`). Rename the
  trait operation.
- **A `#[linear]` value given to a `_` arm** is `E_MUST_CONSUME`:
  `match begin() { _ => {} }` lost it without its consuming call or its
  abandonment action. Consume it, or call `abandon(value)`.
- **Machines hold only data** (`E_MACHINE_DECLARATION`). A resource, linear
  or opaque value or handle in a state, event or output field, including one
  inside a record, collection, `Rc` or generic payload, is refused at the
  field. Keep it in the code that steps the machine and pass an identifier.
  A machine that releases a `#[linear]` value must be able to run its
  `#[on(abandon)]` hook without side effects, even when the value is
  released in a helper; move I/O out of the hook.
- **Named regex groups bind through one match object.** A group no longer
  introduces a local (`E_UNDEFINED_VARIABLE`). Change
  `re"^(?P<x>a*)$" => x` to `re"^(?P<x>a*)$" as m => m.x`, in guards as
  well. A group that always participates is a `string`; one that can be
  skipped is an `Option<string>`.

#### Actors and concurrency

- A private actor method that can fail with a state field moved out no longer
  lets its caller carry on with the field empty. A `handle` block, a deferred
  action or an `#[on(crash)]` hook could read the empty value, and the next
  assignment closed it a second time. The compiler refuses these programs, as
  it already did when the move was written in the handler itself. Assign the
  field in the `handle` block, prepare the replacement before the move so that
  nothing can fail in between, or hold the field as an `Option` and use
  `take()`.
- A service contract that reaches two payload types with one declaration
  name, such as `orders.Event` and `audit.Event`, is refused with
  `E_WIRE_SERVICE_CONTRACT` at `Node.publish`, `Node.lookup`, `peer.export` or
  `peer.receive_service`. A metadata key whose value reaches two such types is
  refused with `E_META_SCHEMA`. These compiled, and the contract named both
  types by module path, so adding the second type renamed the first for every
  existing client and broke its lookup. Give the types distinct names, such as
  `AuditEvent`. For a dependency's type, declare a `#[wire]` copy of it under
  another name and convert where it is used. A `#[serial(skip)]` field's type
  does not count.
- **Mailboxes are bounded by default.** An actor without a `mailbox`
  declaration queues at most 1,024 messages and parks at most 1,024 callers;
  both were unbounded. Keep `mailbox 256;` for equal limits or
  `mailbox unbounded;` for no limit. Options move into a block: replace
  `mailbox 256 overflow drop_old;` (now `E_SYNTAX`, "mailbox options require
  a block") with `mailbox { capacity: 256; overflow: drop_old; }`, with
  `waiters:` and any coalescing `fallback:` in the same block. A fallback
  cannot block, and invalid bounds fail checking or construction.
- **Senders can only tighten admission.** `on_full: .Wait` and
  `on_full: .DropNewest` and the `WaitSend` and `DropNewestSend` witnesses
  are `E_SENDER_ADMISSION`. Omit the option to submit under the destination's
  overflow declaration, or call the handle directly to wait for completion.
  `on_full: .Reject` refuses a capacity wait; to discard on full, write
  `let _ = shed(mailbox(target, on_full: .Reject).work(v));`.
- **`ActorError` gains `Full`**, and a bare completion call returns
  `ActorError<E>` on failure and releases the payload if it cannot wait. To
  keep the request for a retry, use `policy(target, on_full: .Reject)` or a
  `mailbox(target)` submission and match `ActorError.Rejected`.
- **`receive gen fn` streams carry failures.** `receive gen fn rows() -> Y`
  returns `Stream<Result<Y, ActorError<Never>>>`, or
  `Stream<Result<Y, ActorError<E>>>` with `fails E`; using an item as a `Y`
  is a type error. Match each item as `.Ok(y)`. A declared failure gives one
  final `.Err(.Failed(e))` and a producer crash one final
  `.Err(.Trapped(info))`; `ActorError.split()` separates the two. A stream of
  `bytes` from such a handler no longer takes `.lines()`, `.chunks(n)` or
  `stream.forward(from, to)` directly: handle each `Result` in a `for` loop,
  or pipe the unwrapped chunks into a `Stream<bytes>` adapter first.
- **A written `Generator<Y, R>` is local-only.** A generator's `Send` is
  inferred from what it captures and holds across a suspension, so a
  `Generator<Y, R>` function parameter, record field or actor reply that must
  cross a boundary is `E_NOT_SEND` (`E_DUPLEX_NON_SEND` for a reply). Keep
  the producer inferred, or take a generic parameter with a `Send` bound. A
  non-waiting generator can fill `dyn Iterator<Item = Y>`; adapt a waiting
  one with `stream.from_generator`, which takes a `Send` generator.
- **`race` is removed** (`E_RACE_REMOVED`), and the word stays reserved. For
  the first completion write `select { v from a() => v, v from b() => v }`;
  for the first success call `std.concurrency.first_ok(calls)`, which
  consumes the vector.
- **Interceptors wait only through `call.proceed()`** (`E_INTERCEPT_WAIT`).
  Move other waits, including those in helpers, callbacks, iteration and
  cleanup, into the receive handler. For a one-way notification, use
  `mailbox(target, on_full: .Reject).record(x)` and handle its result.
- **A lambda actor handle has no `.send`** (`E_LAMBDA_ACTOR_SEND`). Call
  `worker(msg)` to wait for completion, or `mailbox(worker)(msg)` to submit
  one way to a lambda that returns `()`.
- **Supervisor pools become children sets.** `pool` members and the
  `simple_one_for_one` strategy are `E_SUPERVISOR_POOL_RETIRED`. Declare a
  set under any strategy, as in
  `children workers: Worker { id: 0 } count: 4 restart: permanent;`, giving
  the key template for an actor with fields. Sets default to `temporary`;
  omit `max:` for no count limit. Start a member with
  `spawn farm.workers { ... }` and keep the handle. Pool indexing and `.get()`
  are gone; `Children<Worker>.len()` reports live membership. Remove
  duplicate supervisor fields and child clauses (`E_SYNTAX`), and use `i64`
  for restart counts and set sizes and `duration` for restart windows.
- **`CrashInfo` gains `stage: Option<DeliveryStage>`.** A `CrashInfo` built by
  hand is `E_MISSING_FIELD` until it adds `stage: .None`.
- **Node names are publications.** Replace `Node.register` and
  `Node.unregister` with
  `let publication = Node.publish(name, actor, visibility: .Cluster)?` and
  `publication.close()`; keep the publication alive for as long as clients
  need their handles. `RegisterError` is `PublishError`
  (`InvalidName`, `Dead`). Replace `whereis<A>`, untyped `Node.lookup` and
  `std.net.service.acquire<A>` with `Node.lookup<A>(name)`, or use
  `cluster.snapshot()` and `cluster.wait_registered(name)` for location, and
  handle `LookupError.AtCapacity` on remote lookups. A `.Cluster` name over
  1,024 bytes of UTF-8 is refused with `PublishError.InvalidName`; shorten
  it, or publish it with `.Local` visibility. `Visibility.Filter`
  takes a `fn[nowait, send](PeerInfo) -> bool` predicate.
- **`#[offload]` calls return a `Result`.** An extern declared to return `T`
  yields `Result<T, OffloadError>`. Match `OffloadError.TimedOut`,
  `OffloadError.Failed` and `_`, or propagate with `?`.
- **`with` is a keyword** for experimental `with (k: v, ...) { ... }`
  metadata scopes. Rename identifiers such as `fn with` and `let with`
  (`E_RESERVED_NAME`), always parenthesize the binding list
  (`E_META_PARENS`), and rename declarations that collide with the prelude
  types `MetaKey`, `TraceContext`, `TraceId` or `SpanId`
  (`E_PRELUDE_DECL_COLLISION`).

#### Numerics and constants

- **Constants refuse an operation that would trap.** `const A: i8 = 1 >> 9;`
  and `const B: i8 = -128 % -1;` were `0`, and with `const LOW: i8 = -128;` and
  `const ONE: i32 = 1;`, `-LOW + ONE` was `129`. The running program traps in
  all three, and now each is `E_CONST_INITIALIZER`. Shift by less than the
  operand's width, widen the operand first, or write the value you want.
- **`instant` does not satisfy `Num`**, the bound of `math.min`, `math.max`,
  `math.abs`, `iter.sum` and `iter.product`. `math.max(first, second)` on two
  deadlines, and `fn total<T: Num>(a: T, b: T) -> T { a + b }` called with
  instants, are `E_TRAIT_BOUND`; `instant + instant` already was. Pick the
  later instant with `if a > b { a } else { b }`, and measure between instants
  with `b - a`, a `duration`.
- **Errors provable from constants are refused**, named constants included:
  - integer and duration division or remainder by zero
    (`E_DIVISION_BY_ZERO`), and shift counts that are negative or at least
    the left operand's width (`E_SHIFT_OVERFLOW`);
  - a `scope within` duration that is not positive, or a negative `select`
    timeout or mailbox timer `after` or `overdue` (`E_INVALID_DURATION`);
  - a negative index into a vector, slice, string, bytes or array, or a
    constant array index past the length (`E_INDEX_OUT_OF_RANGE`);
  - a `protobuf.Message` field number outside 1 through 536870911
    (`E_INVALID_STDLIB_ARG`).

#### Standard library API

- **`std.crypto.sign` signs with ML-DSA-65 and Ed25519 together unless you name
  an algorithm.** The combination is designed to resist forgery by a quantum
  computer. To keep existing Ed25519 keys and signatures, pass `.Ed25519`; the
  bytes are the same as before.

  ```hew,ignore
  // Before
  let key = sign.from_seed(seed).expect("seed");
  let public: bytes = key.public_key();
  let valid = sign.verify(message, signature, public);

  // After
  let key = sign.from_secret(seed, .Ed25519).expect("seed");
  let public: bytes = key.public_key().to_bytes();
  let sender = sign.public_key(public, .Ed25519).expect("public key");
  let valid = sender.verify(message, signature);
  ```

  | Before                                    | After                                                 |
  | ----------------------------------------- | ----------------------------------------------------- |
  | `sign.from_seed(sign.generate_seed())`    | `sign.generate(.Ed25519)`                             |
  | `sign.from_seed(seed)`                    | `sign.from_secret(seed, .Ed25519)`                    |
  | `sign.from_expanded(expanded)`            | `sign.from_secret(expanded, .Ed25519)`                |
  | `key.expanded()`                          | `key.secret()`, the 32-byte seed when the key has one |
  | `key.public_key()`                        | `key.public_key().to_bytes()`                         |
  | `sign.verify(message, signature, public)` | `sign.public_key(public, .Ed25519)`, then `verify`    |

  `sign.from_pkcs8` still loads Ed25519 documents, and `key.algorithm()` returns
  what a document held. Always name `.Ed25519` when you load a 64-byte expanded
  key: the combined secret has 64 bytes as well, so the wrong default would give
  you a different key. `KeyError` has a new variant, `WrongAlgorithm`.

  When Hew programs are at both ends, use the default. It needs new keys, a public
  key is 1984 bytes and a signature 3373 bytes, against 32 and 64 for Ed25519, and
  signing one message twice gives two different signatures.

- **Errors are typed per module.** Each change below is refused at compile
  time, as a type mismatch, an unknown variant or a non-exhaustive match,
  until the match or signature is updated. These error enums are open (see
  above).
  - **Files and standard I/O:** `std.io.IoError` is replaced by
    `std.fs.IoError`, also for `scanner.from_stdin()`; match the cause in
    place of `Read` or `Write`. `fs.IoError` adds `InvalidUtf8(error)` and
    `Message(detail)`, and drops `Other`: an unclassified OS error is a
    `Message` carrying the error number and the OS description.
  - **Networking:** `std.net.NetError` adds `Closed(detail)` and
    `Message(detail)` and drops `Other`. `net.Connection.recv()` returned
    `Option<bytes>` and returns `Result<Option<bytes>, fs.IoError>`; only
    `.Ok(.None)` is clean end of data.
  - **Streams:** `std.stream.pipe` fails with `PipeError` (`InvalidCapacity`
    or `AllocationFailed`), `std.stream.open` with `fs.IoError` and
    `std.machine.watch.observe` with `WatchConfigError`
    (`InvalidCapacity` or `InvalidSubscriberLimit`), where each failed with a
    string. A file from `stream.open`, the read half of `Connection.split()`
    and piped child output yield `Result<bytes, fs.IoError>`; lines yield
    `Result<string, fs.IoError>` and frames `Result<T, stream.CodecError>`.
    Handle each item with `?` or a match, or use `stream.forward_io` to
    forward successful items. `CodecError` adds `InvalidConfig(detail)`,
    `FrameTooLarge { declared, max }`, `UnexpectedEof` and `Io` beside
    `Malformed(detail)`.
  - **Node startup and configuration:** all eight `std.builtins.NodeError`
    variants carry a diagnostic string: match `Config(_)`, `Key(_)`,
    `Unreachable(_)` and `Refused(_)`, and handle `TransportUnavailable`,
    `AlreadyRunning`, `NotRunning` and `BindFailed`. The
    `std.net.config.ConfigError` record is an enum of `Io`, `Parse`,
    `UnknownField`, `InvalidValue` and `MissingRequired`, each with the
    source; `Io` also carries the `fs.IoError`.
  - **Metrics:** `std.metrics.MetricsError.Rejected` is replaced by
    `InvalidName`, `ReservedName`, `Collision` and `CapacityExceeded`, each
    with the metric name. Seven built-in series are reserved:
    `string.retains_total`, `string.copied_bytes_total`,
    `collection.retains_total`, `collection.detaches_total`,
    `collection.copied_elements_total`, `collection.copied_bytes_total` and
    `collection.traversed_slots_total`. A user metric whose rendered name
    collides with one draws a warning when the name is constant and returns
    `ReservedName` at registration.
  - **Processes and paths:** `std.process.ProcessError` adds `NotFound`,
    `PermissionDenied`, `Fault`, `Io` and `TimedOut(d)`; `std.os.EnvError`
    adds `InvalidValue`. `os.cwd()` and `os.hostname()` return
    `Result<string, fs.IoError>` and `os.home_dir()` returns
    `Option<string>`. `std.path.PathError` drops `IndexOutOfRange` and
    replaces `GlobFailed` with `InvalidPattern`, `Io` or `Unsupported`.
  - **HTTP and SMTP:** `Request.headers()` fails with `net.NetError` and
    `Response.headers()` with `HttpError`. In
    `std.net.http.client.HttpError`, `Request`, `Body` and `Header` are
    replaced by `InvalidRequest`, `Connect`, `TimedOut`, `Protocol`,
    `BodyTooLarge` and `InvalidUtf8`. In `std.net.smtp.SmtpError`, `Send` is
    replaced by `InvalidInput`, `AuthFailed`, `TimedOut`,
    `Transient(code, detail)` and `Permanent(code, detail)`.
  - **Compression and encoding:** `std.encoding.compress.CompressError`
    replaces `Compress` and `Decompress` with `InvalidLimit`,
    `OutputLimitExceeded`, `CorruptInput` and `CodecFailed`.
    `std.encoding.msgpack.MsgpackError` replaces `Encode` and `Decode` with
    `InvalidJson`, `UnsupportedValue`, `InvalidMsgpack` and `CodecFailed`.
    `CsvError`'s `UnescapedQuote`, `TextAfterQuote` and `UnterminatedQuote`
    carry `{ row, column }`, both counted from one.
  - **URLs, passwords and JWTs:** match `std.net.url.UrlError` as
    `Invalid { input, reason }` or `Resolve { path, base, reason }`.
    `std.crypto.password.PasswordError`'s `MalformedHash` and `HashFailed`
    carry a string, and `EntropyUnavailable(detail)` is new. `std.crypto.jwt`
    calls take `jwt.Algorithm.Hs256`, `Hs384` or `Hs512` in place of an
    algorithm string, and every `JwtError` except `AllocationFailure` carries
    a string.
- **Timeouts are per call.** `client.set_timeout(d)`,
  `dns.resolve_timed(host, d)` and `dns.lookup_host_timed(host, d)` are
  removed (`E_PATH_MEMBER_NOT_FOUND`). Write `client.get(url, timeout: 2s)`,
  `dns.resolve(host, timeout: d)` and `dns.lookup_host(host, timeout: d)`,
  and handle `NetError.TimedOut` and `AddressNotAvailable`; the removed calls
  returned bare values. Files report `IoError.TimedOut`, atomic replacement
  distinguishes `NotCommitted` before work starts from `Uncertain` after it,
  TCP sends report `SendError.WriteTimedOut(n)` with the committed prefix,
  and `Child.wait()` can return `ProcessError.TimedOut(d)` without reaping
  the child.
- **`path.combine(a, b)` is `path.join(a, b)`**; the old name is
  `E_PATH_MEMBER_NOT_FOUND`. The result is the same.
- **`string.lines()` drops the empty last line.** `"a\nb\n".lines()` is
  `["a", "b"]`, where it was `["a", "b", ""]`, and an empty string has no
  lines. This compiles unchanged: look for `.lines()` results that are
  counted, indexed from the end, popped or joined again, and remove code that
  dropped the extra entry, or call `split("\n")` to keep it.
- **`HashSet.clone()` on a type parameter needs `T: Clone`**, as
  `HashMap.clone()` does for its values (`E_ELEMENT_NO_COPY`).
- **Iterating a `HashSet` yields `HashSetIter<T>`.** An annotation of
  `VecIter<T>` on `set.into_iter()` is `E_TYPE_MISMATCH`; use
  `HashSetIter<T>`, or `to_vec().into_iter()` for a `VecIter`. Build cursors
  with `into_iter()`, not from their fields.

#### Attributes, imports and syntax

- **Offloaded calls need `Send` values.** An `#[offload]` or `#[blocking_on]`
  extern function whose parameter or result is not `Send` is refused with
  `E_OFFLOAD_SIGNATURE` or `E_BLOCKING_ON_SIGNATURE` respectively. This covers `Rc<T>`, `Weak<T>` and any record, enum,
  tuple or collection holding one. These compiled, and the blocking-pool thread
  could change the reference count while the caller used it. Pass the values
  the C function reads, such as the record inside the `Rc`, instead.
- **Imports of private names are refused.** `import shapes.{area};` is
  `E_VISIBILITY_PRIVATE` when `area` is private to `shapes`, and
  `E_VISIBILITY_PACKAGE` when it is `package`-visible in another package; it
  compiled and bound nothing. Mark the declaration `pub`, or remove the name.
- **Private trait methods stay inside their module.** Calling a method of
  another module's private trait is `E_VISIBILITY_PRIVATE`, and one of
  another package's `package trait` is `E_VISIBILITY_PACKAGE`, also through a
  value, a bound or a trait object. Mark the trait `pub`, or add a public
  function that makes the call.
- **A quoted file import also binds its file name.** `import "lib/base64.hew";`
  answers to `base64.encode`, so a second import bound to the same name, such
  as `import std.encoding.base64;`, is `E_IMPORT_BINDING_COLLISION`; one
  silently shadowed the other. Give one its own qualifier, as in
  `import std.encoding.base64 as std_base64;`. Two quoted files with the same
  file name can still be imported together.
- **Compiler-only attributes are refused outside `std/`.** `#[lang_item]`,
  `#[intrinsic]`, `#[runtime_capability]` and `#[runtime]` are
  `E_UNKNOWN_ATTRIBUTE`. So is `#[returns_receiver]` everywhere: use
  `var self` for a method that mutates its receiver, or assign the result
  back, as in `b = b.push(x);`.
- **Attribute arguments are checked** (`E_ATTRIBUTE_ARGUMENT`).
  `#[resource]`, `#[linear]`, `#[opaque]` and `#[intercept]` take none, and
  `#[deprecated]` takes none or one quoted reason, as in
  `#[deprecated("use Reader")]`.
- **A record literal's name cannot be in parentheses.** `(Pair<i64>) { a: 1 }`
  is a syntax error (`E_UNEXPECTED_TOKEN`), as `(Point) { x: 1 }` was. Remove
  the parentheses.
- **A variadic `extern` is declared with C's `, ...`**, as in
  `fn printf(fmt: *const u8, ...) -> i32;`. The old bare `..` after the
  parameters is `E_SYNTAX` with a fix that writes `, ...`.
- **Distributed operations are native-only.** For a WASI target, method calls
  on `std.net.PeerSession`, `std.net.Export` and
  `std.net.cluster.Subscription` are `E_TARGET_UNSUPPORTED`. Keep them in a
  native host.

#### Tooling

- **`hew wire check --against` fails on new required fields** and on
  optional fields removed without `reserved`, even when a field carries
  `since`; both were warnings or nothing. Run it before deploying.
- **The `repeated_detach` warning is on by default.** A loop that repeatedly
  detaches shared storage can fail a build that treats warnings as errors.
  Save only what you need before the write, or write the entry in place
  (`m[k].push(x);`); the editor and `hew fix` offer that edit when it is safe.
- **Two more warnings are on by default.** `invalid_stdlib_literal` flags a
  constant argument certain to fail a standard-library call, and
  `dead_error_handler` flags `handle` or `?` on a result whose error type is
  `Never` or an empty enum. Fix the argument or remove the handler before
  building with `--Werror`.

### Behaviour changes

- Lookup and session-offer admission match each `#[wire]` field and variant
  by its number and its text key together: the `#[serial(key)]` value or the
  case-converted name. Two peers that number two same-typed fields, or two
  unit variants, the other way round are refused with
  `LookupError.TypeMismatch` or the incompatible-offer error. They used to be
  admitted, and each side read the other's values in the wrong field. A
  member whose key changes at the same number is still admitted.
- A metadata key's schema fingerprint covers each field and variant text key
  with its number. Renaming a member of the value type, or exchanging two
  numbers, makes the old and new keys incompatible. Upgrade the peers that
  share the key together.
- A node closes a connection whose peer accepts no byte for 10 seconds, and
  holds at most 64 MiB of unsent data for each peer. When that fills, new calls
  to the peer wait as suspended turns, and new requests from it are refused
  with `WorkerAtCapacity`.
- A remote call that ends before its first byte is written reports that it was
  not sent. It used to report an uncertain outcome.
- A remote client that stays unreachable until the cluster forgets it, 30
  seconds after declaring it dead by default, loses its actor handles. Handles
  from `Node.lookup` then answer `ActorError.Dead`. They used to work again
  when the same process reconnected. Look the actor up again after an outage.
- `std.net.http.codec` ends a body after `Content-Length` bytes and returns
  what follows from `remaining()`. A request without `Content-Length`, and a
  1xx, 204 or 304 response, has no body. The body used to include every
  buffered byte after the head.
- `codec.parse_request` and `codec.parse_response` refuse header lines with
  control characters other than tab, a space before the colon, a name that is
  not an HTTP token, or folding onto a second line. `parse_request` also
  refuses a second `Host` header. Both refuse control characters in a request
  target or a status line. `codec.build_request` refuses a space in the
  method, host or path. Percent-encode spaces in a path.
- `codec.parse_request` and `codec.parse_response` return `TooLarge` for more
  than 256 header lines, and `codec.over_limit` and
  `codec.response_over_limit` return true for them. Only the 64 KiB limit on
  the head applied before. Send fewer headers, or join values that belong to
  one header with commas.
- `codec.parse_request` and `codec.parse_response` return `TooLarge` for a
  `Content-Length` of more than 19 digits, leading zeros included, and
  `codec.over_limit`, `codec.request_complete` and
  `codec.response_over_limit` return true for it. HTTP allows leading-zero
  padding, and values up to 19 digits still parse when they fit the body limit.
  Strip excess leading zeros from `Content-Length` values.

#### Copies, `Clone` and collections

- **An authored `impl Clone` runs for every copy that clones.** Hew 0.14.0
  skipped it at most copies, even at an explicit `.clone()`. It now runs for
  an explicit `.clone()`, for copies of values that hold the type (including
  a type that holds an `Rc` or `Weak`: if your `clone` makes a new `Rc`,
  copies no longer share the original's), and where a function body copies
  a borrowed parameter, as in `var rest = t`. A `clone` that prints, counts or allocates is now seen.
  - A borrowed parameter that the body copies is cloned on every call. In an
    accumulator written `v = add(v, x)` over a record with such a field, this
    makes a loop quadratic (about 1.5 million instructions growing to
    140 million at 5,000 calls). Declare the parameter `consume`, as in
    `fn add(consume v: Bag, x: i64)`, to take the caller's value.
  - A repeat `[x; n]` runs an authored `Clone` once for each element, or one
    time fewer where `x` moves into an element at its last use. Whether an
    element is copied from `x` or from another element is not specified, so
    a `clone` that changes the value may leave the elements different.
  - `Vec`, `HashMap` and `HashSet` are copy-on-write: copies share one
    backing until a write detaches the changed level, so a plain-data
    element's `Clone` runs when a shared copy is first written, not at the
    `.clone()` call. A copy no longer retains each `Rc` element, an actor's
    heap budget counts a retained backing once, and a write to a shared
    collection, including removing an end of a `Vec`, needs room for the
    replacement.
- `into_iter()` on a vector that is still used afterwards runs the element's
  authored `Clone` once for each item it yields. 0.14.0 yielded those items
  without running it.
- A value that holds an `Rc` or `Weak` and has no authored `Clone`, such as a
  record with an `Rc` field, is no longer moved out of a variable when the
  body binds a copy of it at its last read, as in `let b = a;`. `a` stays a
  holder until its scope ends, so the count is one higher there and a
  resource it shares closes later. Handing the value to a `consume`
  parameter, a collection, a `match` on its enum variant or back to its own
  variable still moves it. A tuple, record, nested-payload or `let` pattern
  copies the parts it binds, and the variable keeps its value until its
  scope ends.
- A record literal's `..base` is evaluated before its fields, wherever it is
  written. It used to be evaluated after them, so a field that printed or
  changed the base's variable ran first. A base moved out of a variable,
  because a field it supplies has no copy, still moves last.
- An authored `Clone` runs less often in calls: not for an argument that a
  later argument leaves alone, and not for a variable passed to a `consume`
  parameter that a later argument reads. Its side effects no longer appear
  there.
- A destructuring `for` loop runs an authored `Clone` at most once per item,
  and not at all over a collection it consumes, where it used to run two or
  three times.
- **A resource passed to a `consume self` trait default closes when the
  default returns**, not when the caller's binding leaves scope. Move work
  that needs it open before the call or into the default.
- **A `_` arm closes a resource it ignores.**
  `match open() { _ => println("ignored") }` dropped the value without its
  `close`; `close` now runs once, after the arm. A named local that every arm
  ignores closes at the end of its scope. Bind the value to a name to keep it
  open.
- **`HashMap.update` and compound writes.** If an `update` callback faults
  after taking the value, the key is absent on recovery; a fault before the
  transfer leaves the map unchanged. `m[k] += x` faults when its right side
  removes the key, instead of reinserting it.

#### Numbers and text

- Constants that mix integer widths compute each operation at its own width.
  With `const SMALL: u8 = 1;` and `const BIG: u32 = 0;`, the constant
  `~SMALL | BIG` was `4294967294` and is now `254`, as in a function. Widen
  the operand first, as in `const WIDE: u32 = 1;`, for the old value.
- **An unallocatable `string.repeat` or pad traps the actor.**
  `string.repeat` and `pad_left`/`pad_right` with a length that cannot be
  allocated trap the actor with `HeapExceeded`. They used to abort the process.
- **Float `math.min` and `math.max` follow IEEE 754-2019** `minimumNumber`
  and `maximumNumber` everywhere: of the two zeros, `min` gives `-0.0` and
  `max` gives `+0.0` in either order. The result depended on the engine, the
  operand order and the optimization level. NaN results are unchanged.
- **`vec.min` and `vec.max` over floats skip NaN** unless every element is
  NaN, where a leading NaN won. Of the two zeros, `vec.min` returns `-0.0`
  and `vec.max` returns `+0.0`, where they returned whichever came first.
- **`"-0.0".to_float()` returns `-0.0`**, where it returned `+0.0`.

#### Actors, timers and deadlines

- **The first Ctrl-C or SIGTERM ends `main`.** It used to leave `main`
  running until it returned: a `sleep`, a loop or a wait for standard input
  ran on, and a call to an actor returned `ActorError.NodeNotRunning` or
  `SendError.LocalShutdown`. The signal now ends `main` where it waits, or at
  its next loop check. Its deferred actions run, its resources close, and
  turns that actors had accepted finish. Code after that point in `main` no
  longer runs. Move what must happen at the end into a `defer` or a stop hook,
  or call `os.wait_for_shutdown()`: a `main` that has called it, waited for a
  connection, opened `os.shutdown_signal()` or called `shutdown()` itself is
  not ended, and its calls to actors keep working until it returns.
- **A signal no longer waits for standard input in an actor either.** Once
  only such reads remain, they are cancelled and the program stops. A program
  that has called `os.wait_for_shutdown()`, or that takes the signal itself
  with `os.shutdown_signal()`, still waits for its input.
- **After `shutdown()` in a handler, `main` ends at its next new work.** A
  call from `main` to an actor, also one it has just started, or a new process
  or connection, used to return an error there. `main` now ends instead, with
  its deferred actions and closes, so code that matched on those errors no
  longer runs. The same calls as above keep such a `main` running.
- **A `children` member whose supervisor is being replaced answers `Dead`.** It
  used to answer `Restarting`, although it never comes back. Start a new member
  in the set of the new supervisor.
- **A `#[max_heap]` actor is charged for results built outside its turn:**
  extern calls that return a string, bytes or a collection, `fs.read` and
  other offloaded or native I/O results, codec results, interceptor metadata,
  `split`, `lines`, regex captures and a failed `Node.peer`. A pending
  `mailbox(self, after:)` message counts as a pending send does until it is
  cancelled or delivered. A `std.deque.Deque` is charged 8 bytes per ring slot
  and a `std.encoding.protobuf.Message` 32 bytes per field plus each string's
  length, to the actor that grows it. A program near its limit can now trap
  with `HeapExceeded` where it used to run (or abort the process).
- **Periodic and mailbox timers follow the destination's overflow policy.** A
  slow `#[every]` handler has at most one tick pending: ticks that fall due
  while one waits are dropped, the next tick keeps the phase set at spawn,
  and pending ticks no longer keep a program running after `main` returns.
  On a `block` mailbox a one-shot timer holds its delivery until there is
  room instead of dropping it; write `on_full: .Reject` on
  `mailbox(self, after: d, on_full: .Reject)` to skip a delivery that would
  wait. Code that counted every elapsed interval should compute the count
  from `instant.now()`.
- **Overflow and waiters.** One-way submissions follow the destination's
  overflow policy. Completion calls and stream starts are never discarded or
  evicted, so a full `drop_old` mailbox holding only an obligated call refuses
  an ordinary submission with `Full`. `waiters: 0;` refuses any call that
  would park. Lowering a mailbox limit keeps queued messages and waiting
  senders; raising capacity wakes waiting senders at once.
- **`ActorError.Refused.outcome()` is `CallOutcome.Ran`**: the refusing
  interceptor and any outer layers ran and may have had effects. Retry a
  refused call only when it is safe to repeat. In an interceptor, a one-way
  `.Reject` submission reports acceptance at once; when an ownership transfer
  or remote acknowledgement would have to wait, it returns the sealed request
  with `SendError.Backpressure`.
- **Crash hooks and trapped replies report a delivery stage**:
  `BeforeHandler` (including refusal cleanup), `InHandler` or
  `AfterHandler`. Lifecycle and system faults have none.
- **Actor generator streams start at the first pull.** Calling an actor
  generator constructs the stream; its first pull submits the request, and
  closing an unopened stream discards the arguments without running the
  handler. Once started, the producer holds its actor until the consumer
  closes the stream or reads its end or terminal failure. Calling back into
  the producer before that, including through a joined task, crashes the
  waiting turn with `CrashKind.WaitCycle`.
- **Standard-library I/O inherits deadlines.** I/O inherits the earliest
  active scope or incoming request deadline, and a per-call `timeout:` can
  only shorten it. Zero and negative budgets expire at once. A claimed
  handler keeps running after the incoming deadline, but later typed I/O
  fails. One-way handlers inherit no sender deadline after admission.
- **Transport reads report errors.** A transport read failure is a typed
  `fs.IoError` instead of a trap in the reading actor. A losing `select` arm
  leaves socket bytes and pending errors in place, a ready item or end of
  data wins over expiry, and a file read that crosses its deadline delivers
  its chunk before the terminal `IoError.TimedOut`.
- **Cleanup failures come first.** A failing `close()` during cancellation
  becomes the primary fault; handle it even if the operation was cancelled.
  Programs that log node startup, WebSocket or TLS failures should log the
  returned diagnostic themselves.
- **Open wire enums accept unknown tags.** A reader of an open `#[wire]` enum
  skips an unknown tag's payload and yields an unnamed value that a wildcard
  or an irrefutable binding matches. Encoding that value, or letting it reach
  a known-only match inside the declaring package, raises a recoverable
  fault. Closed wire enums still refuse unknown tags.
- **Children sets** return a refused member start's keys with `.retry()`,
  and an initialization fault returns `Faulted(info)`.
- **A set member's `init` runs beside its supervisor.** Starts no longer
  wait for one another's `init`, and a member joins its set when its own
  `init` returns, so members started together join in the order their
  starts finish, not the order they began. That order is the set's start
  order, which stopping reverses. A member whose `init` returns during a
  group restart joins the rebuilt group. Code that relied on one start
  finishing before the next began should wait for the first start's result.
- **Under the deterministic driver**, `timestamp.now()` starts at the Unix
  epoch and advances with `instant.now()`. Tests that need the host's date
  use `#[real_time]`.
- **With trace recording disabled**, relays forward the incoming trace
  identifiers unchanged. Use `call.trace()` for the sender's identifiers and
  `@trace_span` for the receiving span.

- **A remote monitor or link keeps its grant.** A monitor or link made through a
  handle from `Node.lookup` used to give its grant back when the handle was
  dropped. It now keeps the grant while it lasts, because the peer needs it to
  register the observation again after a dropped connection. A program that
  watches more than 64 actors of one node without holding their handles can get
  `LookupError.AtCapacity`. Raise `HEW_NODE_GRANT_LIMIT` on the node that
  publishes them, or close monitors that are no longer needed.
- **`terminate` cuts a supervisor that is already stopping.** After `stop(app)`,
  `terminate(app)` ends the stop hooks that still run. It used to have no effect.
  Leave out the `terminate` where the hooks must finish.
- **`terminate` ends a `transient` child that waits out its restart delay.** The
  child stays gone, and the crash that began the delay counts toward the exit
  status. The child used to come back. Declare it `permanent` if it must return.
- **A restart delay in a nested supervisor no longer holds the root's `stop`.**
  The stop used to wait until the delay had passed and the child had restarted.
  Now it cancels the restart, and the crash counts toward the exit status. To let
  the restart finish first, wait for it before the stop:

  ```hew
  restarted(app.inner.worker);
  stop(app);
  ```

- **A panic in a replacement's `init` after `stop(child)` counts as a crash.** The
  program can exit with status 1 where it used to exit with 0. Handle the failure
  inside `init`, or make the replacement's `init` unable to fail.
- **A `transient` child waits out its `backoff` after `terminate`.** It used to
  restart at once. Leave out `backoff:` on a child that must return at once.
- **A `transient` nested supervisor restarts after `terminate`.** It follows the
  rule every other `transient` child follows. It used to stay gone. Use `stop` to
  end it for good.
- **`stopped(role)` returns at once when the role ended before its supervisor was
  replaced.** It used to wait for the new supervisor's child to end. To wait for
  the live child's end, use `monitor(role)`.
- **A terminated child's restart delay keeps the program alive after `main`.** The
  child comes back and the program then ends as usual. It used to end during the
  delay. Stop the supervisor at the end of `main` where the restart is not wanted.
- **A crash hook's `GiveUp` or `Escalate` counts after a request too.** A crash
  that follows a `stop` or `terminate` of the child used to restart it whatever
  the hook answered. Answer `Restart` where the child must come back.

#### Standard library

- **Encoders share the decoders' depth limit.** `encode` in
  `std.encoding.json`, `yaml`, `toml`, `cbor` and `msgpack` faults for a
  value nested more than 127 levels deep; TOML also limits tables and the
  arrays of one value to 80 levels each. JSON, CBOR and MessagePack wrote
  such a document while the stack lasted, and YAML aborted the process past
  128 levels. Encode a long chain as a list, or its parts one by one.
- **OS errors carry their description.** `fs.IoError`, `net.NetError` and
  `process.ProcessError.System` print as
  `NotFound(2): No such file or directory`. Match the variant and code, not
  the text, which varies by host and language.
- **Child process working directories** fail alike on every host: a missing
  directory is `ProcessError.NotFound` (Windows returned `LaunchFailed`) and a
  directory that is a file is `LaunchFailed` (macOS 15 returned `NotFound`),
  from `process.start_with_options` and `Command.output_with_options`.
- **HTTP header names are checked.** A server `Request.header(name)` and a
  client `Response.header(name)` reject an empty or malformed name; only a
  valid name absent from the message returns `None`.
- **`regex.new` bounds memory.** A pattern whose groups and repetitions could
  make one search need more than 256 MiB returns
  `RegexError.InvalidPattern`. Use non-capturing groups `(?:...)` where the
  text is not read, or lower the counts. Regex literals are not affected.
- **`msgpack.to_json` refuses non-finite numbers** with
  `MsgpackError.UnsupportedValue`.
- **Paths:** under generator confinement, `path.absolute` rejects relative
  and undeclared paths with permission denied instead of resolving against
  the host's working directory. On Unix, `path.glob` fails with
  `PathError.Io` when an expansion matches a non-UTF-8 file name, where it
  skipped the entry.
- **Bounded `#[max_heap]` budgets** may need room: the largest `CodecError`
  payload grew by eight bytes, so a generator's
  `Result<i64, CodecError>` output slot costs 24 bytes.

- **`lines()` on a transport reports invalid UTF-8.** `lines()` on a file,
  socket or child stream yields `.Err(IoError.InvalidUtf8(error))` for a line
  that is not UTF-8 and then ends. It used to fault the reading task. A loop
  that relied on the fault to stop must handle the `.Err`.
- **`f32` decoding refuses out-of-range numbers.** `json.decode<f32>`,
  `cbor.decode<f32>`, `msgpack.decode<f32>` and the other decoders refuse a
  finite number past the `f32` range with `.Err(DecodeError.Range)`. They used
  to return `.Ok` with an infinity. Decode into `f64` to accept such numbers.
- **Decompression reads every gzip member and refuses trailing bytes.**
  `compress.gzip_decompress` returns the data of every member of a
  multi-member file, and the output limit covers their sum. It used to return
  the first member. `gzip_decompress`, `zlib_decompress` and
  `deflate_decompress` refuse bytes after the compressed data as corrupt
  input; they used to ignore them. Zero bytes after the last gzip member,
  the padding of a block-padded `.tar.gz`, are still accepted, as GNU gzip
  accepts them.
- **`string.to_float()` rounds correctly.** Some results differ from 0.14 in
  the last bit, `"0e400"` is `0.0` rather than NaN, `"5e-324"` is the least
  subnormal rather than `0.0`, and an exponent of 13 or more digits gives an
  infinity or zero instead of hanging or trapping.
- **`stream.forward_io` reports a stopped write.** It returns
  `IoError.TimedOut` when a write to the destination passes its deadline
  partway through an item, and `IoError.Cancelled` when the write is
  cancelled. It used to return success. A destination that closes still ends
  forwarding without an error.
- **A QUIC send stopped by a deadline resets the stream.** A `send` or
  `send_timeout` that a deadline or cancellation stops resets the stream's
  send side. Later sends on that stream fail and the peer sees a reset. Open a
  new stream to send again.
- **`frames(stream.Lines {})` limits a line to 1 MiB.** A line longer than
  1,048,576 bytes before its newline is `CodecError.FrameTooLarge`, whether
  or not its newline has arrived. A longer line used to be accepted, and one
  that never ended was buffered without limit. Use `LengthPrefixed` or your
  own codec for longer records.
- **`quic.new_client()` checks the server's certificate.** It verifies the
  certificate against the bundled public authorities, where it used to accept
  any. For a private authority, use `quic.new_client_with_ca(pem)`, and give the
  server a certificate that this authority issued: a certificate marked as an
  authority itself, as `openssl req -x509` makes by default, is refused as a
  server's. For a local test server that made its own certificate with `quic.new_server`, use
  `quic.new_insecure_client()`, which accepts any server.
- **The HTTP client refuses a redirect from `https://` to `http://`.** The
  request fails instead of sending its headers over a connection that anyone on
  the path can read. Request the final address directly if a server you trust
  still redirects this way.
- **`std.crypto.password` refuses extreme costs.** `password.hash_custom`
  returns `PasswordError.InvalidCost` for a cost above 100, and
  `password.verify` fails for a stored hash that asks for more than 1 GiB of
  memory, 100 iterations or 16 lanes. Lower the cost before upgrading if a
  program uses more, and hash those passwords again.
- **`ipnet.is_private()` and `ipnet.is_loopback()` cover more ranges.**
  `is_private()` also returns `true` for IPv4 link-local (`169.254.0.0/16`),
  this host (`0.0.0.0/8`), carrier-grade NAT (`100.64.0.0/10`), protocol
  assignments (`192.0.0.0/24`) and benchmarking (`198.18.0.0/15`), and for IPv6
  `::`, unique local (`fc00::/7`), link-local (`fe80::/10`), site-local
  (`fec0::/10`) and local NAT64 (`64:ff9b:1::/48`). Both functions look at the
  IPv4 address inside an IPv4-mapped, IPv4-compatible, NAT64 or 6to4 IPv6
  address. To mean only RFC 1918, test its three ranges with
  `ipnet.cidr_contains`.
- **A log message stays text.** With JSON output, `key=value` words inside the
  message used to become fields of their own; only the values passed as fields
  do now, so pass `log.info_with("done", [log.field_int("id", id)])` instead of
  writing `id=7` into the message. With text output, a line break or other
  control character in a message prints as an escape such as `\n`, and a field
  value that needs quotes keeps them: `user="John Doe"`. Spaces, `=`, quotes and
  control characters in a field's key become `_`. Update searches and
  dashboards that look for the old text.
- **`std.text.template` nests blocks at most 64 deep.** A template with more
  nested `{{if}}` and `{{range}}` blocks fails with
  `TemplateError.MaxDepthExceeded`.
- **A test is refused for every host operation it can reach.** That now
  includes one behind a value's `close()` or `#[on(abandon)]` method, a one-way
  send, or an actor's hooks and `#[every]` handlers. A spawned actor's other
  handlers count only when something sends to them. Operators and `Clone`,
  `Display`, `From`, `Eq`, `Ord` and `Hash` methods count for every type whose
  values the test handles, whether or not it runs them, and so do the functions
  stored in fields that such a method calls. Mark such a test `#[real_time]`.

  Generators and `#[confined]` functions follow the same rule, so code that
  compiled can now be refused. Move the host operation out of the method, or
  pass the file, connection or service in.

  A test is also refused when an actor's `#[on(start)]`, `#[on(stop)]` or
  `#[every]` handler calls a function held in the actor's state, even one that
  does no I/O.

  A `#[confined]` function that handles a value whose `Display` prints a `dyn`
  field is refused even if it never prints the value.

#### Command line and packages

- **Homebrew's `hew` installs finished releases only.** It used to follow
  release candidates. To keep receiving them, run `brew uninstall hew` and
  `brew install hew-lang/hew/hew-next`. `hew-stable` still works, with the same
  releases as `hew`.
- **`--locked` checks every local package and installed copy.** `hew build`,
  `hew run` and `hew check` with `--locked` refuse a `hew.lock` whose local
  packages no longer match their manifests, including a path dependency of a
  path dependency that moved or changed its requirement. They used to build
  with the packages the lock had linked. Run `hew pkg install` to update the
  lock. `--locked` also checksums each registry package in `.hew/packages`
  against `hew.lock` on every build, and installs again one that differs, so a
  locked build reads each of those packages in full.
- **Copied path dependencies refuse links.** On Windows, a path dependency
  that Hew copies because a junction cannot reach it, on a network share or a
  FAT or exFAT volume, may no longer hold a symbolic link or junction. The
  copy used to follow the link; it is now refused, as `hew pkg publish`
  refuses one. Replace the link with the files it points to.
- **Commands moved.** The old spellings are refused, and exit with 2:
  - registry and package commands are under `hew pkg`: `hew pkg install`,
    `publish`, `native build`, `key generate`, `outdated`, `search`, `info`,
    `list`, `yank`, `deprecate`, `index`, `login`, `logout` and `namespace`.
    `hew add`, `hew remove`, `hew update` and `hew tree` stay;
  - `hew watch FILE` is `hew check --watch FILE` (`build`, `run` and `test`
    take `--watch` too), and `hew watch --run` is `hew run --watch`;
  - `hew check --fix` is `hew fix`, `hew debug --attach PID` is
    `hew debug attach PID` and `hew symbolize` is `hew debug symbolize`;
  - `hew check --explain-cow FILE` is `hew query cow FILE`, and
    `--project-dir DIR` is `hew -C DIR`;
  - `hew tool live` is removed: run `hew eval`, with `hew -C DIR eval` for
    another project. The new `hew live` is a different command that reloads
    a running program.

  A moved subcommand's error names the new spelling; a removed command or
  flag is reported as unknown. Update CI scripts and Makefiles.

- **One `--format` flag.** Replace `hew eval --json`,
  `hew node identity --json` and `hew tool expand --json` with
  `--format json`; `hew machine diagram --dot` and `--format graphviz` with
  `--format dot`; and `hew doc -f md` with `hew doc --format markdown`. Every
  command whose output is text or JSON reads `HEW_FORMAT`, so a shell with
  `HEW_FORMAT=json` set switches them to JSON; `--format text` overrides it.
- **Exit statuses.** A failure of the machine, the network, the registry or
  credentials exits with 5, where most exited with 1. A wrong command line
  exits with 2, including a source file that does not exist and a missing
  `hew.toml`. `hew pkg search` and `hew pkg info` fall back to the local
  cache when the registry cannot be reached. 3 and 4 still mean a compiler limitation and a compiler bug,
  and `hew run` passes on the program's own status. Test for any non-zero
  status, or for the one you mean.
- **Failure messages have codes.** A failure that is not a diagnostic reads
  `error[E_USAGE]: ...` instead of `Error: ...`, and with `--format json` or
  `HEW_FORMAT=json` it is one `hew.error/1` object on stdout, or an entry in
  the diagnostics array of commands that print one. Match the code, not the
  text. A flag that does not parse keeps its `error: ...` line.
- **Builds optimize by default.** `hew build`, `hew run`, `hew test` and
  `hew run --watch` compile at `--opt-level 2`. Pass `-g` to `hew build` or
  `hew run` for a debugger, or `--opt-level 0` to any of them for the fastest
  compile. `[native]` C, C++ and assembly
  sources follow the same level.
- **Commands install missing dependencies.** `hew build`, `hew check`,
  `hew run` and `hew test` do what `hew pkg install` does when a dependency is
  missing or `hew.lock` is out of date, and can write `hew.lock` and
  `.hew/packages` or use the network. Pass `--locked` in CI to fail when
  `hew.lock` would change, or `--offline` to fail when the network is needed.
  `--offline` alone can still write `hew.lock` and install local and cached
  packages.
  Packages placed by hand still build without a `hew.lock` when they satisfy
  every requirement and Hew has never installed into that `.hew/packages`.
- **`hew eval` keeps values and has no default time limit.** The prompt runs
  each `let` and `var` once and keeps the value, so a later line that reuses a
  consumed name is refused instead of making a fresh one. Pass `--timeout 30`
  to restore the old 30-second limit. Output appears as the program writes
  it, and `hew eval` ends with the program's exit status (with
  `--format json`, it exits 1 and reports `exit_code`). A missing file exits
  with 2. `:items` is gone; `:session` lists definitions and values.
- **Whole packages are checked.** `hew check` on a package,
  `hew check --workspace` and `hew pkg publish` check every module, not only
  those the entry imports, so a broken module nothing imported now fails.
  Fix or delete it, or move helpers under `tests/`, `examples/` or
  `benches/`. `hew pkg publish` also leaves out files that `include` and
  `exclude` keep from the archive. `hew check --target TRIPLE` still checks
  only what the entry reaches. `hew check DIR` inside a package checks the
  modules in `DIR`.
- **`hew test`** fails when a test file's imports cannot be resolved, where
  it warned and could pass, and leaves out the tests of a package nested in
  the one it tests unless their workspace lists it (run `hew test DIR`).
- **Dependency versions.** `hew add NAME` writes `^` and the newest version,
  where it wrote `*` (pass `--version "*"` for the old form); in a workspace,
  a member called `NAME` comes first. `hew update` asks the registry and moves
  `hew.lock` to the newest versions `hew.toml` admits, where it wrote cached
  versions into `hew.toml`; run `hew add NAME` or edit the requirement for a
  new major version. `hew pkg install`, and a build after a `hew.toml`
  change, keep every locked version that still fits. `hew pkg outdated` asks
  the registry, prints Package, Requirement, Locked, Compatible, Latest and
  Status, and its JSON gains `locked` and `compatible`.
- **Local packages.** A `path` in the root package's `hew.toml` decides where
  every package of that name comes from, also for dependencies that ask for
  it by version. `hew.lock` records a local package by a path relative to the
  lock; an older lock with an absolute path works until the next
  `hew pkg install`. `hew pkg install` refuses a package that would land
  inside a path dependency, such as `a.b` beside `a = { path = "../a" }`;
  depend on one of the two by version, or rename one.
- **Packages from the official registry** need a counter-signature by the
  registry key that Hew carries, whichever server or mirror sent them. Only
  `slepp/helloworld` 0.1.0 to 0.5.2 has none; use a newer version. Packages
  that an earlier Hew cached are downloaded again. A build with `--offline`
  refuses them, so run `hew pkg install` online once after the upgrade. Other
  registries work as before.
- **Diagnostic paths and codes.** Diagnostics, in text and JSON, name a file
  below the current directory relative to it; a source given as an absolute
  path keeps it. A module that `hew.toml` does not declare is
  `E_MODULE_NOT_FOUND` at its place in the source, where it was `E_MESSAGE`.
- **The browser and mobile sandbox** ends a run with `budget_exhausted` and
  `allocation budget exhausted` once the program has allocated 512 MiB for
  strings, collections and output, counting memory since released. Set
  `allocationBudget` in the run options for more. Native programs are
  unaffected.
- **The processor example** can return HTTP 429 earlier when no connected
  worker offers a job's profile. Once a worker connects, jobs pinned to
  unavailable workers share the backlog with movable jobs that have no
  matching profile. Retry with the same sequence.
- **`hew pkg install` refuses a package without signatures.** A missing
  signature used to give a warning. A package from the official registry needs
  the registry's signature, and Hew also checks the publisher's when the record
  carries one that it can read. A package from any other registry needs both.
  For a registry that does not sign packages, pass `--allow-unsigned` to
  `hew pkg install`, also with `--locked`, and to `hew update` and
  `hew pkg publish`. `--allow-unsigned` does not replace the official
  registry's signature. `hew build` and `hew run` then use the packages that
  were installed. An unsigned package that you accepted once stays in this computer's cache, so
  `hew build` and installs with `--locked` or `--offline` take it from there in
  other projects too.
- **Package downloads from an HTTPS registry use HTTPS.** Hew refuses an
  `http://` download address, or a redirect to one, except on the local machine.
  Give a private registry an `https://` address in its index's `dl`.
- **`hew pkg publish` reads its key only from a private file of its own.** It refuses
  an `id_ed25519` that other accounts can read, or that is a symbolic link, and a
  `credentials.toml` that is a symbolic link. Run `chmod 600` on the key, and put
  the files themselves in Hew's directory. On Windows, Hew restricts the files
  that an earlier version wrote the first time it reads them.
- **`[native]` takes compiler flags from a known list.** `cflags`, `cxxflags` and
  `asflags` accept `-std=`, `-O`, `-g`, `-W<name>`, `-D`, `-U`, `-I`, `-isystem`,
  `-pthread`, `-m<feature>` and the `-f` flags that only change how the package's
  own sources compile; [the manifest reference](docs/package-manifest.md) has the
  list. A build stops at any other flag and names it. Name libraries in
  `link-libs` and their directories in `lib-dirs` instead of passing linker flags.
  A `pkg-config` entry is the name of an installed package, not the path of a
  `.pc` file.
- **A package archive holds only file names that every system can store.** An
  install refuses an archive whose paths contain a backslash, a control
  character or any of `:<>"|?*`, end in a dot or a space, differ only in case, or
  use a name that Windows reserves, such as `aux.hew` or `com0`.
  `hew pkg publish` refuses to make one. Rename the file and publish a new
  version.

### Native, ABI and wire changes

#### Distributed peers

- **Every cluster node needs a new key and a new enrolment.** Nodes now sign with
  ML-DSA-65 and Ed25519 together, over node protocol version 16. Nodes on
  earlier versions cannot join, and Hew refuses their key files, authority keys
  and enrolments. Each `NodeId` changes, so update any filter or service grant
  that names one.

  Upgrade the whole cluster together:
  1. Stop every node.
  2. Move the old files away: the authority key, and each node's key, its
     `.hew-state` journal and its enrolment.
  3. Create a new authority: `hew node authority --key authority.key`.
  4. Issue each node a key and an enrolment:
     `hew node admit --authority authority.key --key node.key --output node.enrollment`.
     For a node that keeps its key on its own machine, run
     `hew node identity --key node.key` there and pass the credential it prints
     with `--credential` in place of `--key`. Add `--region` where you used it.
  5. Install the files, rebuild every program with this release and start the
     nodes.

  A program built with an older Hew that is given a new enrolment stops with
  `Node.start: cannot load cluster enrolment: identity file exceeds its format
bound`. Rebuild it with this release.

  With SPIFFE admission there is no authority or enrolment: move each node's key
  and `.hew-state` journal away, and the node creates a new key when it starts.

  `Node.identity_key()`, `hew node identity` and `hew_node_api_identity_key`
  return 3968 hexadecimal digits instead of 64. Widen any fixed-size field that
  stores one, or store the 32-digit `NodeId`.

- **Nodes on an 0.15.0 candidate up to rc4 cannot join 0.15.0 nodes.** They
  speak protocol 15 and sign with Ed25519 alone. Upgrade every node together.
- **Wire protocol 16.** The distributed wire protocol moves from version 14 to
  16, and older peers are refused during the handshake: upgrade
  communicating nodes together, rebuild native and WASI programs and
  regenerate sandbox bytecode. Since version 14:
  - request tag 2 is declared submission, tag 3 stays rejection and tag 4 is
    retired;
  - envelopes carry ordered metadata at key 9 and the sender's trace context
    at key 10, and a receiver refuses a known key with an incompatible schema
    or malformed value before delivery;
  - control kinds `CTRL_LOOKUP_REQUEST` (17), `CTRL_LOOKUP_RESULT` (18) and
    `CTRL_LOOKUP_RELEASE` (19), gated by `HEW_FEATURE_LOOKUP` (`1 << 9`),
    carry remote lookups;
  - the `failure-diagnostic` payload is version 2 and carries the delivery
    stage;
  - each frame or setup payload is one complete CBOR value with no trailing
    bytes or duplicate keys, using integer field keys, link policy tags 0
    through 4, reciprocity flags 0 or 1 and setup status codes 0 through 3.
- **Service contracts are structural.** Service acquisition and request
  codec registration take a length-delimited structural contract, and peers
  advertise it in the authenticated handshake; the old offer field is
  reserved. A service acquired by a peer has at most 256 operations and a
  65,408-byte compact descriptor (`E_WIRE_SERVICE_CONTRACT` at the peer
  call); local-only actors have no limit. Emitted `contract.json` packages
  are version 2: operation signatures and shared schemas replace digest
  strings. Rust embedders use the checked handler's `wire_declaration` and
  `hew_codec::contract::Contract` in place of `Operation::identity`.
- **Open enums change layout.** Standard-library error enums, codec tables
  and open `#[wire]` enums, which hold an unknown value as its tag and
  payload, have new native layouts. Rebuild services and clients together.
  `hew wire check` accepts added variants on open baselines only.

#### C embedders and runtime exports

- **`hew_ed25519_*` is `hew_sign_*`.** The new functions take the algorithm: 0
  for ML-DSA-65 and Ed25519 together, 1 for Ed25519.
- **About 400 runtime functions that no compiled program calls are no longer
  exported.** A C caller cannot link them, and an `extern "rt"` block that
  names one is refused as unclassified.
  `scripts/runtime-export-classification.toml` lists what is still exported.
  Use the Hew surface (actors, supervisors, `std.net` nodes and the standard
  library) instead. Embedders keep the runtime handle (`hew_runtime_new`,
  `_retain`, `_release`, `_shutdown`), the `hew_host_*` host API and
  `hew_actor_drain_set`. The families affected:
  - the raw actor API (`hew_actor_ask*` except
    `hew_actor_ask_wait_take_request`, `hew_actor_send_by_id`,
    `hew_actor_try_send`, `hew_actor_spawn_opts*`, `hew_actor_spawn_bounded`,
    `hew_actor_stop`, `hew_actor_self*` except `hew_actor_self_id` and
    `hew_actor_self_token`, budget, priority, hibernation and periodic-timer
    setters), and the `hew_local_pid_*` forwarders except
    `hew_local_pid_supervisor_child_get`;
  - mailboxes, message nodes and reply channels (`hew_mailbox_*`, including
    `hew_mailbox_new_with_policy`, `hew_msg_*` except
    `hew_msg_envelope_release` and `hew_msg_envelope_release_begin`,
    `hew_reply_wait_timeout` and the `hew_reply_channel_*` setters);
  - the C supervision API (`hew_supervisor_new`, `_start`, `_add_child_*`,
    `_set_child_*`, `_get_child*`, pool members and role sends), and
    `hew_runtime::pool` (`HewActorPool`, `PoolStrategy`, `hew_pool_*`);
  - the C cluster, connection-manager, node-registration and registry APIs
    (`hew_cluster_*`, `hew_connmgr_*`, `hew_node_new`, `_connect`,
    `_register`, `_stop`, `_free`, `hew_node_name_register`, `_unregister`,
    `_whereis`, `hew_node_api_lookup_location_string`,
    `hew_node_api_unregister`, `hew_registry_*`, `hew_pid_*`), replaced by
    the publication, lease release, cluster filter-event and cancellable
    lookup entry points;
  - timer wheels, tracing spans, crash statistics, memory counters, blocking
    pools and cancellation tokens (`hew_timer_wheel_*`, `hew_trace_*` except
    `hew_trace_live_execution`, `hew_crash_*`, `hew_memory_*` except
    `hew_memory_alloc_count` and `hew_memory_bytes_live`,
    `hew_blocking_pool_*`, `hew_cancel_token_cancel`,
    `hew_cancel_token_new_child`);
  - scheduler metrics: `hew_sched_metrics_snapshot`, `HewSchedMetrics` and
    every `hew_sched_metrics_*` getter;
  - shared state, iterators and groups: `hew_arc_*`, `hew_weak_drop_arc`,
    `hew_weak_upgrade_arc` (move shared state into an actor or the host),
    `hew_iter_*` (use `hew_vec_len` and `hew_vec_get_owned`) and
    `hew_actor_group_*`, `hew_actor_await`, `hew_actor_await_all` and
    `hew_actor_park_lifecycle_cont` (use `stopped(actor)` in Hew; let the
    scheduler resume suspended lifecycle hooks);
  - `hew_checked_task_race` and `hew_http_set_timeout`;
  - legacy C-string helpers: `hew_jwt_encode`, `hew_jwt_decode`,
    `hew_jwt_free`, `hew_encrypt_open*`, `hew_http_get_string` and its
    siblings, `hew_read_file`, `hew_file_write`, `hew_stderr_write` and
    `hew_string_join`;
  - hash map and set helpers `hew_hashmap_get_borrow_layout`,
    `_get_clone_layout`, `_insert_clone_layout`, `_insert_take_layout`,
    `hew_hashmap_probe_insert_take`, `hew_hashset_insert_clone_layout`,
    `_insert_take_layout` and `hew_hashset_probe_insert_clone`, and the
    stream and sink helpers the compiler stopped emitting.
- **Deque pushes and protobuf setters report a budget refusal.**
  `hew_deque_push_front`, `hew_deque_push_back`, `hew_proto_msg_set_string`
  and `hew_proto_msg_set_varint` are replaced by `_checked` forms that return
  `0`, or `HEAP_EXCEEDED` with the deque or message unchanged when a
  `#[max_heap]` actor cannot hold the growth. `hew_string_pad_checked` pads a
  string in one write.
- **Typed vector entry points are removed.** The runtime no longer exports,
  and `hew-cabi` no longer declares, scalar constructors other than
  `hew_vec_new`, `_new_i64`, `_new_f64` and `_new_str`; `push_*` other than
  `_push_i32`, `_push_i64` and `_push_f64`; `get_*` other than `_get_i64`;
  every scalar `set_*` and `pop_*`; the `_generic` family and the `_layout`
  family other than `_new_with_layout` and `_push_layout`; typed `sort`,
  `reverse`, `contains` (other than `_contains_str`), `remove`,
  `slice_range` (other than `_slice_range_owned`); and `hew_vec_append`,
  `_get_clone`, `_take_owned`, `_truncate`, `_is_empty`, `_contains_owned`,
  `_contains_thunk`, `_equals_thunk`, `_remove_at_str`, `_slice_range_str`,
  `_slice_range_bytesize` and `HewVecEqThunk`. Use the string helpers
  (`hew_vec_push_str`, `_get_str`, `_set_str`, `_pop_str`, `_contains_str`,
  `_join_str`), the owned-layout helpers (`hew_vec_new_with_elem_size`,
  `_new_with_elem_layout`, `_push_owned`, `_push_owned_move`, `_get_owned`,
  `_set_owned`, `_set_owned_move`, `_pop_owned`, `_remove_at_owned`,
  `_slice_range_owned`, `_clone_owned`, `_free_owned`) and the general ones
  (`hew_vec_len`, `_clear`, `_free`, `_clone`, `_swap`, `_make_unique` and
  the new `_is_unique`). To shorten a vector, pop, slice or clear it.
- **Collection mutators take the address of the handle.** Vector, map and set
  mutators take `*mut *mut` the owned handle and may replace it: use the
  updated handle after a successful call. Collection headers and the
  `HashSet` representation changed. Rebuild native packages and embedders.
- **Sender snapshots.** C embedders that declare them update both the
  declarations and the output storage. The output grows from a 24-byte caller
  stamp to a 32-byte sender, the stamp followed by a metadata pointer, so a
  caller that keeps the old allocation is written past its end.

  ```c
  typedef struct { uint64_t kind, identity_hi, identity_lo; } HewCallerStamp;
  typedef struct { HewCallerStamp stamp; const void *metadata; } HewSender;

  /* 0.14 */
  void hew_local_sender(HewCallerStamp *out);
  void hew_coro_state_sender(const void *state, HewCallerStamp *out);

  /* 0.15 */
  void hew_local_sender(HewSender *out);
  void hew_coro_state_sender(const void *state, const void *metadata,
                             HewSender *out);
  ```

  Pass `NULL` for `metadata` when there is none.

- **Changed signatures.** Rebuild against the matching runtime:
  - `hew_actor_submit_native*`, `hew_actor_construct_native` (adds the
    waiter bound) and the sender, message, invocation, stream and timer
    interfaces, including `hew_actor_timer_new` and
    `hew_actor_timer_new_inline` (add a rejection flag, metadata and a
    seal status slot);
  - supervisor construction takes an `i64` restart count and a nanosecond
    window, and the new `hew_actor_mailbox_limits` sets mailbox limits;
  - the fifth parameter of `hew_stream_read_start_native` is the inner bytes
    layout witness (`*const HewValueLayout`, null for other item types).
    Nonblocking reads use the new `hew_stream_try_read_native`; native TCP
    uses `hew_tcp_read_stream` and `hew_checked_task_select_add_connection`;
  - generated code calls the new `hew_actor_stream_request`,
    `hew_actor_stream_result`, `hew_actor_stream_poll_release` and
    `hew_dyn_shared_clone`; shared trait objects carry a count beside the
    payload and dynamic calls carry the receiver's access mode.
- **Status codes and manifest rows.** `hew_cabi_manifest_row` has a new
  `release_symbol` field and `hew_cabi_surface.h` ownership categories. Test
  for negative status codes, not only `-1`: metric registration returns `-1`
  for an invalid name, `-2` reserved, `-3` collision and `-4` capacity;
  `hew_env_set` returns `-2` for a value containing a NUL; node calls add
  `TransportUnavailable` (`-5`), `AlreadyRunning` (`-6`), `NotRunning` (`-7`)
  and `BindFailed` (`-8`) to `hew_cabi::node::NodeFailure`. Use
  `hew_errno_message` for an OS description.
- **Circuit breakers are gone from the runtime.** No Hew program could
  configure one. The statics `HEW_CIRCUIT_BREAKER_CLOSED`, `_OPEN` and
  `_HALF_OPEN` are removed from the C header, and Hew Observe's trace events no
  longer include `supervisor_circuit_open`, `supervisor_circuit_half_open` and
  `supervisor_circuit_close`, which nothing could emit. Drop them from any
  `switch` over event types.
- `hew_log_emit` and `hew_log_emit_ex` take the entry's fields as a last
  argument, a managed string of `key=value` pairs or null.
- `hew_ser_finish_bytes` returns a fault, or null, in place of nothing.
- `hew_quic_new_client` verifies the server's certificate.
  `hew_quic_new_insecure_client` accepts any.

#### Rust crates using Hew's libraries

- **`hew_runtime::supervisor`** loses the functions that built a supervisor by
  hand (`hew_supervisor_new`, `hew_supervisor_add_child_*`,
  `hew_supervisor_set_child_*`, `HewChildSpec`, the role asks and
  `hew_actor_set_state_clone`). Declare the supervisor in Hew.
- **`hew-types`:** `service_contract::Payloads::name` is removed; a payload
  type's contract name is its declaration name.
- **`hew-codec`:** `contract::Member` equality compares `label`, and a
  contract whose table has an empty or repeated member label is invalid.
- **Rust tools matching physical MIR** bind the new `failure` edge of
  `PhysicalTerminator::ExternCall`. `RuntimeSemanticContract` has
  `result_budget()` and `publishes_managed_result()` in place of
  `publishes_managed_leaf()`.
- **`hew-cabi`:** `HewManagedStorageVisitor` has new `leaf_edges` and
  `pending` fields; set them to `None` and null when you build a visitor. A
  visitor handed to `visit_value` still has everything below the slot
  visited when the call returns. `HewVec` adds an `owners` field, and
  `hew_runtime`'s `HewLayoutHashMap` adds `owners` and `tombstones`; build
  both through their constructors.
- **`hew-auth`:** JWT errors carry `JwtErrorDetail` (`code`, `detail`), and
  validation returns the status with it. `WorkLimit::hash` and
  `WorkLimit::verify` return `Result<_, PasswordAuthError>`; a password
  mismatch is `.Ok(false)`.
- **`hew-runtime`:** `observe::HotCounterSnapshot` has ten new fields
  (`collection_retains_total`, `collection_detaches_total`,
  `string_copied_bytes_total`, `string_retains_total`,
  `dyn_copied_bytes_total`, `dyn_detaches_total`, `dyn_retains_total`,
  `collection_copied_elements_total`, `collection_copied_bytes_total`,
  `collection_traversed_slots_total`), and
  `parse_error_slot::ErrorSlotKind` adds `Dns`, `TlsConnect`, `QuicWait`,
  `Url`, `Password`, `CryptoRandom`, `EncryptOpen` and `EncryptSeal`.
- **Compiler crates.** Update exhaustive matches and constructors:
  - `hew_compile::FrontendOptions` has no `companion` field, and
    `hew_wasm::sandbox::compile_tests_to_sandbox_bytecode` no longer takes
    one; the frontend finds the file a `_test.hew` file tests from its path.
  - `FnSig` and `MethodCallRewrite` lose `returns_receiver_identity`, and
    `TypeCheckOutput` loses `method_call_preserves_receiver_identity`.
  - `hew_types::TypeErrorKind` adds `BlanketImpl`, `DerivedPredicateImpl`,
    `ImplReceiver`, `DivisionByZero`, `ShiftOverflow`, `InvalidDuration`,
    `InvalidStdlibArgument`, `MailboxBound`, `ActorContextRequired`,
    `SenderAdmission`, `WireServiceContract`, `InterceptWait`,
    `TraceContext`, `MetaKey`, `MetaDuplicate`, `MetaSchema`,
    `LambdaActorSend`, `ResourceCloseSuspends`, `ResourceTraitClose`,
    `RuntimeHookSuspends`, `VariadicArgument` and `UnknownAttribute`.
  - `hew_types::CallTarget` adds `NumericMath`, for a `math.abs`, `math.min`
    or `math.max` call until SIR selects its operation;
    `hew_types::MathGenericOp` adds `ReplacesMin` and `ReplacesMax`; and
    `hew_types::runtime_call::MathIntrinsic` drops `AbsI64`, `MinI64` and
    `MaxI64`. Integer `abs`, `min` and `max` compile to comparisons.
  - `hew_types::RuntimeCallFamily` keeps only `VecNew` and
    `Vector(VecValueOp)` of its vector variants; `VecGetElem` and
    `VecSliceElem` are gone.
  - `hew_types::ValueClass` adds `AffineHandle`.
  - `hew_types::SupervisorErrorKind` replaces `PoolCountMissing`,
    `PoolCountType`, `PoolCountNonPositive`, `PoolOfSupervisors` and
    `StrategyPoolMismatch` with `SetAffineKey`, `SetSizeType`,
    `SetSizeRange` and `SetOfSupervisors`.
  - `hew_types::LintId` adds `InvalidStdlibLiteral`, `DeadErrorHandler` and
    `RepeatedDetach`.
  - `hew_types::BuiltinType` retires `SupervisorPool`, renames
    `RegisterError` to `PublishError`, and adds `Children` and `StartKeys`.
  - `hew_types::actor_delivery`: `ActorDeliveryCall` adds `MailboxLimits`,
    `InterceptorOperation` adds `Trace` and `Meta(MetaKey)`, and
    `SendPolicy` replaces `Wait` and `DropNewest` with `Declared`.
    `hew_types::def_table::KnownDecl` replaces `WaitSend` and
    `DropNewestSend` with `DeclaredSend` and adds `StartError`, `TraceId`,
    `SpanId`, `TraceContext`, `MetaKey`, `IoError`, `OffloadError`,
    `Publication` and `Visibility`.
  - `hew_parser::ParseDiagnosticKind` replaces `LegacyRaceBraces` with
    `RaceRemoved` and adds `SupervisorPoolRetired`, `SupervisorSetTemplate`
    and `MetadataParentheses`. `hew_parser::ast::ActorDecl` replaces
    `mailbox_capacity` and `overflow_policy` with
    `mailbox: Option<MailboxDecl>`, and `ChildClause` adds `Max`.
  - `hew_sir::SemOpKind` adds `DynClone` and drops `TaskRace`.
    `hew_sir::SirOwnershipError` adds `ExternOwnership` and drops
    `InvalidGeneratorSend`. `HirExternFn` and `SirRefusalDetail` literals
    set `param_sites` and `return_site`, or `source`.
  - `hew_sir::actor::ActorOperation` replaces `SupervisorPoolView` with
    `SupervisorReplay`, `SupervisorStart`, `RetryStart` and
    `SupervisorChildren` and adds `MailboxLimits`.
  - `hew_sir::model::CallableInstance` replaces `SupervisorPoolCount` with
    `SupervisorMember`, `SupervisorIntensity` and `SupervisorSize` and adds
    `DirectBody`; `SemVariantKind` adds `UnknownWire`; `RuntimeVariantRole`
    adds `OffloadTimedOut`, `OffloadFailed`, `StartErrorFull`,
    `StartErrorStopping`, `StartErrorFaulted`, `IoErrorNotFound`,
    `IoErrorPermissionDenied`, `IoErrorAlreadyExists`, `IoErrorTimedOut`,
    `IoErrorCancelled`, `IoErrorUnsupported`, `IoErrorMessage` and
    `ActorErrorFull`.
  - `hew_mir`: `MapValueOp` and `PhysicalMapOp` add `IndexBorrow`, which
    borrows an occupied value and traps on a missing key. `PhysicalMapOp`
    also adds `CursorNext`, `OpenSlot`, `TryOpenSlot` and `RefillSlot`;
    `PhysicalVectorOp` adds `IsUnique`, `OpenSlot` and `RefillSlot`;
    `PhysicalSetOp` adds `CursorNext`; `PhysicalSelectSource` adds
    `ConnectionReceive`. `CloneAction` replaces `PoolRetain` with
    `ChildrenRetain` and adds `User`, `TraitObjectRetain` and
    `TraitObjectDetach`. `DestroyAction` replaces `PoolRelease` with
    `ChildrenRelease` and adds `EndHandle`, `SharedTraitObject` and
    `StartKeysRelease`.
  - `hew_lexer`: `Token` adds `With` and `KeywordCategory` adds `Retired`.
  - `hew_types::actor_protocol`: `MailboxContract` adds `Construction`, for
    limits that the spawn supplies, and `Bounded` adds `waiters`.
    `capacity()` returns `None` for a construction-time bound as well as for
    an unbounded mailbox, and the default is now a bound of 1,024.
    `ActorProtocolDescriptor` adds `service_contracts`, and
    `ActorHandlerDescriptor` and `ActorHandlerSpec` rename `wire_identity` to
    `wire_declaration`.
  - `hew_runtime`: `ActorErrorRole` adds `Full` and `ExitReason` adds
    `MetadataLimit`. `RequestKind` replaces `SendWait` and `SendDropNewest`
    with `SendDeclared`. `EnvelopeFrame` adds `delivery`,
    `ServiceOfferPayload` drops `handlers`, `HewExecutionContext` adds
    `deferred_actor_stream` and `incoming`, and `ActorSnapshot` and
    `hew_observe_protocol`'s `ActorInfo` add `activity`.
  - `hew_parser::ast`: `Expr` replaces `Race` with `With`,
    `OverflowFallback` drops `Block`, `SupervisorStrategy` drops
    `SimpleOneForOne`, `TypeDecl` adds `is_open`, `ChildSpec` replaces
    `is_pool` with `kind` and `has_template`, and `CallableCapabilities`
    replaces `suspends` with `wait` and `send`.
  - `hew_types`: `ActorMethodRefusal` drops `Race`; `Predicate` and `MarkerTrait` drop `Frozen`; `KnownDecl` adds
    `IoError`, `OffloadError`, `Publication` and `Visibility`;
    `ValueClass` adds `AffineHandle`; `DiagChannel` adds `Environment`;
    `SealedFields` adds `MetadataKey` and `TraceIdentity`;
    `BuiltinEnumPayload` adds `String`; `SendFact` drops
    `DeferredToClosureFacts`; `VecMethod` adds `CursorRead`;
    `VecUnsupported` replaces `FunctionGet` and `Layout` with
    `CloneWithoutCopy`; `CallableCandidate` adds `SequenceItem`;
    `CodecDirection` adds `MetaGet` and `MetaSet`; `Intrinsic` adds
    `MathReplacesMin` and `MathReplacesMax`.
  - `hew_types::runtime_call`: `RuntimeCallFamily` drops the `Vec*`,
    `Node*` and supervisor pool members and adds `ActorSetStage`,
    `ActorTrace` and `ChildrenLen`; `RuntimeCallAbiShape` drops
    `VecBool`, `VecI32GetSet`, `VecLayout`, `VecOwned` and
    `VecScalarDirect`; `RuntimeValueKind` drops `PoolMember`, `PoolView` and
    `WhereisResult`; `ServiceOp` adds `Publish`, `Lookup` and
    `ClosePublication`; `ServiceHandleKind` adds `Publication`; `TcpOp` adds
    `ReadStream`.
  - `hew_types` structs: `TypeCheckOutput` drops
    `impl_method_declaration_ids`, `pool_accessor_sites` and
    `race_operands` and adds `arithmetic_dispatch`, `children_sites`,
    `generator_views`, `io_timeouts`, `metadata_keys`,
    `moves_after_arguments`, `trait_qualified_calls` and
    `unavailable_default_bodies`. `FnSig` adds `default_supertraits`,
    `io_timeout` and `variadic`; `SupervisorRestartBudget` replaces
    `window_secs` with `window_ns`; `ClosureCaptureFact` adds `taken`;
    `Binding` and `OwnershipState` add `lent_places`; `SuspensionEffects`
    adds `nonwaiting_generators`; `NormalizedProgram` drops `transitions`;
    `DeclaredType` adds `is_std_handle`; `TraitObjectLayout` adds `shared`;
    `DataTable` and `SerialLayout` add `open`, `reserved` and `version`, and
    `hew_codec`'s `Table` adds `open` and its `property::Node` adds
    `OpenVariant`.
  - `hew_hir`: `HirExprKind` replaces `TaskRace` with `ChildrenOperation`,
    `StartMember` and `With`; `HirSupervisorStrategy` drops
    `SimpleOneForOne`; `HirSupervisorChild` replaces `is_pool` and
    `pool_count` with `is_set` and `count`; `HirSupervisorDecl` replaces
    `window_secs` with `window_ns`; `HirModule` replaces
    `pool_accessor_sites` with `io_timeouts`; `HirExternFn` adds
    `is_variadic`, `HirActorDecl` `mailbox_bounds`, `HirTypeDecl`
    `open_wire`, `HirBlock` `continues` and `exit`, `HirBinaryStep`
    `dispatch`, `HirLambdaCapture` `acquisition`, `HirBinding` and
    `HirMatchArmBinding` `origin`, and `HirSourceFacts` `return_sites` and
    `scope_exit_sites`. `BuiltinTy` adds `OptionalDuration`.
  - `hew_sir`: `SemOpKind` drops `TaskRace`; `SemRestartStrategy` drops
    `SimpleOneForOne`; `SirOwnershipError` and `SirDiagnosticKind` drop
    `InvalidGeneratorSend`; `ManagedLayoutError` drops `MissingFacts`.
    `SemActorHandler` drops `wire_identity`; `SemActor` adds `lambda_args`,
    `mailbox_dynamic`, `mailbox_waiters`, `service_contract` and
    `service_interface`; `SemSupervisor` replaces `window_secs` with
    `window_ns` and `SemSupervisorChild` `pool_count` with `is_set` and
    `count`; `SemModule` adds `clone_impls`, `nonwaiting_applications` and
    `nonwaiting_generators`; `SemGenericTemplate` drops `send_parameters`;
    `SemClosure` drops `generator_send_sites` and `locally_invoked`;
    `LoweredModule` drops `generator_send_refusals`; `SirSourceRefusal`
    drops `generator`; `SemDebugFacts` adds `checked_call_effects`,
    `return_sites` and `scope_exit_sites`; `Binding` adds `origin`,
    `ExternSignature` `c_variadic`, `ActorCallProtocol` `metadata`,
    `CallableTargets` `application` and `SemVtable` `shared`.
  - `hew_mir`: `PhysicalOp` drops `TaskRace`, `PhysicalOffload` adds `kind`
    and `observes_deadline`, and `PhysicalVtable` adds `shared`.
  - `hew_wasm::sandbox`: `RestartStrategy` drops `SimpleOneForOne`; `TrapName` adds `MetadataLimit`; `OffloadDetail`
    replaces `function` with `endpoint` and adds `observes_deadline`;
    `ServiceAcquireDetail` adds `operation`; `ManagedType` adds
    `clone_impl`; `Actor` adds `mailbox_dynamic` and `mailbox_waiters`;
    `ActorHandler` adds `stage`; `Vtable` adds `shared`; `Supervisor` drops
    `max_restarts` and `window_secs`; `SupervisorChild` replaces `is_pool`
    with `set_limit`.
  - `hew_compile`: `FrontendOptions` adds `handler_order` and `import_dirs`,
    `ImportResolutionContext` adds `import_dirs` and `live`'s `SourceView`
    adds `label`. `hew_codegen_rs`'s `ExecutableOptions` replaces
    `allow_parallel_object` with `link_units` and `reload`, and
    `hew_pkg`'s `ManifestError` adds `Edit`.

#### Sandbox and browser hosts

- **Regenerate sandbox packages** with the matching compiler: the supervisor
  set descriptors, mailbox limits, lexical metadata snapshots and stream
  operations changed. `hew_wasm::sandbox::bytecode::OpKind` adds `DynClone`
  (opcode `dyn.clone`) and drops `TaskRace` (opcode `task.race`). Integer
  `abs`, `min` and `max` no longer use a math shim.
- **A custom `UnicodeBridge`** implements `stringToUpper`, `stringToLower`
  and `stringTrim` alongside the character operations. The matching
  WebAssembly package supplies all three.

## Hew 0.14.0

### Source changes

- Replace `NodeConfig.bind`, `.local` and `.transport` with a `listen` list
  of URIs. Use `NodeConfig.at("tcp://127.0.0.1:9000")` for one listener.
  Replace `NodeTransport` selections with `unix:///run/hew/app.sock`,
  `tcp://host:port` or `quic://host:port`. Add the scheme to every seed and
  `Node.connect` target. An empty listener list means outbound only.
- Rust mesh users can remove `RoutingNotWired` matches. Connection failures
  carry a message and handshake timeouts use `MeshError::HandshakeTimeout`.
- **Rust profiler clients** can remove calls to
  `profiler::actor_registry::register` and `unregister`. The profiler
  reads the selected runtime's actor table directly. Without the profiler
  server, `snapshot_all` now returns `Vec<ActorSnapshot>` just as it does
  with the server enabled.
- **Rust sandbox embedders** pass the checked `SourceSnapshot` after the
  session in `sir_emit::emit_package`. For hand-built packages supply
  `source_sites` and set `source_site` on functions, operations and
  terminators. An empty table and absent indices represent unknown locations.
- **Rust users of `BuiltinTypeRole`** should remove the
  `WasmNativeOnlyHandle` match arm. Local actor pointers no longer claim
  a TCP requirement. Use `native_only_receivers` in the capability manifest
  for native handles and `native_only_functions` for individual methods.
- **Rust frontends** can match `WasmUnsupportedFeature` directly. It now
  contains only rejected operations. Remove checks for `WasmFeatureDisposition`,
  `Timers`, `PeriodicTimers`, `FilesystemStreams` and `CheckerDisposition::Warn`.
  Timer calls and periodic handlers compile without platform warnings. WASI
  file operations now report missing directory grants at run time.
- **Rust tools that read the capability manifest** should use the version 2
  feature rows. The generator no longer accepts `[[backlog]]` entries,
  `checker = "todo"` or custom checker labels. Use the feature id for each
  operation, including `std-os` for native system queries. A playground
  exclusion must identify an operation the checker rejects.

### Behaviour changes

- `hew install` checks each selected manifest’s `hew` range even when
  the package is already cached. If a locked dependency excludes the
  compiler, choose a compatible package version and run `hew install`
  without `--locked` to refresh the lock. Offline installs can select
  a compatible version already in the cache.

- `std.crypto.password.verify` returns `.Err(.MalformedHash)` for an
  incomplete or unsupported password record, including a PHC string
  missing its salt or digest. Handle the error separately from
  `.Ok(false)`, which means a valid record did not match.

- In `[cluster]`, replace `bind`, `transport` and `local` with
  `listen = ["tcp://127.0.0.1:9000", "unix:///run/hew/app.sock"]`.
  Replace `HEW_NODE_BIND`, `HEW_NODE_TRANSPORT` and `HEW_NODE_LOCAL` with
  `HEW_LISTEN`. Replace `--node-support` and `HEW_NODE_SUPPORT` with
  `--transports` and `HEW_TRANSPORTS`. Use `unix` for the old `local`
  restriction and `tcp,quic` for `network`. Update deployments before rollout.
- **Browser generator runs.** If the host supplies
  `HEW_GENERATE_POLICY`, the guest clock stays at zero, argument zero
  reads `hew generate` and directory handles are unavailable. Omit the
  variable for ordinary programs that sleep or use a browser directory.
- **Observe barriers inside WASI actors.** A turn that calls
  `observe.barrier()` now receives `Err(ObserveError.ActorTurn)`, including
  after it resumes. Wait in the caller after the actor replies. Native
  Hew and the browser apply the same rule.
- **Timer ordering** follows the exact deadline within a tick. Timers
  due at the same instant wake in registration order. A deterministic
  test that relied on a short timer bucket waking the last task first
  can choose a different race winner. Use an explicit signal when the
  order of two actions matters.
- **Observe clients** should use the runtime that owns the actors when
  reading snapshots. Retired actors leave the list even if their storage
  is still retained. WASI commands and reduced native builds report live
  heap and queue gauges. Pass `HEW_OBSERVE=hot` to the guest for detailed
  allocation, turn and mailbox loss counters.
- **Atomic file replacement on WASI** uses the guest's directory grant.
  If the host cannot sync the directory after renaming, `fs.write_atomic`
  returns `CommitError.Uncertain`. Check the saved content before retrying.
- **Jobs pinned to one processor share the queue with other workers.**
  In the two-worker example, a third outstanding job for the same
  processor gets HTTP 429. Wait for a result and retry the unaccepted
  sequence number. If a job can run anywhere, leave its target empty.
  Queues with custom limits divide the slot and upload budgets among
  destinations. A component larger than one destination's byte share
  cannot be pinned and returns HTTP 400.
- **Browser actor streams** skip the producer if the reader closes before
  the turn starts. The queued arguments still close. Put required work in
  a separate handler if it must run after the reader leaves.
- **Waiting for a supervised role** in the browser now follows the selected
  incarnation. If a handler waits for its own end through its role, the
  handler faults with `ActorWaitCycle` and its supervisor decides recovery.
- **Browser string replacement** leaves the text unchanged when the
  search string is empty. To insert text between characters, iterate
  over the characters explicitly.
- **Tools that read failure reports** should count an actor's heap or timer
  failure once. When the active handler observes the stop, its location and
  supervisor appear on the original failure. A child acknowledging scope
  cancellation no longer adds a secondary error. A failed cleanup still does.
- **Resource cleanup in the browser VM** now releases discarded mailbox
  payloads from last to first, after pending timers and before actor state.
- **Replay tools** should record a fresh schedule for programs that send
  through pipes, use custom hashing or equality in the browser, or run
  browser stop hooks. A pipe write with room can finish in the same turn.
  The runtime no longer wakes a sleeping handler to release its message.
  Browser calls to `Hash` and `Eq` enter the callback in the caller’s turn.
  A browser stop hook takes a scheduler turn.
- **Recompile sandbox packages with selected rejecting calls.** The browser
  VM checks for the request layout at call start. Older packages lacked the
  data needed to redirect a refused request. When `main` fails, pending actor
  work now ends immediately after cleanup, as it does under WASI.
- **Embedders draining actors** should retry IDs reported as still live.
  An actor held by another operation at the deadline now stays in that
  list until the runtime can finish releasing it.

### Native, ABI and wire changes

- Rebuild the experimental live transport and re-emit the `Processor`
  interface for both peers. The grant advertises a job profile and
  `TransformJob` carries an optional contract. Set it to `.None` for a
  local component. Result readers must accept the new `contract` field.
  Drain development queues created before this change and start with a
  new state directory.

- Rebuild native programs and hosts. The consumed node record now holds
  `listen`, `key`, `cluster` and `seeds` in that order. Hosts entering a
  compiled module without a Hew executable entry must call the selected
  `hew_node_enable_unix`, `hew_node_enable_tcp` and `hew_node_enable_quic`
  functions before starting nodes. These replace `hew_node_set_build_support`.

## Hew 0.13.1

### Source changes

- **Choose local node support.** Add `local: ""` to existing `NodeConfig`
  literals or use `NodeConfig.at`. Handle `NodeTransport.Unix` in exhaustive
  matches, including `TransportSelection::Unix` in Rust. C embedders must
  append the managed `local` string after `seeds` in `HewNodeConfig`.
  See [node configuration](docs/network-security.md#choose-which-processes-can-communicate).

### Behaviour changes

- **A validated upload repairs damaged portable cache entries.** Reads
  still reject corruption. If you need the damaged file for diagnosis,
  copy it before uploading the component with that digest again.

### Native, ABI and wire changes

- **Re-enrol nodes for wire version 14.** Rebuild all peers and relays together.
  Unix sockets, TCP and QUIC require hybrid TLS 1.3 and a channel-bound Ed25519 proof.
  Choose a fresh key path and enrolment path for each node. Run
  `hew node admit --authority authority.key --key new.key --output new.enrollment`
  and update the node configuration. Existing authority keys work. The new
  node identities invalidate old locations and grants. Remove `--transport`
  from `hew node identity` and `hew node admit`. The four `hew_noise_key*`
  C exports and Noise key files have been retired. All node transports accept
  encoded frames up to 16 MiB.
- **Start a node with one configuration.** C embedders must pass the complete
  `HewNodeConfig` to `hew_node_api_start_config`. This replaces
  `hew_node_api_set_transport`, `hew_node_api_load_keys` and `hew_node_api_start`.
  To select a carrier through `NodeConfig.load()`, use `HEW_NODE_TRANSPORT`.
  The runtime no longer reads or writes `HEW_TRANSPORT`.
- **Protect the session journal alongside the signer.** Keep the key and its
  `.hew-state` file together. Both files require private permissions for the
  account running Hew. On Unix use mode `0600`. On Windows use a protected
  owner-only access list. Preserve the journal when moving a persistent node
  so that a restart advances the incarnation.
- **Rust integrations that construct actor declarations or descriptors**
  must supply the new `wire_owner` field on `ActorDecl` and
  `ActorProtocolDescriptor`. Use `None` for an unannotated interface.
- **Rebuild both ends of the experimental live transport.** The control
  actor gains generation-checked routing. The v4 native callbacks bind
  each processor to its authenticated submitter. Run
  `hew-live-node prepare-transport` with the matching SDK on both peers.
  Pass the full compiler path when the platform omits a binary build
  identity. Rebuild local filters with that same compiler. Existing
  `route` requests still use the current activation.
- **Keep portable job bytes available.** Each submitter has a bounded
  cache under `jobs/` on the worker. A Rust host no longer shares
  deployment entries with job callers. Handle `NeedComponent` by
  supplying the matching bytes again, or use `portable.apply`.
- **Handle isolated transform timeouts.** Rust embedders matching
  `hew_live::component::host::Stage` must handle `Stage::Transform`.

## Hew 0.13.0

### Source changes

- **`Node.register` returns `Result<(), RegisterError>`.** It returned an
  `i32` status, `0` for success. Write `Node.register(name, actor).is_ok()`
  where the code compared with `0`, `.is_err()` where it compared with
  anything else, and `.expect("register")` or `let _ =` for a bare
  `Node.register(...);` statement, which is now refused as a discarded
  `Result`. Registration also no longer needs a started node: a name
  registered before `Node.start` succeeds and is published when the node
  starts, where it used to return `-1`.
- **`LookupError` gains `TypeMismatch`.** `whereis<A>(name)` returns it for a
  name registered as another actor type. A `match` over `LookupError` that
  names every variant needs an arm for it.
- **`stopped` returns a `DownReason`.** `stopped(actor)`, `stopped(sup)` and
  `stopped(role)` now return how the value ended (`Stopped`, `Terminated` or
  `Crashed(kind)`) instead of unit. A `stopped(x);` statement is unchanged. Code
  that used the call as a unit value, such as the last expression of a
  function returning unit, a match arm whose other arms are unit, or a
  `Task<()>` from `fork stopped(x)`, no longer type-checks: end the call with
  `;`, or bind the result with `let _ = stopped(x);`.
- **Explicit type arguments must match the type's parameters.** A type written
  with the wrong number of type arguments is refused with
  ``type `Foo` has 0 type parameter(s) but 1 type argument(s) were supplied``.
  Before, `fn f(x: Pair<i64>)` for a two-parameter `Pair`, or `Foo<i64>` for a
  type without parameters, compiled when nothing else used the value, and
  failed with a confusing mismatch or an internal compiler error when
  something did. This includes a user type that shares a builtin's name: after
  `type Vec { .. }` or `actor Sink { .. }`, `Vec<i64>` and `Sink<i64>` name the
  user type. Write the declared number of arguments, or rename the user type
  so the builtin stays visible. `ActorError<E>` still defaults its omitted
  request parameter.
- **`link` and `monitor` are refused in a `defer` body.** Setting up either
  one for a remote actor waits for the peer's acknowledgement, and a deferred
  action cannot suspend. A direct call and a call through a closure are both
  refused with `InvalidOperation`; a direct call compiled before. Link or
  monitor before the `defer`, or move the call out of cleanup. `unlink` and
  `demonitor` are still accepted.
- **An `#[opaque]` `close` must consume its receiver on every path.** A
  `close(consume self)` body that can finish with `self` still owned, for
  example by freeing the handle in only one branch, is refused with
  `E_OWN_CLOSE_RECEIVER` at the receiver. It compiled before and leaked the
  handle on that path. Pass `self` to the foreign release function on every
  path.
- **A `#[linear]` type names its abandonment action.** Each `#[linear]` type
  marks one inherent `#[on(abandon)] fn name(consume self)` method returning
  unit, or the declaration is refused with `E_LINEAR_MISSING_ABANDON`. The
  method runs when a live value is released by a fault, a cancellation or an
  undelivered message, where before such a value was released silently. Mark
  the method that discards the value, usually `rollback`, `cancel` or
  `discard`; a type with none gains `#[on(abandon)] fn discard(consume self) {}`.
  `#[linear]` on an enum or an `#[opaque]` type is refused with
  `E_LINEAR_NOT_RECORD`, and `#[on(..)]` on an impl method other than this one
  with `E_ABANDON_NOT_LINEAR`. Normal exits still require a consuming call;
  `abandon(value)` is the explicit way to discard a linear value there. A
  consuming method whose binding may hold either its receiver or another
  linear value, where a call could fail, is refused with
  `E_RECEIVER_AMBIGUOUS`; keep the two in separate bindings, or consume the
  binding before the call. A receiver the method stores in another value, a
  tuple included, or passes on is abandoned if a fault then releases it.
- **A linear value is never released implicitly on a normal exit.** A
  consuming method, `close` or abandonment action must consume each linear
  field of its receiver before it returns, or it is refused with
  `E_MUST_CONSUME` naming the field, the type (as instantiated, for a generic
  type) and the method; `abandon(self.field)` or destructuring and consuming
  the field fixes it. An abandonment action may destructure or borrow `self`
  but not move it whole, into a call, another value, another consuming method
  or `abandon`, which is refused with `E_ABANDON_MOVES_SELF`. Assigning a
  `Vec` or fixed-array element, `Vec.clear()` and `HashMap.clear()` on linear
  elements are refused with `E_OWN_ELEMENT_RELEASE`; take the elements out
  with `pop`, `swap` or `remove`, which return them. `HashMap.insert`,
  `m[k] = v` and map literals with a linear value type are refused too; use
  `HashMap.replace(key, value)`, which returns the displaced value as an
  `Option`. A linear type can no longer be a `HashMap` key or `HashSet`
  element; key the collection by an identifier instead. A linear value can
  no longer be erased into a `dyn Trait`, including an error raised into
  `fails dyn Error`, which is refused with `E_OWN_LINEAR_ERASURE`; keep the
  concrete type. A `Stream` of linear
  elements is itself linear: read it to its end with `for`, or `abandon` it.
  A task forked with a linear result is linear too: `await` it or `abandon`
  it. So is a generator whose frame can hold a linear value, such as a
  `consume` parameter used after a `yield`: run it to its end with `for`, or
  `abandon` it. It cannot be passed as a plain `Generator<Y, R>`. Assigning
  a linear actor state field that may still hold its value is refused with
  `E_MUST_CONSUME`; take the value out first, for example with
  `if let .Some(old) = t { old.commit(); }`.
- **`Vec.append` needs a copyable element.** `append` copies each element of
  its argument, so it is refused with `E_ELEMENT_NO_COPY` for a resource,
  linear or other clone-free element type, and for a type parameter without
  a `Clone` bound. Move the elements instead:
  `for item in other.into_iter() { v.push(item); }`.
- **TOML refuses a `Vec`, `HashSet` or `Option` root.** `toml.encode` and
  `toml.decode` already refused a number, string or positional record as the
  document root at compile time (`E_FORMAT_CANNOT_REPRESENT`), because a TOML
  document is a table. A built-in collection other than a `string`-keyed
  `HashMap` slipped through that check and is now refused the same way. Wrap
  the value in a record, such as `type Settings { ports: Vec<i64>; }`.

### Behaviour changes

- **A group restart leaves temporary and stopped siblings down.** Under
  `one_for_all` and `rest_for_one`, a restart stops a `temporary` sibling
  with the rest and does not start it again; its role answers `Dead`. A
  sibling stopped by `stop(sup.role)`, whose kind does not restart after a
  stop, stays down even when its stop is still finishing. Before, the group
  ran the sibling's `init` again. A program that relied on the group to
  bring such a sibling back declares it `transient` or `permanent`.
- **`CrashAction.Escalate` stops the supervisor.** A crash hook answering
  `Escalate` under a nested supervisor now stops that supervisor and
  escalates once, as an exhausted restart budget does; the parent restarts
  the whole subtree. Before, the nested supervisor kept its other children
  running. Answer `Restart` to keep the siblings running.
- **A `GiveUp` answer wins over a group restart.** When a sibling's
  `one_for_all` or `rest_for_one` restart takes a role whose crash hook is
  still running and the hook answers `GiveUp`, the role stays down and the
  group does not start it again. Before, the group ran its `init` again.
- **A top-level stop waits for a crash restart.** `stop(sup)` of a
  top-level supervisor that is restarting children after a crash takes
  effect once that restart settles: the replacements run `init` before they
  stop. Before, the stop cut the restart, the replacements never started, and
  the run exited 1. `terminate(sup)` still cuts the restart; use it where a
  replacement's `init` may never finish.
- **`terminate` of a restarting nested supervisor is not held.**
  `terminate(parent.role)` while that supervisor restarts a crashed child
  ends it at once, the restart does not run and the run exits 1. Before, it
  waited for the restart and the crash counted as recovered. Use `stop` to
  wait for the restart.
- **A shutdown or a signal does not wait for a restart's `init`.** When a
  shutdown is requested or a termination signal arrives while a crash
  restart's replacement is still in its `init`, the replacement is
  cancelled, a stop held behind it applies, and the crash stays unrecovered.
  Before, the program waited for that `init` and kept running while it never
  finished. `main` returning still lets the restart finish.
- **A replacement that faults in `init` is restarted within the
  intensity.** A supervisor whose replacement child faults in its `init`
  counts that as a crash of the role and starts another replacement, after
  the role's `backoff`, until its intensity is spent; a parent rebuilds an
  escalated nested supervisor the same way. Before, a compiled program's
  supervisor gave up at the first faulting replacement and a parent rebuilt
  a nested supervisor once. A program that relied on a single attempt sets
  the intensity to the number of replacements it wants, or has the child's
  `#[on(crash)]` hook answer `GiveUp`.
- **Remote links report what local links report.** A link to a remote actor
  now crashes the linked actor when that actor crashes, whatever partition
  behaviour the link was made with, and no longer crashes it when that actor
  stops cleanly or is terminated, or when this node shuts down. Before, only a
  link made under `CrashLinked` reacted to the peer at all, and it reacted to
  every end. A linked actor that should outlive its peer's crash monitors the
  peer instead of linking to it; one that relied on a crash after the peer's
  clean stop should monitor the peer and stop on `DownReason.Stopped`.
- **An implicitly released linear value runs its abandonment action.** A
  trap, a cancelled task, a deadline, a losing `select` arm, actor
  termination or restart, a message refused by an interceptor or never
  delivered, and an abandoned generator now run the `#[on(abandon)]` method
  of each live linear value they release, once, before its fields are
  released. A fault inside one of the type's own consuming methods does not
  abandon that receiver again; `abandon(self)` there still runs the action,
  and a trait-impl consuming method protects its receiver the same way.
  Unbounded recursion through an abandonment action or a `close` fails with
  `StackOverflow` like any other recursion.
- **A dropped connection no longer ends remote monitors and links at once.**
  While the failure detector still counts the peer as alive or suspect at the
  same session, its monitors and links wait. If the peer reconnects at that
  session they register with it again, and a target that ended meanwhile
  reports its own end (`Stopped`, `Terminated` or `Crashed`). If the peer is
  ruled DEAD, leaves, or comes back as a new session, they end as before with
  `MonitorLost`, or a `PartitionDetected` crash for a crash-linked actor. A
  monitor of a node that was killed therefore reports `MonitorLost` once the
  detector rules it DEAD (about `suspect_timeout_ms`, 3 seconds by default),
  not as soon as the socket closes. Code that treated `MonitorLost` as a
  prompt disconnect signal should allow for that delay.
- **Diagnostic codes are the same in every output.** `hew check --format
json`, the language server and the terminal header now report one code per
  diagnostic. Where a message carried its own code, such as
  `E_ELEMENT_NO_COPY`, JSON used to report a broader kind (`InvalidOperation`,
  `BoundsNotSatisfied`, `Other`, `SupervisorCycle` and others) and kept the
  code in the message text. JSON and the language server now report the
  `E_*` code and drop it from the message, and the terminal prints it as
  `error[E_ELEMENT_NO_COPY]` instead of `error: E_ELEMENT_NO_COPY: ...`.
  Scripts that match on `code` should match the `E_*` code. `hew explain
<CODE>` describes each code.
- **Compiler errors that reported a plain kind now have codes.** Type-checker
  and parser errors that printed as a bare `error:` and reported a CamelCase
  kind in JSON, the language server and the playground's `kind` field now
  print `error[E_*]` and report that code, each with a reference page. A few
  kinds were split or merged on the way. Update scripts and editor settings
  that match on the old kinds:

  | Old kind                                                                                                                    | Code                                                                                                                                        |
  | --------------------------------------------------------------------------------------------------------------------------- | ------------------------------------------------------------------------------------------------------------------------------------------- |
  | `Mismatch`                                                                                                                  | `E_TYPE_MISMATCH`                                                                                                                           |
  | `ReturnTypeMismatch`                                                                                                        | `E_RETURN_TYPE_MISMATCH`                                                                                                                    |
  | `UndefinedVariable`, `UndefinedFunction`, `UndefinedField`, `UndefinedMethod`                                               | `E_UNDEFINED_VARIABLE`, `E_UNDEFINED_FUNCTION`, `E_UNDEFINED_FIELD`, `E_UNDEFINED_METHOD`                                                   |
  | `UndefinedType`, `UnknownTraitInImpl`                                                                                       | `E_UNDEFINED_TYPE`                                                                                                                          |
  | `UndefinedField` for a field left out of a literal                                                                          | `E_MISSING_FIELD`                                                                                                                           |
  | `UndefinedMethod` for `.clone()` on a type without a clone                                                                  | `E_NOT_CLONEABLE`                                                                                                                           |
  | `ArityMismatch`, `ActorTypeArgArityMismatch`, `UnknownTraitBoundShape`                                                      | `E_ARGUMENT_COUNT`                                                                                                                          |
  | `ArityMismatch` for a fixed-size array literal                                                                              | `E_ARRAY_LENGTH`                                                                                                                            |
  | `InferenceFailed`, `MissingActorTypeArgs`                                                                                   | `E_TYPE_ANNOTATION_NEEDED`                                                                                                                  |
  | `AmbiguousType`, `AmbiguousActorReference`                                                                                  | `E_AMBIGUOUS_NAME`                                                                                                                          |
  | `AmbiguousTraitMethod`                                                                                                      | `E_AMBIGUOUS_METHOD`                                                                                                                        |
  | `BoundsNotSatisfied`                                                                                                        | `E_TRAIT_BOUND`                                                                                                                             |
  | `MutabilityError`                                                                                                           | `E_NOT_MUTABLE`                                                                                                                             |
  | `DuplicateDefinition`, and `Shadowing` for a second binding in one scope                                                    | `E_DUPLICATE_DEFINITION`                                                                                                                    |
  | `Shadowing` for a local that hides an actor field or constant                                                               | `E_FORBIDDEN_SHADOWING`                                                                                                                     |
  | `NonExhaustiveMatch`                                                                                                        | `E_NON_EXHAUSTIVE_MATCH`                                                                                                                    |
  | `InvalidSend`                                                                                                               | `E_NOT_SEND`                                                                                                                                |
  | `UseAfterMove`, `UseAfterConsume`                                                                                           | `E_OWN_USE_AFTER_MOVE`, `E_USE_AFTER_CONSUME`                                                                                               |
  | `MachineExhaustivenessError`                                                                                                | `E_MACHINE_DECLARATION`                                                                                                                     |
  | `UnresolvedImport`                                                                                                          | `E_UNRESOLVED_IMPORT`                                                                                                                       |
  | `Supervisor*` kinds                                                                                                         | the matching `E_SUPERVISOR_*` code                                                                                                          |
  | Parser `UnexpectedToken`, `UnexpectedEof`, `MissingExpression`, `InvalidPattern`, `InvalidLiteral`, `InvalidToken`, `Other` | `E_UNEXPECTED_TOKEN`, `E_UNEXPECTED_EOF`, `E_EXPECTED_EXPRESSION`, `E_EXPECTED_PATTERN`, `E_INVALID_LITERAL`, `E_INVALID_TOKEN`, `E_SYNTAX` |

  The other renamed kinds follow the same pattern; the
  [diagnostic index](docs/diagnostics/README.md) lists every code. Any parse
  error that is reported at the end of the file is now `E_UNEXPECTED_EOF`.
  Warnings such as `UnusedVariable` and lints keep their names.

  `InvalidOperation` is being split the same way. These errors now have their
  own codes:

  | Error                                                         | Code                       |
  | ------------------------------------------------------------- | -------------------------- |
  | A unary operator on a type that lacks it (`-true`)            | `E_INVALID_OPERATOR`       |
  | `==`, `<` and friends on a type with no `Eq` or `PartialOrd`  | `E_NOT_COMPARABLE`         |
  | `[]` on a value that cannot be indexed                        | `E_NOT_INDEXABLE`          |
  | A literal index outside a fixed-size array                    | `E_INDEX_OUT_OF_RANGE`     |
  | `for` over a value that cannot be iterated                    | `E_NOT_ITERABLE`           |
  | `break` or `continue` outside a loop                          | `E_BREAK_OUTSIDE_LOOP`     |
  | `break @label` naming no enclosing loop                       | `E_UNKNOWN_LOOP_LABEL`     |
  | `return`, `break`, `continue` or `?` leaving a `defer` body   | `E_DEFER_ESCAPE`           |
  | `?` or `handle` on a value that is not a `Result` or `Option` | `E_TRY_OPERAND`            |
  | A field named twice in a record literal or pattern            | `E_DUPLICATE_FIELD`        |
  | A record pattern that leaves out fields without `..`          | `E_PATTERN_MISSING_FIELDS` |
  | A `for` pattern that can fail to match                        | `E_REFUTABLE_FOR`          |
  | A literal or range pattern the scrutinee type cannot match    | `E_RANGE_PATTERN`          |
  | `main` with parameters or an unsupported return type          | `E_MAIN_SIGNATURE`         |
  | `await` on something that is not a task                       | `E_INVALID_AWAIT`          |
  | A negative or non-integer array repeat count                  | `E_ARRAY_LENGTH`           |

  The remaining `InvalidOperation` errors keep that kind until they are split. Dereferencing a raw pointer inside `unsafe`
  (`E_RAW_POINTER_OP`) is now reported as a compiler limitation, with the
  `compiler limitation:` prefix and exit code 3, instead of exit code 1.

- **A `main` that panics or traps stops the program.** The runtime now
  requests shutdown once `main`'s cleanup has run, with no grace period:
  actors still working are cut and listed in a report, idle actors run their
  `#[on(stop)]` hooks, and the process exits 1. Before, the program kept
  running until every actor had finished its work, which for a server meant
  never. A program that should let its actors finish after `main` fails sets
  `HEW_SHUTDOWN_WITHIN` (for example `HEW_SHUTDOWN_WITHIN=30s`), or handles
  the failure in `main` and returns normally. A `main` that returns, `Err`
  included, still waits for its actors.
- **Durations print in readable units.** `println(d)` and `f"{d}"` for a
  `duration` used to print the nanosecond count, such as `1156299313ns`.
  They now print the value exactly in its largest unit: `999ns`, `1.5us`,
  `10ms`, `1.156299313s`, `1m30s`, `1h2m5.5s`, and `0s` for zero. Code that
  parsed the old text should read `d.nanos()` instead.
- **A failed top-level supervisor asks the program to stop.** A supervisor
  that no other supervisor supervises, and whose restart budget is spent or
  past which an `#[on(crash)]` hook answered `Escalate`, now stops its tree
  and requests shutdown as `shutdown()` would. `main` keeps running and can
  return, but listeners close, shutdown observers wake, and the run exits 1.
  Before, the process kept running with a dead tree that answered `Dead` to
  every request. `Escalate` at a top-level supervisor used to spend only the
  child's role; it now stops the supervisor. To keep a part's failure local,
  put its supervisor under a parent supervisor that restarts it.
- **A `temporary` child's crash and an `#[on(crash)]` `GiveUp` no longer fail
  the run.** The supervisor rules on these crashes as the program declared,
  so they leave the exit status at 0 when nothing else failed. The failure
  line is still written. Before, either made the process exit 1. A script
  that relied on that status should check for the failure line, or the
  program can use `permanent` or `transient` with a restart budget, whose
  exhaustion still fails the run.
- **`stop` and `terminate` on an imported actor release the grant.** On a
  value from `peer.receive_service`, they used to do nothing: the remote
  actor kept answering, and `stopped` waited for that actor to end. They now
  release this node's grant. Later calls through that value or its copies
  return `ActorError.Dead`, submissions are rejected, and `stopped` returns
  at once. The remote actor keeps running for its issuer and other grants. A
  program that stopped an import and kept calling it should drop the `stop`.
- **Offering an imported actor onward reports `RoutingFailed`.**
  `peer.export` on a value from `peer.receive_service` was refused with
  `ActorError.Dead`, although the actor was alive. It is now refused with
  `ActorError.RoutingFailed`. Update a `match` that expected `Dead` there.
- **The package cache reads only per-registry directories.** `hew install`,
  `hew list` and `hew tree` look for cached packages only under
  `~/.hew/packages/.registries/<registry>/`. Packages cached directly under
  `~/.hew/packages/<name>/<version>/` by releases before per-registry caching
  are no longer read or copied forward by `hew install --offline`. Run
  `hew install` once while online to fetch them into the current layout, then
  delete the old directories.
- **The HTTP server closes clients that stall before a request.**
  `std.net.http` servers now give each client the request timeout (30 seconds
  by default) to send each request head, including the next request on a
  kept-alive connection, and close the connection when it runs out. Before,
  an idle or trickling client held its connection indefinitely. Clients that
  keep a connection idle longer than that reconnect. Raise the limit with
  `server.set_request_timeout(...)`, which now covers request heads as well as
  bodies. A server also serves at most 1024 clients at once; further clients
  wait in the listen backlog until one leaves.
- **Node listeners refuse floods of unauthenticated connections.** A TCP node
  now authenticates at most four inbound connections at once from one IPv4
  address or IPv6 /64 and closes further ones at accept, and a quic-mesh node
  completes at most 64 handshakes at once, each within 5 seconds. Peers that
  dial one node many times in parallel from one address may see some dials
  refused; the seed and reconnect loops retry them.
- **`hew fmt --migrate` is removed**, together with its `--root` and
  `--exclude` options. Retired spellings are still refused with an error that
  names the current spelling, and `hew check --fix` applies the punctuation
  fixes. Rewrite older sources by hand using the entries below for the release
  they came from.
- **A link's partition behaviour is written at the `link` call.**
  `set_partition_policy`, `PartitionPolicy` and `PartitionPolicyError` are
  removed. A remote link now crashes the linked actor when its peer's node is
  ruled unreachable, as `CrashLinked` did. Where losing the peer should not
  take the actor down, write `link(peer, on_partition: LinkPartition.Unlink)`.
  The choice must be a `LinkPartition` variant written at the call. A
  `set_partition_policy(PartitionPolicy.CrashLinked)` before `link(peer)` is
  simply deleted. Sends and asks need nothing in its place: a send or ask to
  a peer ruled dead fails with `Partition` until the peer rejoins, which only
  `Quarantine` did before, and every other policy behaved as `FailFast`.

### Native, ABI and wire changes

- **Rust tools constructing `HirModule` literals** must set
  `first_synthetic_binding` to a binding ID above every binding in the
  module, including temporaries in default expressions. The standard
  HIR lowering pass supplies it automatically.
- **Native actor registration requires the actor type.** Replace
  `hew_node_api_register_handle_string` with `hew_node_name_register`.
  Pass the managed name, local handle and the same 64-bit actor type ID
  used by `hew_node_name_whereis`. Hew callers can use `Node.register`
  to supply the type automatically.
- **Supervisor limits are unsigned.** In bindings for `hew_supervisor_new`,
  declare both the restart limit and the window in seconds as `uint32_t`.
  Check signed inputs before conversion. The strategy remains an `int`.
- **Node traffic requires hybrid post-quantum key establishment.** TCP uses
  X25519 with ML-KEM-768 in Noise, and quic-mesh uses X25519MLKEM768 in TLS 1.3.
  Upgrade each communicating cluster together, including relay nodes. Keep
  existing identity keys and enrolments.

- **Service identities include the payload contract.** Rebuild both ends of
  each service. Name-only grants from older builds cannot satisfy a checked
  import. A receive waits past offers of unrelated services from the same
  peer. Use a scope deadline when a service might be absent. A different
  signature for the requested service still
  fails with `ActorError.Refused`. Match `service.ServiceError.Incompatible`
  when using the higher-level acquisition helpers.

- **`hew_set_partition_policy` is removed, and a link request's `policy_tag`
  means its partition choice.** The runtime export is gone with the
  surface it served. A cross-node link request still carries `policy_tag`; 3
  (the old `CrashLinked`) now means `LinkPartition.Crash` and any other value
  means `LinkPartition.Unlink`. Rebuild all nodes that exchange links.

## Hew 0.12.0

### Source changes

- **Untyped integer arithmetic in a float context computes in floating
  point.** `let half: f64 = 7 / 2;` is `3.5`, where it was `3.0`. An untyped
  literal binding that reaches a float context is a float everywhere it is
  used, so after `let n = 7; let half: f64 = n / 2;` the unannotated
  `let q = n / 2;` is also `3.5`. To keep integer division, annotate the
  binding and cast its float uses: `let n: i64 = 7;` and
  `let half: f64 = (n / 2) as f64;`.
- **Integer-only operators need a cast in a float context.**
  `let x: f64 = 1 << 3;` and `~3` in a float context are refused; write
  `(1 << 3) as f64`.
- **An `if` with no expected type joins its branches at one type**, as a
  `match` already did. `if c { small } else { wide }` with an `i32` and an
  `i64`, or an integer and a float, is refused with "cannot implicitly
  convert"; add `as` on one side. An untyped literal still takes the other
  branch's type.
- **Struct-variant patterns follow the record rule.** A pattern names every
  field or ends with `..`. On `Moved { to: i64; tint: i64; }`,
  `.Moved { tint }` is refused; write `.Moved { tint, .. }`. A machine
  state's pattern still names only the fields the state declares.
- **There is no one-element tuple.** `(x,)` is refused in a type, value or
  pattern. It used to read as `x`. Write `x`.
- **A literal index past a fixed array's end is a compile error.** `a[3]` on
  `[i64; 3]` is refused where it faulted at run time.
- **`\xHH` above `\x7F` is refused outside byte strings.** Write the
  character as `\u{HH}`, or the byte in `b"..."`.
- **Duplicate parameter names are refused** at the second name:
  `fn f(a: i64, a: i64)` no longer compiles. Rename one.
- **`link`, `unlink` and `monitor` refuse a supervisor handle** at compile
  time. They compiled and faulted when they ran. Link or monitor the child
  roles you depend on instead.
- **`CrashKind` gained `WaitCycle` and `TrapKind` gained `ActorWaitCycle`.**
  A wait cycle between actors now crashes the turn that closes it with this
  kind, where it reported an ordinary panic. A `match` over `CrashKind` or
  `TrapKind` that names every variant is refused with
  `non-exhaustive match: missing WaitCycle`; add the arm, or a `_` arm.
- **A `var self` method's deferred actions run before the caller sees the
  receiver.** Writes to `self` in a `defer` now reach the caller, on return
  and on failure. With
  `impl Point { fn bump(var self) -> i64 { defer { self.x = self.x + 100; } self.x } }`,
  two calls of `p.bump()` on `Point { x: 1, y: 2 }` leave `p.x` at `201`,
  where it stayed `1`. Move a defer that should not reach the caller into
  the caller.
- **A temporary ends with the statement that created it.** After
  `let n = issue(1).id; println(n);` the value from `issue(1)` is released
  before the `println`, where it lived until the end of the block. A
  temporary in a block's result, as in `let n = scope { issue(1).id };`, is
  released when the block ends. Temporaries within one statement are released
  in reverse order of creation, so `let v = [issue(3).id, issue(4).id];`
  closes `4` then `3`. An `if` condition, a `while` condition and a `match`
  guard release their temporaries before the chosen branch runs. To keep a
  resource until the block ends, bind it: `let t = issue(1); let n = t.id;`.
- **Matching an actor state field moves it on arms that bind by value.** A
  `match`, `if let` or `while let` over a state field reads it as it reads a
  local. `match slot { .Some(c) => take(c), .None => -1 }` now compiles, and
  an arm that only reads, as in `.Some(c) => c.id`, leaves the field empty
  and is refused where the turn ends. Put the payload back,
  `.Some(c) => { let n = c.id; slot = .Some(c); n }`, or test without
  binding with `.Some(_)`.
- **An enum that a `match` only tests stays with its owner.** A resource
  inside `o` in `match o { .Some(_) => println("has"), .None => {} }` is
  released where `o` ends, not at the end of the `match`. To release it in
  the `match`, bind the payload and close it in the arm.
- **A `for` loop over a collection whose elements do not clone holds the
  collection until the loop ends.** Pushing to, draining or replacing it in
  the loop body is refused with `E_OWN_CONSUME_BORROWED`. It compiled before
  and kept walking the old length. Collect new elements in another vector
  and append them after the loop.
- **Ownership diagnostic code.** A `var self` method that moves a field out
  of `self` across a step that can fail reports `E_OWN_RECEIVER_HOLE` at that
  step, where it reported `E_OWN_PARTIAL_CONSUME`. Update tools that match
  the code.

### Behaviour changes

- `n as bool` is `true` for every non-zero integer on native targets. It
  kept only the low byte, so `256 as bool` was `false`.
- A supervised child's graceful stop has no default limit. The five-second
  default is gone; set `stop: 5s` on the child to keep it. `stop: none`
  states no limit explicitly. Unsupervised actors have no stop limit either.
- Program stop runs in one order on every engine: unsupervised actors in
  reverse spawn order, then top-level supervisors, latest first. Supervised
  children stop one at a time in reverse start order, at `stop(sup)`, in a
  group restart and at program end.
- `stopped(role)` waits for the role's latest ending incarnation, or the one
  its latest held request selects. Once a role has ended, it returns at once.
  Use `monitor` to observe a live replacement's future end.
- A call queued on a child that crashes, or that another actor terminates,
  reports `Restarting` when the child will come back, where it reported
  `Dead`. Await `restarted(role)` and repeat the call.
- A call from outside a supervision tree that has begun to stop answers
  `Dead` at once.
- A `main` parked on work that nothing can wake is reported as a stall and
  the program exits 1 on the threaded runtime, where it ran until killed.
- `observe.read` returns `None` for a hot-tier counter while `HEW_OBSERVE`
  leaves that tier off, and the scrape leaves the counter out, where both
  reported `0`.

### Native, ABI and wire changes

- `hew_supervisor_native_spawn_new` takes a trailing `const char *name`, the
  supervisor's declared type name. Rebuild precompiled objects against the
  0.12.0 runtime.
- `hew_rc_strong_count` and `hew_rc_weak_count` return `u64`, where they
  returned `usize`. `extern "rt"` declarations of either must change their
  result type.

## Hew 0.11.3

### Source changes

- **`ActorError` and `SendError` gained `Restarting`.** Calls and sends to a
  supervised role return it during a restart, a backoff or a circuit-breaker
  cooldown. Add the arm to exhaustive matches.
- **`client.HttpError` and `smtp.SmtpError` gained `Cancelled`.** A request
  or exchange refused because the program is shutting down returns it. Add
  the arm to exhaustive matches.

### Behaviour changes

- Returning from `main` no longer starts a five-second drain that abandons
  accepted work. The program runs until its actors' queued turns, sleeps,
  one-shot timers and restart backoffs finish, then stops them. Call
  `shutdown(within: d)` to set a deadline, or set `HEW_SHUTDOWN_WITHIN` for
  signal-requested shutdowns.
- An actor with only an `#[every]` handler no longer keeps a program alive.
- A completed Ctrl-C shutdown ends by SIGINT (shell status 130), and SIGTERM
  exits with the program's final status. Status 124 and the `hew run` signal
  grace period are gone; update scripts that expect them. A signal-requested
  shutdown with work left prints a notice, and a second Ctrl-C ends the
  program at once. A closed standard output ends the program by SIGPIPE.
- Crash reports, `std.observe` labels, traces and `hew-observe` name an actor
  by its spawn order, such as `Worker#7` or `actor="7"`. The mailbox-loss
  series drop the `spawn_serial` label; select on `actor` instead.

### Native, ABI and wire changes

- C embedders replace `hew_shutdown_initiate(drain_timeout_ms)` with
  `hew_shutdown_request(within_ns, code, has_code)`. The deadline is in
  nanoseconds: `hew_shutdown_request(25000000000LL, 0, false)` asks for 25
  seconds and no exit status. Pass `(-1, 0, false)` for no deadline.
- These runtime symbols are no longer available to `extern "rt"`
  declarations: `hew_arena_*`, `hew_cidr_*`, `hew_ip_*`, `hew_uuid_parse`,
  `hew_http_request_body_string`, `hew_http_request_hew`,
  `hew_http_respond_bridge`, `hew_http_respond_json`, `hew_http_respond_text`,
  `hew_http_server_recv`, `hew_quic_stream_recv`, `hew_quic_stream_send`,
  `hew_smtp_connect`, `hew_smtp_connect_tls`, `hew_smtp_send`,
  `hew_smtp_send_html`, `hew_smtp_send_html_once`, `hew_smtp_send_once`,
  `hew_stream_pipe`, `hew_ws_connect` and `hew_ws_recv_next`. Use the
  standard-library modules that wrap them.

## Hew 0.11.2

### Source changes

- **`std.cache.Cache` fields are module-private.** Replace direct field reads
  and writes with `capacity()`, `ttl()` and `set_limits(capacity, ttl)`.

### Behaviour changes

- `CacheError` display messages start with `cache:`.
- Top-level `hew compile` and `hew playground verify` are removed. Use
  `hew build` to produce an executable, `hew tool compile` (same arguments)
  in place of `hew compile`, and `hew tool playground-verify` in place of
  `hew playground verify`.

## Hew 0.11.1

### Source changes

- **Inherent methods and associated functions follow module visibility.** A
  plain `fn` in an `impl` is visible only in its module. Mark methods called
  from other modules of the same package `package fn`, and methods called
  from other packages `pub fn`.
- **`std.io.WatchError` gained `System(string)`** for operating-system
  failures. Add the arm to exhaustive matches.
- **`std.time.datetime` patterns use the Rust `time` crate's strftime
  dialect.** Use `%z` for an offset such as `+0000`. Replace patterns that
  used `%f`, `%.f`, `%.9f` or `%:z` with `datetime.to_iso8601` and
  `datetime.parse_iso8601`.
- **YAML flow collections need a space after an explicit key marker:**
  `{? [north, west]: corner}`.

### Behaviour changes

- `hew run` ends the way its program ends. A program stopped by a signal ends
  `hew run` by the same signal, where `hew run` printed a failure and exited 1.
  The program is named after its source file in `argv[0]`, not `hew_run_bin`.
- `hew run`, `hew debug` and `hew eval` build in a fresh owner-only directory
  under `$TMPDIR` and remove it when the program ends. `$TMPDIR/hew-run-v2`
  is no longer used and can be deleted.

### Native, ABI and wire changes

- Building Hew from source needs LLVM 23 development libraries. Set
  `LLVM_SYS_231_PREFIX` in place of `LLVM_SYS_221_PREFIX`.
- Rust callers of `hew_pkg::happy_eyeballs::HappyEyeballsConnector` or
  `HewTcpTransport` use `hew_pkg::client::RegistryClient` for registry
  operations. Rust callers of `hew_codec::yaml_value::parse` name the result
  `hew_codec::yaml_value::Value`.

## Hew 0.11.0

### Source changes

- **`ActorError.Trapped` carries a `CrashInfo`.** Replace a `.Trapped` arm
  with `.Trapped(info)`, or `.Trapped(_)` when the details are not needed.
- **`CrashInfo` gained `trap`, `site` and `trace`.** Code that constructs a
  `CrashInfo` supplies them; `None` is valid for each. Code that only reads
  `kind` and `message` is unchanged.

### Behaviour changes

- String interpolation and ordinary string growth can keep extra capacity, so
  an actor with `#[max_heap(...)]` can reach its limit sooner. Raise the
  budget if a bounded actor now fails with `HeapExceeded`.

### Native, ABI and wire changes

- Distributed nodes use wire protocol 13 and refuse 0.10's version 12.
  Upgrade communicating nodes together.
- `hew_crash_log_last` and `hew_crash_log_push` are no longer available to
  `extern "rt"` declarations. Read crash details from `CrashInfo` and
  `failure.backtrace(info)`.

## Hew 0.10.0

### Source changes

- **`CrashKind` gained `StackOverflow`.** Native stack exhaustion now crashes
  the actor through supervision with this kind. Add the arm to exhaustive
  matches.
- **A package's `main` must be inside the package.** A `[package] main` that
  names `../other/app.hew` or an absolute path is refused with
  `E_INVALID_MAIN`.

### Behaviour changes

- A supervisor without `backoff` restarts a crashed child at once, every
  time. 0.9 restarted the first crash at once and delayed later crashes,
  from 200 ms doubling up to 30 seconds. Declare
  `backoff: restart.exponential(initial: 200ms, maximum: 30s);` on the
  supervisor to keep a delay.
- `#[max_heap(...)]` limits every managed value an actor retains: state,
  collections, message payloads and suspended work. It applied only to a
  scratch arena before. Choose a budget for the values the actor actually
  keeps, and test its supervision.
- Codecs refuse input they accepted before. The typed JSON decoder refuses
  numbers outside the `f64` range, such as `1e400`. JSON, MessagePack and
  typed wire decoding share a nesting limit of 127. YAML refuses documents
  whose aliases expand past about a million nodes, in place of the old
  200-anchor and 1,024-alias limits. XML refuses element and attribute names
  XML does not allow, and reads literal CRLF and CR in text as LF.

### Native, ABI and wire changes

- These runtime symbols are no longer available to `extern "rt"`
  declarations: the `hew_json_*`, `hew_yaml_*` and `hew_toml_*` value
  builders and accessors, `hew_rng_new`, `hew_rng_next_f64`,
  `hew_rng_next_u64`, `hew_rng_range`, `hew_rng_shuffle_i64`,
  `hew_stream_chunks` and `hew_stream_lines`. Use `std.encoding.json`,
  `std.encoding.yaml`, `std.encoding.toml`, `std.random` and `std.stream`.

## Hew 0.9.3

No breaking changes.

## Hew 0.9.2

No breaking changes.

## Hew 0.9.1

No breaking changes.

## Hew 0.9.0

The [0.9 migration guide](docs/migrations/v0.9.0.md) has examples for each
change.

### Source changes

- **Standard-library modules moved:** `std.misc.log` to `std.log`,
  `std.misc.uuid` to `std.uuid`, `std.crypto.crypto` to `std.crypto.hash`,
  `std.net.http` to `std.net.http.server`, `std.net.http.http_client` to
  `std.net.http.client`, and `std.net.http.http_async_client` and
  `http_async_server` to `std.net.http.codec`.
- **Checked I/O and networking:** `io.read_line`, `io.read_all`, `io.write`
  and `io.write_err` return `io.IoError`. HTTP client operations return
  `client.HttpError`; server operations return `net.NetError`, and
  `Request.respond*` consume the request. The HTTP codec's parse functions
  return `Result<Option<_>, _>`. TLS reads, writes and close are methods on
  the stream. Public `last_error` queries are removed from the crypto, JWT,
  HTTP, QUIC, SMTP, TLS and WebSocket modules; read the returned error.
- **Checked parsing:** `cron.parse` and `Expr.next` return errors (in place
  of `try_parse` and `try_next`), `regex.new` returns a checked pattern,
  `Pattern.matches` is `Pattern.is_match`, `template.render_try` is
  `template.render_template`, and `fs.size` returns an I/O error.
- **Helpers consolidated:** string conversion, padding and repetition are
  string methods; the typed `vec.*_i32`, `_i64`, `_f64` and `_str` helpers
  are generic `vec.index_of`, `first`, `last`, `min` and `max`;
  `iter.sum_f64` and `iter.product_f64` are `iter.sum` and `iter.product`.
  `random.crypto_bytes` is removed; use `hash.random_bytes`, which returns
  an error in place of panicking.
- **Error enums changed:** `CryptoError` and `JwtError` lose their `None`
  variant. `NetError` gained `Protocol`, `UrlError` gained `Invalid` and
  `semver.VersionError` gained `ComponentOutOfRange`.
- **Pipelines:** the fixed-`i64` pipeline types and `pipeline.from` and
  `pipeline.run` are replaced by `pipeline.prefetch` and `pipeline.map`.
  Callbacks that take ownership of their input declare `consume`.
- **Bindings and ranges:** `for` and `select` bindings must be irrefutable;
  match a variant inside the body. A range's `start` and `end` are
  read-only.
- **Lifecycle names:** `supervisor_stop` is `stop`, `closed(actor)` is
  `stopped(actor)`, and `supervisor_child` is replaced by the declared role
  fields.

### Native, ABI and wire changes

- Diagnostic JSON carries guidance in `help`, and related notes carry their
  own `file` and `span`.
- `hew_io_write` and `hew_io_write_err` return an `i32` status.

## Hew 0.8.0

The [0.8 migration guide](docs/migrations/v0.8.0.md) has examples for each
change.

### Source changes

- **`capture(var ...)` is removed.** Write the closure without it; writes in
  the body infer a private mutable capture.
- **Machine `step(event)` returns a typed result.** Handle it with `match`,
  `?` or `expect`. `step_with_limit(event, n)` is
  `step(event, limit: n)`.
- **Timeouts take durations.** Replace unitless integer timeouts with units:
  a millisecond `5000` is `5s`.
- **Confined code takes its services as arguments.** Acquire ambient
  resources outside the confined boundary and pass them in.

## Hew 0.7.1

No breaking changes.

## Hew 0.7.0

No breaking changes.

## Hew 0.6.6

### Behaviour changes

- `into_iter()` on a cloneable actor field iterates an independent copy and
  leaves the field as it was. To drain the field, move it into a local,
  replace the field with an empty vector, then iterate the local.
- Scope recovery and `CrashInfo.message` return the application's fault
  text: `panic("boom")` recovers `"boom"`.

### Native, ABI and wire changes

- `hew_vec_take_all` is no longer available to `extern "rt"` declarations.

## Hew 0.6.5

No breaking changes.

## Hew 0.6.4

### Source changes

- **Nodes join a cluster through an admission authority.**
  `NodeConfig.peers` is replaced by `NodeConfig.cluster`. Create one
  authority, enrol each node's transport credential with `hew node admit`,
  and configure the enrolment through `NodeConfig.cluster` or
  `HEW_NODE_CLUSTER`. `Node.allow_peer` is removed.
- **`Node.peer` takes a `NodeId`**, obtained from discovery, in place of a
  credential string.
- **Machine step reports carry `rules: Vec<i64>`** in place of `rule`.
  Parallel and internal transitions can select more than one rule. A machine
  whose generated types cross a serialization or actor wire boundary is
  declared `#[wire]`.

### Native, ABI and wire changes

- Distributed nodes use wire protocol 12. Upgrade communicating nodes
  together.

## Hew 0.6.3

### Source changes

- **Type methods are declared in `impl` blocks.** A method written inside a
  `type` body is refused with a diagnostic that shows the `impl` spelling.
- **`std.time.datetime` and `std.time.cron` use `timestamp` values** in place
  of integer epoch milliseconds and seconds. Get the current wall time with
  `timestamp.now()` and convert stored integers with
  `timestamp.from_unix_millis(ms)` or `timestamp.from_unix_secs(s)`.
  `datetime.now_ms`, `now_secs` and `now_nanos` are removed; use
  `timestamp.now()` for wall time and `instant.now()` for elapsed time.
  Calendar reads such as `datetime.year` return `DateTimeError` for values
  outside the calendar range.
- **Error enums changed:** `ActorError` and `SendError` gained
  `MessageTooLarge`, returned when a remote request or reply exceeds the
  route's limit. `DateTimeError` gained `Range`. `CronError.InvalidEpoch` is
  replaced by `CronError.CalendarRange`.

### Native, ABI and wire changes

- Distributed nodes use wire protocol 10. Upgrade communicating nodes
  together.
- The `hew_cron_*` and `hew_datetime_*` runtime symbols and
  `hew_node_api_register_by_pid_string` are no longer available to
  `extern "rt"` declarations.

## Hew 0.6.2

The [0.6.2 migration guide](docs/migrations/v0.6.2.md) covers the actor,
string, sorting, native SDK and tool interfaces that changed.

### Unit machine outputs

A machine output without fields is emitted by its name alone: `emit Ready;`.
`emit Ready {}` is refused with `E_EMPTY_KEY_BRACES`; run `hew fmt --migrate`
to rewrite it.

## Hew 0.6.0

The [0.6.0 migration guide](docs/migrations/v0.6.0.md) has the full list.
The entries below record changes made during the 0.6.0 release candidates.

### Keyed construction

`spawn`, supervisor children and machine transition heads take their keys in
braces: `spawn Counter { count: 0 }`, `child w: Worker { id: 1 };`,
`on Open { by }:`. A spawn with no keys is `spawn Store`. The parenthesised
spellings are refused with a fix-it; run `hew fmt --migrate` to rewrite them.
An unknown or repeated spawn key is a checker error at the key, and a
supervisor may declare several header parameters.

### Declaration identity

Calls now follow the declaration selected by lexical scope and trait dispatch.
A local closure shadows a same-named function, and user functions named `len`,
`to_string`, `println` or `assert_eq` take precedence over prelude functions.
An inherent method wins a dot-call over a trait method; two applicable trait
methods without an inherent method produce an ambiguity diagnostic. Generic
bounds and `dyn` values preserve the selected trait's method identity.

User traits named like compiler predicates, including `Clone` and `Send`, are
ordinary traits. They do not inherit the predicates' capabilities. Protected
prelude declarations remain protected. There is no implicit `Drop` trait;
resource cleanup uses `#[resource]` and its checked `close` method.

### Named arguments bind by name

- A named argument binds to the parameter it names. Earlier builds bound
  named arguments by position, so `sub(b: 3, a: 10)` passed `3` as `a`; such
  calls now compute what they say.
- Duplicate, unknown and missing named arguments are errors, as are names on
  closures, function values, tuple constructors and builtin methods.
- An `impl` of a trait method must use the trait's parameter names
  (`E_IMPL_PARAM_NAME_MISMATCH`). Rename the impl's parameters to match.
- `std.log` functions no longer accept extra named arguments
  (`log.info("x", user: 3)`), which failed to compile before this change.

### Errors (0.6.0-rc5)

The `std.concurrency` module is gone; import `std.concurrency.lifecycle` for
`LifecycleError` and the lifecycle operations. `ActorError.Timeout` is
`ActorError.TimedOut`. `link` and `monitor` refuse only when there is no
current actor: `LinkError` has the one variant `NoContext`. A dead, retired or
unreachable target is not an error; a monitor receives its `DOWN` at once and
a link receives the target's exit (or fires its `PartitionPolicy`) at once.

### Declaration separators (0.6.0-rc4)

Bodyless members inside types, enums, actors, machines and supervisors end
with `;`. A member with its own `{ }` body ends at `}`. Commas separate values
and list elements. Actor state fields use `let` or `var`; bare fields are
retired. Run `hew fmt --migrate` across a project before checking or building
it. The command rewrites punctuation before checker-backed migrations, so
imports using the old spelling can migrate together.

### Distributed identity and remote PIDs (0.6.0-rc1)

- Node identity is derived from the stable authenticated Noise key or TLS SPKI.
  Operators persist keys with `Node::load_keys` and exchange
  `Node::identity_key()` output.
- `Node::allow_peer(route_slot, credential_hex)` binds a credential to a
  receiver-local non-zero route slot. Slot `0` is reserved; route slots are not
  identity and may differ between nodes.
- `RemotePid<T>` carries the complete key-derived node identity, actor slot, and
  durable session incarnation. It is allocation-free and cannot be forged from
  scalar PID components.
- Same-key restarts advance the session incarnation. Previously captured remote
  PIDs then fail with `StaleRef`; callers must perform a fresh
  `Node::lookup`.
- Registry names are discovery aliases. Repointing or unregistering a name does
  not mutate an already issued PID.
- Monitor termination is delivered through `#[on(down)]` with
  `DownNotification`; `MonitorRef::id()` provides exact correlation.
- Distributed nodes, remote messaging, and cross-node monitor/link operations
  are native-only and are rejected for wasm32 targets.

See [`docs/specs/HEW-DIST-SPEC.md`](docs/specs/HEW-DIST-SPEC.md) for the
normative protocol. `Node.load_keys` and `Node.allow_peer` have since been
replaced by `NodeConfig` fields and cluster admission; see Hew 0.6.4.

### `HewChildSpec` layout change (0.6.0-rc1)

`HewChildSpec` is a public `#[repr(C)]` struct that C and ahead-of-time
embedders construct directly. It has **grown by one trailing field**, so its
size changed. This is a hard ABI break: there is no version tag in the struct
and no length prefix, so a caller that passes the previous shape leaves the
runtime reading whatever follows the allocation as a function pointer.

**Old shape (tail):**

```c
struct HewChildSpec {
    /* ... leading fields unchanged ... */
    void  *config;
    size_t config_size;
    void (*message_drop_fn)(int32_t, void *, size_t);   /* last field */
};
```

**New shape (tail):**

```c
struct HewChildSpec {
    /* ... leading fields unchanged ... */
    void  *config;
    size_t config_size;
    void (*message_drop_fn)(int32_t, void *, size_t);
    void (*sys_dispatch)(HewActor *, int32_t, void *, size_t);  /* NEW, last */
};
```

**Why:** `sys_dispatch` is the child actor's system-message entry point, the
function that receives its `#[on(exit)]` and `#[on(down)]` deliveries. It is
carried in the spec rather than installed afterwards because the first
supervised spawn happens inside `hew_supervisor_add_child_spec`, before any
setter could run, and because each restart re-registers from the spec. Setting
it post-hoc gave the initial incarnation a different system surface from every
restart.

**Migration:**

- Rebuild against the new header. Field order matters; `sys_dispatch` is last.
- A child actor with no `#[on(exit)]` and no `#[on(down)]` hook sets
  `sys_dispatch = NULL`, which reproduces the previous behaviour exactly.
- A child actor with either hook sets it to that actor's
  `__hew_actor_sys_dispatch_<Actor>` symbol.
- Zero-initialise the whole struct (`memset` or `= {0}`) before filling it, so a
  future trailing field cannot repeat this as a silent read of stack garbage.

Hew source needs no migration: `hew_supervisor_add_child_spec` is no longer
user-declarable and the compiler emits the spec literal, whose codegen mirror
(`hew_child_spec_struct_type`) appends the matching slot.

## Hew 0.5

### `std::collections::hashset` module

- **Removed:** the Hew-source module `std::collections::hashset` and its
  opaque `HashSet` handle API (`hashset.new()`, `insert_int`,
  `insert_string`, `contains_int`, `contains_string`, `remove_int`,
  `remove_string`, `clear`, and `free`).
- **Replacement:** use built-in `HashSet<T>` directly, for example
  `HashSet::<i64>::new()` or `HashSet::<String>::new()`, with `.insert()`,
  `.contains()`, `.remove()`, `.len()`, and `.is_empty()`.
- **Behaviour change:** built-in `HashSet<T>` releases through RAII; callers
  do not call `free()`.

### `HewScope` runtime substrate + `hew_scope_*` C ABI

- **Removed:** the `hew-runtime::scope` module (`HewScope`, `hew_scope_new`,
  `hew_scope_create`, `hew_scope_destroy`, `hew_scope_free`, `hew_scope_spawn`,
  `hew_scope_cancel`, `hew_scope_is_cancelled`, `hew_scope_wait_all`).
- **Removed:** `hew-runtime-testkit::TestScope` (RAII wrapper around the
  legacy ABI).
- **Replacement:** `HewTaskScope` (`hew_task_scope_*`) is the canonical
  structured-concurrency substrate; `scope { … }` source syntax is preserved
  unchanged and now lowers exclusively to `hew_task_scope_*`.
- **Behaviour change (looser):** the legacy `MAX_ACTORS=64` ceiling
  (`HEW_SCOPE_MAX_ACTORS`) is gone; `HewTaskScope` is unbounded.
- **Rationale:** A244 substrate-first / A250 one-canonical-name.
  No compat shim per the pre-1.0 policy.
