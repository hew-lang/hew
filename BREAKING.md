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

- An `impl` for `instant`, or for a type that holds one such as
  `Vec<instant>`, is refused with `E_IMPL_RECEIVER`, because these impls are not
  supported yet. An `impl` for `instant` compiled, but its methods could not be
  called. An `impl` for `Vec<instant>` worked. Declare a record that holds the
  value, such as `type Deadline { at: instant; }`, and write the impl for the
  record. An `impl` for a function type, `()` or `dyn Trait` was already refused
  and now reports the same error.
- Two impls of one trait for one type conflict when their trait arguments
  differ only in `instant` and `i64`, as `From<instant>` and `From<i64>` do
  (`E_CONFLICTING_IMPL`). A program that only made direct calls, such as
  `E.from(instant.now())` and `E.from(4)`, worked and is refused too. A generic
  call ran the `i64` impl for both. Keep one impl, or use a record that holds the
  `instant`, such as `type Deadline { at: instant; }`.
- An impl for `i64` no longer serves an `instant`. With `impl Tag for i64`, a
  call of `fn show<T: Tag>(t: T)` with `instant.now()`, and `type Item = instant`
  under `type Item: Tag`, are refused with `E_TRAIT_BOUND`. Both compiled and ran
  the `i64` impl, because impl selection treats `instant` and `i64` as the same
  type. `impl<T: Tag> Tag for Wrapper<T>` no longer applies to
  `Wrapper<instant>` either. Use a record that holds the `instant`, such as
  `type Deadline { at: instant; }`, and write the impl for the record.
  Displaying, comparing, hashing, copying and sending an `instant` through a
  bound still work.
- A type that contains itself by value through an associated type is refused with
  `E_RECURSIVE_TYPE`, as in `type N { p: P<i64>; }` where `P<i64>` holds
  `i64.Item` and that is `N`. The type has no finite size, so no value of it could
  be built. Recursion through `Vec`, `HashMap` or `Rc` still compiles.
- A call that names concrete types and would need an unbounded number of versions
  of a generic function is refused with `E_LIMIT_SPECIALIZATION` also when it is
  in a function that nothing calls, as `wrap<i64>(3)` is with
  `fn wrap<T>(n: i64) -> i64 { wrap<Option<T>>(n - 1) }`. Keep the type the same
  across recursive calls, or remove the unused function.
- The `hash` of an `impl Hash` must be `(self) -> i64`, and the `eq` of an
  `impl Eq` must be `(self, other: Self) -> bool` (`E_TRAIT_IMPL_SIGNATURE`).
  A method that took `self` or `other` with `consume` ran; remove the `consume`.
  Most other signatures compiled until a map or `==` used the impl, and then
  failed inside the compiler.
- An impl method must have as many type parameters as its trait method
  (`E_TRAIT_IMPL_SIGNATURE`). An impl with extra ones compiled if nothing called
  the method. Remove them.
- `impl Send for T` and `impl Sync for T` are refused with
  `E_DERIVED_PREDICATE_IMPL`. The compiler derives both from the type's fields:
  a type is `Send` when every field is. Delete the impl. If the type is then
  refused where it crosses an actor boundary, a field holds shared state such
  as an `Rc`; hold the value itself instead. A user trait that happens to be
  named `Send` is not affected.
- A trait method's `where Self: ..` clause is proved for the receiver at each
  call, `E_TRAIT_BOUND` at the call, and for each type coerced to `dyn` of the
  trait. A call on a receiver that does not satisfy it, or through a type
  parameter whose bounds do not give it, was accepted and could send an `Rc`
  to another actor. Add the bound to the parameter, or call the method only on
  types that satisfy the clause. A clause on an associated type or on the
  trait's own parameter, such as `where Self.Item: Display`, is proved the same
  way.
- The trait's `where` clause also binds a method the impl writes itself. With
  `fn shout(self) -> i64 where Self: Send;` in the trait, `r.shout()`,
  `Shout.shout(r)` and `let d: dyn Shout = r;` are refused with
  `E_TRAIT_BOUND` for an `r` holding an `Rc`, as they were when the impl
  inherited a default body. Only a call of a method the trait forbids for that
  receiver is refused; its other methods are unaffected. Call the method only
  on types that satisfy the clause, or drop the clause from the trait.
- A generic type in an annotation needs its type arguments: `fn f(v: Vec)`,
  and `let b: Box = ...` for your own `type Box<T>`, are refused with
  `E_ARGUMENT_COUNT`. Such a type matched no value, so a program could keep one
  only where nothing used it. Write `Vec<i64>`, or leave out the annotation.
- A record literal's name cannot be in parentheses: `(.point) { x: 1 }` and
  `(Pair<i64>) { a: 1, b: 2 }` are syntax errors, as `(Point) { x: 1 }` was.
  Remove the parentheses around the name.
- `import shapes.{area};` is refused with `E_VISIBILITY_PRIVATE` when `area` is
  private to `shapes`, and with `E_VISIBILITY_PACKAGE` when it is
  `package`-visible in another package. Before, the import compiled and bound
  nothing. Mark the declaration `pub`, or remove the name from the import.
- A `Result` that nothing uses is refused at the end of a loop body and of a
  branch of an `if` or `match` statement too: `if ready { save() }` is
  `E_RESULT_DROPPED`, as `save();` was. Handle the failure with `?`, `match`
  or `handle`, or write `let _ = save();`.
- `fork save();` is `E_RESULT_DROPPED` when `save` can fail. Keep the task and
  `await` it, or write `let _ = fork save();`. A forked call of an actor's
  handler that declares no failure is still accepted.
- `defer save();` is `E_RESULT_DROPPED` when `save` can fail, as
  `defer { save(); }` was. Handle the failure inside the action, or write
  `defer { let _ = save(); }`.
- `path.combine(a, b)` is now `path.join(a, b)`. Rename the calls; the result
  is the same.
- `string.lines()` no longer adds an empty last line for text that ends in a
  newline, and an empty string has no lines. `"a\nb\n".lines()` is
  `["a", "b"]`; it was `["a", "b", ""]`. This still compiles, so
  search for `.lines()` on a string whose result is counted, indexed from the
  end, popped or joined again. Remove code that dropped the extra entry, or
  call `split("\n")` to keep it.
- Calling a method of another module's private trait is refused with
  `E_VISIBILITY_PRIVATE`, and one of another package's `package trait` with
  `E_VISIBILITY_PACKAGE`. These calls compiled when the method was reached
  through a value, a bound or a trait object. Mark the trait `pub`, or add a
  public function or method that makes the call.
- `HashSet.clone()` on a type parameter needs a `Clone` bound, as
  `HashMap.clone()` does for its values. Declare `T: Clone`; without it the
  call is refused with `E_ELEMENT_NO_COPY`.
- Remove `#[returns_receiver]`. Use `var self` for a method that mutates
  its receiver in place. If the method consumes the receiver and returns
  an updated value, assign it back explicitly, as in `b = b.push(x);`.
- Outside `std/`, `#[lang_item]`, `#[intrinsic]`, `#[runtime_capability]` and
  `#[runtime]` produce `E_UNKNOWN_ATTRIBUTE`. Remove these compiler-only
  attributes from application and package code.
- `#[resource]`, `#[linear]`, `#[opaque]` and `#[intercept]` take no
  arguments. The same applies to `#[wire]` on a receive function.
  Use `#[deprecated]` alone or give one quoted reason, as in
  `#[deprecated("use Reader")]`. Other arguments produce
  `E_ATTRIBUTE_ARGUMENT`.
- The compiler rejects these operations when it can prove the error from
  constants, including named constants.
  - Use a nonzero divisor for integer and duration division and remainder
    (`E_DIVISION_BY_ZERO`). Shift counts must be non-negative and less
    than the width in bits of the left operand (`E_SHIFT_OVERFLOW`).
  - Use a positive duration for `scope within`. A `select` timeout or a
    mailbox timer's `after` or `overdue` duration can be zero but cannot be
    negative (`E_INVALID_DURATION`).
  - Indices into vectors, slices, strings, bytes and arrays must be
    non-negative. A constant array index must also be less than the
    array length, even when a `const` supplies the bound
    (`E_INDEX_OUT_OF_RANGE`).
  - Pass field numbers from 1 through 536870911 to `protobuf.Message`
    (`E_INVALID_STDLIB_ARG`).
- A machine that releases a `#[linear]` value must be able to run its
  `#[on(abandon)]` hook without side effects. Move I/O out of the hook
  even when the value reaches the machine through a helper or event.
- The WASI checker rejects method calls on `std.net.PeerSession`,
  `std.net.Export` and `std.net.cluster.Subscription`. Keep distributed
  operations in a native host.
- **Node startup and configuration.** All eight `std.builtins.NodeError`
  variants carry a diagnostic string. Match `Config`, `Key`, `Unreachable`
  and `Refused` with a payload, as in `NodeError.Unreachable(_)`, and
  handle `TransportUnavailable`, `AlreadyRunning`, `NotRunning` and
  `BindFailed`. Replace field access on the old `std.net.config.ConfigError`
  record with a match on `Io`, `Parse`, `UnknownField`, `InvalidValue` or
  `MissingRequired`. Each carries the source. `Io` also carries the
  underlying `fs.IoError`.
- **Streams and watches.** Replace the string error in `std.stream.pipe`
  with `PipeError` (`InvalidCapacity` or `AllocationFailed`), in
  `std.stream.open` with `fs.IoError` and in `std.machine.watch.observe`
  with `WatchConfigError` (`InvalidCapacity` or `InvalidSubscriberLimit`).
  Match `CodecError.InvalidConfig(detail)`, `FrameTooLarge { declared, max }`
  and `UnexpectedEof` separately from `Malformed(detail)`.
- **Metrics.** Replace `std.metrics.MetricsError.Rejected` with
  `InvalidName`, `ReservedName`, `Collision` or `CapacityExceeded`. Each
  carries the metric name. `string.retains_total` is now a built-in series,
  so a program cannot declare a metric whose rendered name is
  `string_retains_total`.
- **Files and standard I/O.** Replace `std.io.IoError` with
  `std.fs.IoError`, including for `scanner.from_stdin()`. Match the cause
  in place of `Read` or `Write`. Add arms for `InvalidUtf8(error)` and
  `Message(detail)` to existing file error matches.
- **Processes and paths.** Handle `NotFound`, `PermissionDenied` and
  `Fault` in `std.process.ProcessError`, and `InvalidValue` in
  `std.os.EnvError`. `os.cwd()` and `os.hostname()` return
  `Result<string, fs.IoError>`. Match the `Option<string>` returned by
  `os.home_dir()` on `Some` and `None`. In `std.path.PathError`,
  remove `IndexOutOfRange` and replace `GlobFailed` with `InvalidPattern`,
  `Io` or `Unsupported`.
- **Networking.** Add `Closed(detail)` and `Message(detail)` to matches
  on `std.net.NetError`. In `std.net.dns`, `resolve` returns
  `Result<Vec<string>, net.NetError>` and `lookup_host` returns
  `Result<string, net.NetError>`, both accepting an optional `timeout:`
  argument (replacing the removed `resolve_timed` and `lookup_host_timed`
  wrappers). Handle `TimedOut` on a deadline and `AddressNotAvailable` on
  a missing host.
- **HTTP and SMTP.** Handle or propagate `net.NetError` from
  `Request.headers()` and `HttpError` from `Response.headers()`.
  In `std.net.http.client.HttpError`, replace `Request`, `Body` and `Header`
  with `InvalidRequest`, `Connect`, `TimedOut`, `Protocol`, `BodyTooLarge`
  or `InvalidUtf8`. In `std.net.smtp.SmtpError`, replace `Send` with
  `InvalidInput`, `AuthFailed`, `TimedOut`, `Transient(code, detail)` or
  `Permanent(code, detail)`. Only the last two carry an SMTP reply code.
- **Compression and encoding.** The gzip, deflate and zlib functions in
  `std.encoding.compress` return `Result<bytes, CompressError>`. Replace
  `Compress` and `Decompress` with `InvalidLimit`, `OutputLimitExceeded`,
  `CorruptInput` or `CodecFailed`. In `std.encoding.msgpack.MsgpackError`,
  replace `Encode` and `Decode` with `InvalidJson`, `UnsupportedValue`,
  `InvalidMsgpack` or `CodecFailed`. The `UnescapedQuote`, `TextAfterQuote`
  and `UnterminatedQuote` variants of `std.encoding.csv.CsvError` now
  carry `{ row, column }`. Both coordinates start at one.
- **URLs and passwords.** Match `std.net.url.UrlError` as
  `Invalid { input, reason }` or `Resolve { path, base, reason }`.
  In `std.crypto.password.PasswordError`, bind the diagnostic string in
  `MalformedHash` and `HashFailed` and handle `EntropyUnavailable(detail)`.
- **JWTs.** Pass `jwt.Algorithm.Hs256`, `Hs384` or `Hs512` in place of an
  algorithm string to `std.crypto.jwt` encoding, decoding and validation
  calls, including the policy variants. Every `JwtError` except
  `AllocationFailure` now carries a diagnostic string.
- A variadic `extern` function is declared with C's `...` after a comma,
  as in `fn printf(fmt: *const u8, ...) -> i32;`. The old marker, a bare
  `..` written directly after the parameters (`fmt: *const u8 ..`), is a
  parse error whose fix writes `, ...`. A call could not pass variadic
  arguments before, so only the declaration changes.
- A quoted file import such as `import "lib/base64.hew";` also answers to
  its file name as a qualifier (`base64.encode`). Importing a module bound
  to the same name, such as `import std.encoding.base64;`, used to let one
  silently shadow the other. The second import is now refused with
  `E_IMPORT_BINDING_COLLISION`. Give one of them its own qualifier, as in
  `import std.encoding.base64 as std_base64;`. Two quoted files with the same
  file name can still be imported together.

- A lambda actor handle has no `.send` method (`E_LAMBDA_ACTOR_SEND`).
  Call `worker(msg)` to wait for completion, or `mailbox(worker)(msg)` to
  submit one way to a unit-returning lambda.
- A `close` on a `#[resource]`, `#[opaque]` or `#[linear]` type and a
  `#[linear]` type's `#[on(abandon)]` action cannot suspend
  (`E_RESOURCE_CLOSE_SUSPENDS`). Move waits into an explicit consuming
  operation, such as `finish`, called before the value goes out of scope.
- Only an inherent impl may supply `close` on a `#[resource]`, `#[opaque]`
  or `#[linear]` type. A trait impl that supplies `close` is refused
  (`E_RESOURCE_TRAIT_CLOSE`); rename the trait operation.
- Implementations of `Hash.hash`, `Eq.eq`, the `Ord` and `PartialOrd`
  comparisons, `Display.fmt`, `Clone.clone` and `std.stream.Codec`'s
  `encode` and `decode` cannot suspend (`E_RUNTIME_HOOK_SUSPENDS`). Fetch
  the data the hook needs before hashing, comparing, formatting, cloning or
  framing.
- An impl's trait arguments must meet the bounds the trait declares on its
  parameters: `impl Holder<Plain> for i64` is refused with `E_TRAIT_BOUND`
  when the trait is `Holder<T: Named>` and `Plain` is not `Named`. Implement
  the bound for the argument type or remove it from the trait.
- An impl that inherits a default comparing `Self`, a trait parameter or an
  associated type with `==` or `!=` must supply a type with `Eq`
  (`E_NOT_COMPARABLE`). An impl for concrete types is checked where it is
  written, even when nothing calls the default, and a generic impl at the
  calls that reach it. Implement `Eq` for the type, or override the default
  in the impl. A default with `where Self: Eq` is checked only at its calls.
- A trait default declared `consume self` takes its receiver, so a default that
  only borrows `self` cannot call it on a type with no copy operation, such as
  a `#[resource]` (`E_OWN_CONSUME_BORROWED`):
  `fn both(self) -> i64 { self.rel() + self.rel() }` was accepted when `rel`
  was such a default. Declare the calling default `consume self` and call it
  once, or make the called default borrow with `self`.
- A closure that takes a captured resource, or another value with no copy, out
  of its capture is call-once, whichever form takes it: a destructuring `let`,
  a `match` arm that names a field of it, `??`, `?`, a `spawn` field or a
  record update. A second call is `E_OWN_USE_AFTER_MOVE`, and the closure no
  longer fits a plain `fn` type (`E_TYPE_MISMATCH`). Write the type as
  `fn[once]`, or read the value in place. A pattern that leaves the value out,
  as in `let (_, n) = pair`, does not take it, and neither does an arm that
  only reads the payload of a captured enum.
- Rebinding the payload of a captured enum moves it out of the closure, so the
  second call below is `E_OWN_USE_AFTER_MOVE`. It previously compiled.

  ```hew
  let run = move || match held {
      .Some(lock) => { let kept = lock; kept.n },
      .None => 0,
  };
  println(run() + run());
  ```

  The error points at `let kept = lock`. Read the payload where it is, as in
  `.Some(lock) => lock.n`, or bind a copy with `let kept = lock.clone();` when
  the type implements `Clone`.

- A lambda actor cannot rename the payload of a captured enum when the payload
  has no copy and nothing replaces it, since the actor keeps its captures for
  the next message. The actor below is `E_USE_AFTER_CONSUME`. It previously
  compiled, although a named actor already refused the same handler.

  ```hew
  let taker = actor move |x: i64| -> i64 {
      match held {
          .Some(lock) => { let kept = lock; kept.n + x },
          .None => x,
      }
  };
  ```

  Read the payload where it is, as in `.Some(lock) => lock.n + x`, pass it to a
  function that borrows it, or store a replacement in `held` on every path.

- A closure that takes a captured value of a generic type `T` and can run again
  needs a copy of it for each call. A generic function with such a closure is
  refused where it is instantiated with a type that has no copy
  (`E_TRAIT_BOUND`): with
  `fn konst<T>(consume x: T) -> fn() -> T { move || x }`, `konst(5)` compiles
  and `konst(resource)` does not. That call previously stopped the compiler.
  Bound the parameter with `T: Clone`, declare the closure's type
  `fn[once]() -> T`, or read the value in place.
- A `match` arm of `_` closes a resource it ignores.
  `match open() { _ => println("ignored") }` previously dropped the value
  without running its `close`; now `close` runs once, after the arm. A named
  local that every arm ignores stays with its owner and closes at the end of
  its scope. A program that relied on the resource staying open must bind it to
  a name.
- A `#[linear]` value given to a `_` arm, as in `match begin() { _ => {} }`, is
  `E_MUST_CONSUME`. It was previously lost without its consuming call or its
  abandonment action. Consume it, or call `abandon(value)`.
- Named regex groups no longer introduce locals. Bind one match object
  with `as` and read groups as its fields: change
  `re"^(?P<x>a*)$" => x` to `re"^(?P<x>a*)$" as m => m.x`, in guards as
  well. A group that always participates is a `string`; one that can be
  skipped is an `Option<string>`.
- Machine states, events and outputs hold only data
  (`E_MACHINE_DECLARATION`). A resource, linear or opaque value or handle,
  including one inside a record, collection, `Rc` or generic payload, is
  refused at the field declaration. Keep it in the code that steps the
  machine and pass an identifier instead.
- `Frozen` is no longer a built-in marker trait. Remove `Frozen` bounds,
  or use `Send` where the value crosses an actor or task boundary; `Sync`
  still governs concurrent borrows. A program may declare its own trait
  named `Frozen`.
- Iterating a `HashSet` yields a `HashSetIter<T>`. Use that type in explicit
  annotations, or call `to_vec().into_iter()` for a `VecIter`. Build cursors
  through `iter()` or `into_iter()`, not their fields.

- The prelude declares the experimental arithmetic traits `Add`, `Sub`,
  `Neg`, `Mul`, `Div`, `Rem`, `MulBy<N>` and `DivBy<N>`. A local trait of the
  same name keeps its own identity. To give a type an operator, or to satisfy
  an arithmetic bound, write an explicit impl of the prelude trait; an
  inherent `add` alone no longer qualifies. Arithmetic impls cannot suspend
  (`E_RUNTIME_HOOK_SUSPENDS`).
- A match on an `#[open]` enum from another package needs a final
  unguarded `_` arm, even when it lists every current variant
  (`E_NON_EXHAUSTIVE_MATCH`); a nested open enum needs a fallback such as
  `.Err(_)`. The standard library's error enums, `TrapKind` and `CrashKind`
  are open; `DownReason`, `CrashAction`, `LinkPartition`, `CallOutcome` and
  `ScopeFailure` stay closed.
- `IoError.Other` and `NetError.Other` are removed. An unclassified OS
  error is a `Message` carrying the error number and the OS description.
- Supervisor `pool` members and the `simple_one_for_one` strategy are
  retired (`E_SUPERVISOR_POOL_RETIRED`). Declare a `children` set under any
  of the three strategies, for example
  `children workers: Worker count: 4 restart: permanent;`. Sets default to
  `temporary`; omit `max:` for no count limit. Start a member with
  `spawn farm.workers { ... }` and keep the returned handle. Pool indexing
  and `.get()` are removed; a `Children<Worker>` reports live membership with
  `.len()`.

- `HashMap.update` takes `fn(consume V) -> V`. Change explicit callback
  types and write `|consume value| ...` for closures. A missing key still
  skips the callback and returns `.None`.
- A written callable type must include `send` to cross a task or actor
  boundary or satisfy `Send`. Add `fn[send]` to fields, parameters,
  messages and collection elements that cross those boundaries, keeping
  other guarantees in the same brackets (`fn[clone, send, suspends]`). The
  caller reports `E_NOT_SEND` when a closure capture prevents the transfer.
- User `#[opaque]` handles and values containing them now move on assignment
  and no longer satisfy `Copy`, `Clone`, `Send` or `Sync`. Borrow a live
  handle for repeated foreign calls. Mark parameters that take ownership
  with `consume`, including parameters returned to the caller or moved
  into an actor at `spawn`. Use a transferred handle through its actor.
  Compiler consumers matching ownership enums must handle
  `ValueClass::AffineHandle` and `DestroyAction::EndHandle`.
- A type satisfies a trait without an `impl` only when it declares every
  method the trait declares, defaults included, and takes the receiver of
  each the way the trait does (`self`, `var self` or `consume self`).
  A trait whose own methods all have defaults always needs an `impl`, and
  neither an actor's `receive fn` nor a built-in method such as `Vec.len`
  satisfies a trait method.
  Anything less is `E_TRAIT_BOUND`, or `E_TYPE_MISMATCH` when converting to
  `dyn Trait`. Move the methods from `impl Type` to `impl Trait for Type`,
  which also inherits the trait's defaults, and write each receiver as the
  trait does.
- A call that leaves one of its callee's type parameters open is
  `E_TYPE_ANNOTATION_NEEDED` even in a function that is never called, as in
  `f(.Ok(3))` for `fn f<T, E>(x: Result<T, E>)`. Name the type arguments
  (`f<i64, string>(.Ok(3))`) or give the argument a declared type.
- An `indirect enum` derives no ordering. Comparing one with `<`, `<=`, `>` or
  `>=` is `E_NOT_COMPARABLE`, even in a function that is never called, and
  passing one where `T: Ord` or `T: PartialOrd` is required is
  `E_TRAIT_BOUND`, even when nothing compares it. The same applies to a
  value that holds one. Write `impl PartialOrd` or `impl Ord` for the enum,
  or drop the bound if nothing compares.
- `<`, `<=`, `>` and `>=` on values whose type settles after the comparison
  need the same `PartialOrd` bound as any other type parameter
  (`E_NOT_COMPARABLE`). With `var items = Vec.new();`, this used to run:
  `fn f<T>(x: T) { ... let less = items[0] < items[1]; items.push(x); }`.
  Add the bound the comparison needs:
  `fn f<T: PartialOrd>(x: T) { ... let less = items[0] < items[1]; items.push(x); }`.
- `nowait` is a callable qualifier and `#[nowait]` a declaration attribute.
  A `#[nowait]` function, a `fn[nowait]` parameter and an interceptor body
  outside its delegation must finish without waiting; move waiting work out
  of them. A method called on a literal, or on a variable that holds one, is
  checked like any other: `21.run()` is refused when `run` waits.

- `hew wire check --against` now fails on new required fields and on
  optional fields removed without `reserved`, even when a field carries
  `since`. Run it before deploying.
- A loop that repeatedly detaches shared storage now gets the default
  `repeated_detach` warning, so builds that treat warnings as errors can
  fail. Save only what you need before the write, or write the entry in
  place (`m[k].push(x);`); the editor and `hew fix` offer that edit when it
  is safe.
- `on_full: .Wait` and `on_full: .DropNewest` and the `WaitSend` and
  `DropNewestSend` witnesses are removed. Omit the option to submit under
  the destination's overflow declaration, or call the handle directly to
  wait for completion. `on_full: .Reject` refuses a capacity wait. To
  discard on Full, write `shed(mailbox(target, on_full: .Reject).work(v))`.
- A plain `dyn Trait` has one owner. Assignment and owning calls transfer
  it, and copying one is `E_NOT_CLONEABLE`. Borrow elements of a
  `Vec<dyn Trait>` with `get` or a plain `for` loop, or take them with
  `into_iter()`. For copies, snapshots or copying pipelines, box a cloneable
  implementor as `dyn (Trait + Clone)`. A user trait named `Clone` supplies
  only its own methods and does not make an object shared.
- A generator's `Send` is inferred from what it captures and holds across a
  suspension. A written `Generator<Y, R>` parameter, record field or actor
  reply is local-only: keep the producer inferred, or take a generic
  parameter with a `Send` bound. A non-waiting generator can fill
  `dyn Iterator<Item = Y>`; adapt a waiting one with
  `stream.from_generator`, which takes a `Send` generator.
- `receive gen fn rows() -> Y` now returns
  `Stream<Result<Y, ActorError<Never>>>`. With `fails E` it returns
  `Stream<Result<Y, ActorError<E>>>`. Match each item as `.Ok(y)`. A declared
  failure gives one final `.Err(.Failed(e))` and a producer crash one final
  `.Err(.Trapped(info))`, then the end. `ActorError.split()` separates a
  declared failure from the other actor errors. Because a `receive gen fn`
  yielding `bytes` now returns `Stream<Result<bytes, ActorError<E>>>` rather
  than `Stream<bytes>`, `.lines()`, `.chunks(n)` and direct
  `stream.forward(from, to)` no longer apply to it: iterate over the stream
  and handle each `Result` directly (forwarding unwrapped chunks to a `Sink`
  in a `for` loop and finishing it), or pipe the unwrapped chunks into a
  `Stream<bytes>` adapter before calling `.lines()`, `.chunks(n)` or
  `stream.forward`.
- `race [..]` and `race {..}` are refused with `E_RACE_REMOVED`, and
  `race` stays reserved. For the first completion, write
  `select { v from a() => v, v from b() => v }`. For the first success, call
  `std.concurrency.first_ok(calls)`; its `consume calls` parameter takes the
  vector and its sendable operations.
- An actor or supervisor interceptor may wait only through
  `call.proceed()`. `E_INTERCEPT_WAIT` marks each other operation that can
  wait, including waits in helpers, callbacks, iteration and cleanup; move
  that work into the receive handler. For a one-way notification, use
  `mailbox(target, on_full: .Reject).record(x)` and handle its result.
- `CrashInfo` gains `stage: Option<DeliveryStage>`. Add `stage: .None` to a
  `CrashInfo` built by hand outside a delivery.
- `net.Connection.recv() -> Option<bytes> fails fs.IoError` returns
  `Result<Option<bytes>, fs.IoError>`; only `.Ok(.None)` is clean EOF. A file
  opened with `stream.open`, the read half of `Connection.split()` and piped
  child stdout and stderr yield `Result<bytes, fs.IoError>`. Handle each item
  with `?` or a match. Lines yield `Result<string, fs.IoError>`, chunks yield
  `Result<bytes, fs.IoError>` and frames yield
  `Result<T, stream.CodecError>` with transport failures wrapped in
  `CodecError.Io`. Line collection can fail. Use `stream.forward_io` to
  forward successful items. Captured child output can report
  `ProcessError.Io`. Update exhaustive matches on `CodecError` and
  `ProcessError`.
- An actor without a `mailbox` declaration now queues at most 1,024
  messages and parks at most 1,024 callers, where both were unbounded.
  Replace `mailbox 256 waiters 32;` with
  `mailbox { capacity: 256; waiters: 32; }`. Put `overflow:` and any
  coalescing `fallback:` inside that block. A fallback cannot block.
  Keep `mailbox 256;` for equal initial limits or `mailbox unbounded;`
  for an unbounded queue. Invalid bounds fail checking or construction.
- Add `ActorError.Full` to exhaustive matches. A bare completion call now
  returns `ActorError<E>` on failure and releases the payload if it cannot
  wait. To keep the request for retry, use `policy(target, on_full: .Reject)`
  or a `mailbox(target)` submission and match `ActorError.Rejected`.
- Replace `mailbox.set_capacity(n)` and `mailbox.set_waiters(n)` with
  `Mailbox.set_capacity(n)` and `Mailbox.set_waiters(n)`. Handle their
  `Result<(), MailboxError>` or use `Mailbox.set_limits(n, m)` for both.
- Remove duplicate supervisor fields and child clauses. Use `i64` for
  restart counts and set sizes, and `duration` for restart windows.
- Replace `Node.register` and `Node.unregister` with
  `let publication = Node.publish(name, actor, visibility: .Cluster)?` and
  `publication.close()`. `RegisterError` is renamed to `PublishError`
  (`PublishError.InvalidName`, `PublishError.Dead`), so `Node.publish`
  returns `Result<Publication<A>, PublishError>`. Keep the publication
  alive for as long as clients need their handles. `Visibility.Filter`
  requires a `fn[nowait, send](PeerInfo) -> bool` predicate. Replace
  `whereis<A>`, untyped `Node.lookup` and `std.net.service.acquire<A>`
  with `Node.lookup<A>(name)` for an actor or interface, or use
  `cluster.snapshot()` and `cluster.wait_registered(name)` for location
  metadata. Handle `LookupError.AtCapacity` on remote lookups.
- Replace `client.set_timeout(d)` with a per-operation `timeout:` argument
  such as `client.get(url, timeout: 2s)`. The setter is removed. Replace
  `dns.resolve_timed(host, d)` and `dns.lookup_host_timed(host, d)` with
  `dns.resolve(host, timeout: d)` and `dns.lookup_host(host, timeout: d)`.
- A call to an `#[offload]` extern declared to return `T` now yields
  `Result<T, OffloadError>`. `OffloadError` is `#[open]`: match
  `OffloadError.TimedOut`, `OffloadError.Failed` and a wildcard `_` arm, or
  propagate with `?`.
- Handle `ProcessError.TimedOut(d)` as a new outcome of `Child.wait()`
  without assuming the child was reaped. Files report `IoError.TimedOut`,
  atomic replacement distinguishes `NotCommitted` before work starts from
  `Uncertain` after detachment, DNS and network operations report
  `NetError.TimedOut`, and TCP sends report `SendError.WriteTimedOut(n)`
  with the committed prefix.
- `with` is now a keyword for experimental `with (k: v, ...) { ... }`
  metadata scopes. Enclose the entire binding list in parentheses, even
  for one key (`E_META_PARENS`). Rename identifiers such as `fn with` and
  `let with` (`E_RESERVED_NAME`). Rename declarations that collide with
  the protected prelude types `MetaKey`, `TraceContext`, `TraceId` or
  `SpanId` (`E_PRELUDE_DECL_COLLISION`).
- `TrapKind` gains `MetadataLimit`. Handle it when matching trap kinds.
- A call inside a trait's default method now runs that trait's own method.
  When a type implements two traits that each declare a method of the same
  name, a default in trait `A` that calls `self.go()` runs `A`'s `go`, where
  it previously ran the other trait's. When the type also has an inherent
  method of that name, the default runs the trait's method, as a generic
  function bounded by the trait already did; a direct `value.go()` still
  takes the inherent method. To call the other method from a default, give
  it a distinct name.
- `instant` no longer satisfies a `Num` bound, the bound of `math.min`,
  `math.max`, `math.abs`, `iter.sum` and `iter.product`.
  `instant + instant` was already refused, but a generic function such as
  `fn total<T: Num>(a: T, b: T) -> T { a + b }` added two clock readings, and
  `math.max(first_deadline, second_deadline)` compiled. Both are now
  `E_TRAIT_BOUND`. Pick the later instant with a comparison,
  `if a > b { a } else { b }`, and measure between instants with `b - a`, a
  `duration`.
- A type satisfies a trait only where its own impls of the trait's supertraits
  apply. With `trait Shown: Display`, `impl<T> Shown for Wrap<T>` and the
  conditional `impl<T: Display> Display for Wrap<T>`, a `Wrap<Plain>` is not a
  `Shown`. `fn use_s<U: Shown>(u: U)` called with one, a `Shown` default called
  on one and `let d: dyn Shown = w;` are refused with `E_TRAIT_BOUND`, at each
  instance when a generic caller passes `Wrap<T>` on, and so is a concrete
  `Wrap<Plain>` meeting an impl condition `U: Shown`. Hew 0.14.0 compiled and
  ran the bound form when the callee did not render the value, and failed inside
  the compiler for a default called on one. Bound the impl as the supertrait's
  is, `impl<T: Display> Shown for Wrap<T>`, or give `Plain` a `Display` impl.

### Behaviour changes

- A remote client that stays unreachable until the cluster forgets it, 30
  seconds after declaring it dead by default, loses its actor handles. Handles
  from `Node.lookup` then answer `ActorError.Dead`. They used to work again
  when the same process reconnected. Look the actor up again after an outage.
- A resource passed to a `consume self` trait default closes when the default
  returns. It used to close when the caller's binding went out of scope, after
  the statements that follow the call. Move work that needs the resource open
  before the call or into the default.
- Float `math.min` and `math.max` give `-0.0` and `+0.0` for the two zeros,
  in either order. Before, the result depended on the engine, the operand
  order and the optimisation level: native `-O0` gave `+0.0` from
  `math.min(+0.0, -0.0)`, WASI `-O0` gave `+0.0` from either `min` and `-0.0`
  from either `max`, and the sandbox VM gave the first operand of both. NaN
  results are unchanged. Code that relied on the sign of a zero result gets
  the IEEE 754-2019 `minimumNumber`/`maximumNumber` answer everywhere.
- `vec.min` and `vec.max` over floats skip NaN elements unless every element
  is NaN, where a leading NaN used to win. Of the two zeros, `vec.min` returns
  `-0.0` and `vec.max` returns `+0.0`, where they returned whichever came
  first.
- `vec.min` and `vec.max` run an element type's authored `Clone` once per
  element they look at. Each element that became the new minimum or maximum
  used to be cloned a second time. A `Clone` that prints or counts sees one
  call fewer per replacement.
- `"-0.0".to_float()` returns `-0.0`, where it returned `+0.0`. Code that
  tests the sign of a parsed zero, or prints it, sees `-0`.
- A borrowed parameter whose type has an authored `Clone`, directly or through
  a field, variant, tuple or array element or closure capture, runs that
  `Clone` wherever the body copies it, as in `var rest = t`. The compiler used
  to take the caller's value instead when the caller did not use it again, and
  skip the copy; it could also run the `Clone` in the caller, before the body,
  when the caller kept the value. A program whose `Clone` prints or counts now
  sees the copy at the place it is written. To take the caller's value
  without a copy, declare the parameter `consume`, as in
  `fn weigh(consume t: Tree)`. This matters most in an accumulator written
  `v = add(v, x)`: with a borrowed parameter every call copies the whole
  value, so a loop over a record with such a field becomes quadratic (about
  1.5 million instructions growing to 140 million at 5,000 calls), and
  declaring the parameter `consume` restores the in-place cost exactly.
- An explicit `.clone()` of a `dyn (Trait + Clone)` runs the implementor's
  `Clone` at the call and gives the copy a box of its own. It used to share
  the box, so the `Clone` ran only if the copy was later written or consumed.
  A `Clone` that prints or counts now runs once per `.clone()`, and the copy
  counts against `#[max_heap]` at once: an actor that clones a large payload
  close to its limit can now be refused where it ran before. Assign the value
  (`let copy = original;`) to keep sharing the box until a write.
- `encode` in `std.encoding.json`, `yaml`, `toml`, `cbor` and `msgpack` faults
  for a value nested more than 127 levels deep, the limit that `decode` already
  had. In TOML, tables and the arrays of one value are also limited to 80 levels
  each. JSON, CBOR and MessagePack used to write such a document while the stack
  lasted. Encode a long chain as a list, or its parts one by one.
- `hew check` on a package, `hew check --workspace` and `hew pkg publish`
  check every module of the package, not only those its entry imports. A
  module with errors that nothing imported now fails them. Fix it, delete it,
  or move a program or test helper under `tests/`, `examples/` or `benches/`,
  which the check leaves out. `hew pkg publish` also leaves out files that
  `include` and `exclude` keep from the archive. `hew check --target TRIPLE`
  still checks only what the entry reaches.
- `hew check DIR`, where `DIR` lies inside a package, checks the modules in
  `DIR` instead of the package's entry.
- `hew.lock` records a local package that a path dependency needs by a path
  relative to the lock. An older lock with an absolute path keeps working
  until the next `hew pkg install` rewrites it.
- `hew add NAME` writes `^` and the newest version it finds, where it wrote
  `*`. Pass `--version "*"` to accept every version. In a workspace, a member
  called `NAME` comes before a registry package.
- `hew update` asks the registry and moves `hew.lock` to the newest versions
  that `hew.toml` admits. It used to write versions from the local cache into
  `hew.toml`, and replaced a dependency's table with a bare version. To accept
  a new major version, run `hew add NAME` or edit the requirement.
- `hew pkg install`, and a build after a change to `hew.toml`, keep every
  locked version that still fits. They took the newest ones before. Run
  `hew update` for those.
- `hew pkg outdated` asks the registry instead of the local cache, and its
  table has the columns Package, Requirement, Locked, Compatible, Latest and
  Status. The JSON form gains `locked` and `compatible`.
- A `path` in the root package's `hew.toml` decides where every package of
  that name comes from, also for dependencies that ask for it by version. Two
  different sources for one name were refused before.
- `hew test` leaves out the tests of a package nested in the one it tests,
  unless their workspace lists it. Run `hew test DIR` for those.
- `hew pkg install` refuses a package that would be installed inside a path
  dependency, such as `a.b` beside `a = { path = "../a" }`: `a.b` lives at
  `.hew/packages/a/b`, which is the `b` directory of a's own source. The
  install used to write a link or copy there, or delete that directory when
  replacing it. Depend on one of the two by version, or rename one so that
  neither name begins with the other's.
- `hew test` fails when a test file's imports cannot be resolved. It printed a
  warning, left out that file's tests and could pass. Fix the import.
- Diagnostics, in text and in `--format json`, name a file below the current
  directory relative to it. A package's files had absolute paths. A source
  given to the command as an absolute path keeps it.
- A module that `hew.toml` does not declare is reported as
  `E_MODULE_NOT_FOUND` with its place in the source. It was `E_MESSAGE` without
  one.
- Copying an `indirect enum` calls an authored `Clone` for the values in a
  node before those in the nodes below it. It finished each inner node where
  its field stood before. This matters only if your `clone` has effects that
  depend on the order.
- `hew build`, `hew run`, `hew test` and `hew run --watch` optimize. A plain
  `hew build` used to need `--release` or `--opt-level 2` for that. Pass
  `-g` for a debugger, or `--opt-level 0` for the fastest compile. `[native]`
  C, C++ and assembly sources follow the same level.
- On Windows, `process.start_with_options` and
  `Command.output_with_options` return `ProcessError.NotFound` for a
  working directory that does not exist, as Linux, macOS and FreeBSD do.
  They returned `LaunchFailed`. A working directory that is a file still
  returns `LaunchFailed`. Match `NotFound` where the missing directory was
  handled as `LaunchFailed`.
- On macOS 15, `process.start_with_options` and
  `Command.output_with_options` return `ProcessError.LaunchFailed` for a
  working directory that is a file, as the other hosts do. They returned
  `NotFound`, because that release's `posix_spawnp` reports the file as
  missing. Match `LaunchFailed` where the file was handled as `NotFound`.
- The browser and mobile sandbox ends a run with `budget_exhausted` and
  `allocation budget exhausted` once the program has allocated 512 MiB for
  strings, collections and output. The count includes memory the program has
  since released. If a program needs more, set `allocationBudget` in the run
  options to a larger number of bytes. Native programs are unaffected.
- `Request.header(name)` and `Response.header(name)` reject empty or
  malformed HTTP header names. Pass a valid field name such as
  `"Content-Type"`. Only a valid name absent from the message returns
  `None`.
- `regex.new` returns `RegexError.InvalidPattern` for a pattern whose groups
  and repetitions together could make one search need more than 256 MiB of
  memory. Use non-capturing groups `(?:...)` where the text is not read, or
  lower the repetition counts. Regex literals are not affected.
- `msgpack.to_json` returns `MsgpackError.UnsupportedValue` for NaN and
  positive or negative infinity. Encode finite numbers or choose an explicit
  JSON representation for non-finite values before conversion.
- Two warnings are on by default. `invalid_stdlib_literal` flags constant
  arguments guaranteed to fail a fallible standard-library call.
  `dead_error_handler` flags `handle` or `?` on a result whose error type
  is `Never` or an empty enum. Fix the argument or remove the unreachable
  handler before building with `--Werror`.
- `fs.IoError`, `net.NetError` and `process.ProcessError.System` include the
  OS description for positive error numbers, as in
  `NotFound(2): No such file or directory`. Match the variant and code
  in programs and tests. The description varies by host and language.
- Check tight `#[max_heap]` budgets for streams of decoded frames. The
  largest `CodecError` payload grew by eight bytes, so a generator's
  `Result<i64, CodecError>` output slot now costs 24 bytes even before
  the first frame arrives.
- A failing `close()` during cancellation becomes the primary fault.
  Handle the cleanup failure even if the operation was cancelled.
  Programs that log node startup, WebSocket or TLS failures should log
  the returned diagnostic themselves.
- **Commands install missing dependencies.** `hew build`, `hew check`,
  `hew run` and `hew test` run what `hew pkg install` does when a dependency
  is missing or `hew.lock` is out of date, and can then write `hew.lock` and
  `.hew/packages` or use the network. Pass `--locked` in CI to fail when
  `hew.lock` would change, or `--offline` to fail when the network is needed.
  Packages placed by hand still build without a `hew.lock` when they satisfy
  every requirement and Hew has never installed into that `.hew/packages`.
- **Exit statuses.** A failure of the machine, the network, the registry or
  credentials exits with 5; most of these exited with 1. A wrong command line
  exits with 2 everywhere, including a source file that does not exist and a
  missing `hew.toml`. 3 and 4 still mean a compiler limitation and a compiler
  bug, and `hew run` still passes on the program's own status. A script that
  tests for 1 should test for any non-zero status, or for the one it means.
- **Failure messages.** A failure that is not a diagnostic starts with a code,
  as in `error[E_USAGE]: ...`, instead of `Error: ...`. With `--format json`
  or `HEW_FORMAT=json` it is one `hew.error/1` object on stdout, or an entry
  in the array of diagnostics for the commands that print one. Match the code
  rather than the text. A flag that does not parse keeps its `error: ...` line
  in text output.
- **`hew eval` keeps values and has no default time limit.** The prompt runs
  each `let` and `var` once and keeps the value, so a later line that repeats
  a consumed name is refused instead of making a fresh one. An evaluation used
  to stop after 30 seconds; pass `--timeout 30` to keep that. Output appears
  as the program writes it, and `hew eval` ends with the program's own exit
  status. A missing file is exit 2. `:items` is gone; `:session` lists
  definitions and values.
- `hew tool live` is removed. Run `hew eval`, and select another project with
  `hew -C DIR eval`.
- Replace `hew check --explain-cow FILE` with `hew query cow FILE`, and
  `--project-dir DIR` with `hew -C DIR`.
- `hew explain --format json` without a topic has the kind `index` instead of
  `error-list`, and also lists lints, keywords and modules.
- **Command-line output flags are one `--format`.** Replace
  `hew eval --json`, `hew node identity --json` and
  `hew tool expand --json` with `--format json`; replace
  `hew machine diagram --dot` and `--format graphviz` with `--format dot`;
  replace `hew doc -f md` (or `-f markdown`) with `hew doc --format markdown`.
  Every command whose output is text or JSON also reads `HEW_FORMAT`, so a
  `HEW_FORMAT` left set to `json` in a shell now switches those commands to
  JSON. `--format text` overrides it.
- **Package, watch, fix, debug and symbolize commands moved.** The
  registry and package commands are under `hew pkg`: write
  `hew pkg install`, `hew pkg publish`, `hew pkg native build`,
  `hew pkg key generate`, and the same for `outdated`, `search`, `info`,
  `list`, `yank`, `deprecate`, `index`, `login`, `logout` and `namespace`.
  `hew add`, `hew remove`, `hew update` and `hew tree` stay where they are.
  `hew watch FILE` becomes `hew check --watch FILE` (`build`, `run` and
  `test` take `--watch` too; `hew run --watch` replaces `hew watch --run`).
  `hew check --fix` becomes `hew fix`, `hew debug --attach PID` becomes
  `hew debug attach PID` and `hew symbolize` becomes `hew debug symbolize`.
  The old spellings are refused with the new one in the message. Update CI
  scripts and Makefiles that call them.
- The processor example can return HTTP 429 earlier when no connected
  worker offers a job's profile. Once a worker connects, jobs pinned to
  unavailable workers share the same backlog as movable jobs with no
  matching profile. Retry with the same sequence when a worker can run
  the job.

- A slow `#[every]` handler has at most one tick waiting while it runs;
  ticks that fall due while one waits are dropped, and the next tick stays on
  the phase set at spawn. Pending periodic ticks no longer keep a program
  running after `main` returns. Code that counted every elapsed interval
  should compute the count from `instant.now()`.
- Under the deterministic driver, `timestamp.now()` starts at the Unix
  epoch and advances with `instant.now()`. Tests that need the host's date
  use `#[real_time]`.

- `ActorError.Refused.outcome()` is `CallOutcome.Ran`: the refusing
  interceptor and any outer layers ran and may have had effects. Retry a
  refused call only when the operation is safe to repeat.
- Copies of a `Vec`, `HashMap` or `HashSet` share one backing until a write
  detaches the changed level. A copy no longer retains each `Rc` element, and
  an actor's heap budget counts a retained backing once. A write to a shared
  collection, including removing a `Vec` end, needs room for the
  replacement.

- A reader of an open `#[wire]` enum accepts an unknown tag, skips its
  payload and yields an unnamed value that a wildcard or an irrefutable
  binding matches. Encoding that value, or letting it reach a known-only
  match inside the declaring package, raises a recoverable fault. Closed wire enums still refuse unknown tags.
- If an `update` callback faults after taking the value, the key is absent
  on recovery; a fault before the transfer leaves the map unchanged. A
  compound write such as `m[k] += x` faults when its right side removes the
  key, instead of reinserting it.
- A refused member start returns its keys with `.retry()`, and an
  initialization fault returns `Faulted(info)`.
- Under generator confinement, `path.absolute` rejects relative paths and
  undeclared paths with permission denied rather than resolving against the
  host working directory. Pass declared absolute paths inside confined
  generators.
- On Unix, `path.glob` now fails closed with `PathError.Io` when an expansion
  matches a non-UTF-8 filename instead of silently skipping that entry.

- One-way submissions follow the destination's overflow policy; a sender
  can only tighten it. Completion calls and stream starts are never
  discarded or evicted, so a full `drop_old` mailbox holding only an
  obligated call refuses an ordinary submission with `Full`.
- An actor timer follows its destination's overflow policy. On a `block`
  mailbox the timer holds a delivery until there is room instead of
  dropping it, and `#[every]` keeps at most one pending tick. Write
  `on_full: .Reject` on a timer to skip a tick that would wait.
- A user `impl Clone` now runs for every copy that clones: explicit
  `.clone()`, copies of values that hold the type, and the detach of a
  shared `dyn (Trait + Clone)`. Side effects in a `clone` body become
  visible where they were skipped before. This includes a type that holds an
  `Rc` or a `Weak`, whose `clone` was never called: if yours makes a new
  `Rc`, copies no longer share the original's. `Vec`, `HashMap` and `HashSet`
  are copy-on-write: a hand-written `Clone` for a plain-data record they hold
  runs when a shared copy is first written, not at the `.clone()` call.
- Calling an actor generator constructs a stream, and its first pull
  submits the request; closing an unopened stream discards the arguments
  without running the handler. Once started, the producer holds its actor
  until the consumer closes the stream or reads its end or terminal failure.
  A last successful item alone does not release it. Calling back into the
  producer before that, including through a joined task, is a wait cycle
  that crashes the waiting turn with `CrashKind.WaitCycle`.
- In an interceptor, a one-way `.Reject` submission reports acceptance at
  once. When an ownership transfer or remote acknowledgement would have to
  wait, it returns the sealed request with `SendError.Backpressure` before
  publication. Ordinary sends, retries and redirects retain destination
  acknowledgement.
- Crash hooks and trapped replies report where a delivery trapped:
  `BeforeHandler` (including refusal cleanup), `InHandler` or
  `AfterHandler`. Lifecycle and system faults have no stage.
- Transport read failures report a typed `fs.IoError` instead of trapping the
  reading actor, and taking that terminal error publishes clean end of data.
  A losing `select` arm leaves socket bytes and pending errors in place. A
  ready item or EOF wins over expiry, and a file read that crosses its
  deadline delivers its chunk before the terminal `IoError.TimedOut`.
- `waiters: 0;` refuses any call that would park. Lowering a mailbox
  limit preserves queued messages and waiting senders. Increasing capacity
  wakes waiting senders immediately.
- Supervisor restart windows now count nanoseconds. Explicit `count: 0`
  starts an empty set and `max: 0` refuses every member start.
- Closing or dropping a `Publication` withdraws its name and revokes every
  handle acquired through it, including queued calls that have yet to enter a
  handler; their later calls answer `ActorError.Dead`. Repointing a name
  preserves earlier grants until their own lease closes. `.Local` and
  `.Filter` names stay out of cluster gossip, and a trapping or over-budget
  filter predicate denies admission with `LookupError.NotFound` and records a
  `PublicationFilterEvent`.
- Standard-library I/O inherits the earliest active scope or incoming
  request deadline, and a per-call `timeout:` can only shorten it. Zero and
  negative budgets expire immediately. Read the remaining budget with the
  non-suspending `deadline_remaining()`. A claimed handler keeps running
  after the incoming deadline, but subsequent typed I/O fails. One-way
  handlers inherit no sender deadline after admission.
- A `with` binding that leaves more than 256 distinct keys or more than
  1 MiB of CBOR-encoded values in total traps with `TrapKind.MetadataLimit`
  before the block runs. Reduce the bindings or pass larger data in the
  request. The limits apply to local and remote calls alike.
- With trace recording disabled, relays forward the incoming identifiers
  unchanged. Use `call.trace()` for the sender's identifiers and
  `@trace_span` for the receiving span.

### Native, ABI and wire changes

- **Rust tools matching `hew_types::CallTarget`** handle the new
  `NumericMath` variant, which carries a `math.abs`, `math.min` or `math.max`
  call until SIR selects its operation, and `hew_types::MathGenericOp` has
  `ReplacesMin` and `ReplacesMax`. `hew_types::runtime_call::MathIntrinsic`
  has no `AbsI64`, `MinI64` or `MaxI64`, and sandbox bytecode has no such math
  shim: integer `abs`, `min` and `max` compile to comparisons.
- `hew_compile::FrontendOptions` has no `companion` field, and
  `hew_wasm::sandbox::compile_tests_to_sandbox_bytecode` no longer takes one.
  The frontend finds the file a `_test.hew` file tests from its path.
- **Rust tools and sandbox hosts matching ownership operations** handle an
  explicit trait-object clone: `hew_sir::SemOpKind` adds `DynClone`,
  `hew_mir::CloneAction` adds `TraitObjectDetach`, and
  `hew_wasm::sandbox::bytecode::OpKind` adds `DynClone`, encoded as the
  sandbox opcode `dyn.clone`. The runtime adds the export
  `hew_dyn_shared_clone`.
- **Rust tools matching `hew_sir::SirOwnershipError`** handle the new
  `ExternOwnership` variant. No Hew program that compiled is newly refused.
- **Rust tools constructing `HirExternFn` or `SirRefusalDetail` literals**
  set `param_sites` and `return_site`, or `source`.
- Rebuild sandbox packages and native clients. Supervisor construction
  now takes an `i64` restart count and a nanosecond window. The runtime
  entry point `hew_actor_mailbox_limits` replaces `hew_actor_set_mailbox_bound`.
  C callers of `hew_mailbox_new_with_policy` must keep capacity within
  `u32` or the constructor returns null.

- The native `hew_http_set_timeout` export is removed. Rebuild callers of
  `#[offload]` externs against the updated private ABI.
- Compiled callers of `hew_actor_timer_new` and
  `hew_actor_timer_new_inline` pass the added rejection flag; rebuild them.
- Rust code matching `MapValueOp` or `PhysicalMapOp` exhaustively must
  handle `IndexBorrow` alongside the slot operations. It borrows an
  occupied value and traps on a missing key.
- Rust code that matches `hew_runtime::parse_error_slot::ErrorSlotKind`
  exhaustively must handle `Dns`, `TlsConnect`, `QuicWait`, `Url`, `Password`,
  `CryptoRandom`, `EncryptOpen` and `EncryptSeal`.
- **Distributed peers** must send one complete CBOR value per frame or
  setup payload. Remove trailing bytes and duplicate keys. Use integer
  field keys, link policy tags 0 through 4, reciprocity flags 0 or 1 and
  setup status codes 0 through 3.
- **C embedders** reading `hew_cabi_manifest_row` must account for its
  new `release_symbol` field and the ownership categories in
  `hew_cabi_surface.h`. Use `hew_errno_message` for an OS description.
  Test for negative status codes in place of checking only for `-1`.
  Metric registration distinguishes invalid names (`-1`), reserved
  names (`-2`), collisions (`-3`) and capacity limits (`-4`). `hew_env_set`
  returns `-2` for a value containing a NUL. Node calls add
  `TransportUnavailable` (`-5`), `AlreadyRunning` (`-6`), `NotRunning`
  (`-7`) and `BindFailed` (`-8`) to `hew_cabi::node::NodeFailure`.
- **Rust callers of `hew-auth`** receive `JwtErrorDetail` on JWT errors.
  Read its `code` and `detail` fields. Validation returns the status
  alongside that detail. `WorkLimit::hash` and `WorkLimit::verify` return
  `Result` with `PasswordAuthError`. A password mismatch is `.Ok(false)`.
- **Compiler integrations** should remove `returns_receiver_identity`
  from `FnSig` and `MethodCallRewrite` and
  `method_call_preserves_receiver_identity` from `TypeCheckOutput`.
  Update exhaustive matches and constructors across compiler crates:
  - `hew_types::TypeErrorKind` adds `DivisionByZero`, `ShiftOverflow`,
    `InvalidDuration`, `InvalidStdlibArgument`, `MailboxBound`,
    `ActorContextRequired`, `SenderAdmission`, `WireServiceContract`,
    `InterceptWait`, `TraceContext`, `MetaKey`, `MetaDuplicate`,
    `MetaSchema`, `LambdaActorSend`, `ResourceCloseSuspends`,
    `ResourceTraitClose`, `RuntimeHookSuspends`, `VariadicArgument` and
    `UnknownAttribute`.
  - `hew_types::SupervisorErrorKind` replaces `PoolCountMissing`,
    `PoolCountType`, `PoolCountNonPositive`, `PoolOfSupervisors` and
    `StrategyPoolMismatch` with `SetAffineKey`, `SetSizeType`,
    `SetSizeRange` and `SetOfSupervisors`.
  - `hew_types::LintId` adds `InvalidStdlibLiteral`, `DeadErrorHandler`
    and `RepeatedDetach`.
  - `hew_types::BuiltinType` retires `SupervisorPool`, renames
    `RegisterError` to `PublishError`, and adds `Children` and `StartKeys`.
  - `hew_types::actor_delivery` adds `MailboxLimits`, `Trace` and
    `Meta(MetaKey)` to `ActorDeliveryCall`; replaces `Wait` and
    `DropNewest` with `Declared` in `SendPolicy`; replaces `WaitSend` and
    `DropNewestSend` with `DeclaredSend` and adds `StartError`, `TraceId`,
    `SpanId`, `TraceContext` and `MetaKey` in `KnownDecl`.
  - `hew_parser::ParseErrorKind` replaces `LegacyRaceBraces` with
    `RaceRemoved` and adds `SupervisorPoolRetired`,
    `SupervisorSetTemplate` and `MetadataParentheses`.
  - `hew_parser::ast::ActorDecl` replaces `mailbox_capacity` and
    `overflow_policy` with `mailbox: Option<MailboxDecl>`, and
    `ChildClause` adds `Max`.
  - `hew_sir::actor::ActorOperation` replaces `SupervisorPoolView` with
    `SupervisorReplay`, `SupervisorStart`, `RetryStart` and
    `SupervisorChildren` and adds `MailboxLimits`.
  - `hew_sir::model::CallableInstance` replaces `SupervisorPoolCount`
    with `SupervisorMember`, `SupervisorIntensity` and `SupervisorSize`
    and adds `DirectBody`; `SemVariantKind` adds `UnknownWire`;
    `RuntimeVariantRole` adds `OffloadTimedOut`, `OffloadFailed`,
    `StartErrorFull`, `StartErrorStopping`, `StartErrorFaulted`,
    `IoErrorNotFound`, `IoErrorPermissionDenied`, `IoErrorAlreadyExists`,
    `IoErrorTimedOut`, `IoErrorCancelled`, `IoErrorUnsupported`,
    `IoErrorMessage` and `ActorErrorFull`.
  - `hew_mir::physical_types`: `PhysicalVectorOp` adds `IsUnique`,
    `OpenSlot` and `RefillSlot`; `PhysicalMapOp` adds `IndexBorrow`,
    `CursorNext`, `OpenSlot`, `TryOpenSlot` and `RefillSlot`;
    `PhysicalSetOp` adds `CursorNext`; `CloneAction` replaces
    `PoolRetain` with `ChildrenRetain` and adds `User` and
    `TraitObjectRetain`; `DestroyAction` replaces `PoolRelease` with
    `ChildrenRelease` and adds `EndHandle`, `SharedTraitObject` and
    `StartKeysRelease`; `PhysicalSelectSource` adds `ConnectionReceive`.
- **Browser hosts** supplying a custom `UnicodeBridge` must implement
  `stringToUpper`, `stringToLower` and `stringTrim` alongside the character
  operations. The matching WebAssembly package supplies all three.
- **C embedders** should rebuild against the current headers. These
  removals affect direct runtime calls.
  - Move shared state from `hew_arc_*`, `hew_weak_drop_arc` and
    `hew_weak_upgrade_arc` into an actor or manage its lifetime in the host.
  - Replace `hew_iter_*` with indexed access using `hew_vec_len` and
    `hew_vec_get_owned`.
  - Track membership in the host instead of using `hew_actor_group_*`.
    Use `stopped(actor)` in Hew to wait for each actor to exit in place
    of `hew_actor_await` or `hew_actor_await_all`. Let the scheduler resume
    suspended lifecycle hooks. There is no direct C replacement for
    `hew_actor_park_lifecycle_cont`.
  - The runtime no longer provides `hew_sched_metrics_snapshot` or
    `HewSchedMetrics`. The `hew_sched_metrics_*` getters that remain are
    `active_workers`, `worker_count`, `queue_depth` and `steals`. Track
    message counts, tasks and scheduler activity in the host if you need
    the removed counters.
- **C embedders and `extern "rt"` declarations:** about 400 runtime and
  standard-library functions that no compiled Hew program calls are no
  longer exported. They remain inside the runtime, but a C caller can no
  longer link against them and an `extern "rt"` block that names one is
  refused as unclassified. The families affected are:
  - the raw actor API (`hew_actor_ask*`, `hew_actor_send_by_id`,
    `hew_actor_try_send`, `hew_actor_spawn_opts*`, `hew_actor_spawn_bounded`,
    `hew_actor_stop`, `hew_actor_self*`, budget, priority, hibernation and
    periodic-timer setters) and the `hew_local_pid_*` forwarders;
  - mailboxes, message nodes and reply channels (`hew_mailbox_*`,
    `hew_msg_*`, `hew_reply_wait_timeout` and the `hew_reply_channel_*`
    setters);
  - the C supervision API (`hew_supervisor_new`, `_start`, `_add_child_*`,
    `_set_child_*`, `_get_child*`, pool members and role sends);
  - the C cluster, connection-manager, node-registration and registry APIs
    (`hew_cluster_*`, `hew_connmgr_*`, `hew_node_new`, `_connect`,
    `_register`, `_stop`, `_free`, `hew_registry_*`, `hew_pid_*`);
  - timer wheels, tracing spans, crash statistics, memory counters, blocking
    pools and cancellation tokens (`hew_timer_wheel_*`, `hew_trace_*`,
    `hew_crash_*`, `hew_memory_*`, `hew_blocking_pool_*`,
    `hew_cancel_token_cancel`, `hew_cancel_token_new_child`);
  - legacy C-string and layout helpers: `hew_jwt_encode`, `hew_jwt_decode`,
    `hew_jwt_free`, `hew_encrypt_open*`, `hew_http_get_string` and its
    siblings, `hew_read_file`, `hew_file_write`, `hew_stderr_write`,
    `hew_string_join`, the `*_layout` hash map and hash set entry points,
    and the stream, sink and vector helpers the compiler stopped emitting.

  Use the Hew surface for these operations: actors, supervisors, `std.net`
  nodes and the standard library modules. Embedders keep the runtime
  handle (`hew_runtime_new`, `_retain`, `_release`, `_shutdown`), the
  `hew_host_*` host API and `hew_actor_drain_set`.
  `scripts/runtime-export-classification.toml` lists every symbol that is
  still exported.

- **Rust callers of `hew-runtime` and C embedders:** `hew_runtime::pool`
  (`HewActorPool`, `PoolStrategy` and `hew_pool_*`) has been removed. Use a
  supervisor or track worker actors in Hew instead.

- **Rust callers of `hew-cabi`:** `HewManagedStorageVisitor` has a new
  `pending` field. Set it to null when you build a visitor. A visitor that a
  provider hands to `visit_value` still has everything below the slot visited
  when the call returns.

- **C embedders and `extern "rt"` declarations:** most per-element typed
  vector entry points are removed. The runtime no longer exports, and
  `hew-cabi` no longer declares:
  - scalar constructors other than `hew_vec_new`, `hew_vec_new_i64`,
    `hew_vec_new_f64` and `hew_vec_new_str`;
  - scalar `push_*` helpers other than `hew_vec_push_i32`,
    `hew_vec_push_i64` and `hew_vec_push_f64`;
  - scalar `get_*` helpers other than `hew_vec_get_i64`;
  - all scalar `set_*` and `pop_*` variants;
  - the `_generic` family and the `_layout` family other than
    `hew_vec_new_with_layout` and `hew_vec_push_layout`;
  - typed `sort`, `reverse`, `contains` (other than `hew_vec_contains_str`),
    `remove`, `slice_range` (other than `hew_vec_slice_range_owned`), and
    `hew_vec_append`, `_get_clone`, `_take_owned`, `_truncate`,
    `_is_empty`, `_contains_owned`, `_contains_thunk`, `_equals_thunk`,
    `_remove_at_str`, `_slice_range_str`, `_slice_range_bytesize` and the
    `HewVecEqThunk` type.

  Retained exports include `hew_vec_new`, `_new_i64`, `_new_f64`,
  `_new_str`, `_new_with_elem_size`, `_new_with_layout`,
  `_new_with_elem_layout`, `hew_vec_push_i32`, `_push_i64`, `_push_f64`,
  `_push_layout`, `hew_vec_get_i64`, the string helpers (`hew_vec_push_str`,
  `_get_str`, `_set_str`, `_pop_str`, `_contains_str`, `_join_str`), the
  owned-layout helpers (`hew_vec_push_owned`, `_push_owned_move`,
  `_get_owned`, `_set_owned`, `_set_owned_move`, `_pop_owned`,
  `_remove_at_owned`, `_slice_range_owned`, `_clone_owned`, `_free_owned`)
  and general helpers (`hew_vec_len`, `_clear`, `_free`, `_clone`,
  `_swap`, `_is_unique`, `_make_unique`). Mutating entry points now take
  `*mut *mut HewVec` (the address of the owned handle). To shorten a
  vector, pop elements with `hew_vec_pop_owned`, slice with
  `hew_vec_slice_range_owned` or clear with `hew_vec_clear`.

- **Rust crates using Hew's libraries:** `hew_types::RuntimeCallFamily`
  keeps only `VecNew` of its vector variants, and `hew_types::VecGetElem`
  and `VecSliceElem` are gone.

- Collection headers, the `HashSet` representation, the storage visitor and
  the collection mutator signatures changed. A mutator takes the address of
  the owned handle and may replace it: use the updated handle after a
  successful call. Rebuild native packages and embedders, and regenerate
  sandbox bytecode with the matching compiler.

- Standard library error enum layouts, the codec tables and wire enum
  representation changed for open enums. Rebuild native packages and
  embedders with the matching compiler and runtime. `hew wire check`
  accepts added variants on open baselines only.
- The fixed-extent supervisor pool ABI is replaced by children-set
  declaration descriptors and start operations. Rebuild native and sandbox
  artefacts.
- Service acquisition and request codec registration take a
  length-delimited structural contract, and peers advertise structural
  service contracts in the authenticated handshake; the old offer field is
  reserved. Rebuild native actors and upgrade all nodes together. Rust
  embedders use the checked handler's `wire_declaration` and
  `hew_codec::contract::Contract` in place of `Operation::identity`.
  Emitted `contract.json` packages are version 2: operation signatures and
  shared schemas replace digest strings.
- A service acquired by a peer may have at most 256 operations and a
  65,408-byte compact descriptor; larger published interfaces are refused
  at the peer call with `E_WIRE_SERVICE_CONTRACT`. Local-only actors have no
  such limit. Open wire enums hold an unknown value as its tag and payload,
  so native layouts of open wire enums changed; rebuild services and clients
  together.

- **Rust callers of `hew-runtime`:** `hew_runtime::observe::HotCounterSnapshot`
  gains ten public fields (`collection_retains_total`,
  `collection_detaches_total`, `string_copied_bytes_total`,
  `string_retains_total`,
  `dyn_copied_bytes_total`, `dyn_detaches_total`, `dyn_retains_total`,
  `collection_copied_elements_total`, `collection_copied_bytes_total` and
  `collection_traversed_slots_total`). Struct literals and exhaustive
  destructuring must handle all ten fields.
- `hew_actor_submit_native*` signatures changed; rebuild native clients and
  regenerate sandbox packages. The outer distributed wire protocol moves
  from version 14 to version 15: tag 2 becomes declared submission, tag 3
  stays rejection and tag 4 is retired. Older peers are refused during the
  handshake, so upgrade communicating nodes together.
- Shared trait objects carry a count beside the payload, and dynamic calls
  carry the receiver's access mode. Rebuild code that uses them against the
  matching runtime and sandbox VM.
- Generated code calls the new `hew_actor_stream_request`,
  `hew_actor_stream_result` and `hew_actor_stream_poll_release` exports.
  Rebuild native programs and embedders against the matching runtime.
- The hot observe tier reserves four additional built-in collection counters:
  `collection.retains_total`, `collection.copied_elements_total`,
  `collection.copied_bytes_total` and `collection.traversed_slots_total`.
  User metrics whose rendered Prometheus names collide with them are now
  rejected at compile time and at runtime registration.
- The C export `hew_checked_task_race` and the sandbox opcode `task.race`
  are removed. Rebuild callers and sandbox packages.
- The `failure-diagnostic` wire payload moves from version 1 to version 2
  to carry the delivery stage, alongside the outer wire-protocol bump from
  version 14 to version 15. Upgrade communicating peers together, rebuild
  native and WASI programs and regenerate sandbox bytecode.
- The fifth parameter of `hew_stream_read_start_native` is the inner bytes
  layout witness (`*const HewValueLayout`, null for other item types).
  Nonblocking reads use the new `hew_stream_try_read_native` export. Native
  TCP uses `hew_tcp_read_stream` for a borrowed read view and
  `hew_checked_task_select_add_connection` to watch a direct receive. Rebuild
  native programs and embedders against the matching runtime.
- Native clients of `hew_actor_construct_native` pass the new waiter
  bound. Regenerate sandbox packages.
- Native embedders must rebuild for the publication, lease release, cluster
  filter-event and cancellable lookup ABI replacing
  `hew_node_name_{register,unregister,whereis}`,
  `hew_node_api_lookup_location_string` and `hew_node_api_unregister`.
  Wire version 15 gains control kinds `CTRL_LOOKUP_REQUEST` (17),
  `CTRL_LOOKUP_RESULT` (18) and `CTRL_LOOKUP_RELEASE` (19), gated by feature
  flag `HEW_FEATURE_LOOKUP` (`1 << 9`); upgrade distributed peers together to
  negotiate remote lookups.
- Wire version 15 envelopes now also carry ordered metadata entries at key 9
  and the sender's trace context at key 10. A receiver refuses a known key
  with an incompatible schema or malformed value before delivery. Upgrade
  peers together. Rebuild native and WASI callers for the changed sender,
  message, invocation, stream and timer interfaces. Regenerate sandbox
  packages to carry lexical snapshots.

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
