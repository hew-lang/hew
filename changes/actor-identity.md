### Fixed

- `link`, `monitor` and `unlink` act for the actor whose code calls them in
  `init`, in an `#[on(start)]` hook and in a task the actor forks. They acted
  for the actor that spawned it, so that actor received the notice or the
  crash, and answered `LinkError.NoContext` when `main` did the spawning or a
  task made the call.
- An actor with `#[max_heap]` can take strings, lists, maps and other owned
  values as `init` arguments. They were left in the memory account of the actor
  that spawned it, so the program aborted or stopped responding when `init` or
  a later handler changed or dropped them. An actor that can't hold the
  arguments is now refused with `HeapExceeded` before `init` runs.
- An item from a byte stream that a package's C code makes counts against the
  `#[max_heap]` limit of the actor that reads it. It didn't, and the program
  ended when the actor released the item.
- A cluster subscription can move to or from an actor with `#[max_heap]`, as a
  field or as an argument for `init`. The program ended without a message, or
  the new actor was refused with `HeapExceeded`. Its queue is foreign state,
  which the limit doesn't count.
- A generator passed to `init` keeps working after the actor that spawned the
  new one has ended. The `Rc` values of its running task were released with
  that actor.
- A fault of the runtime on a worker thread ends the program with a message
  instead of leaving it waiting.
- A supervisor's arguments, and the keys of its members, no longer count
  against the `#[max_heap]` limit of the actor that started it. Starting
  several supervisors could end that actor with `HeapExceeded`, or stop the
  program when a child changed an argument.
- Decoding into an actor with `#[max_heap]` keeps its memory account right when
  an element is left out of the result, and so does an `Rc` cycle made by the
  initializer of a field, an error that a one-way message leaves to its actor,
  and the partial text of a list or map whose element panics in its `Display`.
- An actor with `#[max_heap]` can call methods that consume a trait object, also
  in a `select` arm, as in `s from value.finish() => s`. The object's box stayed
  in its account, and the program could end in a later allocation.
- A generator that `init` makes and reads keeps its `Rc` values when the actor
  that spawned the new one ends. They were released with that actor, so a
  resource among them closed early and the next read failed.
- An actor with `#[max_heap]` can cancel a file read or another host call with a
  deadline, and can start a node. The program could end in a later allocation,
  because what it lent stayed in its account.
- An actor with `#[max_heap]` can read the headers of an HTTP request or
  response. The call failed with `HeapExceeded`.
