### Fixed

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
