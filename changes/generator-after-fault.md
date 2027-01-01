### Fixed

- Reading a generator again after handling its fault returned garbage or
  crashed the program. It now reports the same fault each time.
- After a `try_recv` on a generator that was waiting for an actor's answer, an
  actor could stop with a wait cycle that did not exist, and a real wait cycle
  could hang the program instead of being reported.
- Moving a generator to an actor after it had awaited a task could crash or hang
  the program.
- An actor with `#[max_heap]` that took a string or `bytes` item from a generator
  with `try_recv` ended the program.
- A read that a time limit or cancellation ended just after the generator had
  published its item crashed the program at the next read.
- Dropping a generator that waited in a `scope within` whose time had run out
  waited until the rest of its body had finished. It now cancels the body.
- When the time limit of a reader's own scope ended a generator, a later read
  outside that scope reported the limit again. It now finds no item.
