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
- When the time limit of a reader's own scope ended a generator, a later read
  outside that scope reported the limit again. It now finds no item.
- In the browser VM, a generator that waited ran on without a reader, a
  `try_recv` never returned an item that was ready at once, and dropping a
  generator could report a fault of its body that no read had reached.
