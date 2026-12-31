### Fixed

- Reading a generator again after handling its fault returned garbage or
  crashed the program. It now reports the same fault each time.
- A `try_recv` on a generator that was waiting for an actor's answer could
  later stop an actor with a wait cycle that did not exist.
