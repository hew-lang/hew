### Fixed

- Sending a generator to another actor no longer waits for its forked tasks to
  end when they wait in a function they call, as in `fork load(id)` where
  `load` sleeps or asks an actor. If the task asked the actor that sent the
  generator, both waited forever.
