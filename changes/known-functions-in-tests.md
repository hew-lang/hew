### Changed

- A deterministic test or generator can call a function it took from a list, a
  map, a generator or an actor's state. The call is refused only when a
  function that the program makes does I/O that the test can't schedule.
