### Changed (breaking)

- After a `shutdown()` in a handler, a `main` that starts an actor and calls it
  ends at that call, as at any other. The first call to a new actor used to be
  let through, so a loop that started an actor for each round never ended.
