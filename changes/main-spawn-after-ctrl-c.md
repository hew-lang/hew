### Changed (breaking)

- After Ctrl-C, SIGTERM or `shutdown()`, a `main` that starts an actor and
  calls it now ends at that call, as at any other. The first call to a new
  actor used to be let through, so a loop that started an actor for each round
  never ended.
