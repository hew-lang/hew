### Changed (breaking)

- The first Ctrl-C or SIGTERM ends a `main` that sleeps, computes in a loop,
  waits for its actors or keeps calling them. Its `defer`s and closes run, and
  its actors finish the messages they accepted. It used to run on until it
  returned, or to report a failed call and cut the work other actors had.
