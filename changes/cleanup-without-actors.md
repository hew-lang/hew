### Changed (breaking)

- Ctrl-C and SIGTERM run the `defer`s and closes of a program that uses no
  actors or tasks. Such a program used to end at once and skip them. A second
  Ctrl-C still ends it at once.
