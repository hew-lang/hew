### Fixed

- After Ctrl-C, SIGTERM or `shutdown()`, a program could hang when a resource
  or a `defer` in `main` sent a message to an actor as `main` ended. The
  message now arrives and the program ends.
