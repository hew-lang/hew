### Fixed

- A long loop in a resource's `close` no longer ends the handler it cleans up
  for. After `terminate`, a handler whose result was ready answered `Dead`
  instead of replying if such a `close` ran on its way out. The handler's own
  waits and loops still observe the termination.
