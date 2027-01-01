### Fixed

- A long loop in a resource's `close` no longer ends the handler it cleans up
  for. After `terminate`, a handler whose result was ready answered `Dead`
  instead of replying if such a `close` ran on its way out. The handler's own
  waits and loops still observe the termination.
- `terminate` ends an actor whose turn computes in a generator behind a
  stream's `try_recv`. It couldn't before.
- `terminate` now ends a stop hook that goes on to wait after the request. The
  hook waited to its end before.
