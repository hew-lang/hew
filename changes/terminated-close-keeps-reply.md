### Fixed

- A long loop in a resource's `close` no longer ends the handler it cleans up
  for. After `terminate`, a handler whose result was ready answered `Dead`
  instead of replying if such a `close` ran on its way out. The handler's own
  waits and loops still observe the termination.
- A generator now belongs to whoever reads it. One first read inside a
  `scope within` failed with a deadline fault at every read after that scope's
  time had run out, also outside the scope. `terminate` also couldn't end an
  actor whose turn computed in a generator that an earlier turn had started, or
  in one behind a stream's `try_recv`.
- `terminate` now ends a stop hook that goes on to wait after the request. The
  hook waited to its end before.
