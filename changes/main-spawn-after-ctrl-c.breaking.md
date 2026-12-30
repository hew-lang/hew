### Behaviour changes

#### Runtime

**After `shutdown()` in a handler, `main` also ends at its first call to a new
actor.** `main` could still start an actor and make one call to it. That call
now ends `main`, as a call to any other actor does. A `main` that has called
`os.wait_for_shutdown()`, waited for a connection, opened `os.shutdown_signal()`
or called `shutdown()` itself still makes every call it needs.
