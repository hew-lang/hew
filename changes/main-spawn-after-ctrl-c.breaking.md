### Behaviour changes

#### Runtime

**A stop also ends `main` at its first call to a new actor.** `main` could
start an actor after a termination signal or `shutdown()` and make one call to
it. That call now ends `main`, as a call to any other actor does. A `main` that
has called `os.wait_for_shutdown()`, accepted connections, opened
`os.shutdown_signal()` or called `shutdown()` itself still makes every call it
needs.
