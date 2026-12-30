### Behaviour changes

#### Runtime

**A stop ends `main` at its next new work.** After a termination signal or
`shutdown()`, a call from `main` to an actor used to return
`ActorError.NodeNotRunning` or `SendError.LocalShutdown`, and a new process or
connection returned an error. `main` now ends there instead, with its deferred
actions and closes, and code that matched on those errors no longer runs. Move
what must happen at the end into a `defer` or a stop hook, or call
`os.wait_for_shutdown()` first: a `main` that has called it, accepted
connections, opened `os.shutdown_signal()` or called `shutdown()` itself keeps
making calls until it returns.
