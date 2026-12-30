### Behaviour changes

#### Runtime

**Ctrl-C and SIGTERM end `main`.** A first termination signal used to leave
`main` running until it returned: a `sleep` or a loop ran on, and a call to an
actor returned `ActorError.NodeNotRunning` or `SendError.LocalShutdown`. The
signal now ends `main` where it waits, or at its next loop check. Its deferred
actions run, its resources close, and turns that actors had accepted finish.
Code after that point in `main` no longer runs. Move what must happen at the
end into a `defer` or a stop hook, or call `os.wait_for_shutdown()`: a `main`
that has called it, waited for a connection, opened `os.shutdown_signal()` or
called `shutdown()` itself is not ended, and its calls to actors keep working
until it returns.

**After `shutdown()` in a handler, `main` ends at its next new work.** A call
from `main` to an actor, or a new process or connection, used to return an
error there. `main` now ends instead, with its deferred actions and closes, so
code that matched on those errors no longer runs. The same calls as above keep
such a `main` running.
