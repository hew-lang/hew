### Behaviour changes

#### Actors and concurrency

**`terminate` cuts a supervisor that is already stopping.** After `stop(app)`,
`terminate(app)` ends the stop hooks that still run. It used to have no effect.
Leave out the `terminate` where the hooks must finish.

**`terminate` ends a `transient` child that waits out its restart delay.** The
child stays gone, and the crash that began the delay counts toward the exit
status. The child used to come back. Declare it `permanent` if it must return.

**A restart delay in a nested supervisor no longer holds the root's `stop`.**
The stop used to wait until the delay had passed and the child had restarted.
Now it cancels the restart, and the crash counts toward the exit status. To let
the restart finish first, wait for it before the stop:

```hew
restarted(app.inner.worker);
stop(app);
```

**A panic in a replacement's `init` after `stop(child)` counts as a crash.** The
program can exit with status 1 where it used to exit with 0. Handle the failure
inside `init`, or make the replacement's `init` unable to fail.

**A `transient` child waits out its `backoff` after `terminate`.** It used to
restart at once. Leave out `backoff:` on a child that must return at once.

**A `transient` nested supervisor restarts after `terminate`.** It follows the
rule every other `transient` child follows. It used to stay gone. Use `stop` to
end it for good.
