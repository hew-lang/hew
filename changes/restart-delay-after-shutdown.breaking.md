### Behaviour changes

#### Actors and concurrency

**A restart delay doesn't hold a program open after a shutdown request.** Once
`shutdown()` is called, or SIGTERM or Ctrl-C arrives, a child that waits out its
`backoff` comes back only if other work is still going on when the delay ends.
Otherwise the program stops without it, and the child's crash makes the run exit
1. The program used to wait for the delay and the restart.

```hew
let _ = app.worker.fail();  // `worker` has `backoff: restart.exponential(initial: 30s)`
shutdown();                 // ends now with exit status 1, not after 30 seconds
```

To let the child recover first, wait for it with `restarted(app.worker)` before
the `shutdown`, or in an actor's handler. A program that returns from `main`
without a shutdown request still waits for the delay, until only turns in
`os.wait_for_shutdown()` are left and the shutdown comes for them. An actor that
waits for the whole supervisor, with `stopped(app)`, or for another child doesn't
keep a delay running.
