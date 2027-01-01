### Behaviour changes

#### Actors and concurrency

**A `stop` waits only for the crashes it met.** A child that crashes after the
`stop` of its supervisor is not started again, and its crash makes the run exit
1, unless a restart still under way takes the child along. The stop used
to wait for the later restart too, so children that kept crashing could hold it
until the restart budget was spent.

```hew
let _ = app.first.fail();   // `first` is being restarted
stop(app);                  // waits until `first` is back
let _ = app.second.fail();  // `second` stays down, and the run exits 1
stopped(app);
```

A `permanent` child that is itself asked to stop during that wait stays down
too, with no effect on the exit status.

To let a child recover first, wait for it with `restarted(app.second)` before
the `stop`.
