### Fixed

- A `stop` during the rebuild of a supervisor that gave up without a crash runs
  the stop hooks of the new children whose `init` has finished. They used to end
  without them. A child whose `init` is still running is cancelled, as before.
- `terminate`, and a `stop:` bound on a supervisor above, cut the stop hook of a
  dynamic child that its stopping supervisor refused. The stop used to wait for
  the whole hook, however long. A dynamic child that `terminate` itself refused
  could also start its stop hook; it no longer does.
- A panic in the `init` or `#[on(start)]` of a restarted child is reported, and
  counts for the exit status, when a stop had overtaken the restart. It used to
  be lost.
