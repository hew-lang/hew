### Changed (breaking)

- The first Ctrl-C or SIGTERM ends a `main` that sleeps, computes in a loop,
  waits for its actors or keeps calling them. Its `defer`s and closes run, and
  its actors finish the messages they accepted. It used to run on until it
  returned, or to report a failed call and cut the work other actors had.
- A `main` that has called `os.wait_for_shutdown()`, waited for a connection,
  opened `os.shutdown_signal()` or called `shutdown()` still decides for itself
  when to end, and can now keep calling its actors, and start processes and
  connections, until it returns. It can save something at the end.
- After a `shutdown()` in a handler, any other `main` ends quietly at the next
  new work it starts, where that work used to fail with an error.

### Fixed

- A shutdown deadline no longer cuts a `defer` that runs for more than a
  second.
- After Ctrl-C, a `defer` or stop hook that takes longer than a second says
  what the program is waiting for.
- `hew run --watch` passes Ctrl-C and SIGTERM on, so the program's `defer`s and
  stop hooks run, and the watch then ends.
- An interrupted `hew test` removes its temporary directories.
