### Changed (breaking)

- After Ctrl-C, SIGTERM or `shutdown()`, a `main` that is still calling its
  actors ends quietly at its next call, after its `defer`s and closes. It used
  to get `NodeNotRunning`, so a loop with `.expect(...)` reported a failure and
  cut the work other actors still had.
- A `main` that has called `os.wait_for_shutdown()`, accepted connections,
  opened `os.shutdown_signal()` or called `shutdown()` can keep calling its
  actors, and start processes and connections, until it returns. It can now
  save something at the end.
