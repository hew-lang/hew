### Changed (breaking)

- One Ctrl-C ends a program that waits at `io.read_line()`, after its `defer`s,
  closes and stop hooks have run; it used to take two, and the second skipped
  that cleanup. SIGTERM does the same. Other work still finishes first, and a
  program that has called `os.wait_for_shutdown()` can still ask a question.
