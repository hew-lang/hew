### Fixed

- A program with a `#[background]` actor waits for a child that crashes as
  `main` returns. It could end before the supervisor decided to restart the
  child, and then exited 1. A program could also end, or stop with "program
  cannot finish", just as a restart delay ran out.
- A program with a `#[background]` actor waits for the replacement of a child
  that `stop` or `terminate` ended. It ended while the replacement's `init`
  still waited.
- `terminate` of a child that waits for the shutdown brings the child back also
  when `main` returns right after it. In rare runs the program ended first.
- A restart under way when `main` returns brings back every child it takes, also
  while it waits for the stop hook or the `init` of a `#[background]` one, or
  for the delay after that `init` failed. The program could end without the
  others, or without a nested supervisor that came back after a delay.
- On WASI, a group restart that takes only `#[background]` children no longer
  keeps a program open. Other targets already ended.
- A child that fails just after a shutdown request or a Ctrl-C is restarted as
  usual. Until the runtime had refused new work, its replacement could still be
  cancelled.
- A stop hook that waits for the shutdown, with `os.wait_for_shutdown()` or by
  reading `os.shutdown_signal()`, finishes when the program ends without a
  request. It waited forever.
- A `stop` of a supervisor that `main` requested before it returned finishes
  before the program ends its `#[background]` actors, also when it waits for the
  crash hook of one. That hook was cut short.
