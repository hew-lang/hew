### Fixed

- `terminate` of a child that waits for the shutdown brings the child back also
  when `main` returns right after it. In rare runs the program ended first.
- A restart under way when `main` returns brings back every child it takes
  also while it waits out the delay after a failed `init` of a `#[background]`
  one. The program could end without the others.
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
