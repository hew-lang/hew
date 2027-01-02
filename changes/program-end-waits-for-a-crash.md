### Fixed

- `terminate` of a child that waits for the shutdown brings the child back also
  when `main` returns right after it. In rare runs the program ended first.
- A stop hook that waits for the shutdown, with `os.wait_for_shutdown()` or by
  reading `os.shutdown_signal()`, finishes when the program ends without a
  request. It waited forever.
- A `stop` of a supervisor that `main` requested before it returned finishes
  before the program ends its `#[background]` actors, also when it waits for the
  crash hook of one. That hook was cut short.
