### Fixed

- When a program ends by itself, its `#[background]` actors end before the
  shutdown is announced. One that waited for it, in `os.wait_for_shutdown()`, on
  `os.shutdown_signal()` or in `accept()`, could run on, call `exit` and keep the
  `#[on(stop)]` hooks of other actors from running. An open server or connection
  no longer announces the shutdown early either. Where ordinary code waits for
  the shutdown, `#[background]` actors still see it, as with any shutdown.
