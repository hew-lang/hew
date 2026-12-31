### Fixed

- A task no longer gives way to another while a C function that called back
  into Hew is still running, whatever the C function was built with. If its
  code had no unwind tables, as in a Rust library with `panic = "abort"` on
  macOS, another task could run in the middle of the C function.
