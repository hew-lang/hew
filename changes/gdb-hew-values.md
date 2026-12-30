### Added

- In gdb, `hew-break NAME` breaks on a Hew function, method or handler and on
  every form of a generic one.
- In gdb, `hew-actor ID` shows the stack of an actor that waits, and
  `hew-actor ID COMMAND` runs a gdb command there.

### Changed

- gdb shows enums, `Option`, `Result`, `HashMap`, `HashSet`, durations,
  characters and actor handles as Hew values. `bt` leaves the runtime's frames
  out of a stack that has Hew frames; `bt -no-filters` shows them all.
- A failure under `hew debug` with gdb selects the Hew line that failed.

### Fixed

- `hew-actors` and `hew-break-receive` work in gdb. `hew-actors` lists each
  actor with its state, handler, wait and mailbox.
- In an optimized build with `-g`, a debugger can break on an actor's handler
  by name or line, and its stack traces name the handler.
