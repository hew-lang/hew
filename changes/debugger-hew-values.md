### Added

- In gdb and lldb, `hew-break NAME` breaks on a Hew function, method or handler
  and on every form of a generic one.
- In gdb and lldb, `hew-actor ID` shows the stack of an actor that waits, and
  `hew-actor ID COMMAND` runs a debugger command there.

### Changed

- gdb and lldb show enums, `Option`, `Result`, `HashMap`, `HashSet`, durations,
  characters and actor handles as Hew values. `hew-bt`, and `bt` in gdb, leave
  the runtime's frames out; `bt -no-filters` shows them all.
- A failure under `hew debug` selects the Hew line that failed.
- The launch configuration from `hew debug --print-config` loads the Hew helper,
  so an editor shows Hew values too.

### Fixed

- `hew-actors` and `hew-break-receive ACTOR` work. `hew-actors` lists each actor
  with its state, handler, wait and mailbox.
- In an optimized build with `-g`, a debugger can break on an actor's handler
  by name or line, and its stack traces name the handler.
