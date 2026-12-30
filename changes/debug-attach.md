### Fixed

- `hew debug attach` explains when a program lacks debug information and
  shows how to rebuild it with `-g`. It still attaches and sets the fault
  breakpoint when the debugger can resolve it.
