### Fixed

- After Ctrl-C, a program with unrecovered actor crashes reports
  `hew: 1 unrecovered actor crash`. It said `exiting 1` before, although the
  signal ends it and a shell shows status 130.
