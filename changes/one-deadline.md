### Fixed

- A `scope within` whose time runs out reports its deadline once. With tasks
  still running, it sometimes reported
  `Deadline; secondary failure: Deadline`, depending on which finished first.
