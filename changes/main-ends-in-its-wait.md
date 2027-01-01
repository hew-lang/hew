### Fixed

- A Ctrl-C or SIGTERM that arrives just before `main` starts to wait ends
  `main` there. When the stop finished what `main` was about to wait for, such
  as a call to an actor whose listener loop it ended, `main` could take the
  result and run on.
