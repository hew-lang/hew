### Fixed

- The trace events and stderr lines of a supervisor tree appear in the order the
  decisions were made. When two children crashed at the same moment, a
  supervisor's restart could follow its own give-up, or a give-up could follow
  the one that it caused. A program that calls `exit` also writes the reports
  that were still due, and a supervisor that gives up no longer waits for a slow
  reader of stderr before it ends its children.
