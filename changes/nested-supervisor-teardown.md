### Fixed

- A program with a nested supervisor that its parent stops during a group
  restart no longer ends, rarely, with "program cannot finish".
- A nested supervisor stopped by its parent no longer reads one of its own
  actors after another thread has freed it.
