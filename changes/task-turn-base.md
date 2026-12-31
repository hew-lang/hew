### Changed

- A task no longer unwinds its whole stack each time a worker takes it up. A
  small HTTP service that answers each request in a task needs about a fifth
  fewer instructions.
