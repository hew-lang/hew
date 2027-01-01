### Fixed

- A generator that yields inside a `scope` of its own, or that forks, follows
  the cancellation of whoever reads it, as any other generator does. In 0.15.0
  it stayed tied to its first reader, so the next read after that reader failed
  or ran out of time reported the failure too.
