### Changed

- Parking and resuming an actor or task turn now swaps a single consolidated
  thread-local struct and moves rare error and cleanup slots as one pointer,
  cutting per-park overhead on busy actor workloads.
