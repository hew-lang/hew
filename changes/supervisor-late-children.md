### Fixed

- A panic in the `init` or `#[on(start)]` of a restarted child is reported, and
  counts for the exit status, when a stop had overtaken the restart. It used to
  be lost.
