### Fixed

- An actor with `#[max_heap]` that moves a stream it reads, as `lines()` does,
  no longer aborts when another worker sends into that stream at the same
  moment.
