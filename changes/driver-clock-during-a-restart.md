### Fixed

- Under the deterministic driver, virtual time no longer passes the end of a
  `#[background]` child that the restart of an ordinary child or the stop of a
  supervisor waits for. A `sleep` could end before a shorter `backoff`, and a
  shutdown deadline could cut a restart that had seconds left.
