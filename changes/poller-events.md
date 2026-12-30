### Changed

- Waiting for I/O and timers no longer clears a buffer first. A small HTTP
  service runs 3 to 6% fewer instructions per request.
