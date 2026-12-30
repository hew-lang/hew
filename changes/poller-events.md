### Changed

- Waiting for I/O and timers no longer clears a buffer first. Requests to a
  small HTTP service that wait for a socket or a timer run 2 to 6% fewer
  instructions.
