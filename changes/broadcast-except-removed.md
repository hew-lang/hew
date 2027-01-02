### Changed (breaking)

- **`std.net.broadcast_except` and `hew_tcp_broadcast_except` removed.**
  Removed the process-global TCP broadcast helper that wrote synchronously to
  every open TCP socket across actors.
