### Fixed

- A program that is stopping now refuses new network clients at once, over TCP,
  WebSocket and QUIC as it already did over HTTP. Before, a client could still
  connect while the program finished its work, and then waited for an answer
  until the program exited.
