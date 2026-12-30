### Changed

- Reads, writes and waits on sockets, files and pipes use cheaper locks. A
  small HTTP service runs up to 3% fewer instructions per request.
