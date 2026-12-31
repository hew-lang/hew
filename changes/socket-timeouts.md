### Fixed

- A socket's read or write timeout limits only the time spent waiting for the
  peer. On a busy machine, a write could report `SendError.WriteTimedOut`
  before it was tried, a read or write could time out although its socket had
  become ready in time, and closing a sink with nothing left to send could end
  the program with `TCP I/O timeout`.
