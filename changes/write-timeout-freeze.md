### Fixed

- A socket write that timed out while the socket became ready again could
  freeze all of the program's network I/O.
