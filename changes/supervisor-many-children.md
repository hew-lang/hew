### Fixed

- A supervisor with thousands of children restarts them faster. The time for a
  group restart, or for a crash or stop of many children at once, grew with the
  square of their number, and now it grows with the number.
