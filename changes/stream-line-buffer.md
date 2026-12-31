### Changed

- `Stream<bytes>.lines()` and the line readers built on it find line ends
  faster and no longer slice the unread bytes for every line. A program that
  reads a CSV file line by line runs about 7% fewer instructions.
