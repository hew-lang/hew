### Changed

- Reading the next item from a generator, such as a line from `lines()`, no
  longer sets up a wait when the item is ready. A program that reads a text
  file line by line takes about 10% fewer instructions.
