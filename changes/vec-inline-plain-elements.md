### Changed

- Reading, writing and appending elements of a `Vec` of plain records, tuples
  or enums no longer calls the runtime for each element, as was already so for
  numbers. The ray tracer example runs 30% fewer instructions.
