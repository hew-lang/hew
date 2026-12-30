### Changed

- Reading an element of a `Vec` of plain records, tuples or enums no longer
  calls the runtime, and writing or appending one is cheaper, as was already
  so for numbers. The ray tracer example runs 30% fewer instructions.
