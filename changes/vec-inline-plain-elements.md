### Changed

- Reading, writing and appending elements of a `Vec` whose element type is plain
  data — such as a record, tuple or enum built from numbers, booleans or other
  plain types — now copies the element directly instead of calling into the
  runtime on every access. Records with strings, collections, a custom `Clone`
  or a `close` method keep using the existing path. The ray-tracer example runs
  about 30% fewer instructions.
