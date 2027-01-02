### Changed

- Actor calls that pass plain values such as strings, options, lists, maps, and
  records between actors without `#[max_heap]` run faster: a key-value store
  uses about 12% fewer instructions and a message pipeline about 15% fewer.
