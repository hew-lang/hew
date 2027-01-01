### Fixed

- `hew test`, `hew run --deterministic` and `hew generate` no longer use all of
  the memory on a generic function that calls itself with its arguments in
  other orders, or on callbacks that a chain of functions wraps more than once.
