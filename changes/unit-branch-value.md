### Fixed

- A generic function whose type parameter is `()` now compiles when it uses
  the result of an `if`, `match` or block, or returns a variable.
- Reading a field of type `()` from a temporary, as in `(log(), 2).0`, no longer
  makes the compiler use memory without end.
