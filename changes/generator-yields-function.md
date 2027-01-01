### Fixed

- A generator can yield a function or a closure through a written function
  type, as in `gen fn steps() -> fn(i64) -> i64 { yield plus_one; }`. It used
  to end in an internal compiler error.
