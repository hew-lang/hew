### Fixed

- `isize`, `usize` and `()` can be `HashMap` keys and `HashSet` elements. They
  were refused by name, and passing them to a generic function with a `Hash`
  bound ended in an internal compiler error.
