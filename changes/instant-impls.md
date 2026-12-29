### Added

- `instant` is its own type all the way through the compiler, so a trait can be
  implemented for it, for types that hold one such as `Vec<instant>`, and for
  `i64` beside it. `instant` also implements `Display`, so `now.fmt()` works.
