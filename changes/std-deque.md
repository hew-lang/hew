### Added

- `std.deque.Deque<T>` holds any type, compares with `==`, iterates from front
  to back and converts to and from a `Vec<T>`.

### Changed (breaking)

- `Deque` is a value, as `Vec` is, instead of a handle to a native queue of
  `i64`. Popping an empty one returns `None` instead of trapping.
