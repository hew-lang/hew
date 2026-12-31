### Changed

- `std.cache.Cache` keeps its keys in one map instead of two. Reading and
  updating a cache takes about a third fewer instructions, and a large cache
  about a third less memory. Removing the last entry gives that memory back.
- Turning an integer into text, `f"{n}"` included, is faster.

### Fixed

- A cache was unusable after a fault while it stored an entry, such as a
  refused allocation in an actor with `#[max_heap]`. It keeps working now.
