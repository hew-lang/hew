### Changed

- `std.cache.Cache` keeps its keys in one map instead of two. A program that
  mostly reads and updates a cache takes about 40% fewer instructions.
- Turning an integer into text, `f"{n}"` included, is faster. A key-value
  store that builds its keys from numbers takes about 6% fewer instructions.
