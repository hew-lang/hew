### Changed

- `std.cache.Cache` lookups and updates take far fewer instructions by keeping eviction order in an indexed list with one map.
- Formatting and interpolating integers into strings is faster without general-purpose decimal formatting.
