### Changed

- `HashMap` lookups, updates and teardown do substantially less work for maps with built-in keys such as strings and integers, speeding up map-heavy programs without changing iteration order, copy-on-write isolation or memory-limit accounting.
