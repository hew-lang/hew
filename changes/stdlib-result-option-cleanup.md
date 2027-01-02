### Changed (breaking)

- `std.encoding.xml`, `std.encoding.csv` and `std.encoding.protobuf` now report
  absence with `Option` and node kind with `bool` instead of empty-string,
  `-1` or null-handle sentinels. See `BREAKING.md` for migration examples.

### Fixed

- `hew tool batch` isolates the worker's protocol pipes on Windows as well as
  Unix so stray stdout writes from the process or its children cannot corrupt
  JSON-lines replies.
