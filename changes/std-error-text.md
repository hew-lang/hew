### Changed (breaking)

- **Errors in `std` print their variant's name first.** `f"{error}"` reads
  `InvalidCapacity: -1 (must be >= 0)` or `Connect: …` for every error enum, so
  a log line carries the name a `match` uses. `cli.ParseError` keeps its
  wording for a program's users.

### Fixed

- A type that cannot be a `HashMap` key or `HashSet` element is reported once,
  where it is first written, instead of at every use.
