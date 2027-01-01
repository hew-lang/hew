### Added

- `std.cli` commands can name their positional arguments with
  `cli.required("INPUT", help)` and `cli.optional("OUTPUT", help)`. The parser
  refuses a missing one by name, and help lists them under "Arguments".

### Changed (breaking)

- `cli.ValueKind` gains `Required` and `Optional`, so a `match` that lists every
  kind needs arms for them.
