### Added

- `std.encoding.value` reads and writes JSON, YAML and TOML documents of any
  shape with one `Value` type. The format is an argument, so a program can pick
  it while it runs: `value.parse(text, .Yaml)`, then `doc.stringify(.Json)`.
- `set`, `push` and `value.from` take a `bool`, `i64`, `u64`, `f64` or `string`
  directly: `doc.set("port", 8080)`. Implement `ToValue` and `FromValue` to
  store and read your own types.

### Changed (breaking)

- `std.encoding.json`, `yaml` and `toml` hold only the typed `encode` and
  `decode`. Their `Value`, `parse` and constructors are in `std.encoding.value`.

### Fixed

- A closure or function that must not wait can call a static trait method
  through a bound, such as `T.make()`, when the type it is used with has a
  method that doesn't wait.
