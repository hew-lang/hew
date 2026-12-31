### Added

- `hash.hmac` also computes HMAC-SHA-384 and HMAC-SHA-512.
- `binary.read` and `binary.put` carry any fixed-width number type, `u8` and
  `f64` included, and its type sets the width.
- `log.field` takes any value that implements `Display`.

### Changed

- `std.log` writes `Info` and more severe messages without being configured.
  Before, it wrote nothing until `log.setup()` or `log.set_level` was called.

### Changed (breaking)

- Several standard library modules had a function for each variant of one task.
  Each now has one function, and the variant is an argument that a program can
  also choose at run time. This changes `std.crypto.hash`, `std.crypto.jwt`,
  `std.crypto.password`, `std.encoding.base64`, `std.encoding.binary`,
  `std.encoding.compress`, `std.encoding.csv`, `std.encoding.hex`,
  `std.encoding.markdown`, `std.fmt`, `std.log` and `std.net.mime`.
- `markdown.to_html` removes raw HTML and unsafe links unless it is told that
  the source is `.Trusted`.
