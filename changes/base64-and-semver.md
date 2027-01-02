### Changed (breaking)

- **`std.encoding.base64.decode` rejects non-zero trailing padding bits.**
  Inputs whose final Base64 quantum carries non-zero unused padding bits
  (RFC 4648 §3.5) now return `DecodeError.InvalidPadding(index)` instead of
  silently discarding those bits.
- **`std.text.semver.matches` returns `false` for empty or blank requirements.**
  Requirement strings with no comparators (such as `""`, `"   "`, or `",,,"`)
  no longer match every version vacuously.
