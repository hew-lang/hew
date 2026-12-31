### Changed (breaking)

- **`std.encoding.base64.decode` rejects non-zero trailing padding bits.**
  Inputs whose final Base64 quantum carries non-zero unused padding bits
  (RFC 4648 §3.5) now return `DecodeError.InvalidPadding(index)` instead of
  silently discarding those bits.
- **`std.text.semver.matches` returns `false` for empty or blank requirements.**
  Requirement strings with no comparators (such as `""`, `"   "`, or `",,,"`)
  no longer match every version vacuously.

### Fixed

- **`std.encoding.csv` avoids quadratic field concatenation.** `parse_impl`
  slices fields directly between quotes and delimiters and joins escaped-quote
  spans once with `Vec.join("")` instead of appending character by character.
- **macOS `RLIMIT_STACK` clamping for Wasmtime.** `hew-cli` clamps requested
  stack limits below Darwin `MAXSSIZ` (`64 MiB - page_size`) so `setrlimit`
  avoids `EINVAL` when `rlim_max` is `RLIM_INFINITY`.
- **`hew-observe` unix-socket HTTP parsing.** Matches `Content-Length` and
  `Transfer-Encoding` case-insensitively and decodes `Transfer-Encoding:
chunked` bodies within the response byte budget, preserving earlier
  `chunked` declarations across multiple `Transfer-Encoding` header lines.
- **Runtime regex FFI consistency and table guard.** `hew_regex_find_all`
  returns a non-null empty `HewVec` for a null handle (matching
  `hew_regex_capture_*` and the sandbox VM), and `hew_regex_compile` enforces
  `search_tables_fit`.
