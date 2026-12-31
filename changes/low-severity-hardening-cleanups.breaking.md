### Behaviour changes

#### Standard library API

**`std.encoding.base64.decode` rejects non-zero trailing padding bits.** Per
RFC 4648 §3.5, unused bits in the final Base64 quantum must be zero. Non-canonical
inputs such as `"QR=="`, `"QUJ="`, or unpadded `"QR"` now return
`Err(DecodeError.InvalidPadding(index))` instead of decoding successfully.
Re-encode inputs with a compliant Base64 encoder if callers depended on
lenient decoding.

**`std.text.semver.matches` returns `false` for empty or blank requirement
lists.** Requirement strings containing no comparators (such as `""`, `"   "`,
or `",,,"`) previously matched every version vacuously and now return `false`.
Pass an explicit comparator such as `">=0.0.0"` when matching all release
versions.
