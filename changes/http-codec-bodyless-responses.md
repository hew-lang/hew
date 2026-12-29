### Changed (breaking)

- `codec.build_response`, `codec.response_text` and `codec.response_json`
  refuse a non-empty body on 1xx, 204, 205 and 304 responses with
  `BuildError.InvalidField`, omit `Content-Length` on 1xx, 204 and 304 (205
  keeps `Content-Length: 0`), and omit `Content-Type` when `content_type` is
  empty, in line with RFC 9110.
