### Behaviour changes

- `codec.build_response`, `codec.response_text` and `codec.response_json`
  return `BuildError.InvalidField` when given a non-empty body for a 1xx, 204,
  205 or 304 status, omit `Content-Length` for 1xx, 204 and 304 (205 keeps
  `Content-Length: 0`), and omit `Content-Type` when `content_type` is empty
  (RFC 9110 sections 6.4.1, 8.6 and 15). Pass an empty body for those statuses,
  and pass a non-empty `content_type` if callers expect a `Content-Type` header.
