### Added

- `client.post` and `client.request` take a stream of `bytes` as the body and
  send it as they read it, so an upload can be of any length: a file from
  `stream.open`, a pipe, a generator, or another response's `body_stream()`. A
  stream that fails gives the request up with `HttpError.BodyFailed`.
