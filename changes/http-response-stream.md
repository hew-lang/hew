### Added

- `response.body_stream()` reads an HTTP response of any length as it arrives,
  as a `Stream<Result<bytes, fs.IoError>>`. In a page too. A body that it has
  taken is `HttpError.BodyTaken` to later reads.

### Changed (breaking)

- `client.get`, `client.post` and `client.request` return once the response's
  headers arrive, and `body()` and `body_bytes()` wait for the body. A body that
  is slow, breaks off or is over 10 MiB fails that read instead of the request.
