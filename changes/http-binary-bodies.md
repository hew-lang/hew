### Added

- The HTTP client and server send and receive `bytes`. `client.request`,
  `client.post` and `request.respond` take text or `bytes`, and `body_bytes()`
  on a response or a request reads a body that is not text.

### Changed (breaking)

- `client.get`, `client.post` and `client.request` return a response whose body
  is not UTF-8. `response.body()` reports `InvalidUtf8` instead of the request.
