### Added

- A TLS, WebSocket, HTTP or QUIC client can refuse servers that have no
  post-quantum key exchange: set `key_exchange` to `.PostQuantum` in
  `tls.TlsOptions`, or pass it to `client.get`, `client.post`, `client.request`
  or `quic.new_client`. See
  [Network security](../docs/network-security.md).

### Changed (breaking)

- `tls.TlsOptions` has a `key_exchange` field, and the C function
  `hew_async_http_send` takes one more argument. See
  [BREAKING.md](../BREAKING.md).
