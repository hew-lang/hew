### Added

- `quic.new_client(trust)` takes a `tls.Trust`, so a QUIC client can trust the
  bundled public authorities or its own.
- `fs.is_file` reports whether a path is a regular file.
- `mime.ContentType` names the content types a program sends most.
- TCP, HTTP, SMTP and WebSocket waits all take their limit the same way:
  `timeout: 5s` in the call.

### Changed (breaking)

- `std.net`, `std.net.http`, `std.net.smtp`, `std.net.websocket`,
  `std.net.quic`, `std.process` and `std.fs` have one function per operation.
  The payload's type, the connection's security, the response's content type
  and the child's options are arguments.
- A QUIC client from `quic.new_client()` verifies the server's certificate.
  `quic.new_insecure_client()` accepts any.
- `net.connect` refuses a malformed address with `InvalidArgument` before it
  looks up a name.
