### Added

- `request.respond_stream()` sends text or `bytes`: what the program sends
  decides the sink's item type. `stream.forward(stream.open(path)?, body)?`
  serves a file of any size.

### Changed (breaking)

- `request.respond_stream()` returns `Sink<T>`, where `T` is `string` or
  `bytes`. Write the type where nothing is sent on the sink.
