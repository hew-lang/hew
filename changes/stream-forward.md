### Changed (breaking)

- `stream.forward_io` is renamed to `stream.forward`. The earlier `forward`, for
  a stream whose items cannot fail, is removed.
