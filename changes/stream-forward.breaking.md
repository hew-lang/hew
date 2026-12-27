### Source changes

#### Standard library API

- `stream.forward_io(from, to)` is now `stream.forward(from, to)`, for a stream
  of `Result<T, fs.IoError>`. The earlier `forward`, for a stream whose items
  cannot fail, is removed. Write
  `for item in from { if to.send(item).is_err() { return; } }` and then
  `to.finish()`.
