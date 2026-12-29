### Source changes

- `std.net.http.codec` replaces the read-loop functions `over_limit`,
  `request_complete`, `response_over_limit`, `MAX_READS` and `CLIENT_MAX_READS`
  with readers: `codec.request_reader()` and `codec.response_reader()`. Pass the
  bytes of each read to `reader.push(data)` until it returns `true` or the
  connection ends, then call `reader.parse()`. The reader keeps what follows the
  message, so a loop that also carried `remaining()` over must stop doing so.
  `parse_request` and `parse_response` still parse text you already hold.
