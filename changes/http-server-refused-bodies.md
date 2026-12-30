### Fixed

- An HTTP server answers 413 as soon as the program reads the body of a request
  whose `Content-Length` is over the limit, without waiting for the body. It
  answers 400, not 500, when a client ends its body early or sends a malformed
  one.
