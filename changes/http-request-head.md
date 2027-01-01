### Changed

- An HTTP server uses less processor time per request. It turns the method, the
  address and the headers into strings only when your program reads them.
