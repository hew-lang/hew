### Changed (breaking)

- `std.net.http.codec` reads messages that arrive in pieces with
  `request_reader()` and `response_reader()`, which replace `over_limit`,
  `request_complete`, `response_over_limit`, `MAX_READS` and
  `CLIENT_MAX_READS`. A character may be split over two reads, a body of up to
  the size limit may arrive in 1 KB pieces, and headers are read once however
  many reads they take.
