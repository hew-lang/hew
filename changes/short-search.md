### Changed

- `find`, `find_from` and `contains` on strings are faster when the text
  searched for is short. A small HTTP service runs about 2% fewer
  instructions per request.
