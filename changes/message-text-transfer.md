### Changed

- Sending a record or an enum that holds text or bytes to another actor does
  less work. A query loop that returns 64 rows runs about 16% fewer
  instructions, and one that returns 8 rows about 8% fewer.
