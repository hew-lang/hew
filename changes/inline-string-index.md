### Changed

- Reading a character of a string by position, with `s[i]` or `s.get(i)`, no
  longer calls the runtime when the string is ASCII. A small HTTP service runs
  7 to 9% fewer instructions per request.
