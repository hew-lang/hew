### Fixed

- `hew fmt` formats a file with a `///` comment inside the attribute of a macro
  call. It refused the file, because the comment swallowed the rest of the
  attribute.
