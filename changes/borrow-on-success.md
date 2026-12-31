### Changed

- Calling a function with a value that the caller still needs no longer copies
  the value unless the function keeps it. Before, `fields[2].to_int()` copied
  the field on every call because `to_int` returns it in an error.
