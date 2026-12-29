### Fixed

- On Windows, `path.dirname` returns `/` for a path of repeated separators such
  as `////`, which it returned whole, and `path.join` keeps the drive when the
  second path starts with three or more separators. Only two separators before a
  name start a server path, and they may be `/`, `\` or one of each.
