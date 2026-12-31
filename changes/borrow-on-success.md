### Changed

- A function that returns its argument only in an error, as `to_int` and
  `to_float` do, no longer makes its callers copy that argument on every call.
