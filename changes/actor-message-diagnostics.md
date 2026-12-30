### Changed (breaking)

- Actor and message errors now report specific codes in place of
  `InvalidOperation`. Use `hew explain` with the reported code to see an
  example and a fix for delivery, handler, hook and service errors.
