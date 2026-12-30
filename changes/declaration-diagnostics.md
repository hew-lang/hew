### Changed (breaking)

- Errors in generic bounds, trait objects, type aliases, implementations,
  interfaces and foreign declarations now report specific diagnostic codes
  in place of `InvalidOperation`. Run `hew explain` with the reported code
  for an example and a fix.
