### Changed (breaking)

- A `match` on an enum that is read again copies only the payloads its arm
  binds. It copied the whole enum, so an authored `Clone` ran for payloads no
  pattern named, even in a match that only tested the variant. This covers
  variables, fields of `self`, captures and actor state. A match with a guard,
  or with an arm that names the whole value, still copies it.
