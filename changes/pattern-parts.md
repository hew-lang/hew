### Changed (breaking)

- A `let`, tuple, record or nested pattern moves the parts it binds out of a
  variable that is not read again, as a `match` on an enum variant already did.
  An authored `Clone` no longer runs there, and `strong_count()` no longer
  counts the variable as a second holder.
