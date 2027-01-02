### Changed (breaking)

- Every mistake that reported `InvalidOperation` now has a diagnostic code of
  its own, in calls, actors and messages, tasks and `select`, traits and
  declarations, collections, patterns and literals. `hew explain CODE` shows an
  example and a fix. The [migration notes](diagnostic-codes.breaking.md) list
  the codes.
