### Changed (breaking)

- A record or tuple `match` copies each part once, for the arm that binds it.
  It copied each part twice, so an authored `Clone` ran twice and
  `strong_count()` counted one holder too many, and it copied parts that only
  other arms bind. A match with a guard still copies the parts its arms name
  before the guards run.
