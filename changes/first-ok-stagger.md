### Added

- `concurrency.first_ok(calls, stagger: d)` starts the operations one at a time,
  each `d` after the last or as soon as a running one fails, so a second request
  goes out only when the first is slow or has failed.
