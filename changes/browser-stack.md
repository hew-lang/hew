### Changed

- The browser compiler avoids redundant conversions when loops branch on
  comparisons and overflow checks.

### Changed (breaking)

- `@hew-lang/wasm-host` now reports exhaustion of the engine's call stack as
  `StackOverflow (215)` on stderr with exit code 1. Applications that handle
  traps should update their result checks.
