### Changed

- The browser compiler avoids redundant conversions when loops branch on
  comparisons and overflow checks.
- The browser compiler reports `E_NO_MAIN` for a file without a `main`, in place
  of an internal message.

### Changed (breaking)

- `@hew-lang/wasm-host` now reports exhaustion of the engine's call stack as
  `StackOverflow (215)` on stderr with exit code 1. Applications that handle
  traps should update their result checks.
