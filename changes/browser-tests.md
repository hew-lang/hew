### Added

- `@hew-lang/browser-compiler` can run a project's tests in a page, stream
  results in the `hew test` JSON format and replay a failure by name and seed.

### Changed (breaking)

- `hew test` runs tests natively and no longer accepts `--engine`. Remove
  the option and its value from scripts and saved replay commands.
