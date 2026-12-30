### Changed

- `hew run`, `hew test` and `hew eval` load the shared Hew runtime instead of
  linking a copy of it into each temporary program, so small programs start
  sooner. Programs with native libraries and `-g` builds still get their own
  copy, as does every program `hew build` makes by default.
