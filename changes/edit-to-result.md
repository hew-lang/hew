### Changed

- `hew live` applies an edit to a large program much faster, because it
  compiles only the parts that changed. In a program of 9,000 lines an edit
  takes effect in about 1.5 seconds instead of 7.
- `hew test` starts sooner in a project with many test files. It looks for
  tests in several files at once and reads each source and the standard library
  once. In a project of 27,000 lines, a run after an edit to one module takes
  about a third of the time.
- `hew` looks up the path of each source file once in a build instead of once
  for each declaration, so checking and building a large program take less time.
- `hew test` notices sooner that a test has finished, which shortens a run of
  many quick tests by about a fifth.
