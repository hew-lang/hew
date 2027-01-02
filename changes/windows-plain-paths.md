### Fixed

- On Windows, `hew doctor` and `hew test` print paths as people write them,
  without the `\\?\` prefix. The summary of `hew test` names a file that does
  not compile by its path below the current directory, as it names tests.
  The language server names tests in the same way.
