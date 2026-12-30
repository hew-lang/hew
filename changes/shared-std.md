### Changed

- The language server reuses parsed standard-library modules across edits and
  rename checks. Unsaved changes to standard-library files take effect when
  the editor checks the next document.

### Changed (breaking)

- Rust hosts that construct Hew module graphs or inspect the checker's builtin
  declarations now use shared item lists. See [the migration notes](shared-std.breaking.md).
