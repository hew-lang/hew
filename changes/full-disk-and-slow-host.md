### Fixed

- `hew eval` reports a temporary-directory or startup failure and exits
  non-zero, and reports non-symbol link errors as they are.
- Building a package's `[native]` sources reports non-permission directory
  errors at the package path instead of falling back to the temporary directory.
- Atomic file writes remove their temporary file when writing or syncing fails.
