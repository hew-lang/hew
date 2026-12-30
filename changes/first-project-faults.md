### Changed (breaking)

- `hew eval` with lines piped into its prompt exits 1 when one of them failed.
  The lines after it still run.

### Changed

- `hew doc` leaves a directory's test files (`*_test.hew`) out of the pages.
- A call refused because the program is shutting down, for example after
  Ctrl-C, says so instead of naming only the local node.

### Fixed

- `hew-wasm-run` names a file it cannot read or that is not WebAssembly, and
  exits 2, instead of printing a stack trace.
