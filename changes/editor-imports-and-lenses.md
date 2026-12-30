### Fixed

- The language server omits reference counts on tests, benchmarks, `main`
  and periodic receive handlers. Test run and rerun commands remain available.
- Import completion and spelling hints skip builtins and internal standard
  library modules. Explicit imports still work.
