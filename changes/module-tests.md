### Fixed

- `hew test` runs inline tests with their module on both the native and VM
  engines. Tests and documentation examples can use private helpers in peer
  files, including in examples on methods, fields and variants. Diagnostics,
  failures and coverage point to the original file and line.
- `hew test --doc` expands macros in statements, declarations and `main`
  in Markdown and Hew doc comments. Expansion errors point to the authored line.
- Expanding a macro in the REPL keeps earlier mutable bindings writable.

### Changed (breaking)

- `hew test` checks the whole directory module even when selecting one file.
  As in `hew check`, tests in the same module must have distinct names.
