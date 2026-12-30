### Added

- `hew doc` documents the enclosing package when you omit the paths.
- `hew clean DIR` cleans a package or workspace from another directory.

### Fixed

- When `hew build -o` cannot write the output, it names the file, explains why
  and suggests how to choose a writable path.
- `hew build` and `hew run` honour Ctrl-C during a native Rust build even
  when Cargo exits before Hew checks for the interrupt.
