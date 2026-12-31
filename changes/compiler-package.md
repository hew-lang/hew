### Added

- `hew.compiler` is an experimental package that compiles Hew to WebAssembly
  from inside a running program. `hew add hew.compiler` puts the compiler into
  the program, which then needs no Hew installation. Each compiler works in a
  process of its own with limits on time, memory and size. It does not work on
  Windows yet, and the memory limit holds only on Linux.
