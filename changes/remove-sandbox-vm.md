### Changed (breaking)

- The browser runs Hew programs only as compiled WebAssembly. The sandbox VM
  (`@hew-lang/sandbox-vm`) is gone, and `@hew-lang/wasm` provides editor
  analysis alone.
- In `@hew-lang/wasm`, `isize` and `usize` are 32 bits, as they are in the
  programs a page compiles.
