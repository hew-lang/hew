### Changed

- `@hew-lang/browser-compiler` now includes the editor functions from
  `@hew-lang/wasm`. Playgrounds can load one WebAssembly module for editing
  and compilation. Reusing a `Compiler` across edits also reuses the checked
  standard library. Call `compiler.warm_up()` while the page loads to prepare
  the first run. Both packages reuse checked standard library declarations
  across editor requests.
