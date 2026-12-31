### Added

- `@hew-lang/browser-compiler` turns Hew source into a WebAssembly module inside
  a web page, with no server and no LLVM. It returns the checker's diagnostics,
  and the module on success, which runs with `@hew-lang/wasm-host` and the
  `hew_runtime.wasm` in the compiler's package. It is experimental.
