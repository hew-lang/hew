### Added

- `make browser-compiler` builds a compiler that turns Hew source into a
  WebAssembly module inside a web page, with no server and no LLVM. It returns
  the checker's diagnostics, and the module on success, which runs with
  `@hew-lang/wasm-host` and the `hew_runtime.wasm` it was compiled against. It
  is experimental and is not published to npm yet.
