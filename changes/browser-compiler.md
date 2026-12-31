### Added

- The opt-in browser compiler builds Hew source into a WebAssembly side module
  in a page. `@hew-lang/browser-compiler` returns structured diagnostics,
  including warnings, and the module bytes on success. Run the module with
  `@hew-lang/wasm-host` and the same `hew_runtime.wasm` used for compilation.
