### Native, ABI and wire changes

- `hew_runtime.wasm` imports a `hew_net` module, which carries HTTP between a
  program and its page. Update `@hew-lang/wasm-host` with the runtime: an older
  one cannot load it. A host of your own must supply the module's `listen`,
  `send`, `wait` and `take`; `hew-wasm-host/src/net.js` shows them, and what a
  host without a network answers.
