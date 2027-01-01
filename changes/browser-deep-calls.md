### Fixed

- Deep recursion in a browser can now unwind through `defer` and resource
  cleanup and reach an actor's crash hook, monitors and supervisor. A
  `StackOverflow` report names the function entry that ran out of stack.
  The browser compiler also uses fewer stack frames for ordinary calls.

### Changed (breaking)

- Pages that serve individual files from `@hew-lang/wasm-host` must also
  serve `stack.js` beside `index.js`.
