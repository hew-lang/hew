### Added

- `std.net.http.server` and `std.net.http.client` work in a program built with
  `--target wasm32-wasi --link=dynamic` and in the browser compiler. The page
  sends requests to the program through `@hew-lang/wasm-host`, the program
  reaches its own server at `localhost`, and other sites through the browser's
  `fetch` where the page and the site allow it. The browser must support
  WebAssembly JavaScript Promise Integration: Chrome or Edge 137, Firefox 153,
  or Safari 27. A program run by a WASI engine has no network, so the checker
  still refuses HTTP there.
