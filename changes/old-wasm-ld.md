### Fixed

- `hew build --target wasm32-wasi --link=dynamic` says that `wasm-ld` is too old
  when it is, with the version it found and the one it needs (LLD 15 or later).
  Debian 12 ships LLD 14.
