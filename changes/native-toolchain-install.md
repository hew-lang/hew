### Fixed

- `hew test` over several packages with Rust code no longer fails with
  `E_NATIVE_TOOLCHAIN` when the pinned Rust version is missing. The packages
  now install it once instead of all at the same time.
