### Changed (breaking)

- A native package whose Rust crate uses the `hew-cabi` of another Hew release
  is refused with `E_NATIVE_ABI`.

### Fixed

- A native package built from source against another release's `hew-cabi` could
  link without a message and then corrupt memory.
