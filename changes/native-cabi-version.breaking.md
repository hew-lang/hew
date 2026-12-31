### Native, ABI and wire changes

- **`hew-cabi`:** when Hew builds a package's Rust crate, it refuses a
  `hew-cabi` from another release series with `E_NATIVE_ABI`. Such a crate
  could link and then corrupt memory. Set the `hew-cabi` dependency to the
  release of Hew you use. Patch releases of one series work with each other.
