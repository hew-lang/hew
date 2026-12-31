# E_NATIVE_ABI

A package's native Rust crate uses the `hew-cabi` of another Hew release.

`hew-cabi` describes how strings, vectors and other values look in memory. That
can change between releases, such as from 0.15 to 0.16, so a crate built
against another one would read and free memory wrongly. Patch releases keep it.

## How to fix

- For a crate of your own, set its `hew-cabi` dependency to the release of Hew
  you use, and build again.
- For a package from a registry, use a version that was made for your release
  of Hew.
