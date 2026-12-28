# E_NATIVE_TOOLCHAIN

A package's native Rust crate needs a different Rust toolchain.

A Rust crate linked into a Hew program must be built with the same Rust version
as the Hew runtime, or the final link fails. The message names the version
needed.

## How to fix

Install it with `rustup toolchain install <version>`. Then select it:

- For a package from a registry, set the environment variable
  `RUSTUP_TOOLCHAIN=<version>` when you run `hew`.
- For a crate of your own, name the version in a `rust-toolchain.toml` beside
  its `Cargo.toml`.
