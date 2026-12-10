# E_NATIVE_TOOLCHAIN

A package's native Rust crate needs a different Rust toolchain.

A Rust crate linked into a Hew program must be built with the same Rust version
as the Hew runtime, or the final link fails. The message names the version
needed.

## How to fix

Install it with `rustup toolchain install <version>` and build again.
