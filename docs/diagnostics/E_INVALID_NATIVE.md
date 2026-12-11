# E_INVALID_NATIVE

A `[native]` section in `hew.toml` is not valid.

`[native]` describes C sources or a Rust crate that the package links in. The
message names the problem, such as a crate without a `Cargo.toml` or a crate
that builds no linkable library.

## How to fix

Fix the section as the message describes. A Rust crate needs `crate-type =
["staticlib"]` in the `[lib]` table of its `Cargo.toml`.
