# E_WORKSPACE_MANIFEST

A `hew.toml` declares both `[package]` and `[workspace]`.

A workspace root lists its member packages and is not a package itself.

## How to fix

Move the package into its own directory and list it as a member.

```toml
[workspace]
members = ["app", "lib"]
```
