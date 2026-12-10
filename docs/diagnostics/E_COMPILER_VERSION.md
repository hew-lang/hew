# E_COMPILER_VERSION

The package needs a different version of Hew.

`[package] hew = "..."` in `hew.toml` states which Hew versions can build the
package. This compiler is outside that range.

## How to fix

Install a Hew release that the package supports, or, if the package works with
this version, widen the range in `hew.toml`.

```toml
[package]
name = "app"
version = "0.1.0"
hew = ">=0.12, <0.13"
```
