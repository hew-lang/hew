# E_PKG_COMPILER_RANGE

A package's `hew` version range excludes this compiler, or is not a valid
range.

Each package states the Hew versions it supports in `[package] hew`. When
resolving dependencies, Hew skips a version that needs a newer compiler and
tries the one before it. It stops at a version made for an earlier Hew, because
an even older one would fail inside its own code. This error means no usable
version is left, or the range itself does not parse.

## How to fix

Use a compiler version the package supports, pick a dependency version that
supports this compiler, or fix the range in `hew.toml`, such as `hew =
">=0.12"`.
