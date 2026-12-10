# E_PKG_COMPILER_RANGE

A package's `hew` version range excludes this compiler, or is not a valid
range.

Each package states the Hew versions it supports in `[package] hew`. When
resolving dependencies, versions whose range excludes this compiler are
skipped; this error means no usable version is left, or the range itself does
not parse.

## How to fix

Use a compiler version the package supports, pick a dependency version that
supports this compiler, or fix the range in `hew.toml`, such as `hew =
">=0.12"`.
