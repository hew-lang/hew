# E_MALFORMED_STD_SOURCE

The standard library source is missing a declaration the language needs.

The compiler reads core types such as `Option`, `Result` and `Vec` from the
standard library. One of them was not found, which usually means the standard
library does not match the compiler.

## How to fix

Reinstall Hew so that the compiler and standard library come from the same
release. If you set `HEW_STD`, check that it names the `std` directory of the
standard library for this compiler.
