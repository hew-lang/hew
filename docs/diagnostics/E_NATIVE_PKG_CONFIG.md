# E_NATIVE_PKG_CONFIG

A native library could not be found with `pkg-config`.

A package that links a system library can find it with `pkg-config`. Either
`pkg-config` is not installed, or it does not know the library.

## How to fix

Install `pkg-config` (or `pkgconf`) and the library's development package.
Alternatively, name the libraries with `link-libs` and `lib-dirs` in a
`[native.<os>]` section.
