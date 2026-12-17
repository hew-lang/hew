# E_PACKAGE_ROOT_MISSING

An installed package has no root module file.

A library package exposes its root module as `<name>.hew` in the package
directory, where `<name>` is the last part of `[package] name`. The installed
copy has no such file.

## How to fix

If you maintain the package, add the root module and publish a new version.
Otherwise, check that the dependency names a library package and reinstall it
with `hew pkg install`.
