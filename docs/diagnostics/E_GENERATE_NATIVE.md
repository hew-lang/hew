# E_GENERATE_NATIVE

A `[[generate]]` step's source belongs to a package with native code.

Generators cannot link native code, because native code could reach the host
directly.

## How to fix

Move the generator into a package without `[native]`.
