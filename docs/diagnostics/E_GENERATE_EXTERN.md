# E_GENERATE_EXTERN

A `[[generate]]` step declares a user `extern` function.

Generators may reach the host only through the standard library, which limits
them to their declared inputs and output. A user `extern` function could do
anything.

## How to fix

Use the standard library instead of the extern function.
