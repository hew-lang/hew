# E_HOST_EXPORT

A function cannot be exported to C as requested.

`hew build --export-c` makes Hew functions callable from C. Each exported
function needs a public, non-generic signature whose parameters and results
have a C representation. The message says which part could not be exported.

## How to fix

Export a wrapper with C-compatible parameter and return types, and call the
original function from it.
