# E_INTRINSIC_SIGNATURE_MISMATCH

An `#[intrinsic]` declaration does not match the compiler's definition.

`#[intrinsic("...")]` binds a standard-library declaration to an operation the
compiler implements. Its parameters and return type must match that operation
exactly. This error appears only when changing the standard library.

## How to fix

Make the declaration match the intrinsic's documented signature.
