# E_INTRINSIC_OUTSIDE_FLOOR

A compiler-internal memory operation was called from ordinary code.

The standard library is built on a small set of raw memory operations that the
compiler checks specially. They are not available to programs.

## How to fix

Use the standard library types and functions built on them, such as `Vec`,
`bytes` and `string`.
