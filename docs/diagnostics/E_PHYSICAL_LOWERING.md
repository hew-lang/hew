# E_PHYSICAL_LOWERING

The compiler could not lay out the program's values for the target.

Before emitting machine code, the compiler decides the size and layout of every
value for the target. This error means one value could not be laid out. The
message says which.

## How to fix

If the message names a target limitation, such as a type that is too large for
a 32-bit target, change the program to avoid it or build for another target.
Otherwise, this is a bug in the compiler. Please report it at
<https://github.com/hew-lang/hew/issues> with the smallest program that still
shows the error, the full output, and the output of `hew --version`.
