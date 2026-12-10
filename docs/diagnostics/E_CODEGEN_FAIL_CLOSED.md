# E_CODEGEN_FAIL_CLOSED

Code generation reached a state the compiler does not expect.

The program passed every check, but the code generator found something it
cannot translate safely, so it stopped instead of producing a wrong binary.

## How to fix

This is a bug in the Hew compiler, not a problem with your program. Please
report it at <https://github.com/hew-lang/hew/issues> with the smallest program
that still shows the error, the full output, and the output of `hew --version`.
