# E_SIR_VERIFY

The compiler's internal form of the program failed verification.

After type checking, the compiler translates the program into an internal form
and verifies it. Verification failed, so the compiler stopped instead of
producing a binary that might misbehave.

## How to fix

This is a bug in the Hew compiler, not a problem with your program. Please
report it at <https://github.com/hew-lang/hew/issues> with the smallest program
that still shows the error, the full output, and the output of `hew --version`.
