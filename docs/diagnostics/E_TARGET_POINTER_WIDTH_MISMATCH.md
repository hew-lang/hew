# E_TARGET_POINTER_WIDTH_MISMATCH

The code generator and the compiler disagree about the target's pointer size.

The compiler checks a program for one pointer width, such as 64 bits, and the
code generator found that the selected machine uses another.

## How to fix

This is a bug in the Hew compiler, not a problem with your program. Please
report it at <https://github.com/hew-lang/hew/issues> with the smallest program
that still shows the error, the full output, and the output of `hew --version`.
