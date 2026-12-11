# E_CODEGEN_ARTEFACT_MISSING

Code generation finished without producing an object file.

The compiler expected the code generator to write an object file for the
linker, and none was produced.

## How to fix

This is a bug in the Hew compiler, not a problem with your program. Please
report it at <https://github.com/hew-lang/hew/issues> with the smallest program
that still shows the error, the full output, and the output of `hew --version`.
