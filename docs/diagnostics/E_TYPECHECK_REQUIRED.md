# E_TYPECHECK_REQUIRED

A command needed a fully type-checked program and did not get one.

Building, exporting and inspecting a program all need its type-checked form.
Only `hew check` can skip type checking, so an ordinary program never gives
this error.

## How to fix

This is a bug in the compiler. Please report it at
<https://github.com/hew-lang/hew/issues> with the smallest program that still
shows the error, the full output, and the output of `hew --version`.
