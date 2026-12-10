# E_TYPECHECK_REQUIRED

A command needed a fully type-checked program and did not get one.

Building, exporting and inspecting a program all need its type-checked form.
This error appears when type checking was skipped or did not finish.

## How to fix

Run `hew check` on the file and fix the errors it reports. If it reports none,
this is a bug in the compiler. Please report it at
<https://github.com/hew-lang/hew/issues> with the smallest program that still
shows the error, the full output, and the output of `hew --version`.
