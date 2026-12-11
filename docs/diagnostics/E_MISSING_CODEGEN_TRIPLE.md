# E_MISSING_CODEGEN_TRIPLE

The selected target has no code generator configuration.

Every native target names the machine it builds for. The compiler was asked to
emit code for a target without one.

## How to fix

Check the `--target` value against the examples in `hew build --help`. If the
target is supported, this is a bug in the compiler. Please report it at
<https://github.com/hew-lang/hew/issues> with the smallest program that still
shows the error, the full output, and the output of `hew --version`.
