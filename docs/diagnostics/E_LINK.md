# E_LINK

The linker could not produce the program.

The Hew code compiled, but the C linker reported an error. The usual cause is
a function declared in an `extern` block that no library defines, or a library
that is not where the linker looks.

## How to fix

- Name the library that defines the symbol in the package's `[native]` table or
  with `--link-lib`.
- Check that the `extern` declaration spells the C name exactly.
- [Linking native code](https://github.com/hew-lang/hew/blob/main/docs/linking.md)
  describes how libraries are found.
