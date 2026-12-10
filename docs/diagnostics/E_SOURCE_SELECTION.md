# E_SOURCE_SELECTION

The compiler could not find the entry point, export or test that was asked for.

Some commands select a declaration to compile: the program's `main`, an
exported function, a `#[test]` function, or a live code update. The selected
name was not found or is not a valid entry point.

## How to fix

Check the name given on the command line and that it is declared in the file.
