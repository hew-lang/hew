# E_DETERMINISTIC_TYPECHECK_REQUIRED

A deterministic run needs a fully type-checked program.

The checks for `--deterministic` follow the program's calls, which needs the
type-checked program.

## How to fix

Fix the errors that `hew check` reports, then run again.
