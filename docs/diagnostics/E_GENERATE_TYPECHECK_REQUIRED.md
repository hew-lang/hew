# E_GENERATE_TYPECHECK_REQUIRED

A `[[generate]]` step's source must type-check before it runs.

Generators are checked for permitted operations, which needs the type-checked
program.

## How to fix

Fix the errors that `hew check` reports for the generator's source.
