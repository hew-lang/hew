# E_GENERATE_ENTRY

A `[[generate]]` step's source has no valid entry point.

A generator is a Hew program run by `hew generate`. Its source needs a `fn
main`.

## How to fix

Add `fn main` to the generator's source.
