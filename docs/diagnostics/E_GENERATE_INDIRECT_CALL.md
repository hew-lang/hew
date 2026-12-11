# E_GENERATE_INDIRECT_CALL

A `[[generate]]` step calls a function value whose target the compiler cannot
see.

Generators are checked to use only permitted operations. A call through a
function value whose origin the compiler cannot trace might reach anything, so
it is refused.

## How to fix

Call the function directly, or pass a closure whose definition the compiler can
follow.
