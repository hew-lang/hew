# E_DETERMINISTIC_INDIRECT_CALL

A program run with `--deterministic` calls a function value whose target the
compiler cannot see.

Deterministic runs are checked to use only operations that can be replayed. A
call through a function value whose origin the compiler cannot trace might
reach anything, so it is refused.

## How to fix

Call the function directly, or pass a closure whose definition the compiler can
follow.
