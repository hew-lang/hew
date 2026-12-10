# E_CONFINED_INDIRECT_CALL

A `#[confined]` body calls a function value whose target the compiler cannot
see.

To check that confined code never reaches the outside world, the compiler
follows every call. A call through a function value whose origin it cannot
trace might reach anything, so it is refused.

## How to fix

Call the function directly, or pass a closure whose definition the compiler can
follow to the call.
