# E_DETERMINISTIC_HOST_OPERATION

A program run with `--deterministic` uses an operation that cannot be replayed.

`hew run --deterministic` and `hew test --deterministic` run actors on a
scheduler that can be replayed from a seed. User `extern` functions and other
host operations outside that scheduler could behave differently on each run.

## How to fix

Run without `--deterministic`, or keep that operation out of the deterministic
program.
