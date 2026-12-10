# E_FIX_REFUSED

`hew check --fix` did not apply a change.

`hew check --fix` applies suggested fixes only when it can show that the result
still parses and keeps the program's meaning. The message says why this one was
refused.

## How to fix

Apply the change by hand, using the diagnostic's help line as a guide.
