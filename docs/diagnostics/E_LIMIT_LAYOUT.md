# E_LIMIT_LAYOUT

A value or a table needed by the program is too large for the compiler or target.

An array must fit within the target's allocation and length limits. Padding
between fields counts toward the size. An enum can have up to 65,536 cases.
An indirect enum needs one spare tag and can have up to 65,535 cases.

## How to fix

Use smaller arrays or split a large type into smaller types. For a 32-bit
allocation limit, a 64-bit target may also help.
