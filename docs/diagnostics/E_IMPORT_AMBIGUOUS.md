# E_IMPORT_AMBIGUOUS

An import matches more than one file.

`import greeting` can refer to `greeting.hew` or to a directory module
`greeting/greeting.hew`. When both exist, the compiler will not guess.

## How to fix

Rename or remove one of them.
