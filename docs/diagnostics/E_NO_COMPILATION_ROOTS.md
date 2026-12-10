# E_NO_COMPILATION_ROOTS

There is nothing to compile: no `fn main` and no public function to export.

Building an object or library needs a starting point: a `fn main`, or a
concrete public function to export. The file has neither.

## How to fix

Add `fn main`, or mark the functions to export `pub`.
