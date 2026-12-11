# E_FMT_FIDELITY

The formatter refused to rewrite a file.

The formatter checks that its output parses to the same program as its input.
When it cannot be sure, it leaves the file unchanged and reports this error,
rather than risk changing what the code means.

## How to fix

Fix any syntax errors in the file first. If the file is valid, this is a bug in
the compiler. Please report it at <https://github.com/hew-lang/hew/issues> with
the smallest program that still shows the error, the full output, and the
output of `hew --version`.
