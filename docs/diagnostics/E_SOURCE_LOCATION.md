# E_SOURCE_LOCATION

`location!()` was used in source that has no file name.

`location!()` produces the file, line and column of the call. Source that does
not come from a file, such as text piped into the compiler, has no file name to
report.

## How to fix

Compile the program from a file.
