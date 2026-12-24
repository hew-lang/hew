# E_MANIFEST

`hew.toml`, `hew.lock` or the workspace they describe is not valid.

The file cannot be parsed, leaves out a required field, or names a workspace
member that is not a package. The message gives the file and the problem.

## How to fix

Correct the file. If `hew.lock` is damaged, delete it and run `hew pkg
install` to write it again.
