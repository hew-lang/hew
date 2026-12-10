# E_WORKSPACE_MEMBER

A workspace member is not a valid package directory.

Each entry in `[workspace] members` is a relative path to a directory inside
the workspace that holds a package `hew.toml`. The message names the entry and
the problem.

## How to fix

Fix the path, or add the member's `hew.toml`.
