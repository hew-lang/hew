# E_DEPENDENCY_INSTALL

The package's dependencies could not be installed.

`hew build`, `hew check`, `hew run` and `hew test` install missing
dependencies before they compile. No set of versions satisfied `hew.toml`, or
`--locked` or `--offline` did not allow the change that was needed.

## How to fix

- Without `--locked`, `hew` updates `hew.lock` to match `hew.toml`. Commit the result.
- With `--offline`, run `hew pkg install` once while the registry is reachable.
- If two packages require incompatible versions, change one requirement in
  `hew.toml`. `hew tree` shows who asks for what.
