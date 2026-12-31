### Changed (breaking)

- `--no-typecheck` is a flag of `hew check` only. `hew build`, `hew run` and
  the other commands refuse it as a usage error that names `hew check`, and
  leave it out of their help. Compiling a program needs its types.
