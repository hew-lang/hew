### Added

- `hew tool batch` runs many `check`, `build` and `tool compile` commands in
  one process. Each line of input is a JSON request with a command line, and
  may name a directory and a time limit. A command gets the output and exit
  status that its own process would give it, and a crash in one leaves the
  others unharmed.
- `hew tool compile --opt-level 0,2` checks a program once and writes both
  levels, into the `O0` and `O2` directories below `--emit-dir`.

### Fixed

- Modules that export an undefined name are always suggested in the same
  order.
