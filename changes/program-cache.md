### Added

- `hew run` and `hew build` keep the programs they finish, so running or
  building an unchanged program again starts at once, with the same warnings.
  Set `HEW_CACHE` to move the kept programs, or to `off` to keep none, and use
  `hew clean --cache` to remove them.
