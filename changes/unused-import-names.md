### Changed (breaking)

- Hew warns about each unused name in a selective import. `hew fix` removes
  the unused names and keeps imports needed for method calls and operators.
  Editors can remove unused imports in a single code action.
