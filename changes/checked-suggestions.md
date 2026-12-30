### Fixed

- `hew fix` and editor quick fixes can simplify Boolean branches, redundant
  scalar clones, redundant `else` clauses, simple option matches and indexed
  loops over scalar values. They can spell out invisible characters in comments.
- Spelling errors point to the affected name. The checker suggests methods
  from generic bounds, identifies unknown machine states and explains when a
  task needs `await`. A conflicting wire number points to its own member and
  leaves the following declaration intact.
