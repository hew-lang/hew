### Fixed

- A crash of a replacement in its `init` is reported with the role it was made
  for, such as `supervised as App#3/worker`, and appears in the crash list that
  `hew observe` shows. The report named the supervisor as the failed actor.
- A program that exits 1 because of a crash nobody recovered always says so, with
  the number of crashes. The last line was missing when `terminate` or the
  program's end cut a restart, and when a stop hook failed.
