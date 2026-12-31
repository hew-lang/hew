### Changed

- Repeated checks and rename checks in the language server reuse parsed
  standard-library files, signatures, checked bodies, type facts and lowered
  items. Each request reads only the standard-library files it reaches.
  Edits on disk and unsaved changes in the editor take effect on the next
  check.

### Changed (breaking)

- Rust compiler hosts now use shared module item lists, signature tables and
  lowered functions.
  Library modules, files and declarations have reserved
  number ranges in compiler inspection output. See [the migration notes](shared-std.breaking.md).
