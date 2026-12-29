### Added

- A supervisor child's `wired_to` can fill a plain field, not only an `init`
  parameter: `child front: Front wired_to: { store };` sets `front`'s `store`
  field to the sibling `store`, and does so again after a restart.

### Fixed

- `hew fmt` keeps a `wired_to` key written alone, as in `wired_to: { store }`.
  It used to refuse the whole file.
