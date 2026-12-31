### Changed

- Maps and sets whose keys are numbers, `bool`, `char`, `string` or `bytes`
  find an entry in one runtime call. Work that is all map lookups and inserts
  takes a little over half as many instructions as before, and no lookup
  allocates memory for its own bookkeeping.
