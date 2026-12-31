### Changed

- Dropping a list of strings or byte buffers takes about a third of the time it
  did, and `split` on a one-byte separator no longer grows its list as it goes.
