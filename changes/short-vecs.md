### Changed

- Short vectors (`Vec.new()`, vector literals, `split`/`lines`, slices, and
  copy-on-write detaches) now store their header and initial elements in a
  single allocation and avoid redundant slow-path work on unbudgeted push,
  growth, and teardown.
