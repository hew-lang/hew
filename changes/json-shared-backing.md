### Changed

- `json.Value` reads and copies share the document instead of duplicating it,
  and strings of up to 22 bytes need no separate allocation. Reading one field
  no longer costs more in a larger document. A shared value is copied only when
  it is edited.
