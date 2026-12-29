### Changed

- `json.Value` reads and copies share the document instead of duplicating it,
  and strings of up to 22 bytes need no separate allocation. Reading one field
  no longer costs more in a larger document. A shared value is copied only when
  it is edited.
- `json.Value.keys()` counts one slot per key against `max_heap`, not at least
  four.

### Fixed

- In the browser sandbox, adding a JSON, TOML or YAML value to a document no
  longer counts that value twice against `max_heap` during the edit.
