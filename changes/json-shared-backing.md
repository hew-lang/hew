### Changed (breaking)

- An actor with a tight `#[max_heap]` can need a higher limit for JSON it
  receives or edits. It is charged for the sender's array capacity, where it
  used to be charged for a compact copy, and editing an array that is still held
  elsewhere needs room for the array and its copy at once.

### Changed

- `json.Value` reads and copies share the document instead of duplicating it,
  and strings of up to 22 bytes need no separate allocation. Reading one field
  no longer costs more in a larger document. A shared value is copied only when
  it is edited.
