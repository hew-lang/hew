### Fixed

- `hew check` reports `E_LIMIT_CLASS_RECURSION` for a generic type that grows
  without end through an associated type. It ran for half a minute and then
  crashed, or never finished.
- An impl's associated type can name a type whose bound needs that same impl,
  such as `type Next = Wrap<P>;` in `impl Step for P`.
- `f"{value:?}"` renders a field whose type is an associated type of a generic
  impl.

### Changed (breaking)

- A field, variant payload or type alias must meet the bounds of the generic
  types it names, as a function signature must.
