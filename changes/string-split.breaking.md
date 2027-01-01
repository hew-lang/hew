### Behaviour changes

- **`split` and `lines`:** the vector they return has no spare room, so
  `#[max_heap]` charges exactly its pieces, as it already did in the browser.
  Five fields cost 40 bytes, not 64. The first `push` to the result now has to
  grow it: a sixth field makes it 80 bytes, not 64. Raise the `#[max_heap]` of
  an actor that adds to a split result and was close to its limit.
