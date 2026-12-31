### Behaviour changes

- **`split` and `lines`:** the vector they return has no spare room, so
  `#[max_heap]` charges exactly its pieces, as it already did in the browser.
  Five fields cost 40 bytes, not 64. The first `push` to the result now has to
  grow it: a sixth field makes it 80 bytes, not 64. Raise the `#[max_heap]` of
  an actor that adds to a split result and was close to its limit.

### Native, ABI and wire changes

- **`hew-cabi`:** a managed string no longer has a size header in front of it,
  so `string_release` in an older `hew-cabi` frees the wrong address. Set the
  `hew-cabi` dependency of every native package to this release and rebuild
  the package. Its source needs no change.
