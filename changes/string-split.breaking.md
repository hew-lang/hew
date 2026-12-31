### Native, ABI and wire changes

- **`hew-cabi`:** a managed string no longer has a size header in front of it,
  so `string_release` in an older `hew-cabi` frees the wrong address. Set the
  `hew-cabi` dependency of every native package to this release and rebuild
  the package. Its source needs no change.
