### Native, ABI and wire changes

- **`hew_cabi::value::HewValueLayout` adds `pub release_flags: u8` after
  `ownership_kind`.** The field uses one byte of the existing trailing padding,
  so `size_of::<HewValueLayout>()` and all other field offsets are unchanged.
  Rust callers constructing `HewValueLayout` literals must supply
  `release_flags: 0` (the safe default) or `HewValueLayout::DIRECT_DROP`.
