### Changed

- Creating, splitting and decoding strings takes less work, and each string
  uses 16 bytes less memory. A program that reads and splits lines of a text
  file takes about 17% fewer instructions.

### Changed (breaking)

- Strings are laid out differently in memory. Rebuild native packages against
  the `hew-cabi` of this release.
- `split` and `lines` return a vector without spare room, which is what
  `#[max_heap]` charges for it.
