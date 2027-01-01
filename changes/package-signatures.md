### Added

- A registry can sign a proof for each version it accepts, and Hew checks it
  against that registry's keys. Hew carries the official registry's; list those
  of any other as `signing-keys` in `~/.hew/config.toml`. See
  [Registry proofs](../docs/package-manifest.md#registry-proofs).

### Changed

- `hew pkg publish --local` needs no signing key.

### Changed (breaking)

- `hew pkg` signs packages with ML-DSA-65 and Ed25519 together (RFC 10073), and
  publishers need a new key. See [BREAKING.md](../BREAKING.md).
