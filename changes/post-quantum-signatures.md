### Added

- `std.crypto.sign` has an `Algorithm` that a program can choose while it runs,
  such as from configuration: `MlDsa65Ed25519`, the default, or `Ed25519`.

### Changed (breaking)

- `std.crypto.sign` signs with ML-DSA-65 and Ed25519 together (RFC 10073) by
  default, and such a signature is valid only when both parts are. Its key and
  verification functions have changed. See
  [BREAKING.md](../BREAKING.md).
- Cluster nodes and authorities sign with ML-DSA-65 and Ed25519 together. The
  node protocol is version 16, and every node needs a new key and enrolment.
  See [BREAKING.md](../BREAKING.md).

### Fixed

- `Node.connect` says when a peer closed the connection or did not answer. It
  could report the reason for an earlier failed connection instead.
