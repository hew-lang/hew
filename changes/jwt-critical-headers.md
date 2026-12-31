### Changed (breaking)

- `std.crypto.jwt` no longer accepts tokens whose `crit` header names an
  extension.

### Security

- `std.crypto.jwt` rejects a token whose `crit` header names an extension it
  does not support, as RFC 7515 requires. Before, it ignored the header and
  accepted the token.
