### Security

- A node's own TLS certificate uses ML-DSA-65 instead of ECDSA P-256. Nodes still
  connect to Hew 0.15 nodes.

### Documentation

- `std.crypto.sign` says when NIST stops allowing new signatures with Ed25519
  alone: after 2027.
