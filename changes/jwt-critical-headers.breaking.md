### Behaviour changes

#### Standard library API

**`std.crypto.jwt` refuses tokens with an unknown `crit` header.** The issuer
of such a token requires its reader to understand the extensions named there.
Leave `crit` out of tokens that Hew programs must accept.
