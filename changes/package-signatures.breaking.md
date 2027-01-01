### Behaviour changes

**Publishing packages needs a new signing key.** `hew pkg publish` now signs with
ML-DSA-65 and Ed25519 together. It no longer uses the Ed25519 key in
`~/.hew/keys/id_ed25519`. On each machine that you publish from, run:

```sh
hew pkg login
hew pkg key generate
```

This creates and registers `~/.hew/keys/id_mldsa65_ed25519`. The old key file
stays where it is, and packages that it signed still install. A workflow that
publishes with `--auth github-actions` makes its own key and needs no change.

A private registry must accept `mldsa65-ed25519` keys and serve a proof for each
version at `/packages/{name}/{version}/proof` before you publish to it with this
release. Signed packages still install from a registry without proofs, unless
you list its `signing-keys`.

**Packages from the official registry are downloaded again once.** Hew checks
the registry's proof for each package, and the ones in your cache from an earlier
version have none. Before you build offline or with a cache that you carry
between machines, run `hew pkg install` online in each project.
