### Behaviour changes

#### Package manager

**`hew pkg install` now rejects unsigned packages by default.** Packages fetched from a registry must carry both a publisher Ed25519 signature and a registry counter-signature. Missing signatures fail installation instead of printing a warning; incomplete or invalid signatures are always rejected.

If you need to install from a registry that does not yet sign packages, pass `--allow-unsigned`:

```sh
hew pkg install --allow-unsigned
```
