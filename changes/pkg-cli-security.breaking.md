### Behaviour changes

#### Package manager

**`hew pkg install` now rejects unsigned packages by default.** Packages fetched from a registry must carry a publisher signature and a registry counter-signature, or the registry's proof. Missing signatures fail installation instead of printing a warning; incomplete or invalid signatures are always rejected.

If you need to install from a registry that does not yet sign packages, pass `--allow-unsigned`. It has no effect for a registry whose `signing-keys` Hew knows:

```sh
hew pkg install --allow-unsigned
```
