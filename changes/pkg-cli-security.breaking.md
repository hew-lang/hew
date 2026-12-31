### Behaviour changes

#### Package manager

**`hew pkg install` now rejects unsigned packages by default.** Packages fetched from a registry must carry a publisher signature and a registry counter-signature, or the registry's proof. Missing signatures fail installation instead of printing a warning; incomplete or invalid signatures are always rejected.

If you need to install from a registry that does not yet sign packages, pass `--allow-unsigned`, also with `--locked` and to `hew update` and `hew pkg publish`. `hew build` and `hew run` then use the packages that were installed. An unsigned package that you accepted once stays in this computer's cache, so `hew build` and installs with `--locked` or `--offline` take it from there in other projects too. The flag has no effect for a registry whose `signing-keys` Hew knows.

```sh
hew pkg install --allow-unsigned
```

**Package downloads from an HTTPS registry use HTTPS.** Hew refuses an `http://` download address, or a redirect to one, except on the local machine. Give a private registry an `https://` address in its index's `dl`.

**`hew pkg publish` reads its key only from a private file of its own.** It refuses an `id_mldsa65_ed25519` that other accounts can read, or that is a symbolic link, and a `credentials.toml` that is a symbolic link. Run `chmod 600` on the key, and put the files themselves in Hew's directory. On Windows, Hew restricts files of yours that others can read the first time it reads them.
