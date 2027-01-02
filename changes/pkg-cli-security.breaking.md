### Behaviour changes

#### Package manager

**`hew pkg install` accepts a registry's proof in place of a publisher signature and a registry counter-signature.** `--allow-unsigned` has no effect for a registry whose `signing-keys` Hew knows.

**`hew pkg publish` reads its key only from a private file of its own.** It refuses an `id_mldsa65_ed25519` that other accounts can read, or that is a symbolic link, and a `credentials.toml` that is a symbolic link. Run `chmod 600` on the key, and put the files themselves in Hew's directory. On Windows, Hew restricts files of yours that others can read the first time it reads them.
