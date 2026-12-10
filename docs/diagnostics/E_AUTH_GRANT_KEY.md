# E_AUTH_GRANT_KEY

The registry granted a different signing key than the one this run uses.

When publishing from GitHub Actions, the registry grants a key for the
workflow, and the run must sign with that key.

## How to fix

Check that the workflow uses the key the registry has on record for it.
