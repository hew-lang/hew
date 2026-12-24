# E_REGISTRY

The package registry could not be reached, or it refused the request.

The network is down, a proxy blocked the request, or the registry answered
with an error. The message carries what it said. This is a problem with the
environment, so `hew` exits with status 5 and the same command can succeed
later.

## How to fix

Run `hew doctor` to see whether the registry answers. `HEW_REGISTRY` selects
another one. If the packages are already installed, `--offline` avoids the
registry.
