# E_NOT_LOGGED_IN

The registry needs an account for this command.

Publishing, yanking, and managing keys or namespaces need a login or a signing
key, and this machine has none.

## How to fix

Run `hew pkg login`. To sign packages, create a key with `hew pkg key
generate` and register it with `hew pkg key register`.
