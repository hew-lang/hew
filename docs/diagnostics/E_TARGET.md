# E_TARGET

The `--target` value is not a supported target.

`--target` selects the platform to build for, such as `wasm32-unknown-unknown`.
The value given does not name a target this compiler supports.

## How to fix

Use a target triple such as those shown by `hew build --help`, or leave
`--target` out to build for the current machine.
