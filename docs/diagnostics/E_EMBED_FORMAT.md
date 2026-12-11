# E_EMBED_FORMAT

`embed!` was given a file that is not JSON, YAML or TOML.

`embed!` picks its decoder from the file extension: `.json`, `.yaml`, `.yml` or
`.toml`.

## How to fix

Rename the file with the right extension, or read other files with
`include_str!` or `include_bytes!` and parse them in code.
