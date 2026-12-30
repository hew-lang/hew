### Fixed

- Commands suggested by `hew check`, `hew test` and `hew add` quote arguments
  that contain spaces or shell punctuation. Debugger source mappings printed
  by `hew build -g` also preserve spaces.

### Changed (breaking)

- `hew env --link-args` quotes linker arguments for pasting into a shell
  command or expanding in a Make recipe. See [linking](../docs/linking.md).
