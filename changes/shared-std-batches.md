### Changed

- Workspace packages and commands in one `hew tool batch` share the checked
  standard library for each target. Each compile reads the files it reaches
  and picks up edits to them.
