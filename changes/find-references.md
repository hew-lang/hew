### Fixed

- Find references in the editor lists every use in the workspace, including
  those in files that aren't open and in the test file beside a module. It no
  longer lists methods and fields of other types that only share the name.
- Find references and `hew query refs` on a trait's method list the methods
  that implement it and the calls that reach it.
