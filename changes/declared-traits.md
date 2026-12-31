### Changed (breaking)

- A type meets a trait only through an `impl Trait for Type`. Methods that match
  the trait's by name no longer count on their own. The impl can be one line:
  `impl Labelled for Card {}` uses the `label` that `Card` already has, also when
  the trait has a default for it. The error names the line to write, and
  `hew fix` adds it when the type and the trait are in the same file.

### Changed

- The editor renames a type's own method together with the trait method that an
  empty impl uses it for, and lists calls through the trait among its uses.
