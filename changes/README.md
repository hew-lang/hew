# Change entries

Each pull request that changes what a Hew user sees adds its entries here, in
files of its own, so two pull requests never edit the same lines.

- `changes/<topic>.md` holds entries for [CHANGELOG.md](../CHANGELOG.md).
- `changes/<topic>.breaking.md` holds migration entries for
  [BREAKING.md](../BREAKING.md).

Name the file after the change, not after a pull request number. Put each entry
under the heading it belongs to in the finished document:

```markdown
### Fixed

- `hew fmt` keeps the blank line before a trailing comment.
```

A migration entry may also name a topic, such as
`#### Actors and concurrency`, under its part:

````markdown
### Source changes

#### Standard library API

**`text.chars()` is now `text.iter()`.** The iterator still yields `char`.

```hew
for c in text.iter() { print(c); }
```
````

`CHANGELOG.md` takes `Added`, `Changed`, `Changed (breaking)`, `Deprecated`,
`Removed`, `Fixed`, `Security` and `Documentation`. `BREAKING.md` takes
`Source changes`, `Behaviour changes` and
`Native, ABI and wire changes`. Write links relative to this directory, such as
`../docs/linking.md`.

`make changes-check` validates the files. At a release, `make changes` moves
every entry into the two documents' unreleased sections and deletes the files.
