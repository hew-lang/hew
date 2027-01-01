### Changed

- `hew pkg install` tries lower versions when the highest ones do not fit together, and refuses a graph only when no combination of versions fits. Before, it stopped at the first conflict, and it could also refuse a graph because of a requirement made by a version it did not choose. The answer no longer depends on the order of the downloads.

### Changed (breaking)

- `hew pkg install` refuses every set of packages that depend on each other in a circle. It missed some circles that go through an optional dependency. See BREAKING.md.
