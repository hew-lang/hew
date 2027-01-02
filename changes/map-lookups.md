### Changed

- Looking up a key in a `HashMap` or `HashSet` is faster: two to three times for number keys and twice for short text keys. Large maps with text or `bytes` keys gain as well, because a search no longer reads each wrong key it passes.
