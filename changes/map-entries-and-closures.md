### Changed

- Updating a map entry in place (`m[k] += 1`, `m[k].field = ...`, `HashMap.update`) is faster when no other value shares the map.
- Creating and releasing closures costs less, most of all closures that capture nothing. Counting words with `HashMap.update` takes about 16% fewer instructions.
