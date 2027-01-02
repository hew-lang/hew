### Changed

- Swapping list elements, assigning to a field of a list element (`v[i].field = x`, `v[i].count += 1`), and `bytes` `push` and index assignment are faster, by 2 to 15 times in loops that do little else. A Dijkstra search ran 1.8 times as fast and an LRU cache 1.5 times.
