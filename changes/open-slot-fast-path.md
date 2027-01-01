### Changed

- In-place map updates (`m[k] += 1`, `m[k].field = ...`, and `HashMap.update`) on unshared maps skip the detach check and run about 11% faster in counting loops.
