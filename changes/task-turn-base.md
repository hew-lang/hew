### Changed

- Tasks and root turns executed directly on a worker fiber now record their base return site once instead of performing a full DWARF stack walk on every new task turn, cutting total instruction count by ~20% on concurrent HTTP/task workloads while preserving the full frame walk for every nested or callback caller.
