### Changed

- A forked task that waits, for example in `sleep` or an actor call, takes about a third of the memory while it waits: 24 MB instead of 65 MB for 10,000 tasks. This holds when the function that waits is called only from tasks, and not in a loop.
