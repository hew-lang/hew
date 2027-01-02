### Changed

- A forked task that waits, for example in `sleep` or an actor call, takes about a third of the memory while it waits: 24 MB instead of 65 MB for 10,000 tasks. This holds when the function that waits is called only by name from tasks, is not called in a loop, and has no loop of its own that runs without waiting.
