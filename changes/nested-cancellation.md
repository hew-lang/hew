### Fixed

- Nested scopes and generators cost the same at every depth. Each level used to
  subscribe to the cancellation of every enclosing level, so a nest of N levels
  did N squared work: 400 nested scopes that each fork a task took 147 million
  instructions and now take 9 million. An authored `Clone` that enters a scope
  at each link no longer pays for every level it is nested in.
- A `scope ... handle failure` in a branch that is not taken costs nothing. A
  function that contained one used to open a scope on every call.
- On Linux before 6.13, every coroutine stack has a guard page while the
  process has memory mappings to spare, up to an eighth of
  `vm.max_map_count` stacks. Only the first of each 64 stacks had one.
