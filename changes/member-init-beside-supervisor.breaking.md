### Behaviour changes

#### Actors and concurrency

- **A set member's `init` runs beside its supervisor.** Starts no longer
  wait for one another's `init`, and a member joins its set when its own
  `init` returns, so members started together join in the order their
  starts finish, not the order they began. That order is the set's start
  order, which stopping reverses. A member whose `init` returns during a
  group restart joins the rebuilt group. Code that relied on one start
  finishing before the next began should wait for the first start's result.
