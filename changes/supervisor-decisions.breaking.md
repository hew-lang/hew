### Behaviour changes

#### Actors and concurrency

**A `children` member whose supervisor is being replaced answers `Dead`.** It
used to answer `Restarting`, although it never comes back. Start a new member
in the set of the new supervisor.
