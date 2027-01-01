### Fixed

- A function that passes a closure or a `dyn` value to an actor and waits
  nowhere else compiles. It stopped with "resumable destruction lacks caller
  continuation".
