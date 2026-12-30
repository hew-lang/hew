### Fixed

- An actor with a heap limit no longer crashes with `HeapExceeded` far below
  that limit when a value from another actor arrives at an address the actor
  has just freed, as while it pushes into a `json.Value` or grows a vector.
