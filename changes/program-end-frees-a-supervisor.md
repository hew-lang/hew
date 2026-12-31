### Fixed

- A program that ended while one of its supervisors was still stopping could
  read an actor that the supervisor had just freed.
