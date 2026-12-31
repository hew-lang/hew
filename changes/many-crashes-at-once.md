### Fixed

- A program recovers from any number of crashes that wait for their restart at
  the same time. From the 65th on, each such crash counted as unrecovered, so
  the program exited 1 although every child came back.
