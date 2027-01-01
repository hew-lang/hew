### Fixed

- Stopping thousands of dynamic children that had crashed, while a slow `init`
  held up their restarts, took time that grew with the square of their number.
