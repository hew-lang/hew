### Changed (breaking)

- `stop` on a supervisor waits only for the crashes it met. A child that crashes
  later is not started again unless one of the restarts under way takes it
  along. Its crash then makes the program exit 1, and the report says why.
  Children that kept crashing used to hold the stop until the restart budget was
  spent.
