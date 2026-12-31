### Fixed

- A debugger shows an actor's fields inside its handlers and a closure's
  captured values inside its body.
- Stepping through an unoptimized program stops once on each line and ends at
  the function's closing brace. It no longer returns to an earlier line or
  steps onto the next handler's declaration.
- A breakpoint on the first line of a handler is one location, and the resumed
  part of a function that waits is named after the function.
- A local that holds the result of a call that waits shows its value from the
  next line on, not one line later.
- Stepping past a `yield` leaves the generator instead of returning to its
  first line.
- With the Hew helper in gdb and lldb, a step out of a handler ends on the next
  line of the program that runs instead of in the runtime, and `step` goes into
  a closure instead of over it.
- Stepping through a closure whose last line only names a value no longer visits
  the closing brace before that line.
