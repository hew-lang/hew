### Fixed

- When native code crashes a handler that holds a generator from another actor,
  and a task of that generator still runs, the program now stops with a clear
  message, as it does for the handler's own generators. Such a task could go on
  with memory that the crashed actor had freed.
- An actor that has passed its generator on before such a crash no longer takes
  the whole program down with it.
