### Behaviour changes

- After `main` has returned, a program that only the shutdown can still move
  announces it and ends. It used to wait for a request from outside, such as
  Ctrl-C, if what remained was a call to an actor in `os.wait_for_shutdown()`
  or the requested stop of a supervisor with a child there. The caller gets its
  answer and the stop finishes. A server in `accept()`, a timer or a signal
  subscription still keeps the program running. To keep one running with none
  of these, wait at the end of `main` with `os.wait_for_shutdown();`.
