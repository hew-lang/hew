### Fixed

- A program that ends while another thread stops a supervisor no longer waits
  forever for that supervisor. The stop could hand its last work to the
  scheduler just as the scheduler's threads left.
- Ending the runtime frees an actor that was still waiting for its turn when
  the scheduler's threads left. It was reported as non-quiescent and leaked.
