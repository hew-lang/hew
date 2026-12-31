### Changed

- A reply to a waiting actor or task wakes its worker thread only when that
  thread sleeps. Before, every reply made a system call.
