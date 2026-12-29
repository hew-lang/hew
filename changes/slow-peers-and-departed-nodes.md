### Fixed

- A node no longer keeps a record of released handles for every node that left
  the cluster while it held handles from it.
- A program that keeps publishing or withdrawing names no longer queues without
  limit for a peer that reads slowly. Such a peer loses its connection at 64 MiB
  unread, as it does for other notices, and gets the current names when it
  reconnects.
