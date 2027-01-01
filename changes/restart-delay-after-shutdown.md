### Changed (breaking)

- A restart delay (`backoff`) no longer keeps a program running after a shutdown
  request, such as SIGTERM, unless other work is still going on. A service whose
  child kept failing in `init` under a long backoff used to ignore SIGTERM until
  the restart budget was spent. The child's crash then makes the program exit 1.
