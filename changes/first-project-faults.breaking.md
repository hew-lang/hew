### Behaviour changes

- `hew eval` with lines piped into its prompt exits 1 when one of them failed,
  where it exited 0. The lines after it still run. A script that expects some
  lines to fail can ignore the status.
