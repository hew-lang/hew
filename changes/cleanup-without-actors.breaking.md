### Behaviour changes

#### Runtime

**Ctrl-C and SIGTERM run cleanup in a program without actors.** Such a program
used to end at once, by the signal, with no `defer` or `close` run. Its `main`
now ends where it waits or at its next loop check, and its cleanup runs. After
SIGTERM the process then exits with its own status, 0 for an ordinary `main`,
where a supervisor used to see it killed by the signal. A program with nothing
to clean up still ends by the signal.
