### Behaviour changes

#### Runtime

**A signal no longer waits for standard input.** After SIGINT or SIGTERM, a
program whose remaining work only waits for a line of standard input cancels
that wait and stops; it used to stay open until the input arrived. A program
that has called `os.wait_for_shutdown()`, or that takes the signal itself with
`os.shutdown_signal()`, still waits for its input.
