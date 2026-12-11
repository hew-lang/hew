# E_SUPERVISOR_TEMPORARY_BACKOFF

A supervisor child that is never restarted declares a restart backoff.

A `restart: temporary` child is not restarted when it stops, so a `backoff:`
for its restarts would never be used.

## Example

```hew,compile_fail
import std.restart;

actor Worker {
    receive fn work() {}
}

supervisor Pool {
    child worker: Worker restart: temporary backoff: restart.immediate();
}

fn main() {}
```

## How to fix

Remove the `backoff:` clause, or use `restart: transient` if the child should
be restarted after it fails.

```hew
import std.restart;

actor Worker {
    receive fn work() {}
}

supervisor Pool {
    child worker: Worker restart: transient backoff: restart.immediate();
}

fn main() {}
```
