# E_SUPERVISOR_BACKOFF_TYPE

A supervisor's `backoff:` clause is not a restart backoff policy.

`backoff:` says how long to wait before restarting a child. It takes a
`std.restart.Backoff` value, built with `restart.immediate()` or
`restart.exponential(initial: ..., maximum: ...)`.

## Example

```hew,compile_fail
actor Worker {
    receive fn work() {}
}

supervisor Pool {
    child worker: Worker backoff: 5;
}

fn main() {}
```

## How to fix

Build the policy with `std.restart`.

```hew
import std.restart;

actor Worker {
    receive fn work() {}
}

supervisor Pool {
    child worker: Worker backoff: restart.exponential(initial: 100ms, maximum: 5s);
}

fn main() {}
```
