# E_DEFER_SUSPENDS

A `defer` body might suspend.

Deferred code runs while its scope is being left, including on the way out of
a failure. It must finish without waiting: it cannot `await`, ask an actor
and wait for the reply, sleep, or call a function that might do any of these.

## Example

```hew,compile_fail
fn main() {
    defer { sleep(1ms); }
    println("done");
}
```

## How to fix

Do the waiting work before the end of the scope, and keep `defer` for
cleanup that finishes immediately.

```hew
fn main() {
    sleep(1ms);
    defer { println("cleaned up"); }
    println("done");
}
```
