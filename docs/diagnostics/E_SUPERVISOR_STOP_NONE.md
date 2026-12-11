# E_SUPERVISOR_STOP_NONE

`stop: none` reads as "no limit", although a declaration named `none` is in
scope.

A child's `stop:` clause bounds how long it may take to shut down, and
`stop: none` means it has no bound. When a function or other declaration is
also called `none`, the clause still means no limit, which may not be what
was intended. This is reported as a warning.

## Example

```hew,compile_fail
actor Worker {
    receive fn work() {}
}

fn none() -> duration { 1s }

supervisor Pool {
    child worker: Worker stop: none;
}

fn main() {}
```

## How to fix

Call the function, as `stop: none()`, to bound the stop by its result, or
rename the declaration so `none` is unambiguous.

```hew
actor Worker {
    receive fn work() {}
}

fn grace() -> duration { 1s }

supervisor Pool {
    child worker: Worker stop: grace();
}

fn main() {}
```
