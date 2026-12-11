# E_DEFER_ESCAPE

`return`, `break`, `continue` or `?` tries to leave a `defer` body.

A `defer` body runs while its scope is already exiting, so it must finish on
its own. It cannot return from the function, jump out of a loop, or propagate
an error to the surrounding code.

## Example

```hew,compile_fail
fn main() {
    defer {
        return;
    }
    println("working");
}
```

## How to fix

Keep the deferred work self-contained, and handle errors inside it.

```hew
fn main() {
    defer {
        println("cleaned up");
    }
    println("working");
}
```
