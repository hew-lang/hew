# E_SHUTDOWN_ARG

`shutdown` was called with an argument it does not take.

`shutdown` ends the program. It takes only the labelled arguments `within:`, a
duration to wait for actors to stop, and `code:`, the exit code, each at most
once. Remove any type arguments from the call.

## Example

```hew,compile_fail
fn main() {
    shutdown(5s);
}
```

## How to fix

Label the arguments.

```hew
fn main() {
    println("finishing");
    shutdown(within: 5s, code: 0);
}
```
