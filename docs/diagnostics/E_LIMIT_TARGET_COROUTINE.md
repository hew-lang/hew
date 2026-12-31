# E_LIMIT_TARGET_COROUTINE

The selected target cannot run actors, generators or concurrent tasks.

These features need a scheduler for the target architecture. Choose a
supported native target such as x86-64 or AArch64, or use the WASI runtime.
If the program only needs sequential computation, replace the concurrent
operation with a direct call.

## Example

This program needs a task scheduler even though it waits immediately.

```hew
fn answer() -> i64 { 42 }

fn main() {
    let task = fork answer();
    println(await task);
}
```

## How to fix

```hew
fn answer() -> i64 { 42 }

fn main() {
    println(answer());
}
```
