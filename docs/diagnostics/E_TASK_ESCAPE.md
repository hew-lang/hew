# E_TASK_ESCAPE

A task handle would leave the scope that started it.

The scope joins its children before it finishes. Returning a handle or
sending it to an actor would let another part of the program use it after
that point. The same rule applies to a closure or record holding the handle.

## Example

```hew,compile_fail
fn main() {
    let answer = scope {
        let task = fork { 42 };
        task
    };
    let _ = answer;
}
```

## How to fix

Await the task within the scope and pass on its result.

```hew
fn main() {
    let answer = scope {
        let task = fork { 42 };
        await task
    };
    println(answer);
}
```
