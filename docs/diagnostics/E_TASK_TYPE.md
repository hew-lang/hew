# E_TASK_TYPE

`Task<T>` was written as a type.

A task's handle comes from `let name = fork expression`, and its type is
inferred there. It cannot be named in an annotation, a parameter, a field or
a return type, because a task must be awaited inside the `scope` that
started it and cannot be passed elsewhere.

## Example

```hew,compile_fail
fn main() {
    scope {
        let task: Task<i64> = fork { 1 };
    }
}
```

## How to fix

Leave the binding unannotated and `await` it inside the same `scope`.

```hew
fn main() {
    let total = scope {
        let task = fork { 40 + 2 };
        await task
    };
    println(total);
}
```
