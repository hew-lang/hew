# E_SELECT_ARM

A `select` needs at least one source or timer arm and waits for its sources itself.

A source can be a task, a function or actor call, or a stream receive.
An `after` arm supplies a timer. A plain value offers nothing to wait for,
and writing `await` on a task would wait before the selection.

## Example

```hew,compile_fail
fn main() {
    let task = fork { 42 };
    let answer = select {
        value from await task => value,
        after 1s => 0,
    };
    println(answer);
}
```

## How to fix

Give the arm the task handle directly.

```hew
fn main() {
    let task = fork { 42 };
    let answer = select {
        value from task => value,
        after 1s => 0,
    };
    println(answer);
}
```
