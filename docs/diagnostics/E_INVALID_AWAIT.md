# E_INVALID_AWAIT

`await` is applied to something that is not a task.

`await` waits for a task started with `fork`. An ordinary call already waits
for its result, so `await` before it adds nothing, and other values have
nothing to wait for.

## Example

```hew,compile_fail
fn answer() -> i64 { 42 }

fn main() {
    let value = await answer();
    println(value);
}
```

## How to fix

Call the function directly, or `fork` it and `await` the task.

```hew
fn answer() -> i64 { 42 }

fn main() {
    let value = answer();
    println(value);
}
```
