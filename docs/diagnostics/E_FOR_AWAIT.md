# E_FOR_AWAIT

A loop was written `for await`.

A `for` loop already waits for each item of a stream or generator in turn, so
there is no separate `for await` form.

## Example

```hew,compile_fail
fn main() {
    let items = [1, 2, 3];
    for await item in items { println(item); }
}
```

## How to fix

Remove `await`.

```hew
fn main() {
    let items = [1, 2, 3];
    for item in items { println(item); }
}
```
