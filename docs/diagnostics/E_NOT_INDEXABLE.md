# E_NOT_INDEXABLE

`[]` is used on a value that does not support indexing.

Indexing works on arrays, `Vec`, tuples (with a constant index) and types
that implement `Index`. Maps are read with `.get(key)` because a key may be
missing. A supervisor's `children` set has no index. Start a member
with `spawn` on the set and keep the handle that it returns.

## Example

```hew,compile_fail
fn main() {
    let count = 10;
    println(count[0]);
}
```

## How to fix

Index a collection, or use the type's own accessor.

```hew
fn main() {
    let counts = [10, 20, 30];
    println(counts[0]);
}
```
