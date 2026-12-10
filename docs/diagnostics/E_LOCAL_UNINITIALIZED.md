# E_LOCAL_UNINITIALIZED

A local was used before it was given a value.

`let name: T;` declares a local without a value. Reading it, or storing into
one of its fields or elements, needs a whole value first.

## Example

```hew,compile_fail
fn main() {
    let total: i64;
    println(total);
}
```

## How to fix

Give the local a value before using it, usually where it is declared.

```hew
fn main() {
    let total: i64 = 0;
    println(total);
}
```
