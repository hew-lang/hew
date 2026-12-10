# E_DEFERRED_DECL_TYPE

A declaration without a value did not name its type.

When a variable is declared now and assigned later, there is no value to infer
its type from, so the declaration must state it.

## Example

```hew,compile_fail
fn main() {
    let total;
    total = 1;
    println(total);
}
```

## How to fix

Add the type, or assign the value in the declaration.

```hew
fn main() {
    let total: i64;
    total = 1;
    println(total);
}
```
