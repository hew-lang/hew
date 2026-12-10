# E_DEFERRED_DECL_PATTERN

A declaration without a value used a pattern instead of a single name.

`let name: Type;` declares a variable that is assigned later. Only a single
name can be declared this way, because there is no value yet to destructure.

## Example

```hew,compile_fail
fn main() {
    let (a, b): (i64, i64);
    a = 1;
}
```

## How to fix

Declare each variable separately, or give the declaration its value.

```hew
fn main() {
    let a: i64;
    let b: i64;
    a = 1;
    b = 2;
    println(a + b);
}
```
