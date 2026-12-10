# E_OPTIONAL_CHAIN_NOT_OPTION

`?.` was used on a value that is not an `Option`.

`value?.member` reads a member only when an `Option` holds a value. Any other
value is always present, so use plain `.`.

## Example

```hew,compile_fail
fn main() {
    let name = "hew";
    println(name?.len());
}
```

## How to fix

Use `.` on values that are not optional.

```hew
fn main() {
    let name = "hew";
    println(name.len());
}
```
