# E_IS_VALUE_TYPE

`is` was used to compare values instead of handles.

`is` asks whether two handles, such as actor references, refer to the same
thing. Values like numbers, strings and records have no identity, only
contents.

## Example

```hew,compile_fail
fn main() {
    let a = 1;
    let b = 1;
    println(a is b);
}
```

## How to fix

Compare values with `==`.

```hew
fn main() {
    let a = 1;
    let b = 1;
    println(a == b);
}
```
