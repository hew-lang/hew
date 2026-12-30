# E_LITERAL_OUT_OF_RANGE

A numeric literal or constant does not fit the required type.

A `u8` holds integers from 0 through 255. The same limit applies when a
later use of a binding determines its type.

## Example

```hew,compile_fail
fn main() {
    let count: u8 = 300;
    println(count);
}
```

## How to fix

Use a type that holds the value, or choose a value in the required range.
For a generic `Num` parameter, integer literals from 0 through 127 fit
every possible instance.

```hew
fn main() {
    let count: u16 = 300;
    println(count);
}
```
