# E_RANGE_PATTERN

A range or literal pattern cannot match values of the type being matched.

Range patterns match integers and `char`. A literal or range in a pattern must
fit the scrutinee's type: a negative literal never matches an unsigned value,
a value outside the type's range never matches, and an empty range such as
`5..=1` matches nothing.

## Example

```hew,compile_fail
fn main() {
    let level: u8 = 3;
    match level {
        -1 => println("unset"),
        _ => println(level),
    }
}
```

## How to fix

Use literals and ranges that the type can hold.

```hew
fn main() {
    let level: u8 = 3;
    match level {
        0 => println("unset"),
        _ => println(level),
    }
}
```
