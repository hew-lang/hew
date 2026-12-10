# E_UNKNOWN_ATTRIBUTE

An attribute is not defined.

An attribute such as `#[test]` or `#[resource]` must be one that Hew defines,
or an attribute macro in scope. This is often a misspelling, or an attribute
from another language.

## Example

```hew,compile_fail
#[inline_always]
fn helper() -> i64 {
    1
}

fn main() {
    println(helper());
}
```

## How to fix

Remove the attribute, fix its spelling, or import the macro that defines it.

```hew
fn helper() -> i64 {
    1
}

fn main() {
    println(helper());
}
```
