# E_UNKNOWN_ATTRIBUTE

An attribute is unknown or appears in the wrong place.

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

Check the spelling and where the attribute is allowed. For example, `#[test]`
belongs on a free function. A modifier such as `#[ignore]` needs `#[test]`
or `#[bench]` on that same function. If the attribute names a macro, import
the macro. Remove an attribute you do not need.

```hew
fn helper() -> i64 {
    1
}

fn main() {
    println(helper());
}
```
