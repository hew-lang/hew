# E_RESERVED_NAME

A reserved word was used as a name.

Keywords such as `match`, `with`, `actor` and `type` cannot name a function, type,
variable or field.

## Example

```hew,compile_fail
fn match(n: i64) -> i64 { n }

fn main() {}
```

## How to fix

Choose another name.

```hew
fn matches(n: i64) -> i64 { n }

fn main() { println(matches(1)); }
```
