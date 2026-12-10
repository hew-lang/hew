# E_WILDCARD_VALUE

`_` was used as a value.

`_` discards: it can stand for a binding or pattern you do not need, but it
holds no value, so it cannot be read or passed as an argument.

## Example

```hew,compile_fail
fn show(n: i64) { println(n); }

fn main() {
    show(_);
}
```

## How to fix

Pass a real value.

```hew
fn show(n: i64) { println(n); }

fn main() {
    show(0);
}
```
