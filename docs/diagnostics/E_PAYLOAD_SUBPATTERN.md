# E_PAYLOAD_SUBPATTERN

A tuple or record taken apart inside a variant's payload contains a pattern
that can fail to match.

Inside a payload, a tuple or record pattern may only bind names or use `_`.
Literals, nested variants, or-patterns and regular expressions there are not
supported yet.

## Example

```hew,compile_fail
fn describe(value: Option<(i64, bool)>) -> i64 {
    match value {
        .Some((1, true)) => 1,
        _ => 0,
    }
}

fn main() {
    println(describe(.Some((1, true))));
}
```

## How to fix

Bind the parts and test them in a guard.

```hew
fn describe(value: Option<(i64, bool)>) -> i64 {
    match value {
        .Some((n, flag)) if n == 1 && flag => 1,
        _ => 0,
    }
}

fn main() {
    println(describe(.Some((1, true))));
}
```
