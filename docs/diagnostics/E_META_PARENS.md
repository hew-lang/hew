# E_META_PARENS

`with` requires parentheses around the metadata bindings.

The parentheses separate the binding list from the block that uses it.
They are required even when there is only one key.

## Example

```hew,compile_fail
const TENANT: MetaKey<i64> = MetaKey.new();

fn main() {
    with TENANT: 7 { println("request"); }
}
```

## How to fix

Put the opening parenthesis after `with` and the closing parenthesis
after the last value. Leave the block outside the parentheses.

```hew
const TENANT: MetaKey<i64> = MetaKey.new();

fn main() {
    with (TENANT: 7) { println("request"); }
}
```
