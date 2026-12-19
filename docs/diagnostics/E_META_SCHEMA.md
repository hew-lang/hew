# E_META_SCHEMA

A metadata value must be Send and match its key’s wire schema.

The type in `MetaKey<T>` fixes the value type for both local and remote
calls. Each value must be safe to send and have a wire encoding.

## Example

```hew,compile_fail
const TENANT: MetaKey<i64> = MetaKey.new();

fn main() {
    with TENANT: "seven" { println("request"); };
}
```

## How to fix

Pass a value of the declared type, such as `with TENANT: 7 { ... }`.
For a record or enum, give its members stable wire tags and mark the
declaration `#[wire]`. Rebuild peers with the same key declaration and
compatible wire schema.
