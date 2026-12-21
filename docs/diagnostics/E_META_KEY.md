# E_META_KEY

Metadata requires a constant declared with `MetaKey.new()`.

Both `with` and `call.meta` use the identity of a constant declaration.
A local variable or string cannot identify a metadata entry. A record
literal such as `MetaKey {}` cannot create a key, even with a type annotation.

## Example

```hew,compile_fail
fn main() {
    let tenant = "tenant";
    with (tenant: 7) { println("request"); };
}
```

## How to fix

Declare the key once, with its value type. Import that declaration in each
module that sets or reads it.

```hew
const TENANT: MetaKey<i64> = MetaKey.new();

fn main() {
    with (TENANT: 7) { println("request"); };
}
```
