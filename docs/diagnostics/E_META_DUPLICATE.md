# E_META_DUPLICATE

A metadata scope binds the same key twice.

The compiler checks the declaration behind each key. Two paths to the same
constant count as the same key, even when one uses an import alias.

## Example

```hew,compile_fail
const TENANT: MetaKey<i64> = MetaKey.new();

fn main() {
    with (TENANT: 7, TENANT: 9) { println("request"); };
}
```

## How to fix

Bind the key once. For a temporary override, put a second `with` inside
the first. Calls after the inner block then use the outer value again.

```hew
const TENANT: MetaKey<i64> = MetaKey.new();

fn main() {
    with (TENANT: 7) {
        with (TENANT: 9) { println("inner request"); };
        println("outer request");
    };
}
```
