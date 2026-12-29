# E_META_SCHEMA

A metadata key needs a value type that is `Send`, wire-encodable and free of
two payload types with one name.

The type in `MetaKey<T>` fixes the value type for both local and remote
calls. Each value must be safe to send and have a wire encoding. Its schema
names each payload type by its declaration name, without its module, so a
value type that reaches two types with one name, such as `orders.Event` and
`audit.Event`, is refused as an ambiguous wire name.

## Example

```hew,compile_fail
type Label {
    text: string;
}

const LABEL: MetaKey<Label> = MetaKey.new();

fn main() {}
```

## How to fix

For a record or enum, give its members stable wire tags and mark the
declaration `#[wire]`. Rebuild peers with the same key declaration and
compatible wire schema.

```hew
#[wire]
type Label {
    text: string @1;
}

const LABEL: MetaKey<Label> = MetaKey.new();

fn main() {
    with (LABEL: Label { text: "west" }) { println("request"); };
}
```

For an ambiguous wire name, give the payload types distinct declaration
names. A type from a dependency cannot be renamed: declare a `#[wire]` type of
your own with the same fields and convert to and from the dependency's type
where the key is bound and read. A record that only holds the dependency's
type as a field still reaches it.

If the key is valid but the value in `with` has the wrong type, see
[`E_TYPE_MISMATCH`](E_TYPE_MISMATCH.md).
