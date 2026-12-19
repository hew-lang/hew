# E_META_SCHEMA

A metadata key needs a value type that is `Send` and wire-encodable.

The type in `MetaKey<T>` fixes the value type for both local and remote
calls. Each value must be safe to send and have a wire encoding.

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

If the key is valid but the value in `with` has the wrong type, see
[`E_TYPE_MISMATCH`](E_TYPE_MISMATCH.md).
