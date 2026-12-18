# E_WIRE_OPTIONAL_REQUIRES_OPTION

A `#[wire]` field is marked `optional` but its type is not an `Option`.

An `optional` wire field may be missing from a message. When it is, it decodes
as `None`, so its type must be `Option<T>`.

## Example

```hew,compile_fail
#[wire]
type User {
    id: u64 @1;
    nickname: string @2 optional;
}

fn main() {}
```

## How to fix

When adding a field to a published schema, use `Option<T>` and mark it
`optional` at a fresh tag. Older writers can then omit the field. Removing
`optional` makes a field required, even if its type is `Option<T>`.

Check the change with `hew wire check current.hew --against published.hew`.
Changing the presence rule of an existing field fails this check. If you
remove an optional field, reserve its tag with a declaration such as
`reserved @2;`.

```hew
#[wire]
type User {
    id: u64 @1;
    nickname: Option<string> @2 optional;
}

fn main() {
    let u = User { id: 1, nickname: .None };
    println(u.id);
}
```
