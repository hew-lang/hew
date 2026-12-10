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

Make the field's type `Option<T>`, or remove `optional`.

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
