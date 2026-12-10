# E_OPAQUE_TYPE_SHAPE

An `#[opaque]` type declared fields.

An `#[opaque]` type stands for a handle owned by foreign code, such as a C
library's object. Hew never sees inside it, so it has no fields: its values
come only from `extern` functions.

## Example

```hew,compile_fail
#[opaque]
type Handle { fd: i64; }

fn main() {}
```

## How to fix

Leave the body empty. If the type needs fields, it is an ordinary type and
should not be `#[opaque]`.

```hew
#[opaque]
type Handle {}

fn main() {}
```
