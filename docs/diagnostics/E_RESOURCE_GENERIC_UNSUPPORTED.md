# E_RESOURCE_GENERIC_UNSUPPORTED

A generic opaque type is declared `#[resource]` or `#[linear]`.

An opaque resource is released by native code that knows its layout. A generic
opaque type has a different instance for each type argument, and there is no
way to release each one.

## Example

```hew,compile_fail
#[resource]
#[opaque]
type Handle<T> {}

impl<T> Handle<T> {
    fn close(consume self) {}
}

fn main() {}
```

## How to fix

Declare one opaque resource type per concrete use, or wrap the opaque handle in
an ordinary generic type.
