# E_RESOURCE_TRAIT_CLOSE

A trait impl supplies a reserved `close` method.

## Example

```hew,compile_fail
#[resource]
type Port {}
impl Port { fn close(consume self) {} }

trait Shutdown { fn close(self); }
impl Shutdown for Port { fn close(self) {} }

fn main() {}
```

## How to fix

On a `#[resource]`, `#[opaque]` or `#[linear]` type, declare `close` in an
inherent impl only. Give the trait operation a different name.
