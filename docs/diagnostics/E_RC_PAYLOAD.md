# E_RC_PAYLOAD

An `Rc` needs a concrete payload that the last owner can release.

An unconstrained type parameter could stand for a linear value that
must be consumed explicitly.

## Example

```hew,compile_fail
fn share<T>(value: T) -> Rc<T> {
    Rc.new(value)
}

fn main() {
    let _ = share(42);
}
```

## How to fix

Choose a concrete type before creating the handle. Keep linear values
outside the shared data and share an identifier if necessary.

```hew
fn share(value: i64) -> Rc<i64> {
    Rc.new(value)
}

fn main() {
    let _ = share(42);
}
```
