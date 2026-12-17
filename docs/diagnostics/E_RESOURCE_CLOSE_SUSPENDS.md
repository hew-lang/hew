# E_RESOURCE_CLOSE_SUSPENDS

A `close` method or `#[on(abandon)]` action may suspend.

The compiler checks the body of `close` on a `#[resource]`, `#[opaque]` or
`#[linear]` type and the abandonment action of a `#[linear]` type. The check
includes the functions they call.

## Example

```hew,compile_fail
#[resource]
type Session {}
impl Session {
    fn close(consume self) { sleep(1ms); }
}
fn main() {}
```

## How to fix

Move the wait to an explicit operation such as `finish`. A linear type can
wait in a consuming method. Keep its abandonment action ready to release
the value on a fault or cancellation.
