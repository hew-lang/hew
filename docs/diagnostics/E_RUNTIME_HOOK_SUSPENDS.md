# E_RUNTIME_HOOK_SUSPENDS

A method called by the runtime may suspend.

The runtime can call `Hash`, `Eq`, `Ord`, `PartialOrd`, `Display`, `Clone` and
the `encode` and `decode` methods of `std.stream.Codec` where the caller
cannot wait. The checker reports the wait at the impl.

## Example

```hew,compile_fail
type Key { id: i64; }
impl Hash for Key {
    fn hash(self) -> i64 { sleep(1ms); self.id }
}
fn main() {}
```

## How to fix

Do any waiting work before constructing the value. For example, obtain a
label from an actor first and have `Display.fmt` return the stored label.
