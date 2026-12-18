# E_RUNTIME_HOOK_SUSPENDS

A method called by the runtime may suspend.

The runtime can call `Hash`, `Eq`, `Ord`, `PartialOrd`, `Display`, `Clone` and
the `encode` and `decode` methods of `std.stream.Codec` where the caller
cannot wait. The same rule applies to the arithmetic traits `Add`, `Sub`,
`Neg`, `Mul`, `Div`, `Rem`, `MulBy<N>` and `DivBy<N>`. The checker reports
the wait at the impl, even if a helper suspends or the program never uses
the hook.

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
