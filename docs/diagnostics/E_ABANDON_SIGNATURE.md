# E_ABANDON_SIGNATURE

An `#[on(abandon)]` method has the wrong signature.

The abandonment action takes the value by `consume self`, has no other
parameters and returns unit, because a fault or cancellation runs it with
nothing to pass and nowhere to return a result.

## Example

```hew,compile_fail
#[linear]
type Tx { id: i64; }

impl Tx {
    #[on(abandon)]
    fn rollback(consume self, reason: string) { println(f"{reason} {self.id}"); }
}

fn main() {
    abandon(Tx { id: 1 });
}
```

## How to fix

Take only `consume self` and return nothing.

```hew
#[linear]
type Tx { id: i64; }

impl Tx {
    #[on(abandon)]
    fn rollback(consume self) { println(f"rollback {self.id}"); }
}

fn main() {
    abandon(Tx { id: 1 });
}
```
