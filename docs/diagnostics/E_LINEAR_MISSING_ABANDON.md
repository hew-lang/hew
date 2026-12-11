# E_LINEAR_MISSING_ABANDON

A `#[linear]` type does not mark its abandonment action.

A linear value is released implicitly only by a fault, a cancellation or an
undelivered message. Each `#[linear]` type marks one inherent
`#[on(abandon)] fn name(consume self)` method returning unit, which runs then
and when `abandon(value)` discards the value.

## Example

```hew,compile_fail
#[linear]
type Tx { id: i64; }

impl Tx {
    fn commit(consume self) { println(f"commit {self.id}"); }
}

fn main() {
    let tx = Tx { id: 1 };
    tx.commit();
}
```

## How to fix

Mark the method that discards the value, usually `rollback`, `cancel` or
`discard`.

```hew
#[linear]
type Tx { id: i64; }

impl Tx {
    fn commit(consume self) { println(f"commit {self.id}"); }

    #[on(abandon)]
    fn rollback(consume self) { println(f"rollback {self.id}"); }
}

fn main() {
    let tx = Tx { id: 1 };
    tx.commit();
}
```
