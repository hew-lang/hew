# E_LINEAR_DUPLICATE_ABANDON

A `#[linear]` type marks more than one abandonment action.

An implicitly released value runs exactly one action, so a type marks one
method `#[on(abandon)]`.

## Example

```hew,compile_fail
#[linear]
type Tx { id: i64; }

impl Tx {
    #[on(abandon)]
    fn rollback(consume self) { println(f"rollback {self.id}"); }

    #[on(abandon)]
    fn cancel(consume self) { println(f"cancel {self.id}"); }
}

fn main() {
    abandon(Tx { id: 1 });
}
```

## How to fix

Keep the marker on the one method that discards the value.

```hew
#[linear]
type Tx { id: i64; }

impl Tx {
    #[on(abandon)]
    fn rollback(consume self) { println(f"rollback {self.id}"); }

    fn cancel(consume self) { println(f"cancel {self.id}"); }
}

fn main() {
    abandon(Tx { id: 1 });
}
```
