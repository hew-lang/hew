# E_ABANDON_MOVES_SELF

An abandonment action moves `self` whole.

The `#[on(abandon)]` method is the last thing that happens to the value, so it
may read `self` or take it apart, but not hand it on to a call, another value,
another consuming method or `abandon`.

## Example

```hew,compile_fail
#[linear]
type Tx { id: i64; }

impl Tx {
    fn commit(consume self) { println(f"commit {self.id}"); }

    #[on(abandon)]
    fn rollback(consume self) { self.commit(); }
}

fn main() {
    abandon(Tx { id: 1 });
}
```

## How to fix

Do the work on the fields directly.

```hew
#[linear]
type Tx { id: i64; }

impl Tx {
    fn commit(consume self) { println(f"commit {self.id}"); }

    #[on(abandon)]
    fn rollback(consume self) { println(f"rollback {self.id}"); }
}

fn main() {
    abandon(Tx { id: 1 });
}
```
