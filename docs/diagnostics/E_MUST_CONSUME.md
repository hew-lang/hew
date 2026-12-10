# E_MUST_CONSUME

A `#[linear]` value reached the end of its scope without being consumed.

A `#[linear]` type, such as a transaction that must be committed or rolled
back, cannot be dropped silently. Every path must pass it to a `consume`
parameter or call one of its `consume self` methods before the binding goes out
of scope or is overwritten. Only a fault or a cancellation releases it
implicitly, by running its `#[on(abandon)]` method.

The same applies to a linear value held inside another one: a consuming
method must consume each linear field of its receiver, and a stream or task
holding linear values must be read to its end, awaited or abandoned.

## Example

```hew,compile_fail
#[linear]
type Tx { label: string; }

impl Tx {
    fn commit(consume self) { println(f"commit {self.label}"); }

    #[on(abandon)]
    fn rollback(consume self) { println(f"rollback {self.label}"); }
}

fn main() {
    let tx = Tx { label: "order" };
    println(tx.label);
}
```

## How to fix

Finish the value explicitly on every path, or discard it with
`abandon(value)`, which runs its abandonment action.

```hew
#[linear]
type Tx { label: string; }

impl Tx {
    fn commit(consume self) { println(f"commit {self.label}"); }

    #[on(abandon)]
    fn rollback(consume self) { println(f"rollback {self.label}"); }
}

fn main() {
    let tx = Tx { label: "order" };
    println(tx.label);
    tx.commit();
}
```
