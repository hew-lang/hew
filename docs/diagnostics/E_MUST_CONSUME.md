# E_MUST_CONSUME

A `#[linear]` value reached the end of its scope without being consumed.

A `#[linear]` type, such as a transaction that must be committed or rolled
back, cannot be dropped silently. Every path must pass it to a `consume`
parameter or call one of its `consume self` methods before the binding goes out
of scope or is overwritten.

## Example

```hew,compile_fail
#[linear]
type Tx { label: string; }

impl Tx {
    fn commit(consume self) { println(f"commit {self.label}"); }
}

fn main() {
    let tx = Tx { label: "order" };
    println(tx.label);
}
```

## How to fix

Finish the value explicitly on every path.

```hew
#[linear]
type Tx { label: string; }

impl Tx {
    fn commit(consume self) { println(f"commit {self.label}"); }
}

fn main() {
    let tx = Tx { label: "order" };
    println(tx.label);
    tx.commit();
}
```
