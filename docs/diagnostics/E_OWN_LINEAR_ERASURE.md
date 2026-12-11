# E_OWN_LINEAR_ERASURE

A linear value was erased into a type whose drop would release it.

A `dyn Trait` value releases what it holds when it is dropped, overwritten or
cleared out of a collection, and its methods cannot name the concrete type's
consuming call. A linear value must be consumed by an explicit call on every
normal path, so it cannot become a trait object: not in a `let`, an argument,
a return, a collection element, or an error raised into `fails dyn Error`.
The refusal applies in each generic instantiation too.

A generator whose frame can hold a linear value, and a closure that captures
one, are linear themselves. A plain `Generator<Y, R>` or `fn(...)` parameter,
field or element type records neither, so such a generator or closure cannot
be passed or stored as one.

## Example

```hew,compile_fail
#[linear]
type Tx { id: i64; }

impl Tx {
    fn commit(consume self) { println(f"commit {self.id}"); }

    #[on(abandon)]
    fn rollback(consume self) { println(f"rollback {self.id}"); }
}

trait Named { fn name(self) -> string; }

impl Named for Tx {
    fn name(self) -> string { f"tx {self.id}" }
}

fn main() {
    let named: dyn Named = Tx { id: 1 };
    println(named.name());
}
```

## How to fix

Keep the concrete type, or an enum of the linear types a site accepts, so the
consuming call stays reachable.

```hew
#[linear]
type Tx { id: i64; }

impl Tx {
    fn commit(consume self) { println(f"commit {self.id}"); }

    #[on(abandon)]
    fn rollback(consume self) { println(f"rollback {self.id}"); }
}

trait Named { fn name(self) -> string; }

impl Named for Tx {
    fn name(self) -> string { f"tx {self.id}" }
}

fn main() {
    let tx = Tx { id: 1 };
    println(tx.name());
    tx.commit();
}
```
