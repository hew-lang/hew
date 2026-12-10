# E_RECEIVER_AMBIGUOUS

A binding in a consuming method may hold either the receiver or another
linear value where a call can fail.

A fault inside a type's own consuming method does not abandon that receiver
again, but it does abandon any other linear value. When one binding could hold
either, the compiler cannot tell which release a fault owes.

## Example

```hew,compile_fail
#[linear]
type Tx { id: i64; }

fn check(id: i64) {
    if id < 0 {
        panic("negative");
    }
}

impl Tx {
    fn commit(consume self) { println(f"commit {self.id}"); }

    fn merge(consume self, consume other: Tx) {
        let kept = if self.id > other.id { self } else { other };
        check(kept.id);
        kept.commit();
    }

    #[on(abandon)]
    fn rollback(consume self) { println(f"rollback {self.id}"); }
}

fn main() {
    Tx { id: 1 }.merge(Tx { id: 2 });
}
```

## How to fix

Keep the receiver and the other value in separate bindings, or finish the
choice before the call that can fail.

```hew
#[linear]
type Tx { id: i64; }

fn check(id: i64) {
    if id < 0 {
        panic("negative");
    }
}

impl Tx {
    fn commit(consume self) { println(f"commit {self.id}"); }

    fn merge(consume self, consume other: Tx) {
        check(self.id);
        check(other.id);
        if self.id > other.id {
            self.commit();
            abandon(other);
        } else {
            other.commit();
            abandon(self);
        }
    }

    #[on(abandon)]
    fn rollback(consume self) { println(f"rollback {self.id}"); }
}

fn main() {
    Tx { id: 1 }.merge(Tx { id: 2 });
}
```
