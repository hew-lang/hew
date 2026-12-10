# E_LINEAR_NO_CONSUMING_METHODS

A `#[linear]` type has no method that consumes it.

A linear value must be used up exactly once, by a method that takes `consume
self`. Without one, no value of the type could ever be finished.

## Example

```hew,compile_fail
#[linear]
type Ticket {
    id: i64;
}

impl Ticket {
    fn id(self) -> i64 { self.id }
}

fn main() {}
```

## How to fix

Add at least one method that takes `consume self`.

```hew
#[linear]
type Ticket {
    id: i64;
}

impl Ticket {
    fn redeem(consume self) -> i64 { self.id }
}

fn main() {
    let t = Ticket { id: 7 };
    println(t.redeem());
}
```
