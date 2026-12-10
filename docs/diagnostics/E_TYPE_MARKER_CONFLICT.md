# E_TYPE_MARKER_CONFLICT

A type combined markers that describe different kinds of value.

`#[resource]` means a value is closed automatically when its owner goes away;
`#[linear]` means it must be finished explicitly; `#[wire]` describes data sent
between programs. A type can be only one of these.

## Example

```hew,compile_fail
#[resource]
#[linear]
type Ticket { id: i64; }

fn main() {}
```

## How to fix

Keep the marker that matches how the value is used.

```hew
#[linear]
type Ticket { id: i64; }

impl Ticket {
    fn redeem(consume self) { println(self.id); }

    #[on(abandon)]
    fn discard(consume self) {}
}

fn main() {
    let ticket = Ticket { id: 1 };
    ticket.redeem();
}
```
