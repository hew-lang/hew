# E_SUPERVISOR_SET_AFFINE_KEY

A restartable children set needs copyable keys.

The supervisor reuses each member’s keys every time it restarts that
member. A resource has only one owner, so it cannot be copied for replay.

## Example

```hew,compile_fail
#[resource]
type Ticket {
    id: i64;
}

impl Ticket {
    fn close(consume self) {}
}

actor Worker {
    let ticket: Ticket;
    receive fn read() -> i64 { ticket.id }
}

supervisor Farm {
    children workers: Worker restart: transient;
}

fn main() {}
```

## How to fix

Use a temporary set so the keys move into the member once.

```hew
#[resource]
type Ticket {
    id: i64;
}

impl Ticket {
    fn close(consume self) {}
}

actor Worker {
    let ticket: Ticket;
    receive fn read() -> i64 { ticket.id }
}

supervisor Farm {
    children workers: Worker restart: temporary;
}

fn main() {}
```
