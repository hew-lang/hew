# E_TIMER_WAIT

A timer was told to wait when the mailbox is full.

The destination controls admission. A timer cannot force a full mailbox to
hold a delivery by selecting `.Wait`.

## Example

```hew,compile_fail
actor Worker {
    receive fn tick() {}
    receive fn run() {
        let _ = mailbox(self, after: 1s, on_full: .Wait).tick();
    }
}

fn main() {}
```

## How to fix

Leave out `on_full` to follow the destination's policy. With `overflow block`,
the timer holds the delivery until capacity frees up. Use `on_full: .Reject`
to discard the delivery if it would have to wait.

```hew
actor Worker {
    receive fn tick() {}
    receive fn run() {
        let _ = mailbox(self, after: 1s, on_full: .Reject).tick();
    }
}

fn main() {
    let w = spawn Worker;
    w.run().expect("run");
}
```
