# E_TIMER_WAIT

A timer was told to wait when the mailbox is full.

A timer fires on its own schedule, with no caller that could wait. When the
mailbox is full, it must give up: `on_full: .Reject` drops this message, and
`on_full: .DropNewest` keeps the queue and drops the newest message.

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

Use `.Reject` or `.DropNewest`, or leave `on_full:` out.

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
