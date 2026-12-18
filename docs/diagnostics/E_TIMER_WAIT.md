# E_TIMER_WAIT

A timer was told to wait when the mailbox is full.

A timer fires without a caller that could wait for capacity. If the
destination cannot admit the message immediately, the timer gives up.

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

Leave out `on_full` or use `.Reject`.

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
