# E_MAILBOX_BOUND

A mailbox setter received a bound outside its allowed range.

`mailbox.set_capacity(n)` accepts 1 through 2,147,483,647 queued messages.
`mailbox.set_waiters(n)` accepts 0 through 2,147,483,647 waiting callers.
The compiler checks constant arguments. An out-of-range value computed at
run time faults the actor's turn.

## Example

```hew,compile_fail
actor Worker {
    receive fn resize() {
        mailbox.set_capacity(0);
    }
}

fn main() {}
```

## How to fix

Keep at least one queue slot. To refuse any call that would have to wait
for admission, set the waiter limit to zero.

```hew
actor Worker {
    receive fn resize() {
        mailbox.set_capacity(1);
        mailbox.set_waiters(0);
    }
}

fn main() {}
```
