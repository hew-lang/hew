# E_MAILBOX_UNBOUNDED

An actor declared `mailbox unbounded` and tried to change a mailbox limit.

An unbounded mailbox has neither a queue limit nor a waiter limit.
Both `mailbox.set_capacity(n)` and `mailbox.set_waiters(n)` require a
bounded mailbox.

## Example

```hew,compile_fail
actor Worker {
    mailbox unbounded;

    receive fn resize() {
        mailbox.set_waiters(4);
    }
}

fn main() {}
```

## How to fix

Remove `mailbox unbounded;` to start with the default limits of 1,024
messages and 1,024 waiting callers, or declare the initial limits explicitly.
To keep the mailbox unbounded, remove the setter.

```hew
actor Worker {
    mailbox 16 waiters 8;

    receive fn resize() {
        mailbox.set_waiters(4);
    }
}

fn main() {}
```
