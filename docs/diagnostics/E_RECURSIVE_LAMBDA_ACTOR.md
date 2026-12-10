# E_RECURSIVE_LAMBDA_ACTOR

A lambda actor refers to the variable that holds its own handle.

A lambda actor (`actor |x: T| { ... }`) cannot call or capture its own handle:
the actor's state would then own a reference to itself.

## Example

```hew,ignore
fn main() {
    let countdown = actor |n: i64| {
        println(n);
        if n > 0 {
            countdown(n - 1).expect("send");
        }
    };
    countdown(3).expect("send");
}
```

## How to fix

Declare a named actor. Inside a receive handler, `self` is the actor's own
handle, and `mailbox(self)` sends it a message without waiting for the reply.

```hew
actor Countdown {
    receive fn tick(n: i64) {
        println(n);
        if n > 0 {
            let inbox = mailbox(self);
            let _ = inbox.tick(n - 1);
        } else {
            stop(self);
        }
    }
}

fn main() {
    let countdown = spawn Countdown;
    countdown.tick(3).expect("tick");
    stopped(countdown);
}
```
