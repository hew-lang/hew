# E_RECURSIVE_LAMBDA_ACTOR

A lambda actor refers to the variable that holds its own handle.

A captured value becomes part of the actor's state. Capturing its own
handle would make the actor own a reference to itself. A direct call to the
same handle has a separate [compiler limit](E_LIMIT_LAMBDA_ACTOR_CALL.md).

## Example

```hew,compile_fail
fn main() {
    let worker = actor |n: i64| {
        let _handle = worker;
        println(n);
    };
    worker(3).expect("send");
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
