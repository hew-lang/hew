# E_ACTOR_METHOD_OUTSIDE

An actor's private method was called from outside the actor, or from code that
cannot see its state.

A plain `fn` inside an actor is a helper for that actor's own handlers: it
reads and writes the actor's state, so it can only run during one of the
actor's turns. Other code talks to the actor through its `receive fn` handlers.
The same applies inside the actor to a closure, task or callback that may run
outside the current turn.

## Example

```hew,compile_fail
actor Counter {
    var count: i64 = 0;
    fn next() -> i64 { count + 1 }
    receive fn bump() { count = next(); }
}

fn main() {
    let counter = spawn Counter;
    println(Counter.next());
}
```

## How to fix

Expose the behaviour as a `receive fn` and send it a message.

```hew
actor Counter {
    var count: i64 = 0;
    fn next() -> i64 { count + 1 }
    receive fn bump() -> i64 {
        count = next();
        count
    }
}

fn main() {
    let counter = spawn Counter;
    println(counter.bump().expect("bump"));
    stop(counter);
    stopped(counter);
}
```
