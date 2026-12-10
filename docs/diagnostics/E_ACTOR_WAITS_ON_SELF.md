# E_ACTOR_WAITS_ON_SELF

An actor tried to wait for itself to stop.

`stopped(actor)` waits until the actor has fully stopped. An actor waiting for
itself could never finish its current turn, so it would never stop.

## Example

```hew,compile_fail
actor Worker {
    receive fn finish() {
        stopped(self);
    }
}

fn main() {}
```

## How to fix

Ask the actor to stop with `stop(self)` and let the turn end. Code outside the
actor can then wait with `stopped`.

```hew
actor Worker {
    receive fn finish() {
        stop(self);
    }
}

fn main() {
    let worker = spawn Worker;
    worker.finish().expect("finish");
    stopped(worker);
    println("stopped");
}
```
