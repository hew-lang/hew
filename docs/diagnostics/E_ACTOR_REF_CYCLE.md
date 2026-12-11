# E_ACTOR_REF_CYCLE

Actors hold handles to each other in a cycle, so none of them can stop on its
own.

An actor's state keeps every actor it holds a handle to alive. When `Ping`
holds a `Pong` and `Pong` holds a `Ping`, each keeps the other running even
after nothing else refers to either. This is reported as a warning.

## Example

```hew,compile_fail
actor Ping {
    let peer: Pong;
    receive fn hit() {}
}

actor Pong {
    let peer: Ping;
    receive fn hit() {}
}

fn main() {}
```

## How to fix

Let one side receive the handle as a message argument when it needs to reply,
instead of keeping it in its state, or stop the actors explicitly.

```hew
actor Pong {
    receive fn hit() -> i64 { 1 }
}

actor Ping {
    let peer: Pong;
    receive fn hit() -> i64 {
        peer.hit().expect("pong") + 1
    }
}

fn main() {
    let pong = spawn Pong;
    let ping = spawn Ping { peer: pong };
    println(ping.hit().expect("ping"));
}
```
