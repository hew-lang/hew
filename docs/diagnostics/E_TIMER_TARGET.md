# E_TIMER_TARGET

A timer was set on another actor.

`mailbox(self, after: duration)` schedules a message to the current actor.
Timers belong to the actor that sets them and are cancelled when it stops, so
they cannot target another actor.

## Example

```hew,compile_fail
actor Worker {
    receive fn tick() {}
    receive fn run(other: Worker) {
        let _ = mailbox(other, after: 1s).tick();
    }
}

fn main() {}
```

## How to fix

Set the timer on `self`, and send to the other actor when it fires.

```hew
actor Worker {
    receive fn tick() {
        println("tick");
    }

    receive fn run(other: Worker) {
        let _ = mailbox(self, after: 1ms).tick();
        other.tick().expect("tick");
    }
}

fn main() {
    let a = spawn Worker;
    let b = spawn Worker;
    a.run(b).expect("run");
}
```
