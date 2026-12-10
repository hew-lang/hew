# E_MACHINE_SELF

`self` was used inside a machine transition, guard or hook.

Machine rules are pure functions of the current state and the event. Inside
them, `state` is the source state and `event` is the event payload. `self`
means an actor or method receiver and is not bound here.

## Example

```hew,compile_fail
machine Counter {
    events { Inc; }
    state Counting { hits: i64; }
    on Inc: Counting => Counting { hits: self.hits + 1 }
}

fn main() {}
```

## How to fix

Read fields of the current state with `state.field` and of the event with
`event.field`.

```hew
machine Counter {
    events { Inc; }
    state Counting { hits: i64; }
    on Inc: Counting => Counting { hits: state.hits + 1 }
}

fn main() {
    var counter: Counter = .Counting { hits: 0 };
    _ = counter.step(.Inc).expect("step");
    println(counter.state_name());
}
```
