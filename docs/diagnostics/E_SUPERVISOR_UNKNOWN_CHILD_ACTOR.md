# E_SUPERVISOR_UNKNOWN_CHILD_ACTOR

A supervisor child names an actor that is not in scope.

The name after `child name:` must be an actor or supervisor declared in this
module or imported into it. This is often a misspelling or a missing import.

## Example

```hew,compile_fail
supervisor Service {
    strategy: one_for_one;
    child worker: Wroker { id: 1 };
}

fn main() {}
```

## How to fix

Fix the spelling, or import the actor from its module.

```hew
actor Worker {
    let id: i64;
    receive fn work(value: i64) -> i64 { value + id }
}

supervisor Service {
    strategy: one_for_one;
    intensity: 5 within 10s;
    child first: Worker { id: 1 };
    child second: Worker { id: 2 };
}

fn main() {
    let service = spawn Service;
    println(service.first.work(10).expect("work"));
    println(service.second.work(10).expect("work"));
}
```
